import { Inject, Injectable } from '@nestjs/common';
import type {
  ChainDataApiV1,
  DelegationHistoryEvent,
  DelegationTarget,
} from '@govtool/data-providers/chain-data';

import { CacheService } from 'src/cache/cache.service';
import { asHttp, withMethod } from 'src/common/errors';
import { LegacyNetwork } from 'src/common/legacy-network';
import { readAll } from 'src/common/snapshot';
import { CHAIN_DATA } from 'src/providers/providers.module';
import {
  AccountInfoResponse,
  DelegationHistoryResponse,
  DelegationHistoryRow,
} from './account.type';

/** A governance delegation, which always names its target. */
type GovernanceDelegation = DelegationHistoryEvent & {
  target: DelegationTarget;
};

/**
 * Newest first. The contract fixes no order, so the epoch decides, then the
 * slot or block where both events carry one; a tie keeps the provider's order.
 */
function newestFirst(
  a: DelegationHistoryEvent,
  b: DelegationHistoryEvent,
): number {
  if (a.at.epoch !== b.at.epoch) return b.at.epoch - a.at.epoch;
  if (a.at.slot !== undefined && b.at.slot !== undefined) {
    return b.at.slot - a.at.slot;
  }
  const blockA = a.at.block ?? a.txRef.block;
  const blockB = b.at.block ?? b.txRef.block;
  if (blockA !== undefined && blockB !== undefined) return blockB - blockA;
  return 0;
}

function toHistoryRow(event: GovernanceDelegation): DelegationHistoryRow {
  const { target } = event;
  return {
    target:
      target.kind === 'drep'
        ? { type: 'drep', dRepId: target.drep.id }
        : {
            type:
              target.target === 'alwaysAbstain' ? 'abstain' : 'noConfidence',
            dRepId: null,
          },
    at: { epoch: event.at.epoch, time: event.at.time ?? null },
    txHash: event.txRef.txHash,
  };
}

@Injectable()
export class AccountService {
  constructor(
    @Inject(CHAIN_DATA) private readonly chain: ChainDataApiV1,
    private readonly cacheService: CacheService,
    private readonly network: LegacyNetwork = new LegacyNetwork(chain),
  ) {}

  async getAccountInfo(stakeKey: string): Promise<AccountInfoResponse> {
    return this.cacheService.getOrSet('accountInfo', stakeKey, () =>
      asHttp(async () => {
        const { data } = await this.chain.accounts.get(
          await this.network.stakeAddress(stakeKey),
        );

        return {
          // The legacy response exposed db-sync's internal row id. No provider
          // carries one now, and the legacy shape has no way to say "absent",
          // so this reports null rather than NaN.
          id: null,
          view: data.stakeAddress,
          isRegistered: data.isRegistered,
          // Optional on the contract: derivable from the address form, so a
          // provider that does not have it cheaply omits it.
          isScriptBased: data.isScriptBased ?? false,
        };
      }),
    );
  }

  /**
   * The account's governance delegation certificates, newest first. The
   * newest is the latest certificate, which may no longer stand: deregistering
   * the stake key or the DRep retiring ends a delegation without one, so the
   * current delegation is AdaHolderService.getCurrentDelegation's answer.
   * An account delegates a handful of times, so the whole history is read and
   * paged here: the contract fixes no order, and a provider may omit the
   * total. A malformed key is a 400 under every provider; 501 where the
   * provider has no history.
   */
  async getDelegationHistory(
    stakeKey: string,
    page: number,
    pageSize: number,
  ): Promise<DelegationHistoryResponse> {
    const rows = await asHttp(async () => {
      // The key first, so a malformed one is a 400 under every provider, as
      // on the other account routes, not the 501 of a provider without the
      // history. The cache keys on the address it names, so every spelling
      // of one account (hex in either case, bech32) shares one entry.
      const stakeAddress = await this.network.stakeAddress(stakeKey);
      return this.cacheService.getOrSet(
        'accountDelegationHistory',
        stakeAddress,
        () => this.readDelegationHistory(stakeAddress),
      );
    });

    const start = (page - 1) * pageSize;
    return {
      elements: rows.slice(start, start + pageSize),
      page,
      pageSize,
      total: rows.length,
    };
  }

  private async readDelegationHistory(
    stakeAddress: string,
  ): Promise<DelegationHistoryRow[]> {
    const accounts = withMethod(
      this.chain.accounts,
      'listDelegationHistory',
      'accounts.listDelegationHistory',
    );
    const events = await readAll(
      (q) =>
        accounts.listDelegationHistory(stakeAddress, {
          ...q,
          kind: 'governance',
        }),
      { label: 'delegation history' },
    );
    return events
      .filter(
        (event): event is GovernanceDelegation =>
          event.kind === 'governance' && event.target !== undefined,
      )
      .sort(newestFirst)
      .map(toHistoryRow);
  }
}
