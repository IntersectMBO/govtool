import {
  Inject,
  Injectable,
  UnprocessableEntityException,
} from '@nestjs/common';
import type {
  ChainDataApiV1,
  DelegationHistoryEvent,
  DelegationTarget,
} from '@govtool/data-providers/chain-data';

import { CacheService } from 'src/cache/cache.service';
import { asHttp, withMethod } from 'src/common/errors';
import { LegacyNetwork } from 'src/common/legacy-network';
import { readAll, RowLimitError } from 'src/common/snapshot';
import { CHAIN_DATA } from 'src/providers/providers.module';
import {
  AccountInfoResponse,
  DelegationHistoryResponse,
  DelegationHistoryRow,
} from './account.type';

/**
 * The most delegation certificates one request reads from the provider: two
 * pages of SNAPSHOT_PAGE_SIZE. Re-delegating every mainnet epoch (73 a year)
 * takes over thirteen years to pass it.
 */
export const MAX_DELEGATION_CERTIFICATES = 1_000;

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
   * The whole history is read and paged here, since the contract fixes no
   * order and a provider may omit the total, so one read is capped at
   * MAX_DELEGATION_CERTIFICATES: a longer history is a 422. A malformed key
   * is a 400 under every provider; 501 where the provider has no history.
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

    if (rows === null) {
      throw new UnprocessableEntityException({
        errorType: 'LimitExceededError',
        message: `The account has more than ${MAX_DELEGATION_CERTIFICATES} delegation certificates, more than this route reads.`,
      });
    }

    const start = (page - 1) * pageSize;
    return {
      elements: rows.slice(start, start + pageSize),
      page,
      pageSize,
      total: rows.length,
    };
  }

  /**
   * `null` for a history longer than MAX_DELEGATION_CERTIFICATES. It is
   * cached like an answer, so such an account costs one read per cache
   * entry, not one per request: one provider page when the provider reports
   * a total, three without.
   */
  private async readDelegationHistory(
    stakeAddress: string,
  ): Promise<DelegationHistoryRow[] | null> {
    const accounts = withMethod(
      this.chain.accounts,
      'listDelegationHistory',
      'accounts.listDelegationHistory',
    );
    let events: DelegationHistoryEvent[];
    try {
      events = await readAll(
        (q) =>
          accounts.listDelegationHistory(stakeAddress, {
            ...q,
            kind: 'governance',
          }),
        {
          label: 'delegation history',
          maxRows: MAX_DELEGATION_CERTIFICATES,
        },
      );
    } catch (error) {
      if (error instanceof RowLimitError) {
        return null;
      }
      throw error;
    }
    return events
      .filter(
        (event): event is GovernanceDelegation =>
          event.kind === 'governance' && event.target !== undefined,
      )
      .sort(newestFirst)
      .map(toHistoryRow);
  }
}
