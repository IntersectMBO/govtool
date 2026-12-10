import { Inject, Injectable } from '@nestjs/common';
import type { ChainDataApiV1 } from '@govtool/data-providers/chain-data';

import { CacheService } from 'src/cache/cache.service';
import { asHttp } from 'src/common/errors';
import { dbInteger, type ApiInteger } from 'src/common/integer';
import { CHAIN_DATA } from 'src/providers/providers.module';
import {
  GetNetworkInfoResponse,
  GetNetworkMetricsResponse,
  GetNetworkTotalStakeResponse,
} from './network.type';

@Injectable()
export class NetworkService {
  constructor(
    @Inject(CHAIN_DATA) private readonly chain: ChainDataApiV1,
    private readonly cacheService: CacheService,
  ) {}

  async getNetworkInfo(): Promise<GetNetworkInfoResponse> {
    return this.cacheService.getOrSet('networkInfo', 'default', () =>
      asHttp(async () => {
        const { data } = await this.chain.network.getNetworkInfo();
        return {
          // Wall clock, not a chain value — the legacy field is the server's
          // own time and is what the frontend compares epoch boundaries to.
          currentTime: new Date().toISOString(),
          epochNo: data.currentEpoch,
          // Optional on a `ChainPoint`: a source may date the tip by slot
          // alone. The legacy field is a required number.
          blockNo: data.tip.block ?? 0,
          networkName: data.network,
        };
      }),
    );
  }

  async getNetworkTotalStake(): Promise<GetNetworkTotalStakeResponse> {
    return this.cacheService.getOrSet('networkTotalStake', 'default', () =>
      asHttp(async () => {
        const { data } = await this.chain.network.getStakeDistribution();
        const activeDReps = data.totalStakeControlledByDReps;
        const noConfidence = data.alwaysNoConfidenceVotingPower;
        return {
          // As the Haskell backend reported it: active DReps plus the
          // always-no-confidence stake, which the ledger counts in the DRep
          // denominator. The frontend divides the DRep yes and no stake,
          // which already include it, by this figure.
          totalStakeControlledByDReps:
            activeDReps === undefined || noConfidence === undefined
              ? null
              : this.toInteger(
                  (BigInt(activeDReps) + BigInt(noConfidence)).toString(),
                ),
          totalStakeControlledBySPOs: this.optional(
            data.totalStakeControlledBySPOs,
          ),
          alwaysAbstainVotingPower: this.optional(
            data.alwaysAbstainVotingPower,
          ),
          alwaysNoConfidenceVotingPower: this.optional(noConfidence),
        };
      }),
    );
  }

  /**
   * The thirteen legacy counters, assembled from the resources that own them.
   *
   * There is no metrics resource any more: the committee's size and quorum are
   * committee state, the DRep counts are the DRep directory's, and the stake
   * total is the network's. Five of the thirteen had no owner to move to —
   * they counted rows nothing reads — and those are null rather than failing
   * the whole response, which would take the dashboard down for numbers no
   * screen renders. So is any counter the provider omits: null, never 0, which
   * would read as a count (D179).
   */
  async getNetworkMetrics(): Promise<GetNetworkMetricsResponse> {
    return this.cacheService.getOrSet('networkMetrics', 'default', () =>
      asHttp(async () => {
        // Written out rather than destructured: `test/capabilities.spec.ts`
        // greps `this.chain.…` for the call sites behind each declared
        // feature, and a shorthand here would hide one.
        const [counts, actions, committee, stake] = await Promise.all([
          this.chain.governance.dreps.getCounts?.(),
          this.chain.governance.proposals.list({ page: 1, size: 1 }),
          this.chain.governance.committee.getCommittee(),
          this.chain.network.getStakeDistribution(),
        ]);

        return {
          uniqueDelegators: null,
          totalDelegations: null,
          totalGovernanceActions: actions.data.total ?? null,
          totalDRepVotes: null,
          totalRegisteredDReps: counts?.data.totalRegistered ?? null,
          totalDRepDistr: this.optional(stake.data.totalStakeControlledByDReps),
          totalActiveDReps: counts?.data.totalActive ?? null,
          totalInactiveDReps: counts?.data.totalInactive ?? null,
          // Was "registered with a valid CIP-119 document". Compliance is a
          // property of the document, which chain data no longer resolves.
          totalActiveCIP119CompliantDReps: null,
          // Direct voters are not a ledger concept and are gone from the
          // contract; the nearest fact, a DRep registered with no anchor, is
          // `anonymous` and is a different set.
          totalRegisteredDirectVoters: null,
          noOfCommitteeMembers: committee.data.members.length,
          quorumNumerator: committee.data.quorum.numerator,
          quorumDenominator: committee.data.quorum.denominator,
        };
      }),
    );
  }

  /**
   * The governance stake breakdown is optional on the contract: a provider
   * has it only once it has aggregated the epoch's DRep or pool distribution;
   * db-sync and Koios leave the SPO total out when no pool has a voting power
   * for the epoch yet. A figure it does not have is null, never 0, which
   * would read as "no stake", and the frontend shows that role without
   * shares (D179). Failing the whole response instead took the DRep shares
   * down with a missing SPO total.
   */
  private optional(value: string | undefined): ApiInteger | null {
    return value === undefined ? null : this.toInteger(value);
  }

  /**
   * Exact, not rounded: total supply is above Number.MAX_SAFE_INTEGER, so a
   * stake total that fits in a double stays a number and anything larger
   * becomes a bigint, which the response interceptor writes to JSON without
   * quoting or rounding it.
   */
  private toInteger(value: string | number): ApiInteger {
    return dbInteger(value);
  }
}
