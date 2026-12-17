import type {
  GovernanceActionRecord,
  GovernanceActionStatus,
  GovernanceActionVoteAggregate,
} from "@/models";
import { voteAggregateResult } from "@/utils/voteAggregate";

const HOUR = 60 * 60 * 1000;
const DAY = 24 * HOUR;

/** "4d 1h" or "5h 20m" until the expiry date; undefined once it has passed. */
export const timeLeft = (expiry: string | undefined, now = new Date()) => {
  if (!expiry) return undefined;
  const remaining = new Date(expiry).getTime() - now.getTime();
  if (!(remaining > 0)) return undefined;
  const days = Math.floor(remaining / DAY);
  const hours = Math.floor((remaining % DAY) / HOUR);
  if (days > 0) return `${days}d ${hours}h`;
  const minutes = Math.floor((remaining % HOUR) / 60000);
  return `${hours}h ${minutes}m`;
};

type Withdrawal = { receivingAddress: string; amount: number };

/** Lovelace a treasury withdrawal moves; undefined for any other action. */
export const treasuryTotal = (details: unknown) => {
  if (!Array.isArray(details)) return undefined;
  const amounts = (details as Withdrawal[])
    .map((item) => item?.amount)
    .filter((amount): amount is number => typeof amount === "number");
  return amounts.length
    ? amounts.reduce((sum, amount) => sum + amount, 0)
    : undefined;
};

/**
 * One role's tally in percent of its non-abstaining total: yes, everything
 * that is not yes (no plus not voted, as ratification counts it), explicit no
 * votes alone, and the threshold.
 */
export const voteBar = (aggregate: GovernanceActionVoteAggregate) => {
  const result = voteAggregateResult(aggregate);
  if (!result || result.yesPercentage === undefined) return undefined;
  const { numerator, denominator } = aggregate.threshold;
  const ratification = Number(result.ratification);
  return {
    yesPercent: result.yesPercentage,
    noPercent: result.noPercentage ?? 0,
    votedNoPercent:
      ratification > 0
        ? Math.round((Number(aggregate.no) / ratification) * 10000) / 100
        : 0,
    thresholdPercent: Math.round((numerator / denominator) * 1000) / 10,
    passing: result.passing,
  };
};

export type DecidedStatus = {
  /** dropped: removed once a sibling of the same purpose was enacted. */
  key: "enacted" | "ratified" | "expired" | "dropped";
  /** When the action reached this status: enactment for an enacted one. */
  time: string | null;
  /** When the vote was decided: ratification for an enacted action. */
  decidedAt: string | null;
  ratified: boolean;
};

/** How a concluded action ended; undefined while it is still live. */
export const decidedStatus = ({
  status,
  status_times: times,
}: Pick<GovernanceActionRecord, "status" | "status_times">):
  | DecidedStatus
  | undefined => {
  if (status.enacted_epoch !== null)
    return {
      key: "enacted",
      time: times.enacted_time,
      decidedAt: times.ratified_time ?? times.enacted_time,
      ratified: true,
    };
  if (status.ratified_epoch !== null)
    return { key: "ratified", time: times.ratified_time, decidedAt: times.ratified_time, ratified: true };
  // An expired action is also dropped, an epoch later: expiry is the outcome.
  if (status.expired_epoch !== null) {
    const time = times.expired_time ?? times.dropped_time;
    return { key: "expired", time, decidedAt: time, ratified: false };
  }
  if (status.dropped_epoch !== null)
    return {
      key: "dropped",
      time: times.dropped_time,
      decidedAt: times.dropped_time,
      ratified: false,
    };
  return undefined;
};

export type ActionPhase = "live" | "enacted" | "ratified" | "expired" | "dropped" | "closed";

/**
 * The last epoch in which an action takes votes. Its expiry epoch is the
 * submission epoch + gov_action_lifetime + 1: the ledger refuses votes once
 * the submission epoch + lifetime has passed (votingWindow's lastEpoch), so
 * voting closes at the start of the expiry epoch, which is the expiryDate.
 */
export const lastVotingEpoch = (expiryEpochNo: number) => expiryEpochNo - 1;

/**
 * Where an action stands for a card: its outcome when the row carries one
 * (no list row does yet; a details page passes its record's), else live up to
 * its last voting epoch and "closed" from its expiry epoch on, since expiry
 * alone cannot tell ratified from expired.
 */
export const actionPhase = (
  { status, expiryEpochNo }: { status?: GovernanceActionStatus; expiryEpochNo?: number },
  currentEpoch?: number,
): ActionPhase => {
  if (status) {
    if (status.enacted_epoch !== null) return "enacted";
    if (status.ratified_epoch !== null) return "ratified";
    if (status.expired_epoch !== null) return "expired";
    if (status.dropped_epoch !== null) return "dropped";
  }
  if (
    typeof expiryEpochNo === "number" &&
    typeof currentEpoch === "number" &&
    currentEpoch > lastVotingEpoch(expiryEpochNo)
  ) {
    return "closed";
  }
  return "live";
};
