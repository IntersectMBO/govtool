import { bech32 } from "bech32";
import type {
  CurrentDelegation,
  DelegationHistoryRow,
  GovernanceActionRecord,
  ProposalData,
  ProposalVote,
  VotingPowerHistoryPoint,
} from "@/models";

import { AutomatedVotingOptionCurrentDelegation } from "@/types/automatedVotingOptions";
import { GovernanceActionType } from "@/types/governanceAction";

// Figures for a DRep's own dashboard, from its votes and every governance
// action record. All dates are compared in UTC.

const DAY = 24 * 60 * 60 * 1000;

export type DashboardVote = {
  vote: Pick<ProposalVote, "vote" | "epochNo" | "date"> | null;
  proposal: Pick<ProposalData, "txHash" | "index" | "type" | "createdDate">;
};

export type DashboardAction = Pick<
  GovernanceActionRecord,
  "tx_hash" | "index" | "type" | "epoch_no" | "time" | "status" | "status_times"
>;

export type ActionOutcome =
  | "active"
  | "ratified"
  | "enacted"
  | "expired"
  | "dropped"
  | "unknown";

export const actionKey = (txHash: string, index: number | string) =>
  `${txHash}#${index}`;

const voteKey = ({ proposal }: DashboardVote) =>
  actionKey(proposal.txHash, proposal.index);

const recordKey = (record: DashboardAction) =>
  actionKey(record.tx_hash, record.index);

const share = (part: number, whole: number) =>
  (whole ? Math.round((part / whole) * 100) : 0);

/** Totals and rounded shares of a DRep's yes, no and abstain votes. */
export const voteSummary = (votes: DashboardVote[]) => {
  const cast = votes.filter((row) => row.vote);
  const count = (choice: string) =>
    cast.filter((row) => row.vote?.vote === choice).length;
  const yes = count("yes");
  const no = count("no");
  const abstain = count("abstain");
  const total = cast.length;
  return {
    total,
    yes,
    no,
    abstain,
    yesPct: share(yes, total),
    noPct: share(no, total),
    abstainPct: share(abstain, total),
  };
};

/** Where an action stands, from its record; `unknown` without one. */
export const actionOutcome = (record?: Pick<DashboardAction, "status">): ActionOutcome => {
  if (!record) return "unknown";
  const { status } = record;
  if (status.enacted_epoch !== null) return "enacted";
  if (status.ratified_epoch !== null) return "ratified";
  if (status.dropped_epoch !== null) return "dropped";
  if (status.expired_epoch !== null) return "expired";
  return "active";
};

/**
 * The epochs an action could be voted on: from its submission epoch to the
 * epoch before it was ratified, enacted, dropped or expired, or to the current
 * epoch while it is open.
 */
const votingWindow = (record: DashboardAction, currentEpoch: number) => {
  const ends = [
    record.status.ratified_epoch,
    record.status.enacted_epoch,
    record.status.dropped_epoch,
    record.status.expired_epoch,
  ].filter((epoch): epoch is number => typeof epoch === "number");
  return {
    from: record.epoch_no,
    to: ends.length ? Math.min(...ends) - 1 : currentEpoch,
  };
};

const votableSince = (
  actions: DashboardAction[],
  fromEpoch: number | undefined,
  currentEpoch: number,
) =>
  actions.filter((record) => {
    const { from, to } = votingWindow(record, currentEpoch);
    return to >= (fromEpoch ?? -Infinity) && from <= currentEpoch && from <= to;
  });

/**
 * The epoch a DRep registered in: the latest epoch known (from dated anchors
 * such as action submissions) to have started by the registration date.
 */
export const registrationEpoch = (
  registeredAt: string | undefined,
  anchors: { time: string; epoch: number }[],
) => {
  if (!registeredAt) return undefined;
  const at = new Date(registeredAt).getTime();
  if (Number.isNaN(at)) return undefined;
  const dated = anchors
    .filter(({ time }) => !!time)
    .map(({ time, epoch }) => ({ at: new Date(time).getTime(), epoch }))
    .filter((anchor) => !Number.isNaN(anchor.at));
  const before = dated
    .filter((anchor) => anchor.at <= at)
    .sort((a, b) => b.at - a.at || b.epoch - a.epoch)[0];
  if (!before) return undefined;
  const after = dated
    .filter((anchor) => anchor.at > at)
    .sort((a, b) => a.at - b.at || a.epoch - b.epoch)[0];
  if (!after || after.epoch <= before.epoch) return before.epoch;
  // Epochs are evenly spaced in time, so place the date between the two.
  const elapsed = (at - before.at) / (after.at - before.at);
  return before.epoch + Math.floor(elapsed * (after.epoch - before.epoch));
};

/** Of the actions open since registration, how many the DRep voted on. */
export const participation = (
  votes: DashboardVote[],
  actions: DashboardAction[],
  fromEpoch: number | undefined,
  currentEpoch: number,
) => {
  // Counting every action ever submitted would not be "since registration".
  if (fromEpoch === undefined) return { voted: 0, votable: 0, rate: null };
  const voted = new Set(votes.filter((row) => row.vote).map(voteKey));
  const votable = votableSince(actions, fromEpoch, currentEpoch);
  const count = votable.filter((record) => voted.has(recordKey(record))).length;
  return {
    voted: count,
    votable: votable.length,
    rate: votable.length ? Math.floor((count / votable.length) * 100) : null,
  };
};

/** Dated epochs, to place a registration date: now, submissions and votes. */
export const epochAnchors = (
  actions: DashboardAction[],
  votes: DashboardVote[],
  currentEpoch: number | undefined,
) => [
  ...(currentEpoch !== undefined ? [{ time: new Date().toISOString(), epoch: currentEpoch }] : []),
  ...actions.map((record) => ({ time: record.time, epoch: record.epoch_no })),
  ...votes.flatMap(({ vote }) => (vote ? [{ time: vote.date, epoch: vote.epochNo }] : [])),
];

/**
 * The epoch of the DRep's registration certificate: the backend's
 * registrationEpoch, else its registrationDate placed among dated anchors.
 * Never the newest certificate's date, which a profile update moves, so a
 * backend that sends neither leaves it unknown.
 */
export const registeredEpochOf = (
  dRep:
    | {
        registrationEpoch?: number | null;
        registrationDate?: string | null;
        /** The newest certificate's date: never used here. */
        latestRegistrationDate?: string;
      }
    | undefined,
  anchors: { time: string; epoch: number }[],
) => {
  if (typeof dRep?.registrationEpoch === "number") return dRep.registrationEpoch;
  return dRep?.registrationDate ? registrationEpoch(dRep.registrationDate, anchors) : undefined;
};

/**
 * A directory card's delegator count: the /drep/list row's when the backend
 * sends one (db-sync and Koios do), else the delegators route's total once it
 * is served, else none to show.
 */
export const pickDelegatorCount = (
  rowCount: number | null | undefined,
  route: { isServed: boolean; total?: number; isLoading: boolean },
) => {
  if (typeof rowCount === "number") return { show: true, count: rowCount, isLoading: false };
  if (route.isServed) return { show: true, count: route.total, isLoading: route.isLoading };
  return { show: false, count: undefined, isLoading: false };
};

/** Mean days from an action's submission to the DRep's vote, one decimal. */
export const averageResponseDays = (votes: DashboardVote[]) => {
  const gaps = votes
    .map(({ vote, proposal }) =>
      (vote?.date && proposal.createdDate
        ? new Date(vote.date).getTime() - new Date(proposal.createdDate).getTime()
        : Number.NaN))
    .filter((gap) => Number.isFinite(gap) && gap >= 0);
  if (!gaps.length) return null;
  const mean = gaps.reduce((sum, gap) => sum + gap, 0) / gaps.length / DAY;
  return Math.round(mean * 10) / 10;
};

const epochsVoted = (votes: DashboardVote[]) =>
  new Set(
    votes
      .map(({ vote }) => vote?.epochNo)
      .filter((epoch): epoch is number => typeof epoch === "number"),
  );

/**
 * Consecutive epochs with at least one vote, ending this epoch, or the last
 * one while this epoch has no vote yet.
 */
export const votingStreak = (votes: DashboardVote[], currentEpoch: number) => {
  const epochs = epochsVoted(votes);
  let epoch = epochs.has(currentEpoch) ? currentEpoch : currentEpoch - 1;
  let streak = 0;
  while (epochs.has(epoch)) {
    streak += 1;
    epoch -= 1;
  }
  return streak;
};

/**
 * One row per epoch since registration, newest first, at most `limit`. An
 * epoch's participation is the share of the actions open in it that the DRep
 * had voted on by its end: an action stays open for several epochs but takes
 * one vote, so counting only that epoch's votes would read 0% in the others.
 * `votes` is the number of votes cast in the epoch.
 */
export const epochActivity = (
  votes: DashboardVote[],
  actions: DashboardAction[],
  currentEpoch: number,
  fromEpoch: number | undefined,
  limit: number,
) => {
  const last = Math.max(fromEpoch ?? -Infinity, currentEpoch - limit + 1);
  const windows = actions.map((record) => ({
    key: recordKey(record),
    ...votingWindow(record, currentEpoch),
  }));
  // The epoch of the DRep's vote on each action. /drep/getVotes keeps only
  // the latest vote per action, so a changed vote counts from the epoch of
  // the change, and the epochs before it read that action as not voted.
  // Left out: a vote from before the registration, which retiring cancelled
  // (D160), and one with no epoch, which some providers send as 0.
  const firstCounted = Math.max(1, fromEpoch ?? 1);
  const votedIn = new Map<string, number>();
  votes.forEach((row) => {
    if (row.vote && row.vote.epochNo >= firstCounted) {
      votedIn.set(voteKey(row), row.vote.epochNo);
    }
  });
  return Array.from(
    { length: Math.max(0, currentEpoch - last + 1) },
    (_, offset) => {
      const epoch = currentEpoch - offset;
      const open = windows.filter(({ from, to }) => from <= epoch && epoch <= to);
      const voted = open.filter(({ key }) => (votedIn.get(key) ?? Infinity) <= epoch).length;
      const cast = new Set(
        votes.filter((row) => row.vote?.epochNo === epoch).map(voteKey),
      ).size;
      return {
        epoch,
        available: open.length,
        votes: cast,
        participation: open.length ? Math.floor((voted / open.length) * 100) : null,
        isCurrent: epoch === currentEpoch,
      };
    },
  );
};

export const CATEGORY_TYPES = {
  treasury: [GovernanceActionType.TreasuryWithdrawals],
  protocol: [
    GovernanceActionType.ParameterChange,
    GovernanceActionType.HardForkInitiation,
  ],
  info: [GovernanceActionType.InfoAction],
  committee: [
    GovernanceActionType.NewCommittee,
    GovernanceActionType.NoConfidence,
    GovernanceActionType.NewConstitution,
  ],
} as const;

export type ActionCategory = keyof typeof CATEGORY_TYPES;

export const categoryOf = (type: string): ActionCategory | undefined =>
  (Object.keys(CATEGORY_TYPES) as ActionCategory[]).find((key) =>
    (CATEGORY_TYPES[key] as readonly string[]).includes(type));

/** Votable and voted actions since registration, per design category. */
export const categoryPattern = (
  votes: DashboardVote[],
  actions: DashboardAction[],
  fromEpoch: number | undefined,
  currentEpoch: number,
) => {
  const voted = new Set(votes.filter((row) => row.vote).map(voteKey));
  const votable = votableSince(actions, fromEpoch, currentEpoch);
  return (Object.keys(CATEGORY_TYPES) as ActionCategory[]).map((key) => {
    const inCategory = votable.filter((record) => categoryOf(record.type) === key);
    return {
      key,
      voted: inCategory.filter((record) => voted.has(recordKey(record))).length,
      votable: inCategory.length,
    };
  });
};

export type CalendarDay = {
  date: string;
  count: number;
  level: 0 | 1 | 2 | 3 | 4;
  future: boolean;
};

const utcDay = (time: number) => new Date(time).toISOString().slice(0, 10);

const levelOf = (count: number): CalendarDay["level"] => {
  if (count >= 5) return 4;
  if (count >= 3) return 3;
  return count as 0 | 1 | 2;
};

/** Votes per UTC day as 53 Sunday-first weeks ending with this week. */
export const voteCalendar = (votes: DashboardVote[], today: Date) => {
  const counts = new Map<string, number>();
  votes.forEach(({ vote }) => {
    if (!vote?.date) return;
    const at = new Date(vote.date).getTime();
    if (Number.isNaN(at)) return;
    const day = utcDay(at);
    counts.set(day, (counts.get(day) ?? 0) + 1);
  });
  const todayStart = Date.UTC(
    today.getUTCFullYear(),
    today.getUTCMonth(),
    today.getUTCDate(),
  );
  const firstSunday = todayStart - (today.getUTCDay() + 52 * 7) * DAY;
  return Array.from({ length: 53 }, (_, week) =>
    Array.from({ length: 7 }, (__, weekday) => {
      const time = firstSunday + (week * 7 + weekday) * DAY;
      const date = utcDay(time);
      const count = counts.get(date) ?? 0;
      return { date, count, level: levelOf(count), future: time > todayStart };
    }));
};

const csvCell = (value: string | number | null | undefined) => {
  if (value === null || value === undefined) return "";
  let text = String(value);
  // A cell a spreadsheet would read as a formula is prefixed so it stays text.
  if (/^[=+\-@\t\r]/.test(text)) text = `'${text}`;
  return /[",\r\n]/.test(text) ? `"${text.replace(/"/g, "\"\"")}"` : text;
};

/** RFC 4180 CSV, with formula-like cells defused. */
export const toCsv = (rows: (string | number | null | undefined)[][]) =>
  rows.map((row) => row.map(csvCell).join(",")).join("\r\n");

/**
 * A reward address in hex (header e0 or e1 plus a 28-byte key hash) as
 * bech32: stake1… on mainnet, stake_test1… elsewhere. Undefined otherwise.
 */
export const stakeHexToBech32 = (hex?: string) => {
  if (!hex || !/^e[01][0-9a-f]{56}$/i.test(hex)) return undefined;
  const bytes = (hex.match(/../g) ?? []).map((pair) => parseInt(pair, 16));
  const prefix = hex[1] === "1" ? "stake" : "stake_test";
  return bech32.encode(prefix, bech32.toWords(bytes));
};

type VoterRoles = {
  isRegisteredAsDRep: boolean;
  isRegisteredAsSoleVoter: boolean;
  wasRegisteredAsDRep: boolean;
  wasRegisteredAsSoleVoter: boolean;
  url: string | null;
};

/**
 * The role a wallet holds, or the one it retired from; undefined if it never
 * registered. GovTool switches between DRep and direct voter with an update
 * certificate, while the was* flags read only the latest registration
 * certificate, so after a switch they name the role switched away from. The
 * anchor in force survives retirement (db-sync, Koios and Blockfrost all keep
 * the last one), and an anchor is what makes a registration a DRep.
 */
export const lastRole = (voter: VoterRoles): "drep" | "directVoter" | undefined => {
  if (voter.isRegisteredAsDRep) return "drep";
  if (voter.isRegisteredAsSoleVoter) return "directVoter";
  if (!voter.wasRegisteredAsDRep && !voter.wasRegisteredAsSoleVoter) return undefined;
  return voter.url !== null ? "drep" : "directVoter";
};

/**
 * A wallet that retired as a DRep and is now neither a DRep nor a direct
 * voter, with no registration on its way: it gets the retired DRep dashboard.
 */
export const isRetiredDRep = (
  voter: VoterRoles,
  pending: { registerAsDrep?: unknown },
) =>
  !voter.isRegisteredAsDRep &&
  lastRole(voter) === "drep" &&
  !pending.registerAsDrep;

/**
 * A retired DRep's voting power from its history: the last point at or
 * before the retirement epoch (the last point when that epoch is unknown) and
 * the largest up to it. Points that are not lovelace are skipped. Nothing
 * stands in without a history: today's figure reads 0 once the DRep leaves
 * the distribution.
 */
export const retiredPowerFigures = (
  points: VotingPowerHistoryPoint[] | undefined,
  retiredEpoch?: number,
): { final?: number; peak?: number } => {
  const tenure = (points ?? [])
    .filter((point) => /^\d+$/.test(String(point.votingPower)))
    .filter((point) => retiredEpoch === undefined || point.epoch <= retiredEpoch)
    .sort((a, b) => a.epoch - b.epoch)
    .map((point) => Number(point.votingPower));
  if (!tenure.length) return {};
  return { final: tenure[tenure.length - 1], peak: Math.max(...tenure) };
};

/** Whole calendar months from one date to another, in UTC. */
export const tenureMonths = (from?: string | null, to?: string | null) => {
  if (!from || !to) return undefined;
  const start = new Date(from);
  const end = new Date(to);
  if (Number.isNaN(start.getTime()) || Number.isNaN(end.getTime()) || end < start) {
    return undefined;
  }
  return (
    (end.getUTCFullYear() - start.getUTCFullYear()) * 12 +
    end.getUTCMonth() -
    start.getUTCMonth() -
    (end.getUTCDate() < start.getUTCDate() ? 1 : 0)
  );
};

/** Where a delegation points, from the current delegation's `dRepView`. */
export const delegationTarget = (
  view: string | null | undefined,
): DelegationHistoryRow["target"]["type"] => {
  if (view === AutomatedVotingOptionCurrentDelegation.drep_always_abstain) return "abstain";
  if (view === AutomatedVotingOptionCurrentDelegation.drep_always_no_confidence) return "noConfidence";
  return "drep";
};

/**
 * A DRep credential's hash in lower-case hex, from its CIP-129 id (a header
 * byte, then the hash), its CIP-105 id or the hex itself; undefined for
 * anything else, such as the predefined options.
 */
export const dRepHashOf = (id: string | null | undefined): string | undefined => {
  if (!id) return undefined;
  if (/^[0-9a-f]{56}$/i.test(id)) return id.toLowerCase();
  try {
    const bytes = Buffer.from(bech32.fromWords(bech32.decode(id, 120).words));
    if (bytes.length === 29) return bytes.subarray(1).toString("hex");
    if (bytes.length === 28) return bytes.toString("hex");
  } catch {
    // Not a bech32 id.
  }
  return undefined;
};

/** Whether two DRep ids, in any of CIP-129, CIP-105 or hex, name one DRep. */
export const sameDRep = (a: string | null | undefined, b: string | null | undefined): boolean => {
  const hash = dRepHashOf(a);
  return !!hash && hash === dRepHashOf(b);
};

/**
 * Which delegation history row still stands, if any. The history lists
 * certificates, newest first, and the newest one may not stand: a
 * deregistered stake key or a retired DRep ends a delegation without a new
 * certificate (D178). So a row is current only when it is the certificate
 * behind the account's current delegation, matched by its transaction. A
 * current delegation without a transaction falls back to the newest row, and
 * only when that row delegates where the account does now. Undefined while
 * the current delegation is unknown, or when none stands.
 */
export const currentDelegationIndex = (
  events: Pick<DelegationHistoryRow, "txHash" | "target">[],
  current: CurrentDelegation | undefined,
): number | undefined => {
  if (!current) return undefined;
  if (current.txHash) {
    const index = events.findIndex(({ txHash }) => txHash === current.txHash);
    return index >= 0 ? index : undefined;
  }
  const newest = events[0];
  if (!newest) return undefined;
  const type = delegationTarget(current.dRepView);
  if (newest.target.type !== type) return undefined;
  if (type !== "drep") return 0;
  const standing = dRepHashOf(current.dRepHash) ?? dRepHashOf(current.dRepView);
  return standing && dRepHashOf(newest.target.dRepId) === standing ? 0 : undefined;
};

/**
 * When a DRep registered: its latest registration certificate's date, or
 * undefined. A backend without registrationDate sends only
 * latestRegistrationDate, the newest registration or update certificate's,
 * which a profile update moves, so it is never shown as the registration; a
 * null registrationDate is a registration the provider cannot date.
 */
export const registrationDateOf = (
  dRep?: { registrationDate?: string | null; latestRegistrationDate?: string } | null,
): string | undefined => dRep?.registrationDate || undefined;
