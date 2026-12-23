import { bech32 } from "bech32";
import { describe, expect, it } from "vitest";

import { GovernanceActionType } from "@/types/governanceAction";

import {
  actionOutcome,
  averageResponseDays,
  categoryPattern,
  epochActivity,
  isRetiredDRep,
  lastRole,
  participation,
  registeredEpochOf,
  pickDelegatorCount,
  registrationEpoch,
  stakeHexToBech32,
  tenureMonths,
  toCsv,
  voteCalendar,
  voteSummary,
  votingStreak,
  type DashboardAction,
  type DashboardVote,
  currentDelegationIndex,
  dRepHashOf,
  registrationDateOf,
  sameDRep,
} from "../drepDashboard";

const NO_STATUS = {
  ratified_epoch: null,
  enacted_epoch: null,
  dropped_epoch: null,
  expired_epoch: null,
};
const NO_TIMES = {
  ratified_time: null,
  enacted_time: null,
  dropped_time: null,
  expired_time: null,
};

const action = (
  id: string,
  epoch: number,
  over: Partial<DashboardAction> = {},
): DashboardAction => ({
  tx_hash: id,
  index: 0,
  type: GovernanceActionType.InfoAction,
  epoch_no: epoch,
  time: `2026-01-${String((epoch % 28) + 1).padStart(2, "0")}T00:00:00Z`,
  status: NO_STATUS,
  status_times: NO_TIMES,
  ...over,
});

const vote = (
  id: string,
  epoch: number,
  choice: "yes" | "no" | "abstain" = "yes",
  over: { date?: string; createdDate?: string; type?: string } = {},
): DashboardVote => ({
  vote: { vote: choice, epochNo: epoch, date: over.date ?? "2026-03-01T00:00:00Z" },
  proposal: {
    txHash: id,
    index: 0,
    type: (over.type ?? GovernanceActionType.InfoAction) as GovernanceActionType,
    createdDate: over.createdDate ?? "2026-02-27T00:00:00Z",
  },
});

describe("voteSummary", () => {
  it("counts each choice and rounds the shares", () => {
    const votes = [
      ...Array.from({ length: 7 }, (_, i) => vote(`y${i}`, 1, "yes")),
      vote("n", 1, "no"),
      vote("n2", 1, "no"),
      vote("a", 1, "abstain"),
      { vote: null, proposal: vote("x", 1).proposal },
    ];
    expect(voteSummary(votes)).toEqual({
      total: 10, yes: 7, no: 2, abstain: 1, yesPct: 70, noPct: 20, abstainPct: 10,
    });
  });

  it("reports zero shares for no votes", () => {
    expect(voteSummary([])).toMatchObject({ total: 0, yesPct: 0, noPct: 0, abstainPct: 0 });
  });
});

describe("actionOutcome", () => {
  it("prefers enacted, then ratified, dropped and expired", () => {
    expect(actionOutcome(action("a", 1, { status: { ...NO_STATUS, ratified_epoch: 5, enacted_epoch: 6 } }))).toBe("enacted");
    expect(actionOutcome(action("a", 1, { status: { ...NO_STATUS, ratified_epoch: 5 } }))).toBe("ratified");
    expect(actionOutcome(action("a", 1, { status: { ...NO_STATUS, dropped_epoch: 5, expired_epoch: 5 } }))).toBe("dropped");
    expect(actionOutcome(action("a", 1, { status: { ...NO_STATUS, expired_epoch: 5 } }))).toBe("expired");
  });

  it("is active with no status and unknown without a record", () => {
    expect(actionOutcome(action("a", 1))).toBe("active");
    expect(actionOutcome(undefined)).toBe("unknown");
  });
});

describe("registrationEpoch", () => {
  const anchors = [
    { time: "2026-01-01T00:00:00Z", epoch: 500 },
    { time: "2026-01-11T00:00:00Z", epoch: 502 },
    { time: "2026-01-21T00:00:00Z", epoch: 504 },
  ];

  it("takes the latest epoch known to have started by the registration date", () => {
    expect(registrationEpoch("2026-01-15T00:00:00Z", anchors)).toBe(502);
    expect(registrationEpoch("2026-01-21T00:00:00Z", anchors)).toBe(504);
  });

  it("interpolates between the anchors either side of the registration", () => {
    const sparse = [
      { time: "2026-01-01T00:00:00Z", epoch: 500 },
      { time: "2026-02-20T00:00:00Z", epoch: 510 },
    ];
    expect(registrationEpoch("2026-01-26T00:00:00Z", sparse)).toBe(505);
  });

  it("ignores anchors without a time", () => {
    const withNull = [
      { time: null as unknown as string, epoch: 600 },
      { time: "2026-01-01T00:00:00Z", epoch: 500 },
    ];
    expect(registrationEpoch("2026-01-02T00:00:00Z", withNull)).toBe(500);
  });

  it("is undefined before every anchor or without a date", () => {
    expect(registrationEpoch("2025-12-01T00:00:00Z", anchors)).toBeUndefined();
    expect(registrationEpoch(undefined, anchors)).toBeUndefined();
  });
});

describe("participation", () => {
  const actions = [
    action("old", 400, { status: { ...NO_STATUS, expired_epoch: 410 } }),
    action("ratified", 500, { status: { ...NO_STATUS, ratified_epoch: 503 } }),
    action("live", 505),
    action("live2", 506),
  ];

  it("counts the actions open since registration that the DRep voted on", () => {
    const votes = [vote("ratified", 501), vote("live", 506), vote("old", 405)];
    expect(participation(votes, actions, 501, 507)).toEqual({ voted: 2, votable: 3, rate: 66 });
  });

  it("has no rate when nothing was votable", () => {
    expect(participation([], [], 501, 507)).toEqual({ voted: 0, votable: 0, rate: null });
  });

  it("treats an action as closed from its ratification epoch", () => {
    expect(participation([], actions, 503, 507).votable).toBe(2);
  });

  it("has no rate when the registration epoch is unknown, rather than counting every action", () => {
    const votes = [vote("ratified", 501)];
    expect(participation(votes, actions, undefined, 507).rate).toBeNull();
  });
});

describe("registeredEpochOf", () => {
  const anchors = [
    { time: "2025-01-01T00:00:00Z", epoch: 400 },
    { time: "2026-01-01T00:00:00Z", epoch: 500 },
  ];

  it("takes the registration certificate's epoch when the backend sends it", () => {
    const dRep = { registrationEpoch: 450, registrationDate: null };
    expect(registeredEpochOf(dRep, anchors)).toBe(450);
  });

  it("places the registration certificate's date among dated anchors", () => {
    // Five months into a year of 100 epochs.
    expect(registeredEpochOf({ registrationDate: "2025-06-01T00:00:00Z" }, anchors)).toBe(441);
  });

  it("never counts from the latest update", () => {
    // An older backend sends only the newest certificate, which an update moves.
    const olderBackend = { latestRegistrationDate: "2026-02-01T00:00:00Z" };
    expect(registeredEpochOf(olderBackend, anchors)).toBeUndefined();
    expect(registeredEpochOf({ registrationDate: null }, anchors)).toBeUndefined();
  });
});

describe("pickDelegatorCount", () => {
  const route = { isServed: true, total: 12, isLoading: false };

  it("prefers the directory row's count, zero included", () => {
    expect(pickDelegatorCount(920, route)).toEqual({ show: true, count: 920, isLoading: false });
    expect(pickDelegatorCount(0, route)).toEqual({ show: true, count: 0, isLoading: false });
  });

  it("falls back to the delegators route, then to nothing", () => {
    expect(pickDelegatorCount(null, route)).toEqual({ show: true, count: 12, isLoading: false });
    expect(pickDelegatorCount(undefined, { ...route, isServed: false })).toEqual({
      show: false,
      count: undefined,
      isLoading: false,
    });
  });
});

describe("averageResponseDays", () => {
  it("averages the days from submission to vote, to one decimal", () => {
    const votes = [
      vote("a", 1, "yes", { createdDate: "2026-03-01T00:00:00Z", date: "2026-03-02T00:00:00Z" }),
      vote("b", 1, "yes", { createdDate: "2026-03-01T00:00:00Z", date: "2026-03-03T12:00:00Z" }),
    ];
    expect(averageResponseDays(votes)).toBe(1.8);
  });

  it("is null with no dated votes", () => {
    expect(averageResponseDays([])).toBeNull();
  });
});

describe("votingStreak", () => {
  it("counts consecutive epochs with a vote, ending this epoch", () => {
    expect(votingStreak([vote("a", 10), vote("b", 9), vote("c", 8), vote("d", 6)], 10)).toBe(3);
  });

  it("ends at the previous epoch while this one has no vote yet", () => {
    expect(votingStreak([vote("b", 9), vote("c", 8)], 10)).toBe(2);
  });

  it("is zero when the last two epochs have no vote", () => {
    expect(votingStreak([vote("c", 7)], 10)).toBe(0);
  });
});

describe("epochActivity", () => {
  const actions = [
    action("a", 8),
    action("b", 9, { status: { ...NO_STATUS, ratified_epoch: 10 } }),
    action("c", 10),
  ];

  it("lists each epoch since registration, newest first", () => {
    const rows = epochActivity([vote("a", 9), vote("b", 9), vote("c", 10)], actions, 10, 9, 8);
    // Epoch 10: a (voted in 9) and c (voted in 10) are open, both voted on.
    expect(rows).toEqual([
      { epoch: 10, available: 2, votes: 1, participation: 100, isCurrent: true },
      { epoch: 9, available: 2, votes: 2, participation: 100, isCurrent: false },
    ]);
  });

  it("counts an action open in an epoch as voted once the DRep voted on it by that epoch's end", () => {
    // Five actions open across 672-674, each voted on once (issue 4354: a
    // DRep that voted on all of them read 20%, 0%, 0%).
    const open = ["p", "q", "r", "s", "t"].map((id) => action(id, 670));
    const votes = [vote("p", 672), vote("q", 672), vote("r", 673), vote("s", 674), vote("t", 674)];
    const rows = epochActivity(votes, open, 674, 670, 3);
    expect(rows.map(({ epoch, participation: rate }) => [epoch, rate])).toEqual([
      [674, 100],
      [673, 60],
      [672, 40],
    ]);
    expect(rows.map((row) => row.votes)).toEqual([2, 1, 2]);
  });

  it("reads 100% in every epoch for a DRep that voted on each action when it opened", () => {
    const open = [action("p", 672), action("q", 673)];
    const rows = epochActivity([vote("p", 672), vote("q", 673)], open, 674, 672, 3);
    expect(rows.map((row) => row.participation)).toEqual([100, 100, 100]);
  });

  it("leaves out votes with no epoch, which some providers send as 0", () => {
    const open = [action("p", 670), action("q", 670)];
    const rates = (from?: number) =>
      epochActivity([vote("p", 0), vote("q", 673)], open, 674, from, 3)
        .map((row) => row.participation);
    expect(rates(670)).toEqual([50, 50, 0]);
    // The registration can be unknown, or in a devnet's epoch 0.
    expect(rates(undefined)).toEqual([50, 50, 0]);
    expect(rates(0)).toEqual([50, 50, 0]);
  });

  it("leaves out votes from before the current registration, which retiring cancelled", () => {
    // Voted on p in 650, retired, registered again in 654, then voted on q.
    const open = [action("p", 650), action("q", 654)];
    const rows = epochActivity([vote("p", 650), vote("q", 655)], open, 656, 654, 8);
    expect(rows.map((row) => [row.epoch, row.participation])).toEqual([
      [656, 50],
      [655, 50],
      [654, 0],
    ]);
  });

  it("counts a vote cast in the epoch of the registration", () => {
    const rows = epochActivity([vote("p", 654)], [action("p", 650)], 655, 654, 8);
    expect(rows.map((row) => row.participation)).toEqual([100, 100]);
  });

  it("stops at the row limit", () => {
    expect(epochActivity([], actions, 10, undefined, 2).map((row) => row.epoch)).toEqual([10, 9]);
  });
});

describe("categoryPattern", () => {
  it("groups votable actions into the four design categories", () => {
    const actions = [
      action("t", 5, { type: GovernanceActionType.TreasuryWithdrawals }),
      action("t2", 5, { type: GovernanceActionType.TreasuryWithdrawals }),
      action("p", 5, { type: GovernanceActionType.HardForkInitiation }),
      action("c", 5, { type: GovernanceActionType.NewConstitution }),
    ];
    const rows = categoryPattern([vote("t", 5), vote("p", 5)], actions, 5, 6);
    expect(rows).toEqual([
      { key: "treasury", voted: 1, votable: 2 },
      { key: "protocol", voted: 1, votable: 1 },
      { key: "info", voted: 0, votable: 0 },
      { key: "committee", voted: 0, votable: 1 },
    ]);
  });
});

describe("voteCalendar", () => {
  it("lays out 53 Sunday-first weeks ending with this week, with levels", () => {
    const today = new Date("2026-11-18T10:00:00Z"); // a Wednesday
    const votes = [
      vote("a", 1, "yes", { date: "2026-11-17T08:00:00Z" }),
      vote("b", 1, "yes", { date: "2026-11-17T09:00:00Z" }),
    ];
    const weeks = voteCalendar(votes, today);
    expect(weeks).toHaveLength(53);
    expect(weeks.every((week) => week.length === 7)).toBe(true);
    const last = weeks[52];
    expect(last[0].date).toBe("2026-11-15");
    expect(last[2]).toMatchObject({ date: "2026-11-17", count: 2, level: 2, future: false });
    expect(last[4].future).toBe(true);
  });
});

describe("toCsv", () => {
  it("quotes separators and defuses formula cells", () => {
    expect(toCsv([["Title", "Vote"], ["A, \"B\"", "=1+1"], ["-2", null]])).toBe(
      "Title,Vote\r\n\"A, \"\"B\"\"\",'=1+1\r\n'-2,",
    );
  });
});

describe("stakeHexToBech32", () => {
  const hash = "ab".repeat(28);

  it("encodes a mainnet and a testnet reward address", () => {
    const main = stakeHexToBech32(`e1${hash}`);
    const test = stakeHexToBech32(`E0${hash}`);
    expect(main?.startsWith("stake1")).toBe(true);
    expect(test?.startsWith("stake_test1")).toBe(true);
    const decoded = bech32.decode(main ?? "");
    expect(Buffer.from(bech32.fromWords(decoded.words)).toString("hex")).toBe(`e1${hash}`);
  });

  it("refuses anything that is not a 29-byte reward address", () => {
    expect(stakeHexToBech32(`01${hash}`)).toBeUndefined();
    expect(stakeHexToBech32("e1abc")).toBeUndefined();
    expect(stakeHexToBech32(undefined)).toBeUndefined();
  });
});

describe("lastRole", () => {
  const none = {
    isRegisteredAsDRep: false,
    isRegisteredAsSoleVoter: false,
    wasRegisteredAsDRep: false,
    wasRegisteredAsSoleVoter: false,
    url: null,
  };

  it("is the role held now", () => {
    expect(lastRole({ ...none, isRegisteredAsDRep: true, url: "https://x" })).toBe("drep");
    // A DRep that switched to direct voting with an update certificate.
    expect(lastRole({ ...none, isRegisteredAsSoleVoter: true, wasRegisteredAsDRep: true }))
      .toBe("directVoter");
  });

  it("is the role retired from, by the anchor in force, whatever the latest registration was", () => {
    // Registered as a direct voter, became a DRep, then retired.
    expect(lastRole({ ...none, wasRegisteredAsSoleVoter: true, url: "https://x" })).toBe("drep");
    // Registered as a DRep, switched to direct voting, then retired.
    expect(lastRole({ ...none, wasRegisteredAsDRep: true })).toBe("directVoter");
  });

  it("is nothing for a wallet that never registered", () => {
    expect(lastRole(none)).toBeUndefined();
  });
});

describe("isRetiredDRep", () => {
  const voter = {
    isRegisteredAsDRep: false,
    wasRegisteredAsDRep: true,
    isRegisteredAsSoleVoter: false,
    wasRegisteredAsSoleVoter: false,
    url: "https://example.com/drep.jsonld" as string | null,
  };

  it("follows the anchor in force, not the latest registration certificate", () => {
    const switchedFirst = { ...voter, wasRegisteredAsDRep: false, wasRegisteredAsSoleVoter: true };
    expect(isRetiredDRep(switchedFirst, {})).toBe(true);
    expect(isRetiredDRep({ ...voter, url: null }, {})).toBe(false);
  });

  it("is a former DRep that is neither a DRep nor a direct voter now", () => {
    expect(isRetiredDRep(voter, {})).toBe(true);
  });

  it("is not while registering again, nor for a direct voter or a current DRep", () => {
    expect(isRetiredDRep(voter, { registerAsDrep: { transactionHash: "t" } })).toBe(false);
    expect(isRetiredDRep({ ...voter, isRegisteredAsSoleVoter: true }, {})).toBe(false);
    expect(isRetiredDRep({ ...voter, isRegisteredAsDRep: true }, {})).toBe(false);
    expect(isRetiredDRep({ ...voter, wasRegisteredAsDRep: false, url: null }, {})).toBe(false);
  });
});

describe("tenureMonths", () => {
  it("counts whole months between two dates", () => {
    expect(tenureMonths("2025-03-15T00:00:00Z", "2026-08-20T00:00:00Z")).toBe(17);
    expect(tenureMonths("2026-03-15T00:00:00Z", "2026-03-20T00:00:00Z")).toBe(0);
  });

  it("is undefined for a missing or reversed range", () => {
    expect(tenureMonths(undefined, "2026-08-20T00:00:00Z")).toBeUndefined();
    expect(tenureMonths("2026-08-20T00:00:00Z", "2025-08-20T00:00:00Z")).toBeUndefined();
  });
});

describe("dRepHashOf", () => {
  const hash = "ab".repeat(28);
  const bytes = Buffer.from(hash, "hex");

  it("reads the credential hash from a CIP-129 id, a CIP-105 id or hex", () => {
    const cip129 = bech32.encode("drep", bech32.toWords(Buffer.concat([Buffer.from([0x22]), bytes])));
    const cip105 = bech32.encode("drep", bech32.toWords(bytes));
    expect(dRepHashOf(cip129)).toBe(hash);
    expect(dRepHashOf(cip105)).toBe(hash);
    expect(dRepHashOf(hash.toUpperCase())).toBe(hash);
  });

  it("gives nothing for an id it cannot read", () => {
    expect(dRepHashOf("drep_always_abstain")).toBeUndefined();
    expect(dRepHashOf(null)).toBeUndefined();
  });
});

describe("sameDRep", () => {
  const hash = "ab".repeat(28);
  const bytes = Buffer.from(hash, "hex");
  const cip129 = bech32.encode("drep", bech32.toWords(Buffer.concat([Buffer.from([0x22]), bytes])));
  const cip105 = bech32.encode("drep", bech32.toWords(bytes));

  it("matches a history row's CIP-129 id to the wallet's hex key hash", () => {
    expect(sameDRep(cip129, hash)).toBe(true);
    expect(sameDRep(cip105, hash)).toBe(true);
  });

  it("does not match another DRep or an id it cannot read", () => {
    expect(sameDRep(cip129, "cd".repeat(28))).toBe(false);
    expect(sameDRep("drep_always_abstain", "drep_always_abstain")).toBe(false);
    expect(sameDRep(null, hash)).toBe(false);
    expect(sameDRep(cip129, undefined)).toBe(false);
  });
});

describe("currentDelegationIndex", () => {
  const hashA = "aa".repeat(28);
  const hashB = "bb".repeat(28);
  const drepA = bech32.encode("drep", bech32.toWords(Buffer.concat([Buffer.from([0x22]), Buffer.from(hashA, "hex")])));
  const event = (txHash: string, type: "drep" | "abstain" | "noConfidence", dRepId: string | null = null) => ({
    txHash,
    target: { type, dRepId },
  });
  const current = (over: Record<string, unknown>) => ({
    dRepHash: null,
    dRepView: null,
    isDRepScriptBased: false,
    txHash: "",
    ...over,
  });

  it("marks the certificate that still stands, matched by its transaction", () => {
    const events = [event("tx2", "abstain"), event("tx1", "drep", drepA)];
    expect(currentDelegationIndex(events, current({ txHash: "tx2", dRepView: "drep_always_abstain" }))).toBe(0);
  });

  it("marks none when the newest delegation no longer stands", () => {
    // A deregistered stake key, or a DRep that retired: no current delegation.
    const events = [event("tx1", "drep", drepA)];
    expect(currentDelegationIndex(events, null)).toBeUndefined();
  });

  it("marks none while the current delegation is unknown", () => {
    expect(currentDelegationIndex([event("tx1", "drep", drepA)], undefined)).toBeUndefined();
  });

  it("does not guess when the standing certificate is not in the history", () => {
    const events = [event("tx1", "drep", drepA)];
    expect(currentDelegationIndex(events, current({ txHash: "tx9", dRepHash: hashA }))).toBeUndefined();
  });

  it("without a transaction to match, takes the newest row only if it delegates where the account does now", () => {
    const events = [event("tx2", "drep", drepA), event("tx1", "abstain")];
    expect(currentDelegationIndex(events, current({ dRepHash: hashA }))).toBe(0);
    expect(currentDelegationIndex(events, current({ dRepHash: hashB }))).toBeUndefined();
    expect(currentDelegationIndex(events, current({ dRepView: "drep_always_abstain" }))).toBeUndefined();
  });
});

describe("registrationDateOf", () => {
  it("takes the registration certificate's date, not the latest update's", () => {
    expect(
      registrationDateOf({
        registrationDate: "2026-01-01T00:00:00Z",
        latestRegistrationDate: "2026-06-01T00:00:00Z",
      }),
    ).toBe("2026-01-01T00:00:00Z");
  });

  it("has no date from a backend that sends only the newest certificate's, which an update moves", () => {
    expect(registrationDateOf({ latestRegistrationDate: "2026-06-01T00:00:00Z" })).toBeUndefined();
    expect(registrationDateOf(undefined)).toBeUndefined();
  });

  it("leaves a registration the provider cannot date undated, not dated by an update", () => {
    expect(
      registrationDateOf({ registrationDate: null, latestRegistrationDate: "2026-06-01T00:00:00Z" }),
    ).toBeUndefined();
  });
});
