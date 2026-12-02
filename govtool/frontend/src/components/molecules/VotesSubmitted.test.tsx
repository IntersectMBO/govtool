import { render, screen } from "@testing-library/react";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@/i18n";
import type { SubmittedVotesData } from "@models";
import { GovernanceActionType } from "@/types/governanceAction";

import { VotesSubmitted } from "./VotesSubmitted";

const ADA = 1_000_000;

// The barrels pull in every provider and the theme; these are enough.
vi.mock("@atoms", async () => ({
  Typography: (await import("../atoms/Typography")).Typography,
  VotePill: (await import("../atoms/VotePill")).VotePill,
}));

vi.mock("@consts", async () => ({
  IMAGES: (await import("@/consts/images")).IMAGES,
  SECURITY_RELEVANT_PARAMS_MAP: {},
}));

vi.mock("@utils", async () => ({
  correctAdaFormatWithSuffix: (await import("@/utils/adaFormat"))
    .correctAdaFormatWithSuffix,
  getGovActionVotingThreshold: () => undefined,
}));

// Active DReps 100, always-no-confidence 50: the backend's total is 150.
const stake = vi.hoisted(() => ({
  current: {
    totalStakeControlledByDReps: 150_000_000,
    totalStakeControlledBySPOs: 0,
    alwaysAbstainVotingPower: 0,
    alwaysNoConfidenceVotingPower: 50_000_000,
  } as Record<string, number | null> | undefined,
}));

const metrics = vi.hoisted(() => ({
  current: undefined as Record<string, number> | undefined,
}));

vi.mock("@hooks", async () => ({
  useTranslation: (await import("react-i18next")).useTranslation,
  useGetNetworkTotalStake: () => ({
    networkTotalStake: stake.current,
    fetchNetworkTotalStake: () => Promise.resolve(),
  }),
  useGetNetworkMetrics: () => ({
    networkMetrics: metrics.current,
    fetchNetworkMetrics: () => Promise.resolve(),
  }),
}));

const flags = vi.hoisted(() => ({ spo: false, cc: false }));

vi.mock("@/context", () => ({
  useAppContext: () => ({ epochParams: undefined }),
  useFeatureFlag: () => ({
    areDRepVoteTotalsDisplayed: () => true,
    areSPOVoteTotalsDisplayed: () => flags.spo,
    areCCVoteTotalsDisplayed: () => flags.cc,
    isFeatureAvailable: () => true,
  }),
}));

const KNOWN_STAKE = {
  totalStakeControlledByDReps: 150 * ADA,
  totalStakeControlledBySPOs: 0,
  alwaysAbstainVotingPower: 0,
  alwaysNoConfidenceVotingPower: 50 * ADA,
};

// The DRep figures of mainnet action 3815fd9e…#0 on 2 December 2026.
const liveVotes = (): SubmittedVotesData => ({
  type: GovernanceActionType.InfoAction,
  protocolParams: null,
  dRepYesVotes: 192_609_393 * ADA,
  dRepNoVotes: 1_600_036_361 * ADA,
  dRepAbstainVotes: 782_859_771 * ADA,
  poolYesVotes: 0,
  poolNoVotes: 0,
  poolAbstainVotes: 0,
  ccYesVotes: 1,
  ccNoVotes: 0,
  ccAbstainVotes: 0,
});

const expectNoDRepShares = () => {
  expect(screen.getByTestId("submitted-votes-dReps-yes")).toHaveTextContent(
    "₳ 192.61M",
  );
  expect(
    screen.queryByTestId("submitted-votes-dReps-yes-percentage"),
  ).toBeNull();
  expect(
    screen.queryByTestId("submitted-votes-dReps-no-percentage"),
  ).toBeNull();
  expect(screen.queryByTestId("submitted-votes-dReps-notVoted")).toBeNull();
  expect(
    screen.getByTestId("submitted-votes-dReps-shares-unavailable"),
  ).toHaveTextContent("Percentages are not available");
};

describe("VotesSubmitted", () => {
  beforeEach(() => {
    stake.current = { ...KNOWN_STAKE };
    metrics.current = undefined;
    flags.spo = false;
    flags.cc = false;
  });

  it("shows no committee shares while the committee size is unknown", () => {
    // /network/metrics failed, or has not answered yet.
    flags.cc = true;
    const votes = { ...liveVotes(), ccYesVotes: 1, ccAbstainVotes: 2 };
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    expect(
      screen.getByTestId("submitted-votes-ccCommittee-yes"),
    ).toHaveTextContent("1");
    expect(
      screen.queryByTestId("submitted-votes-ccCommittee-yes-percentage"),
    ).toBeNull();
    expect(
      screen.queryByTestId("submitted-votes-ccCommittee-notVoted"),
    ).toBeNull();
    expect(screen.queryByText("0%")).toBeNull();
    expect(
      screen.getByTestId("submitted-votes-ccCommittee-shares-unavailable"),
    ).toHaveTextContent("Percentages are not available");
  });

  it("shows the committee shares once the committee size is known", () => {
    flags.cc = true;
    metrics.current = {
      noOfCommitteeMembers: 7,
      quorumNumerator: 2,
      quorumDenominator: 3,
    };
    const votes = { ...liveVotes(), ccYesVotes: 1, ccAbstainVotes: 2 };
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    expect(
      screen.getByTestId("submitted-votes-ccCommittee-notVoted"),
    ).toHaveTextContent("4");
    expect(
      screen.getByTestId("submitted-votes-ccCommittee-yes-percentage"),
    ).toHaveTextContent("14.29%");
    expect(
      screen.queryByTestId("submitted-votes-ccCommittee-shares-unavailable"),
    ).toBeNull();
  });

  it("shows no DRep shares while the network total is missing", () => {
    // /network/total-stake failed, or has not answered yet.
    stake.current = undefined;
    const votes = liveVotes();
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    expectNoDRepShares();
  });

  it("shows no DRep shares when the backend has no DRep total", () => {
    stake.current = { ...KNOWN_STAKE, totalStakeControlledByDReps: null };
    const votes = liveVotes();
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    expectNoDRepShares();
  });

  it("shows no DRep shares when the total is not above the abstain stake", () => {
    // Totals from different moments can disagree; never divide by <= 0.
    stake.current = {
      ...KNOWN_STAKE,
      totalStakeControlledByDReps: 500_000_000 * ADA,
    };
    const votes = liveVotes();
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    expectNoDRepShares();
  });

  it("shows no DRep abstain figure without the always-abstain stake", () => {
    // The row adds the always-abstain stake to the action's abstain votes, so
    // without it any figure would be too low.
    stake.current = undefined;
    const votes = liveVotes();
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    expect(
      screen.getByTestId("submitted-votes-dReps-abstain"),
    ).toHaveTextContent("—");
  });

  it("adds the always-abstain stake to the DRep abstain figure", () => {
    stake.current = { ...KNOWN_STAKE, alwaysAbstainVotingPower: 17_140_229 * ADA };
    const votes = liveVotes();
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    // 782,859,771 + 17,140,229 ADA.
    expect(
      screen.getByTestId("submitted-votes-dReps-abstain"),
    ).toHaveTextContent("₳ 800.00M");
  });

  it("keeps the DRep shares when only the SPO total is missing", () => {
    stake.current = {
      ...KNOWN_STAKE,
      totalStakeControlledByDReps: 5_000_000_000 * ADA,
      totalStakeControlledBySPOs: null,
    };
    const votes = liveVotes();
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    // 192.61M of the 4,217.14M that did not abstain.
    expect(
      screen.getByTestId("submitted-votes-dReps-yes-percentage"),
    ).toHaveTextContent("4.57%");
    expect(
      screen.queryByTestId("submitted-votes-dReps-shares-unavailable"),
    ).toBeNull();
  });

  it("says the SPO shares are unavailable without the SPO total", () => {
    flags.spo = true;
    stake.current = { ...KNOWN_STAKE, totalStakeControlledBySPOs: null };
    const votes = { ...liveVotes(), poolYesVotes: 10 * ADA };
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    expect(screen.getByTestId("submitted-votes-sPos-yes")).toHaveTextContent(
      "₳ 10",
    );
    expect(
      screen.queryByTestId("submitted-votes-sPos-yes-percentage"),
    ).toBeNull();
    expect(
      screen.getByTestId("submitted-votes-sPos-shares-unavailable"),
    ).toHaveTextContent("Percentages are not available");
  });

  it("shows the SPO shares, and no note, with the SPO total", () => {
    flags.spo = true;
    stake.current = { ...KNOWN_STAKE, totalStakeControlledBySPOs: 40 * ADA };
    const votes = { ...liveVotes(), poolYesVotes: 10 * ADA };
    render(<VotesSubmitted type={votes.type} votes={votes} />);
    expect(
      screen.getByTestId("submitted-votes-sPos-yes-percentage"),
    ).toHaveTextContent("25.00%");
    expect(
      screen.queryByTestId("submitted-votes-sPos-shares-unavailable"),
    ).toBeNull();
  });

  it("counts as not voted only the stake left after yes and no", () => {
    // 25 ADA explicit yes on a NoConfidence action, plus the 50 ADA
    // always-no-confidence stake the backend already counts as yes.
    const votes: SubmittedVotesData = {
      type: GovernanceActionType.NoConfidence,
      protocolParams: null,
      dRepYesVotes: 75 * ADA,
      dRepNoVotes: 0,
      dRepAbstainVotes: 0,
      poolYesVotes: 0,
      poolNoVotes: 0,
      poolAbstainVotes: 0,
      ccYesVotes: 0,
      ccNoVotes: 0,
      ccAbstainVotes: 0,
    };
    render(<VotesSubmitted type={votes.type} votes={votes} />);

    expect(
      screen.getByTestId("submitted-votes-dReps-notVoted"),
    ).toHaveTextContent("₳ 75");
    expect(
      screen.getByTestId("submitted-votes-dReps-yes-percentage"),
    ).toHaveTextContent("50.00%");
  });
});
