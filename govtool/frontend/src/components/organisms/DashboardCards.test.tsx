import { render, screen } from "@testing-library/react";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { DashboardCards } from "./DashboardCards";

const power = vi.hoisted(() => ({
  votingPower: undefined as number | undefined,
  isVotingPowerUnavailable: false,
}));

const reads = vi.hoisted(() => ({
  currentDelegation: null as object | null | undefined,
  isCurrentDelegationUnavailable: false,
  voter: {} as object | undefined,
  isVoterInfoUnavailable: false,
}));

vi.mock("@context", () => ({
  useCardano: () => ({ dRepID: "", pendingTransaction: {}, stakeKey: "s" }),
  useFeatureFlag: () => ({ isFeatureAvailable: () => true }),
}));

vi.mock("@hooks", () => ({
  useGetAdaHolderVotingPowerQuery: () => power,
  useScreenDimension: () => ({ screenWidth: 1440 }),
  useGetAdaHolderCurrentDelegationQuery: () => ({
    currentDelegation: reads.currentDelegation,
    isCurrentDelegationUnavailable: reads.isCurrentDelegationUnavailable,
  }),
  useGetVoterInfo: () => ({
    voter: reads.voter,
    isVoterInfoUnavailable: reads.isVoterInfoUnavailable,
  }),
  useTranslation: () => ({ t: (key: string) => key }),
}));

// Only what the dashboard hands the delegation card matters here.
vi.mock("./DashboardCards/DelegateDashboardCard", () => ({
  DelegateDashboardCard: ({ votingPower }: { votingPower?: number }) => (
    <p data-testid="delegate-card">{votingPower ?? "unknown"}</p>
  ),
}));
vi.mock("./DashboardCards/DRepDashboardCard", () => ({
  DRepDashboardCard: () => null,
}));
vi.mock("./DashboardCards/DirectVoterDashboardCard", () => ({
  DirectVoterDashboardCard: () => null,
}));
vi.mock("./DashboardCards/ListGovActionsDashboardCard", () => ({
  ListGovActionsDashboardCards: () => null,
}));
vi.mock("./DashboardCards/ProposeGovActionDashboardCard", () => ({
  ProposeGovActionDashboardCard: () => null,
}));

describe("DashboardCards", () => {
  beforeEach(() => {
    power.votingPower = undefined;
    power.isVotingPowerUnavailable = false;
    reads.currentDelegation = null;
    reads.isCurrentDelegationUnavailable = false;
    reads.voter = {};
    reads.isVoterInfoUnavailable = false;
  });

  it("hides the delegation card, not saying 'not delegated', when the delegation could not be read", () => {
    power.votingPower = 5;
    reads.currentDelegation = undefined;
    reads.isCurrentDelegationUnavailable = true;
    render(<DashboardCards />);
    expect(screen.queryByRole("progressbar")).toBeNull();
    expect(screen.queryByTestId("delegate-card")).toBeNull();
  });

  it("says the dashboard could not be loaded when the voter info could not be read", () => {
    power.votingPower = 5;
    reads.voter = undefined;
    reads.isVoterInfoUnavailable = true;
    render(<DashboardCards />);
    expect(screen.queryByRole("progressbar")).toBeNull();
    expect(screen.getByTestId("load-failed")).toBeInTheDocument();
  });

  it("waits while the voting power loads", () => {
    render(<DashboardCards />);
    expect(screen.getByRole("progressbar")).toBeInTheDocument();
    expect(screen.queryByTestId("delegate-card")).toBeNull();
  });

  it("shows the cards when the voting power could not be read", () => {
    power.isVotingPowerUnavailable = true;
    render(<DashboardCards />);
    expect(screen.queryByRole("progressbar")).toBeNull();
    expect(screen.getByTestId("delegate-card")).toHaveTextContent("unknown");
  });
});
