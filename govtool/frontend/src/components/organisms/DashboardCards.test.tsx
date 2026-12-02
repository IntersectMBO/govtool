import { render, screen } from "@testing-library/react";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { DashboardCards } from "./DashboardCards";

const power = vi.hoisted(() => ({
  votingPower: undefined as number | undefined,
  isVotingPowerUnavailable: false,
}));

vi.mock("@context", () => ({
  useCardano: () => ({ dRepID: "", pendingTransaction: {}, stakeKey: "s" }),
  useFeatureFlag: () => ({ isFeatureAvailable: () => true }),
}));

vi.mock("@hooks", () => ({
  useGetAdaHolderVotingPowerQuery: () => power,
  useScreenDimension: () => ({ screenWidth: 1440 }),
  useGetAdaHolderCurrentDelegationQuery: () => ({ currentDelegation: null }),
  useGetVoterInfo: () => ({ voter: {} }),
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
