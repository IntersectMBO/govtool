import { beforeEach, describe, expect, it, vi } from "vitest";
import { render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";

import "@/i18n";

import { DashboardCards } from "./DashboardCards";

const mocks = vi.hoisted(() => ({
  pending: {} as Record<string, unknown>,
}));

const power = vi.hoisted(() => ({
  votingPower: 0 as number | undefined,
  isVotingPowerUnavailable: false,
}));

const reads = vi.hoisted(() => ({
  currentDelegation: null as object | null | undefined,
  isCurrentDelegationUnavailable: false,
  voter: {} as Record<string, unknown> | undefined,
  isVoterInfoUnavailable: false,
}));
const { stub } = vi.hoisted(() => ({ stub: (name: string) => () => name }));

vi.mock("@context", () => ({
  useAppContext: () => ({ epochParams: { epoch_no: 524 } }),
  useCardano: () => ({ dRepID: "id", stakeKey: "e1ab", pendingTransaction: mocks.pending }),
  useFeatureFlag: () => ({ isFeatureAvailable: () => true }),
}));
vi.mock("@hooks", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@hooks")>()),
  useGetAdaHolderCurrentDelegationQuery: () => ({
    currentDelegation: reads.currentDelegation,
    isCurrentDelegationUnavailable: reads.isCurrentDelegationUnavailable,
  }),
  useGetAdaHolderVotingPowerQuery: () => power,
  useGetVoterInfo: () => ({
    voter: reads.voter,
    isVoterInfoUnavailable: reads.isVoterInfoUnavailable,
  }),
}));
vi.mock("./DashboardWalletCard", () => ({ DashboardWalletCard: stub("wallet") }));
// Only what the dashboard hands the delegation card matters here.
vi.mock("./DashboardCards/DelegateDashboardCard", () => ({
  DelegateDashboardCard: ({ votingPower }: { votingPower?: number }) => (
    <p data-testid="delegate-card">{votingPower ?? "unknown"}</p>
  ),
}));
vi.mock("./DashboardCards/DRepDashboardCard", () => ({ DRepDashboardCard: stub("drep") }));
vi.mock("./DashboardCards/DirectVoterDashboardCard", () => ({ DirectVoterDashboardCard: stub("direct") }));
vi.mock("./DashboardCards/ListGovActionsDashboardCard", () => ({ ListGovActionsDashboardCards: stub("list") }));
vi.mock("./DashboardCards/ProposeGovActionDashboardCard", () => ({ ProposeGovActionDashboardCard: stub("propose") }));

const base = {
  isRegisteredAsDRep: false,
  wasRegisteredAsDRep: false,
  isRegisteredAsSoleVoter: false,
  votingPower: 0,
};

const renderCards = () => render(<MemoryRouter><DashboardCards /></MemoryRouter>);

describe("DashboardCards", () => {
  beforeEach(() => {
    mocks.pending = {};
    power.votingPower = 0;
    power.isVotingPowerUnavailable = false;
    reads.currentDelegation = null;
    reads.isCurrentDelegationUnavailable = false;
    reads.voter = base;
    reads.isVoterInfoUnavailable = false;
  });

  it("offers a direct voter to retire from the header", () => {
    reads.voter = { ...base, isRegisteredAsSoleVoter: true };
    renderCards();
    expect(screen.getByTestId("retire-direct-voter-header-button")).toHaveAttribute("href", "/my/direct-voter/retire");
  });

  it("hides it once the retire page reports the retirement", () => {
    reads.voter = { ...base, isRegisteredAsSoleVoter: true };
    render(
      <MemoryRouter initialEntries={[{ pathname: "/dashboard", state: { retired: "directVoter" } }]}>
        <DashboardCards />
      </MemoryRouter>,
    );
    expect(screen.queryByTestId("retire-direct-voter-header-button")).toBeNull();
    // The pending transaction's toast confirms it; the page adds no second note.
    expect(screen.queryByText(/successfully retired/i)).toBeNull();
  });

  it("hides it while a retirement is pending, and for anyone else", () => {
    reads.voter = { ...base, isRegisteredAsSoleVoter: true };
    mocks.pending = { retireAsDirectVoter: { transactionHash: "t" } };
    const { unmount } = renderCards();
    expect(screen.queryByTestId("retire-direct-voter-header-button")).toBeNull();
    unmount();
    mocks.pending = {};
    reads.voter = base;
    renderCards();
    expect(screen.queryByTestId("retire-direct-voter-header-button")).toBeNull();
  });

  it("hides the delegation card, not saying 'not delegated', when the delegation could not be read", () => {
    power.votingPower = 5;
    reads.currentDelegation = undefined;
    reads.isCurrentDelegationUnavailable = true;
    renderCards();
    expect(screen.queryByRole("progressbar")).toBeNull();
    expect(screen.queryByTestId("delegate-card")).toBeNull();
  });

  it("says the dashboard could not be loaded when the voter info could not be read", () => {
    power.votingPower = 5;
    reads.voter = undefined;
    reads.isVoterInfoUnavailable = true;
    renderCards();
    expect(screen.queryByRole("progressbar")).toBeNull();
    expect(screen.getByTestId("load-failed")).toBeInTheDocument();
  });

  it("waits while the voting power loads", () => {
    power.votingPower = undefined;
    renderCards();
    expect(screen.getByRole("progressbar")).toBeInTheDocument();
    expect(screen.queryByTestId("delegate-card")).toBeNull();
  });

  it("shows the cards when the voting power could not be read", () => {
    power.votingPower = undefined;
    power.isVotingPowerUnavailable = true;
    renderCards();
    expect(screen.queryByRole("progressbar")).toBeNull();
    expect(screen.getByTestId("delegate-card")).toHaveTextContent("unknown");
  });
});
