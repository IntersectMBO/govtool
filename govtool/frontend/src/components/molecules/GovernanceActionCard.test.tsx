import { describe, expect, it, vi, beforeEach } from "vitest";
import { render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import "@/i18n";

import type { GovernanceActionVoteAggregate, ProposalData } from "@/models";
import { GovernanceActionType } from "@/types/governanceAction";

const { recordRead, context } = vi.hoisted(() => ({
  recordRead: vi.fn(),
  context: { epochParams: { epoch_no: 100 } as { epoch_no: number } | undefined },
}));

vi.mock("@services", async (importOriginal) => ({
  ...(await importOriginal<object>()),
  getGovernanceActionRecord: recordRead,
}));

vi.mock("@context", async (importOriginal) => ({
  ...(await importOriginal<object>()),
  useAppContext: () => context,
}));

// eslint-disable-next-line import/first
import { GovernanceActionCard } from "./GovernanceActionCard";

const drep: GovernanceActionVoteAggregate = {
  role: "drep",
  representation: "stake",
  yes: "70",
  no: "10",
  abstain: "0",
  notVoted: "20",
  totalEligible: "100",
  threshold: { numerator: 67, denominator: 100 },
};

const proposal = (extra: Partial<ProposalData> = {}) =>
  ({
    createdDate: "2026-11-01T00:00:00Z",
    createdEpochNo: 95,
    expiryDate: "2026-12-30T00:00:00Z",
    expiryEpochNo: 101,
    index: 0,
    metadataHash: "h",
    txHash: "a".repeat(64),
    type: GovernanceActionType.TreasuryWithdrawals,
    url: "https://example.com",
    prevGovActionIndex: null,
    prevGovActionTxHash: null,
    protocolParams: null,
    title: "Fund it",
    dRepYesVotes: null,
    dRepNoVotes: null,
    dRepAbstainVotes: null,
    ccYesVotes: null,
    ccNoVotes: null,
    ccAbstainVotes: null,
    poolYesVotes: null,
    poolNoVotes: null,
    poolAbstainVotes: null,
    ...extra,
  }) as Omit<ProposalData, "id">;

const renderCard = (props: Partial<ProposalData> & { myVote?: "yes" } = {}) =>
  render(
    <QueryClientProvider client={new QueryClient()}>
      <MemoryRouter>
        <GovernanceActionCard {...proposal(props)} myVote={props.myVote} />
      </MemoryRouter>
    </QueryClientProvider>,
  );

const tally = (role: string) =>
  screen.getByTestId(`govaction-${"a".repeat(64)}#0-${role}-tally`);

describe("GovernanceActionCard", () => {
  beforeEach(() => {
    recordRead.mockReset();
    context.epochParams = { epoch_no: 100 };
  });

  it("shows the list row's tallies without reading each action's record", () => {
    renderCard({ voteAggregates: [drep] });
    expect(recordRead).not.toHaveBeenCalled();
    expect(tally("drep")).toHaveTextContent("70.0% / 67.0%");
  });

  it("shows a dash while the backend sends no tallies on list rows", () => {
    renderCard();
    expect(tally("drep")).toHaveTextContent("—");
    expect(tally("drep")).not.toHaveTextContent(/not eligible/i);
  });

  it("says a role that votes on the action but has no tally is not supported", () => {
    renderCard({ voteAggregates: [] });
    expect(tally("drep")).toHaveTextContent(/not supported/i);
    // SPOs do not vote on treasury withdrawals.
    expect(tally("spo")).toHaveTextContent(/not eligible/i);
  });

  it("names a decided action's outcome instead of calling it active", () => {
    renderCard({
      myVote: "yes",
      status: { ratified_epoch: 99, enacted_epoch: 100, dropped_epoch: null, expired_epoch: null },
    });
    expect(screen.getByTestId("governance-action-phase")).toHaveTextContent("Enacted");
    expect(screen.queryByText("Active")).not.toBeInTheDocument();
  });

  it("says voting closed once the expiry epoch has passed and no status is known", () => {
    renderCard({ expiryEpochNo: 98 });
    expect(screen.getByTestId("governance-action-phase")).toHaveTextContent("Voting closed");
  });

  it("says voting closed during its expiry epoch", () => {
    renderCard({ expiryEpochNo: 100 });
    expect(screen.getByTestId("governance-action-phase")).toHaveTextContent("Voting closed");
  });

  it("calls an action active before its expiry epoch", () => {
    renderCard();
    expect(screen.getByTestId("governance-action-phase")).toHaveTextContent("Active");
  });

  it("exposes the expiry date for the E2E specs", () => {
    renderCard();
    expect(screen.getByTestId("expiry-date")).toHaveAttribute("aria-label", expect.stringContaining("2026"));
  });
});
