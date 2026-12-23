import { render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@/i18n";

import type { ProposalData } from "@/models";

const context = vi.hoisted(() => ({ epoch: 500 }));
const record = vi.hoisted(() => ({
  id: undefined as string | undefined,
  state: {} as {
    governanceAction?: { status: Record<string, number | null> };
    isGovernanceActionLoading?: boolean;
    governanceActionError?: unknown;
  },
}));

vi.mock("@/hooks/queries/useGetGovernanceActionRecordQuery", () => ({
  useGetGovernanceActionRecordQuery: (id: string) => {
    record.id = id;
    return {
      governanceAction: undefined,
      isGovernanceActionLoading: false,
      governanceActionError: null,
      ...(id ? record.state : {}),
    };
  },
}));

vi.mock("@/context", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@/context")>()),
  useAppContext: () => ({ epochParams: { epoch_no: context.epoch } }),
  useFeatureFlag: () => ({ areDRepVoteTotalsDisplayed: () => true }),
}));

vi.mock("@molecules", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@molecules")>()),
  VoteActionForm: () => <div data-testid="vote-action-form" />,
  VotesSubmitted: () => <div />,
}));

vi.mock("@organisms", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@organisms")>()),
  GovernanceActionDetailsCardData: ({
    isVotingOpen,
    section,
    statusPill,
  }: {
    isVotingOpen?: boolean;
    section?: string;
    statusPill?: React.ReactNode;
  }) => (
    <div data-testid={`details-${section}`} data-voting-open={String(isVotingOpen)}>
      {statusPill}
    </div>
  ),
}));

// eslint-disable-next-line import/first
import { GovernanceActionDetailsCard } from "./GovernanceActionDetailsCard";

const proposal = {
  txHash: "ab".repeat(32),
  index: 0,
  type: "TreasuryWithdrawals",
  url: "https://example.org/ga.jsonld",
  metadataHash: "cd".repeat(32),
  createdDate: "2026-10-01T00:00:00Z",
  createdEpochNo: 495,
  expiryEpochNo: 501,
  protocolParams: null,
} as unknown as ProposalData;

const renderCard = (overrides: Partial<ProposalData> = {}) =>
  render(
    <MemoryRouter>
      <GovernanceActionDetailsCard isVoter proposal={{ ...proposal, ...overrides }} />
    </MemoryRouter>,
  );

describe("GovernanceActionDetailsCard voting", () => {
  beforeEach(() => {
    context.epoch = 500;
    record.id = undefined;
    record.state = {};
  });

  it("offers the vote form while voting is open", () => {
    renderCard();
    expect(screen.getByTestId("vote-action-form")).toBeInTheDocument();
    expect(screen.getByTestId("governance-action-status")).toHaveTextContent("Voting open");
  });

  it("offers no vote form once the action is decided", () => {
    renderCard({
      status: { ratified_epoch: 499, enacted_epoch: 500, dropped_epoch: null, expired_epoch: null },
    });
    expect(screen.queryByTestId("vote-action-form")).not.toBeInTheDocument();
    expect(screen.queryByTestId("vote-on-action-button")).not.toBeInTheDocument();
    expect(screen.getByTestId("governance-action-status")).toHaveTextContent("Enacted");
  });

  it("reads no record when the row already says how the action ended", () => {
    renderCard({
      status: {
        ratified_epoch: null,
        enacted_epoch: null,
        dropped_epoch: null,
        expired_epoch: null,
      },
    });
    expect(record.id).toBe("");
  });

  it("offers no vote form on an action its record says was decided, though its row cannot say", () => {
    // List rows carry no status yet, so a ratified action still inside its
    // expiry epoch would otherwise read as open.
    record.state = {
      governanceAction: {
        status: {
          ratified_epoch: 499,
          enacted_epoch: null,
          dropped_epoch: null,
          expired_epoch: null,
        },
      },
    };
    renderCard();
    expect(record.id).toBe(`${"ab".repeat(32)}#0`);
    expect(screen.queryByTestId("vote-action-form")).not.toBeInTheDocument();
    expect(screen.getByTestId("governance-action-status")).toHaveTextContent("Ratified");
  });

  it("offers no vote form until the record says whether the action was decided", () => {
    record.state = { isGovernanceActionLoading: true };
    renderCard();
    expect(screen.queryByTestId("vote-action-form")).not.toBeInTheDocument();
  });

  it("still offers the vote form when the record cannot be read", () => {
    record.state = { governanceActionError: new Error("501") };
    renderCard();
    expect(screen.getByTestId("vote-action-form")).toBeInTheDocument();
  });

  it("offers no vote form during the expiry epoch", () => {
    context.epoch = 501;
    renderCard();
    expect(screen.queryByTestId("vote-action-form")).not.toBeInTheDocument();
    expect(screen.queryByTestId("vote-on-action-button")).not.toBeInTheDocument();
    expect(screen.getByTestId("governance-action-status")).toHaveTextContent("Voting closed");
  });

  it("offers no vote form after the expiry epoch has passed", () => {
    context.epoch = 503;
    renderCard();
    expect(screen.queryByTestId("vote-action-form")).not.toBeInTheDocument();
    expect(screen.getByTestId("governance-action-status")).toHaveTextContent("Voting closed");
  });
});

describe("GovernanceActionDetailsCard time remaining", () => {
  const inTenDays = new Date(Date.now() + 10 * 24 * 60 * 60 * 1000).toISOString();

  beforeEach(() => {
    context.epoch = 500;
    record.state = {};
  });

  it("counts down while voting is open", () => {
    renderCard({ expiryDate: inTenDays });
    expect(screen.getByTestId("details-header")).toHaveAttribute("data-voting-open", "true");
    expect(screen.getByTestId("time-remaining-stat")).toHaveTextContent(/\d+d/);
    expect(screen.getByTestId("time-remaining-stat")).toHaveTextContent("Closes at epoch 501");
  });

  it("counts nothing down once the action is decided, though its expiry is ahead", () => {
    renderCard({
      expiryDate: inTenDays,
      status: { ratified_epoch: 499, enacted_epoch: 500, dropped_epoch: null, expired_epoch: null },
    });
    expect(screen.getByTestId("details-header")).toHaveAttribute("data-voting-open", "false");
    expect(screen.getByTestId("time-remaining-stat")).toHaveTextContent("Voting closed");
    expect(screen.getByTestId("time-remaining-stat")).not.toHaveTextContent(/\d+d|Closes at/);
  });
});
