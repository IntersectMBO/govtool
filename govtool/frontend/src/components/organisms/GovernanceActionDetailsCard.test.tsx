import { render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@/i18n";

import type { ProposalData } from "@/models";

const context = vi.hoisted(() => ({ epoch: 500 }));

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
  GovernanceActionDetailsCardData: ({ statusPill }: { statusPill?: React.ReactNode }) => (
    <div>{statusPill}</div>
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

  it("offers no vote form after the expiry epoch has passed", () => {
    context.epoch = 503;
    renderCard();
    expect(screen.queryByTestId("vote-action-form")).not.toBeInTheDocument();
    expect(screen.getByTestId("governance-action-status")).toHaveTextContent("Voting closed");
  });
});
