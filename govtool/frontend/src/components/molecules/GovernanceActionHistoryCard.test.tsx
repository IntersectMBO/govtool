import { describe, expect, it, vi } from "vitest";
import { render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";

import "@/i18n";
import type { GovernanceActionRecord } from "@/models";
import { MetadataValidationStatus } from "@/models/metadataValidation";
import { getMetadataDataMissingStatusTranslation } from "@/utils/getMetadataDataMissingStatusTranslation";

import { GovernanceActionHistoryCard } from "./GovernanceActionHistoryCard";

const meta = vi.hoisted(() => ({
  current: {
    metadata: { data: { title: "An action" } } as Record<string, unknown>,
    metadataValid: true,
  },
}));

vi.mock("@hooks", async () => ({
  useTranslation: (await import("react-i18next")).useTranslation,
  useGetGovernanceActionMetadata: () => ({
    ...meta.current,
    isMetadataLoading: false,
  }),
}));

const action = (over: Partial<GovernanceActionRecord>) =>
  ({
    id: "1",
    tx_hash: "ab".repeat(32),
    index: 0,
    type: "TreasuryWithdrawals",
    time: "2026-07-01T00:00:00Z",
    epoch_no: 640,
    expiry_date: "2026-08-01T00:00:00Z",
    expiration: 646,
    status: {
      ratified_epoch: 644,
      enacted_epoch: 645,
      dropped_epoch: null,
      expired_epoch: null,
    },
    status_times: {
      ratified_time: "2026-07-20T00:00:00Z",
      enacted_time: "2026-07-25T00:00:00Z",
      dropped_time: null,
      expired_time: null,
    },
    vote_aggregates: [
      {
        role: "drep",
        representation: "stake",
        yes: "70",
        no: "10",
        abstain: "0",
        notVoted: "20",
        totalEligible: "100",
        threshold: { numerator: 67, denominator: 100 },
      },
    ],
    ...over,
  }) as unknown as GovernanceActionRecord;

const renderCard = (record: GovernanceActionRecord) =>
  render(
    <MemoryRouter>
      <GovernanceActionHistoryCard action={record} />
    </MemoryRouter>,
  );

describe("GovernanceActionHistoryCard", () => {
  it("shows why the document failed, not the title it carries", () => {
    // The metadata route returns the body even when its hash check failed.
    meta.current = {
      metadata: {
        data: { title: "Swapped title" },
        metadataStatus: MetadataValidationStatus.INVALID_HASH,
      },
      metadataValid: false,
    };
    renderCard(action({ title: "Swapped title" }));
    const title = screen.getByTestId(/-card-title$/);
    expect(title).not.toHaveTextContent("Swapped title");
    expect(title).toHaveTextContent(
      getMetadataDataMissingStatusTranslation(MetadataValidationStatus.INVALID_HASH),
    );
    meta.current = {
      metadata: { data: { title: "An action" } },
      metadataValid: true,
    };
  });

  it("labels the ratification date of an enacted action as ratified", () => {
    renderCard(action({}));
    expect(screen.getByText("Ratified")).toBeInTheDocument();
    // The E2E page object reads each date by `<id>-<label>-date`.
    expect(screen.getByTestId(/-Ratified-date$/)).toHaveTextContent(
      "Jul 20, 2026 · Epoch 644",
    );
    expect(screen.getByTestId(/-Submitted-date$/)).toBeInTheDocument();
    expect(screen.getByText("Jul 20, 2026 · Epoch 644")).toBeInTheDocument();
    expect(screen.getByText("Enacted")).toBeInTheDocument();
  });

  it("gives info action tallies no pass or fail colour", () => {
    renderCard(action({ type: "InfoAction" }));
    const square = screen.getByTestId(/-drep-tally$/).firstElementChild;
    expect(square).toHaveStyle({ backgroundColor: "#98A2B3" });
  });
});
