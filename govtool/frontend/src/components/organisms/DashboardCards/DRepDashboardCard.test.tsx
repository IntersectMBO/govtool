import { ReactNode } from "react";
import { render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { describe, expect, it, vi } from "vitest";

import "@/i18n";
import type { PendingTransaction } from "@context";
import type { VoterInfo } from "@models";

import { DRepDashboardCard } from "./DRepDashboardCard";

vi.mock("@hooks", async () => ({
  useTranslation: (await import("react-i18next")).useTranslation,
  useGetDRepDetailsQuery: () => ({ dRep: undefined }),
}));

// The molecules barrel pulls in every provider; the card's text is enough.
vi.mock("@molecules", () => ({
  CopyableInfo: () => null,
  DashboardActionCard: ({ description }: { description?: ReactNode }) => (
    <div data-testid="card-description">{description}</div>
  ),
}));

const retiring = {
  retireAsDrep: { transactionHash: "aa".repeat(32) },
} as unknown as PendingTransaction;

const renderCard = (deposit: number | null) =>
  render(
    <MemoryRouter>
      <DRepDashboardCard
        dRepID="drep1abc"
        pendingTransaction={retiring}
        voter={{ deposit, givenName: null } as unknown as VoterInfo}
      />
    </MemoryRouter>,
  );

describe("DRepDashboardCard", () => {
  it("names the refund while the retirement is in progress", () => {
    renderCard(500_000_000);
    expect(screen.getByTestId("card-description")).toHaveTextContent(
      "refund of 500 ada",
    );
  });

  it("shows an unknown deposit as a dash, not 0 ada", () => {
    renderCard(null);
    expect(screen.getByTestId("card-description")).toHaveTextContent(
      "refund of — ada",
    );
  });
});
