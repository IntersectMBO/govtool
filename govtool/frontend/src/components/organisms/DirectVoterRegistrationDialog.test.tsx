import { fireEvent, render, screen } from "@testing-library/react";
import { describe, expect, it, vi } from "vitest";

// Loads consts before the theme, to break their import cycle.
import "@consts";
import "@/i18n";

import { ReactNode } from "react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import {
  DirectVoterRegistrationDialog,
  DirectVoterRegistrationDialogView,
} from "./DirectVoterRegistrationDialog";

vi.mock("@/context/wallet", () => ({
  useCardano: () => ({ dRepID: "ab".repeat(28), pendingTransaction: {} }),
}));
vi.mock("@/context/appContext", () => ({
  useAppContext: () => ({ cExplorerBaseUrl: "https://explorer.example" }),
}));
vi.mock("@/hooks/queries/useGetVoterInfoQuery", () => ({
  useGetVoterInfo: () => ({ voter: { isRegisteredAsSoleVoter: false } }),
}));

const renderView = (
  progress: "waiting" | "takingLonger" | "confirmed" | "notConfirmed",
  handlers: Partial<
    Record<"onBackToDashboard" | "onViewGovernanceActions" | "onTryAgain" | "onClose", () => void>
  > = {},
) =>
  render(
    <DirectVoterRegistrationDialogView
      onBackToDashboard={handlers.onBackToDashboard ?? vi.fn()}
      onClose={handlers.onClose ?? vi.fn()}
      onTryAgain={handlers.onTryAgain ?? vi.fn()}
      onViewGovernanceActions={handlers.onViewGovernanceActions ?? vi.fn()}
      progress={progress}
      txLink="https://preview.cexplorer.io/tx/abc"
    />,
  );

describe("DirectVoterRegistrationDialogView", () => {
  it("shows the submitted registration under the id the E2E spec waits for", () => {
    renderView("waiting");
    const dialog = screen.getByTestId("registration-transaction-submitted-modal");
    expect(dialog).toHaveTextContent("Registration transaction submitted!");
    expect(screen.getByRole("link", { name: "this link" })).toHaveAttribute(
      "href",
      "https://preview.cexplorer.io/tx/abc",
    );
  });

  it("confirms the registration as the design shows it", () => {
    const onViewGovernanceActions = vi.fn();
    renderView("confirmed", { onViewGovernanceActions });
    expect(screen.getByText("Registration complete")).toBeInTheDocument();
    expect(
      screen.getByRole("heading", { name: "You’re registered as a Direct Voter" }),
    ).toBeInTheDocument();
    fireEvent.click(screen.getByRole("button", { name: "View Governance Actions" }));
    expect(onViewGovernanceActions).toHaveBeenCalled();
  });

  it("offers to try again when the registration was not confirmed", () => {
    const onTryAgain = vi.fn();
    renderView("notConfirmed", { onTryAgain });
    expect(screen.getByText("The transaction wasn’t confirmed.")).toBeInTheDocument();
    fireEvent.click(screen.getByRole("button", { name: "Try again" }));
    expect(onTryAgain).toHaveBeenCalled();
  });

  it("goes to the dashboard from confirm-modal-button in every state", () => {
    (["waiting", "takingLonger", "confirmed", "notConfirmed"] as const).forEach((progress) => {
      const onBackToDashboard = vi.fn();
      const { unmount } = renderView(progress, { onBackToDashboard });
      fireEvent.click(screen.getByTestId("confirm-modal-button"));
      expect(onBackToDashboard).toHaveBeenCalled();
      unmount();
    });
  });

  it("passes Try again to the page's own handler, not to Close", () => {
    // Not pending and not registered: the registration was not confirmed.
    const onTryAgain = vi.fn();
    const onClose = vi.fn();
    const wrapper = ({ children }: { children: ReactNode }) => (
      <QueryClientProvider client={new QueryClient()}>{children}</QueryClientProvider>
    );
    render(
      <DirectVoterRegistrationDialog
        onBackToDashboard={vi.fn()}
        onClose={onClose}
        onTryAgain={onTryAgain}
        onViewGovernanceActions={vi.fn()}
        txHash="tx-1"
      />,
      { wrapper },
    );

    fireEvent.click(screen.getByText("Try again"));

    expect(onTryAgain).toHaveBeenCalled();
    expect(onClose).not.toHaveBeenCalled();
  });
});
