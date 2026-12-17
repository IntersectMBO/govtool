import { fireEvent, render, screen, waitFor } from "@testing-library/react";
import { describe, expect, it, vi } from "vitest";

import "@/i18n";

import { RegistrationConfirmationView } from "./RegistrationConfirmation";

const alerts = vi.hoisted(() => ({ success: vi.fn(), error: vi.fn() }));
vi.mock("@/context/snackbar", () => ({
  useSnackbar: () => ({ addSuccessAlert: alerts.success, addErrorAlert: alerts.error }),
}));

const DREP_ID = "drep1yg0r9x4m7v2n8q5k3p6s0t1c4e7h9j2l5w8z";

const renderView = (
  progress: "waiting" | "takingLonger" | "confirmed" | "notConfirmed",
  handlers: Partial<Record<"onBackToDashboard" | "onViewProfile" | "onTryAgain", () => void>> = {},
) =>
  render(
    <RegistrationConfirmationView
      confirmedAt={new Date("2026-09-30T14:46:00Z")}
      dRepId={DREP_ID}
      name="Alexandra Chen"
      onBackToDashboard={handlers.onBackToDashboard ?? vi.fn()}
      onTryAgain={handlers.onTryAgain ?? vi.fn()}
      onViewProfile={handlers.onViewProfile ?? vi.fn()}
      progress={progress}
      txLink="https://preview.cexplorer.io/tx/abc"
    />,
  );

describe("RegistrationConfirmationView", () => {
  it("shows the submitted registration with its link while Cardano confirms it", () => {
    renderView("waiting");
    const panel = screen.getByTestId("governance-action-submitted-modal");
    expect(panel).toHaveTextContent("Registration transaction submitted!");
    expect(screen.getByRole("link", { name: "this link" })).toHaveAttribute(
      "href",
      "https://preview.cexplorer.io/tx/abc",
    );
    expect(panel).toHaveTextContent("Waiting for on-chain confirmation");
  });

  it("says when confirmation is taking longer", () => {
    renderView("takingLonger");
    expect(screen.getByTestId("registration-taking-longer")).toBeInTheDocument();
  });

  it("confirms the registration with the DRep's ID, name and date", () => {
    const onViewProfile = vi.fn();
    renderView("confirmed", { onViewProfile });
    expect(screen.getByRole("heading", { level: 1, name: "You’re now a DRep" })).toBeInTheDocument();
    expect(screen.getByText("Registration confirmed")).toBeInTheDocument();
    expect(screen.getByTestId("registration-drep-id")).toHaveTextContent(DREP_ID);
    expect(screen.getByText("Alexandra Chen")).toBeInTheDocument();
    expect(screen.getByText("30 Sep 2026 · 14:46 UTC")).toBeInTheDocument();
    expect(screen.getByText("Ready to participate")).toBeInTheDocument();
    fireEvent.click(screen.getByRole("button", { name: "View your profile" }));
    expect(onViewProfile).toHaveBeenCalled();
  });

  it("copies the DRep ID", async () => {
    const writeText = vi.fn().mockResolvedValue(undefined);
    Object.assign(navigator, { clipboard: { writeText } });
    renderView("confirmed");
    fireEvent.click(screen.getByRole("button", { name: "Copy" }));
    await waitFor(() => expect(writeText).toHaveBeenCalledWith(DREP_ID));
    await waitFor(() => expect(alerts.success).toHaveBeenCalled());
  });

  it("offers to try again or cancel when the registration was not confirmed", () => {
    const onTryAgain = vi.fn();
    const onBackToDashboard = vi.fn();
    renderView("notConfirmed", { onTryAgain, onBackToDashboard });
    expect(screen.getByText("The transaction wasn’t confirmed.")).toBeInTheDocument();
    fireEvent.click(screen.getByRole("button", { name: "Try again" }));
    expect(onTryAgain).toHaveBeenCalled();
    fireEvent.click(screen.getByRole("button", { name: "Cancel registration" }));
    expect(onBackToDashboard).toHaveBeenCalled();
  });

  it("keeps the dashboard button the E2E specs click in every state", () => {
    (["waiting", "takingLonger", "confirmed", "notConfirmed"] as const).forEach((progress) => {
      const onBackToDashboard = vi.fn();
      const { unmount } = renderView(progress, { onBackToDashboard });
      fireEvent.click(screen.getByTestId("confirm-modal-button"));
      expect(onBackToDashboard).toHaveBeenCalled();
      unmount();
    });
  });
});
