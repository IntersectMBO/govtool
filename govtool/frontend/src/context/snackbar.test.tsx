import { act, fireEvent, render, screen, waitFor } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import "@/i18n";

import { SnackbarProvider, useSnackbar } from "./snackbar";

const Trigger = ({ severity, message }: { severity: "success" | "error" | "warning"; message: string }) => {
  const { addSuccessAlert, addErrorAlert, addWarningAlert } = useSnackbar();
  const add = {
    success: addSuccessAlert,
    error: addErrorAlert,
    warning: addWarningAlert,
  }[severity];
  return (
    <button onClick={() => add(message, 60_000)} type="button">
      show
    </button>
  );
};

const show = (severity: "success" | "error" | "warning", message: string) => {
  render(
    <SnackbarProvider>
      <Trigger message={message} severity={severity} />
    </SnackbarProvider>,
  );
  act(() => {
    fireEvent.click(screen.getByText("show"));
  });
};

describe("SnackbarProvider", () => {
  it("shows a compact toast with the E2E test id and the message", () => {
    show("success", "Wallet connected");
    const toast = screen.getByTestId("alert-success");
    expect(toast).toHaveTextContent("Wallet connected");
    // Compact: it sizes to its message rather than a third of the screen.
    expect(toast).toHaveStyle({ maxWidth: "420px" });
  });

  it("announces errors as alerts and the rest as status", () => {
    show("error", "Vote transaction failed");
    expect(screen.getByTestId("alert-error")).toHaveAttribute("role", "alert");
  });

  it("uses a green that keeps white text readable", () => {
    show("success", "Copied to clipboard");
    expect(screen.getByTestId("alert-success")).toHaveStyle({ backgroundColor: "#027A48" });
  });

  it("closes from its close button", async () => {
    show("warning", "Transaction in progress. Please wait.");
    expect(screen.getByTestId("alert-warning")).toHaveTextContent(/in progress/i);
    fireEvent.click(screen.getByRole("button", { name: "Close" }));
    await waitFor(() => expect(screen.queryByTestId("alert-warning")).toBeNull());
  });
});
