import { act, fireEvent, render, screen, waitFor } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { useTranslation } from "react-i18next";
import { beforeEach, describe, expect, it, vi } from "vitest";

// Loads consts before the theme, to break their import cycle.
import "@consts";
import "@/i18n";

import { RegisterAsDirectVoter } from "./RegisterAsDirectVoter";

const state = vi.hoisted(() => ({
  voter: { isRegisteredAsSoleVoter: false, isRegisteredAsDRep: false },
  pending: {} as Record<string, { transactionHash: string }>,
  navigate: vi.fn(),
}));

vi.mock("react-router", async (importOriginal) => ({
  ...(await importOriginal<typeof import("react-router")>()),
  useNavigate: () => state.navigate,
}));

vi.mock("@emurgo/cardano-serialization-lib-asmjs", () => ({
  CertificatesBuilder: { new: () => ({ add: () => {} }) },
}));
vi.mock("@context", () => ({
  useAppContext: () => ({ epochParams: { drep_deposit: 500000000 } }),
  useCardano: () => ({
    buildStakeKeyRegCert: async () => ({}),
    buildSignSubmitConwayCertTx: async () => "tx-1",
    buildDRepRegCert: async () => ({}),
    buildDRepUpdateCert: async () => ({}),
    buildVoteDelegationCert: async () => ({}),
    dRepID: "ab".repeat(28),
    isStakeKeyRegistered: () => true,
    pendingTransaction: state.pending,
  }),
}));
vi.mock("@hooks", () => ({
  useTranslation,
  useGetVoterInfo: () => ({ voter: state.voter }),
  useScreenDimension: () => ({ isMobile: false }),
  useWalletErrorModal: () => vi.fn(),
}));
vi.mock("@utils", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@utils")>()),
  checkIsWalletConnected: () => true,
}));
vi.mock("@molecules", () => ({
  // The top nav hands the chosen link's path to onClickBackToDashboard.
  CenteredBoxPageWrapper: ({
    children,
    onClickBackToDashboard,
  }: {
    children: React.ReactNode;
    onClickBackToDashboard?: (to?: string) => void;
  }) => (
    <div>
      {onClickBackToDashboard && (
        <button onClick={() => onClickBackToDashboard("/actions")} type="button">nav link</button>
      )}
      {children}
    </div>
  ),
  CenteredBoxBottomButtons: ({ onActionButton }: { onActionButton: () => void }) => (
    <button onClick={onActionButton} type="button">register</button>
  ),
}));
vi.mock("@organisms", () => ({
  WrongRouteInfo: ({ title }: { title: string }) => <p>{title}</p>,
}));
vi.mock("@/components/organisms/DirectVoterRegistrationDialog", () => ({
  DirectVoterRegistrationDialog: ({
    txHash,
    onClose,
    onTryAgain,
  }: {
    txHash: string;
    onClose: () => void;
    onTryAgain: () => void;
  }) => (
    <div>
      <button data-testid="direct-voter-dialog" onClick={onClose} type="button">{txHash}</button>
      <button onClick={onTryAgain} type="button">try again</button>
    </div>
  ),
}));

const renderPage = () =>
  render(
    <MemoryRouter>
      <RegisterAsDirectVoter />
    </MemoryRouter>,
  );

describe("RegisterAsDirectVoter", () => {
  beforeEach(() => {
    state.voter = { isRegisteredAsSoleVoter: false, isRegisteredAsDRep: false };
    state.pending = {};
    state.navigate.mockReset();
  });

  it("follows a registration still pending when the page is opened again", () => {
    state.pending = { registerAsDirectVoter: { transactionHash: "tx-0" } };
    const { rerender } = renderPage();
    expect(screen.getByTestId("direct-voter-dialog")).toHaveTextContent("tx-0");

    // It lands: no longer pending, and the voter is a direct voter now.
    state.pending = {};
    state.voter = { isRegisteredAsSoleVoter: true, isRegisteredAsDRep: false };
    rerender(<MemoryRouter><RegisterAsDirectVoter /></MemoryRouter>);
    expect(screen.getByTestId("direct-voter-dialog")).toHaveTextContent("tx-0");
  });

  it("leaves for the dashboard when the dialog closes, not back to a second Register", async () => {
    renderPage();
    fireEvent.click(screen.getByText("register"));
    fireEvent.click(await screen.findByTestId("direct-voter-dialog"));
    expect(state.navigate).toHaveBeenCalledWith("/dashboard");
  });

  it("stays on the page to register again after Try again", async () => {
    renderPage();
    fireEvent.click(screen.getByText("register"));
    await screen.findByTestId("direct-voter-dialog");

    fireEvent.click(screen.getByText("try again"));

    expect(state.navigate).not.toHaveBeenCalled();
    expect(screen.queryByTestId("direct-voter-dialog")).toBeNull();
    expect(screen.getByText("register")).toBeInTheDocument();
  });

  it("follows the submitted registration in its dialog, even once it lands", async () => {
    const { rerender } = renderPage();
    fireEvent.click(screen.getByText("register"));
    await waitFor(() => expect(screen.getByTestId("direct-voter-dialog")).toHaveTextContent("tx-1"));

    act(() => {
      state.voter = { isRegisteredAsSoleVoter: true, isRegisteredAsDRep: false };
    });
    rerender(
      <MemoryRouter>
        <RegisterAsDirectVoter />
      </MemoryRouter>,
    );
    expect(screen.getByTestId("direct-voter-dialog")).toBeInTheDocument();
  });

  it("still turns away a direct voter who opens the page", () => {
    state.voter = { isRegisteredAsSoleVoter: true, isRegisteredAsDRep: false };
    renderPage();
    expect(screen.queryByText("register")).toBeNull();
    expect(screen.queryByTestId("direct-voter-dialog")).toBeNull();
  });

  it("guards the top nav like every wallet flow, going to the link the user chose", () => {
    renderPage();
    fireEvent.click(screen.getByRole("button", { name: "nav link" }));
    expect(state.navigate).toHaveBeenCalledWith("/actions");
  });
});
