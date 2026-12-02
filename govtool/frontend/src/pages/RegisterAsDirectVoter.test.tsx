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
  CenteredBoxPageWrapper: ({ children }: { children: React.ReactNode }) => <div>{children}</div>,
  CenteredBoxBottomButtons: ({ onActionButton }: { onActionButton: () => void }) => (
    <button onClick={onActionButton} type="button">register</button>
  ),
}));
vi.mock("@organisms", () => ({
  WrongRouteInfo: ({ title }: { title: string }) => <p>{title}</p>,
}));
vi.mock("@/components/organisms/DirectVoterRegistrationDialog", () => ({
  DirectVoterRegistrationDialog: ({ txHash }: { txHash: string }) => (
    <p data-testid="direct-voter-dialog">{txHash}</p>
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
});
