import { act, fireEvent, render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { useTranslation } from "react-i18next";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@/i18n";

import { RegisterAsdRep } from "./RegisterAsdRep";

const state = vi.hoisted(() => ({
  voter: { isRegisteredAsDRep: false, wasRegisteredAsDRep: false },
}));

vi.mock("@context", () => ({
  useCardano: () => ({ dRepID: "ab".repeat(28) }),
  useModal: () => ({ openModal: vi.fn(), closeModal: vi.fn() }),
}));
vi.mock("@hooks", () => ({
  useTranslation,
  defaultRegisterAsDRepValues: { givenName: "Alexandra Chen" },
  useGetVoterInfo: () => ({ voter: state.voter }),
  useGetDRepDetailsQuery: () => ({ dRep: undefined }),
}));
vi.mock("@utils", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@utils")>()),
  checkIsWalletConnected: () => true,
}));
vi.mock("@molecules", () => ({
  CenteredBoxPageWrapper: ({ children }: { children: React.ReactNode }) => <div>{children}</div>,
}));
vi.mock("@organisms", () => ({
  RolesAndResponsibilities: ({ setStep }: { setStep: (step: number) => void }) => (
    <button onClick={() => setStep(4)} type="button">to publish</button>
  ),
  DRepStorageInformation: ({ onSubmitted }: { onSubmitted: (hash: string) => void }) => (
    <button onClick={() => onSubmitted("tx-1")} type="button">sign</button>
  ),
  RegisterAsDRepForm: () => null,
  DRepStoreDataInfo: () => null,
  ReRegisterIntro: () => null,
  WrongRouteInfo: ({ title }: { title: string }) => <p>{title}</p>,
}));
vi.mock("@/components/organisms/RegisterAsDRepSteps/RegistrationConfirmation", () => ({
  RegistrationConfirmation: ({ txHash, name }: { txHash: string; name: string }) => (
    <p data-testid="confirm-step">{`${txHash} ${name}`}</p>
  ),
}));

describe("RegisterAsdRep", () => {
  beforeEach(() => {
    state.voter = { isRegisteredAsDRep: false, wasRegisteredAsDRep: false };
  });

  it("follows the submitted registration on the Confirm step, even once it lands", () => {
    const { rerender } = render(
      <MemoryRouter>
        <RegisterAsdRep />
      </MemoryRouter>,
    );
    fireEvent.click(screen.getByText("to publish"));
    fireEvent.click(screen.getByText("sign"));
    expect(screen.getByTestId("confirm-step")).toHaveTextContent("tx-1 Alexandra Chen");

    // The voter info catches up: still the Confirm step, not "already a DRep".
    act(() => {
      state.voter = { isRegisteredAsDRep: true, wasRegisteredAsDRep: true };
    });
    rerender(
      <MemoryRouter>
        <RegisterAsdRep />
      </MemoryRouter>,
    );
    expect(screen.getByTestId("confirm-step")).toBeInTheDocument();
    expect(screen.queryByText("You already are a DRep")).toBeNull();
  });

  it("still turns a DRep away who opens the page", () => {
    state.voter = { isRegisteredAsDRep: true, wasRegisteredAsDRep: true };
    render(
      <MemoryRouter>
        <RegisterAsdRep />
      </MemoryRouter>,
    );
    expect(screen.getByText("You already are a DRep")).toBeInTheDocument();
  });
});
