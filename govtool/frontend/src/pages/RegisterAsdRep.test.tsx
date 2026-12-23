import { act, fireEvent, render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { useTranslation } from "react-i18next";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@/i18n";

import { RegisterAsdRep } from "./RegisterAsdRep";

const state = vi.hoisted(() => ({
  voter: { isRegisteredAsDRep: false, wasRegisteredAsDRep: false } as Record<string, unknown>,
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
  CenteredBoxPageWrapper: ({
    children,
    stepper,
    onClickBackToDashboard,
  }: {
    children: React.ReactNode;
    stepper?: { steps: string[]; current: number };
    onClickBackToDashboard?: (to?: string) => void;
  }) => (
    <div>
      {onClickBackToDashboard && <p data-testid="nav-guarded" />}
      <p data-testid="stepper">
        {stepper ? `${stepper.current} of ${stepper.steps.length}` : "none"}
      </p>
      {children}
    </div>
  ),
}));
vi.mock("@organisms", () => ({
  RolesAndResponsibilities: ({ setStep }: { setStep: (step: number) => void }) => (
    <button onClick={() => setStep(4)} type="button">to publish</button>
  ),
  DRepStorageInformation: ({ onSubmitted }: { onSubmitted: (hash: string) => void }) => (
    <button onClick={() => onSubmitted("tx-1")} type="button">sign</button>
  ),
  RegisterAsDRepForm: ({ setStep }: { setStep: (step: number) => void }) => (
    <button onClick={() => setStep(4)} type="button">form to publish</button>
  ),
  DRepStoreDataInfo: () => null,
  ReRegisterIntro: ({ onContinue }: { onContinue: () => void }) => (
    <button data-testid="re-register-intro" onClick={onContinue} type="button">again</button>
  ),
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

  it("asks a retired DRep to register again", () => {
    state.voter = { wasRegisteredAsDRep: true, url: "https://example.com/drep.jsonld" };
    render(<MemoryRouter><RegisterAsdRep /></MemoryRouter>);
    expect(screen.getByTestId("re-register-intro")).toBeInTheDocument();
  });

  it("keeps a returning DRep's steps once its registration lands", () => {
    state.voter = { wasRegisteredAsDRep: true, url: "https://example.com/drep.jsonld" };
    const page = () => <MemoryRouter><RegisterAsdRep /></MemoryRouter>;
    const { rerender } = render(page());
    fireEvent.click(screen.getByTestId("re-register-intro"));
    fireEvent.click(screen.getByText("form to publish"));
    fireEvent.click(screen.getByText("sign"));
    expect(screen.getByTestId("stepper")).toHaveTextContent("4 of 4");

    // Registered again: no "Understand" step appears mid-confirmation.
    act(() => {
      state.voter = { isRegisteredAsDRep: true, wasRegisteredAsDRep: true, url: "https://example.com/drep.jsonld" };
    });
    rerender(page());
    expect(screen.getByTestId("confirm-step")).toBeInTheDocument();
    expect(screen.getByTestId("stepper")).toHaveTextContent("4 of 4");
  });

  it("does not tell a direct voter that was once a DRep that the DRep retired", () => {
    state.voter = { isRegisteredAsSoleVoter: true, wasRegisteredAsDRep: true, url: null };
    render(<MemoryRouter><RegisterAsdRep /></MemoryRouter>);
    expect(screen.queryByTestId("re-register-intro")).toBeNull();
  });

  it.each([
    ["while the voter loads", undefined],
    ["on the already registered screen", { isRegisteredAsDRep: true, wasRegisteredAsDRep: true }],
  ])("guards the top nav like every wallet flow %s", (_, voter) => {
    state.voter = voter as Record<string, unknown>;
    render(
      <MemoryRouter>
        <RegisterAsdRep />
      </MemoryRouter>,
    );
    expect(screen.getByTestId("nav-guarded")).toBeInTheDocument();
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
