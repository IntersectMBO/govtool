import { ReactNode } from "react";
import { beforeEach, describe, expect, it, vi } from "vitest";
import { act, renderHook } from "@testing-library/react";
import { FormProvider, useForm } from "react-hook-form";
import { AxiosError } from "axios";

import "@/i18n";
import { GovernanceActionType } from "@/types/governanceAction";

import { useCreateGovernanceActionForm } from "./useCreateGovernanceActionForm";
import { useEditDRepInfoForm } from "./useEditDRepInfoForm";
import { useRegisterAsdRepForm } from "./useRegisterAsdRepForm";

const mocks = vi.hoisted(() => ({
  apiGet: vi.fn(),
  buildInfo: vi.fn(),
  closeModal: vi.fn(),
  navigate: vi.fn(),
  openModal: vi.fn(),
  submit: vi.fn(),
  validate: vi.fn(),
}));

vi.mock("react-router", async (importOriginal) => ({
  ...(await importOriginal<typeof import("react-router")>()),
  useNavigate: () => mocks.navigate,
}));
vi.mock("@context", () => ({
  useAppContext: () => ({
    cExplorerBaseUrl: "https://cexplorer.io",
    epochParams: { epoch_no: 600, gov_action_lifetime: 6 },
  }),
  useCardano: () => ({
    buildDRepRegCert: vi.fn(async () => "cert"),
    buildDRepUpdateCert: vi.fn(async () => "cert"),
    buildNewInfoGovernanceAction: mocks.buildInfo,
    buildSignSubmitConwayCertTx: mocks.submit,
    buildStakeKeyRegCert: vi.fn(async () => "cert"),
    buildVoteDelegationCert: vi.fn(async () => "cert"),
    dRepID: "drep",
    isStakeKeyRegistered: () => true,
  }),
  useModal: () => ({ closeModal: mocks.closeModal, openModal: mocks.openModal }),
}));
vi.mock("@hooks", () => ({
  useGetVoterInfo: () => ({ voter: { isRegisteredAsSoleVoter: false } }),
  useWalletErrorModal: () => vi.fn(),
}));
vi.mock("@/hooks/mutations", () => ({
  useValidateMutation: () => ({ validateMetadata: mocks.validate }),
}));
vi.mock("@services", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@services")>()),
  API: { get: mocks.apiGet },
}));
vi.mock("@utils", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@utils")>()),
  generateJsonld: vi.fn(async () => ({ body: {} })),
  generateMetadataBody: vi.fn(async () => ({})),
}));

const withForm = (defaultValues: Record<string, unknown>) =>
  // eslint-disable-next-line react/function-component-definition
  function Wrapper({ children }: { children: ReactNode }) {
    const methods = useForm({ defaultValues });
    return <FormProvider {...methods}>{children}</FormProvider>;
  };

type ModalState = Record<string, unknown> & {
  onCancel?: () => void;
  onSubmit?: () => void;
};
const lastStatusModal = (): ModalState => {
  const calls = mocks.openModal.mock.calls.filter(([modal]) => modal.type === "statusModal");
  return calls[calls.length - 1][0].state;
};

beforeEach(() => {
  Object.values(mocks).forEach((mock) => mock.mockReset());
  mocks.validate.mockResolvedValue({});
  mocks.buildInfo.mockResolvedValue({ proposal: true });
});

describe("DRep registration, when the wallet does not sign", () => {
  it("says that its second button leaves for the dashboard, and Try Again keeps the form", async () => {
    mocks.submit.mockRejectedValue("user declined");
    const setStep = vi.fn();
    const { result } = renderHook(() => useRegisterAsdRepForm(setStep), {
      wrapper: withForm({ givenName: "Ada", storingURL: "https://x.io/a.jsonld" }),
    });
    await act(async () => {
      await result.current.generateMetadata();
    });
    await act(async () => {
      await result.current.registerAsDrep();
    });

    const modal = lastStatusModal();
    expect(modal.dataTestId).toBe("registration-transaction-error-modal");
    expect(modal.buttonText).toBe("Try Again");
    expect(modal.onSubmit).toBe(mocks.closeModal);
    expect(modal.cancelText).toBe("Back to Dashboard");
    modal.onCancel?.();
    expect(mocks.navigate).toHaveBeenCalledWith("/dashboard");
  });
});

describe("Editing a DRep profile, when the metadata check fails", () => {
  it("offers the dashboard, not to cancel a registration", async () => {
    const { result } = renderHook(() => useEditDRepInfoForm(vi.fn()), {
      wrapper: withForm({ givenName: "Ada", storingURL: "https://x.io/a.jsonld" }),
    });
    await act(async () => {
      await result.current.editDRepInfo();
    });

    const modal = lastStatusModal();
    expect(modal.cancelText).toBe("Go to Dashboard");
    expect(JSON.stringify(modal)).not.toMatch(/Cancel Registration/);
  });
});

describe("Creating a governance action", () => {
  const renderCreate = async (values: Record<string, unknown>, { withHash = true } = {}) => {
    const setStep = vi.fn();
    const { result } = renderHook(() => useCreateGovernanceActionForm(setStep), {
      wrapper: withForm({
        governance_action_type: GovernanceActionType.InfoAction,
        storingURL: "https://x.io/a.jsonld",
        ...values,
      }),
    });
    if (withHash) {
      await act(async () => {
        await result.current.generateMetadata();
      });
    }
    await act(async () => {
      await result.current.createGovernanceAction();
    });
    return { setStep };
  };

  it("offers Edit, not Try again, when the survey hash is malformed", async () => {
    const { setStep } = await renderCreate({ surveyTxId: "not-a-hash" }, { withHash: false });

    const modal = lastStatusModal();
    expect(modal.title).toBe("Check your Governance Action");
    expect(modal.buttonText).toBe("Back to edit");
    expect(modal.message).toMatch(/64 hexadecimal characters/);
    modal.onSubmit?.();
    expect(setStep).toHaveBeenCalledWith(3);
    expect(mocks.submit).not.toHaveBeenCalled();
  });

  it("offers Edit when the action's fields do not build", async () => {
    await renderCreate({ governance_action_type: GovernanceActionType.NewConstitution });

    expect(lastStatusModal().buttonText).toBe("Back to edit");
    expect(mocks.submit).not.toHaveBeenCalled();
  });

  it("never asks the wallet to sign when the builder returns nothing", async () => {
    mocks.buildInfo.mockResolvedValue(undefined);
    await renderCreate({});

    expect(mocks.submit).not.toHaveBeenCalled();
    expect(lastStatusModal().buttonText).toBe("Back to edit");
  });

  it("still offers Try again when the survey cannot be reached", async () => {
    mocks.apiGet.mockRejectedValue(new AxiosError("Network Error", "ERR_NETWORK"));
    await renderCreate({ surveyTxId: "ab".repeat(32) }, { withHash: false });

    expect(lastStatusModal().buttonText).toBe("Try again");
  });

  it("still offers Try again when the wallet declines", async () => {
    mocks.submit.mockRejectedValue("user declined");
    await renderCreate({});

    expect(mocks.submit).toHaveBeenCalledTimes(1);
    expect(lastStatusModal().buttonText).toBe("Try again");
  });

  it("offers the dashboard, not to cancel a registration, when the metadata check fails", async () => {
    mocks.validate.mockResolvedValue({ status: "URL_NOT_FOUND" });
    await renderCreate({});

    expect(lastStatusModal().cancelText).toBe("Go to Dashboard");
  });
});
