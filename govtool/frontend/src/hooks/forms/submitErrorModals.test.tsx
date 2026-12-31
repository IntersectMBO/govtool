import { ReactNode } from "react";
import { beforeEach, describe, expect, it, vi } from "vitest";
import { act, renderHook } from "@testing-library/react";
import { FormProvider, useForm } from "react-hook-form";
import { AxiosError } from "axios";

import "@/i18n";
import { downloadJson } from "@utils";
import surveyFixture from "@/cip179/fixtures/dbSyncMetadata.json";
import { GovernanceActionType } from "@/types/governanceAction";

import { useCreateGovernanceActionForm } from "./useCreateGovernanceActionForm";
import { useEditDRepInfoForm } from "./useEditDRepInfoForm";
import { useRegisterAsdRepForm } from "./useRegisterAsdRepForm";

const mocks = vi.hoisted(() => ({
  epochParams: { epoch_no: 600, gov_action_lifetime: 6 } as Record<string, number> | undefined,
  addErrorAlert: vi.fn(),
  apiGet: vi.fn(),
  buildCommittee: vi.fn(),
  buildInfo: vi.fn(),
  buildNoConfidence: vi.fn(),
  closeModal: vi.fn(),
  refreshEpochParams: vi.fn(),
  enacted: vi.fn(),
  navigate: vi.fn(),
  openModal: vi.fn(),
  submit: vi.fn(),
  validate: vi.fn(),
  // The builders of the wallet connected now: new ones after a reconnect.
  wallet: { buildInfo: undefined as unknown },
}));

vi.mock("react-router", async (importOriginal) => ({
  ...(await importOriginal<typeof import("react-router")>()),
  useNavigate: () => mocks.navigate,
}));
vi.mock("@context", () => ({
  useAppContext: () => ({
    cExplorerBaseUrl: "https://cexplorer.io",
    epochParams: mocks.epochParams,
    refreshEpochParams: mocks.refreshEpochParams,
  }),
  useCardano: () => ({
    buildDRepRegCert: vi.fn(async () => "cert"),
    buildDRepUpdateCert: vi.fn(async () => "cert"),
    buildNewInfoGovernanceAction: mocks.wallet.buildInfo,
    buildNoConfidenceGovernanceAction: mocks.buildNoConfidence,
    buildSignSubmitConwayCertTx: mocks.submit,
    buildStakeKeyRegCert: vi.fn(async () => "cert"),
    buildUpdateCommitteeGovernanceAction: mocks.buildCommittee,
    buildVoteDelegationCert: vi.fn(async () => "cert"),
    dRepID: "drep",
    isStakeKeyRegistered: () => true,
  }),
  useModal: () => ({ closeModal: mocks.closeModal, openModal: mocks.openModal }),
  useSnackbar: () => ({ addErrorAlert: mocks.addErrorAlert }),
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
  getEnactedProposalDetails: mocks.enacted,
}));
vi.mock("@utils", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@utils")>()),
  downloadJson: vi.fn(),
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
  mocks.epochParams = { epoch_no: 600, gov_action_lifetime: 6 };
  Object.values(mocks).forEach((mock) => {
    if (typeof mock === "function") mock.mockReset();
  });
  vi.mocked(downloadJson).mockReset();
  mocks.refreshEpochParams.mockImplementation(async () => mocks.epochParams);
  mocks.validate.mockResolvedValue({});
  mocks.buildInfo.mockResolvedValue({ proposal: true });
  mocks.buildCommittee.mockResolvedValue({ proposal: true });
  mocks.buildNoConfidence.mockResolvedValue({ proposal: true });
  mocks.enacted.mockResolvedValue(null);
  mocks.wallet.buildInfo = mocks.buildInfo;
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
  beforeEach(() => {
    window.history.replaceState(null, "", "/actions/new");
  });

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

  it.each([
    ["the action's fields do not build", () => {}, GovernanceActionType.NewConstitution],
    ["the wallet is locked", () => mocks.buildInfo.mockRejectedValue(new Error("Can not get reward address")), GovernanceActionType.InfoAction],
  ])("offers Try again and Back to edit when %s, since either can be the cause", async (_, arrange, type) => {
    arrange();
    const { setStep } = await renderCreate({ governance_action_type: type });

    const modal = lastStatusModal();
    expect(modal.buttonText).toBe("Try again");
    expect(modal.cancelText).toBe("Back to edit");
    expect(modal.message).not.toMatch(/fail the same way/);
    modal.onCancel?.();
    expect(setStep).toHaveBeenCalledWith(3);
    expect(mocks.submit).not.toHaveBeenCalled();
  });

  // It would remove the script in force. The form asks for one, so this is for
  // a form that would not.
  it.each([undefined, "", " "])("builds no constitution without a guardrails script (%j)", async (scriptHash) => {
    await renderCreate({
      constitutionHash: "ab".repeat(32),
      constitutionUrl: "https://x.io/constitution.txt",
      governance_action_type: GovernanceActionType.NewConstitution,
      scriptHash,
    });

    expect(lastStatusModal().message).toMatch(/guardrails script/);
    expect(mocks.submit).not.toHaveBeenCalled();
  });

  it.each([
    ["cannot be reached", () => mocks.apiGet.mockRejectedValue(new AxiosError("Network Error", "ERR_NETWORK"))],
    ["answers 429", () => mocks.apiGet.mockRejectedValue(new AxiosError("Too many", "ERR_BAD_REQUEST", undefined, undefined, { status: 429 } as never))],
    ["answers 408", () => mocks.apiGet.mockRejectedValue(new AxiosError("Timeout", "ERR_BAD_REQUEST", undefined, undefined, { status: 408 } as never))],
    ["is asked before the epoch parameters load", () => { mocks.epochParams = undefined; }],
  ])("still offers Try again when the survey %s", async (_, arrange) => {
    arrange();
    await renderCreate({ surveyTxId: "ab".repeat(32) }, { withHash: false });

    expect(lastStatusModal().buttonText).toBe("Try again");
  });

  it.each([
    ["does not exist", () => mocks.apiGet.mockRejectedValue(new AxiosError("Not found", "ERR_BAD_REQUEST", undefined, undefined, { status: 404 } as never))],
    ["is not a survey GovTool can show", () => mocks.apiGet.mockResolvedValue({ data: { txId: "cd".repeat(32), surveyIndex: 0, metadataLabel: 17, payloadCborHex: "" } })],
  ])("offers Edit when the linked survey %s", async (_, arrange) => {
    arrange();
    await renderCreate({ surveyTxId: "ab".repeat(32) }, { withHash: false });

    expect(lastStatusModal().buttonText).toBe("Back to edit");
  });

  it("still offers Try again when the wallet declines", async () => {
    mocks.submit.mockRejectedValue("user declined");
    await renderCreate({});

    expect(mocks.submit).toHaveBeenCalledTimes(1);
    expect(lastStatusModal().buttonText).toBe("Try again");
  });

  it.each(["/actions/new", "/actions/new/"])("leaves the form at %s once the action is submitted, however the dialog is closed", async (path) => {
    window.history.replaceState(null, "", path);
    mocks.submit.mockResolvedValue("tx");
    await renderCreate({});

    expect(lastStatusModal().status).toBe("success");
    expect(mocks.navigate.mock.calls).toEqual([["/dashboard"]]);
  });

  it("does not add the dashboard to the history again from the dialog's button", async () => {
    mocks.submit.mockResolvedValue("tx");
    await renderCreate({});
    window.history.replaceState(null, "", "/dashboard");
    lastStatusModal().onSubmit?.();

    expect(mocks.navigate).toHaveBeenCalledTimes(1);
    expect(mocks.closeModal).toHaveBeenCalled();
  });

  it.each([
    ["the wallet declines", () => mocks.submit.mockRejectedValue("user declined")],
    ["another transaction is pending", () => mocks.submit.mockResolvedValue(undefined)],
  ])("keeps the form when %s", async (_, arrange) => {
    arrange();
    await renderCreate({});

    expect(mocks.submit).toHaveBeenCalledTimes(1);
    expect(mocks.navigate).not.toHaveBeenCalled();
  });

  it("offers the dashboard, not to cancel a registration, when the metadata check fails", async () => {
    mocks.validate.mockResolvedValue({ status: "URL_NOT_FOUND" });
    await renderCreate({});

    expect(lastStatusModal().cancelText).toBe("Go to Dashboard");
  });

  it("gives the form the app's epoch parameters, which limit a member's term", () => {
    const { result } = renderHook(() => useCreateGovernanceActionForm(), {
      wrapper: withForm({}),
    });
    expect(result.current.epochParams).toBe(mocks.epochParams);
  });

  describe("that follows the last enacted committee action", () => {
    const enacted = { hash: "ab".repeat(32), index: 0, id: null, txId: null, description: null };
    const committeeChange = {
      governance_action_type: GovernanceActionType.NewCommittee,
      numerator: "2",
      denominator: " 3 ",
    };
    const quorumThreshold = { numerator: "2", denominator: "3" };

    it.each([
      [GovernanceActionType.NewCommittee, mocks.buildCommittee],
      [GovernanceActionType.NoConfidence, mocks.buildNoConfidence],
    ])("names it in a %s action", async (type, build) => {
      mocks.enacted.mockResolvedValue(enacted);
      mocks.submit.mockResolvedValue("tx");
      await renderCreate({ ...committeeChange, governance_action_type: type });

      expect(mocks.enacted).toHaveBeenCalledWith(type);
      expect(build).toHaveBeenCalledWith(
        expect.objectContaining({
          prevGovernanceActionHash: enacted.hash,
          prevGovernanceActionIndex: "0",
        }),
      );
      expect(lastStatusModal().status).toBe("success");
    });

    it("names none when no committee action was ever enacted", async () => {
      mocks.submit.mockResolvedValue("tx");
      await renderCreate(committeeChange);

      expect(mocks.buildCommittee.mock.lastCall![0].prevGovernanceActionHash).toBeUndefined();
      expect(lastStatusModal().status).toBe("success");
    });

    it("stops, and offers Try again, when that action could not be read", async () => {
      mocks.enacted.mockRejectedValue(new AxiosError("Request failed with status code 503"));
      await renderCreate(committeeChange);

      const modal = lastStatusModal();
      expect(modal.buttonText).toBe("Try again");
      expect(modal.message).toMatch(/could not read the last enacted action/);
      expect(modal.message).not.toMatch(/503/);
      expect(mocks.submit).not.toHaveBeenCalled();
    });

    it("asks for another expiry epoch when the one entered has started since", async () => {
      const values = { newCommitteeHash: "cc_cold1new", newCommitteeExpiryEpoch: "601" };
      mocks.refreshEpochParams.mockResolvedValue({ epoch_no: 601, gov_action_lifetime: 6 });
      await renderCreate({ ...committeeChange, ...values });

      const modal = lastStatusModal();
      expect(modal.message).toMatch(/after the current one, 601/);
      expect(modal.buttonText).toBe("Back to edit");
      expect(mocks.buildCommittee).not.toHaveBeenCalled();
      expect(mocks.submit).not.toHaveBeenCalled();

      mocks.submit.mockResolvedValue("tx");
      await renderCreate({ ...committeeChange, ...values, newCommitteeExpiryEpoch: "602" });
      expect(lastStatusModal().status).toBe("success");
    });

    it("does not wait for the current epoch when no expiry epoch is entered", async () => {
      mocks.refreshEpochParams.mockReturnValue(new Promise(() => {}));
      mocks.submit.mockResolvedValue("tx");
      await renderCreate(committeeChange);
      expect(lastStatusModal().status).toBe("success");
    });

    it.each([
      ["only the quorum", {}, { newCommittee: [], removeCommittee: [] }],
      [
        "only a member to add",
        { newCommitteeHash: " cc_cold1new ", newCommitteeExpiryEpoch: " 700 " },
        { newCommittee: [{ committee: "cc_cold1new", expiryEpoch: "700" }], removeCommittee: [] },
      ],
      [
        "only a member to remove",
        { newCommitteeHash: "", newCommitteeExpiryEpoch: "", removeCommitteeHash: "cc_cold1old" },
        { newCommittee: [], removeCommittee: ["cc_cold1old"] },
      ],
    ])("can change %s", async (_, values, expected) => {
      mocks.submit.mockResolvedValue("tx");
      await renderCreate({ ...committeeChange, ...values });

      expect(mocks.buildCommittee).toHaveBeenCalledWith(
        expect.objectContaining({ quorumThreshold, ...expected }),
      );
    });

    it.each([
      ["a quorum", { numerator: "" }],
      ["the epoch a new member's term ends", { newCommitteeHash: "cc_cold1new" }],
    ])("builds nothing without %s", async (_, values) => {
      await renderCreate({ ...committeeChange, ...values });

      expect(mocks.buildCommittee).not.toHaveBeenCalled();
      expect(lastStatusModal().message).toMatch(/needs a quorum/);
    });
  });

  it.each([
    [
      "ConwayGovFailure (InvalidPrevGovActionId (ProposalProcedure {pProcDeposit = Coin 100000000000}))",
      "Try again",
      /not the last one enacted/,
    ],
    [
      "ConwayGovFailure (ExpirationEpochTooSmall (fromList [(KeyHashObj (KeyHash \"a1\"),EpochNo 600)]))",
      "Back to edit",
      /expiry epoch has already started/,
    ],
  ])("explains in plain words that the ledger refused it: %s", async (raw, button, reason) => {
    mocks.submit.mockRejectedValue(raw);
    await renderCreate({});

    const modal = lastStatusModal();
    expect(modal.buttonText).toBe(button);
    expect(modal.message).toMatch(reason);
    expect(modal.message).not.toMatch(/ConwayGovFailure/);
  });

  describe("after a failure", () => {
    const surveyTxId = surveyFixture.txId;
    const survey = {
      data: {
        txId: surveyTxId,
        surveyIndex: 0,
        metadataLabel: 17,
        payloadCborHex: surveyFixture.dbSyncRowCborHex,
      },
    };
    // The survey ends in epoch 500, the action's last voting epoch.
    const epochParams = { epoch_no: 494, gov_action_lifetime: 6 };
    const rateLimited = new AxiosError("Too many", "ERR_BAD_REQUEST", undefined, undefined, { status: 429 } as never);

    // The confirm step as it opens: it makes the file and its hash once.
    const openConfirmStep = async (values: Record<string, unknown> = {}) => {
      const hook = renderHook(() => useCreateGovernanceActionForm(vi.fn()), {
        wrapper: withForm({
          governance_action_type: GovernanceActionType.InfoAction,
          storingURL: "https://x.io/a.jsonld",
          ...values,
        }),
      });
      await act(async () => {
        await hook.result.current.generateMetadata().catch(() => undefined);
      });
      return hook;
    };
    const tryAgain = async () => {
      const modal = lastStatusModal();
      expect(modal.buttonText).toBe("Try again");
      await act(async () => {
        modal.onSubmit?.();
      });
    };

    it("submits again when Try again is pressed", async () => {
      mocks.submit.mockRejectedValueOnce("user declined").mockResolvedValueOnce("tx");
      const { result } = await openConfirmStep();
      await act(async () => {
        await result.current.createGovernanceAction();
      });
      await tryAgain();

      expect(mocks.submit).toHaveBeenCalledTimes(2);
      expect(lastStatusModal().status).toBe("success");
    });

    it("recovers once the survey answers, though its check failed as the step opened", async () => {
      mocks.epochParams = epochParams;
      mocks.apiGet.mockRejectedValue(rateLimited);
      const { result } = await openConfirmStep({ surveyTxId });
      await act(async () => {
        await result.current.createGovernanceAction();
      });
      expect(mocks.submit).not.toHaveBeenCalled();

      mocks.apiGet.mockResolvedValue(survey);
      mocks.submit.mockResolvedValue("tx");
      await tryAgain();

      const { hash } = mocks.validate.mock.lastCall![0];
      expect(hash).toMatch(/^[0-9a-f]{64}$/);
      expect(mocks.buildInfo).toHaveBeenCalledWith({ hash, url: "https://x.io/a.jsonld" });
      expect(lastStatusModal().status).toBe("success");
    });

    it("names the hash it checked when the stored file does not match", async () => {
      mocks.epochParams = epochParams;
      mocks.apiGet.mockRejectedValueOnce(rateLimited).mockResolvedValue(survey);
      mocks.validate.mockResolvedValue({ status: "INVALID_HASH" });
      const { result } = await openConfirmStep({ surveyTxId });
      await act(async () => {
        await result.current.createGovernanceAction();
      });

      const { hash } = mocks.validate.mock.lastCall![0];
      expect(lastStatusModal().metadataAnchor).toEqual({ url: "https://x.io/a.jsonld", hash });
    });

    it.each([
      ["waits for the epoch parameters instead of failing the survey check", undefined],
      ["checks the survey against the epoch it is now", { ...epochParams, epoch_no: 490 }],
    ])("%s", async (_, loaded) => {
      mocks.epochParams = loaded;
      mocks.refreshEpochParams.mockResolvedValue(epochParams);
      mocks.apiGet.mockResolvedValue(survey);
      mocks.submit.mockResolvedValue("tx");
      const { result } = await openConfirmStep({ surveyTxId });
      await act(async () => {
        await result.current.createGovernanceAction();
      });

      expect(lastStatusModal().status).toBe("success");
    });

    it("builds with the wallet connected now, not the one the step opened with", async () => {
      mocks.buildInfo.mockRejectedValue(new Error("account changed"));
      const { rerender, result } = await openConfirmStep();
      await act(async () => {
        await result.current.createGovernanceAction();
      });

      const reconnected = vi.fn(async () => ({ proposal: true }));
      mocks.wallet.buildInfo = reconnected;
      mocks.submit.mockResolvedValue("tx");
      rerender();
      await tryAgain();

      expect(reconnected).toHaveBeenCalledTimes(1);
      expect(lastStatusModal().status).toBe("success");
    });

    it("makes the file when Download is pressed, or says why it cannot", async () => {
      mocks.epochParams = epochParams;
      mocks.apiGet.mockRejectedValue(rateLimited);
      const { result } = await openConfirmStep({ surveyTxId });
      await act(async () => {
        await result.current.onClickDownloadJson();
      });
      expect(downloadJson).not.toHaveBeenCalled();
      expect(mocks.addErrorAlert).toHaveBeenCalledWith(
        expect.stringContaining("Too many"),
        10_000,
      );

      mocks.apiGet.mockResolvedValue(survey);
      await act(async () => {
        await result.current.onClickDownloadJson();
      });
      expect(downloadJson).toHaveBeenCalledTimes(1);
    });
  });
});
