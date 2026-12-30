import {
  Dispatch,
  SetStateAction,
  useCallback,
  useEffect,
  useRef,
  useState,
} from "react";
import { matchPath, useNavigate } from "react-router";
import { useFormContext } from "react-hook-form";
import { blake2bHex } from "blakejs";
import { useTranslation } from "react-i18next";
import { NodeObject } from "jsonld";
import { isAxiosError } from "axios";

import {
  GOVERNANCE_ACTION_CONTEXT,
  GOVERNANCE_ACTION_CONTEXT_WITH_CIP179,
  PATHS,
  storageInformationErrorModals,
} from "@consts";
import {
  useCardano,
  useModal,
  useAppContext,
  useSnackbar,
} from "@context";
import {
  adaOrUnknown,
  adaToLovelace,
  correctVoteAdaFormat,
  downloadJson,
  ExpiryEpochProblem,
  expiryEpochProblem,
  generateJsonld,
  generateMetadataBody,
} from "@utils";
import { useWalletErrorModal } from "@hooks";
import { ValidateMetadataResult } from "@models";
import { API, getEnactedProposalDetails } from "@services";
import {
  decodeDefinition,
  getRenderabilityProblem,
  type SurveyDefinitionEnvelope,
} from "@/cip179/core";
import {
  ledgerRejectionOf,
  readSubmissionError,
} from "@/utils/submissionError";
import {
  GovernanceActionFieldSchemas,
  GovernanceActionType,
} from "@/types/governanceAction";
import { useGovernanceActionSubmission } from "@/context/governanceActionSubmission";

import { useValidateMutation } from "../mutations";

// Read when asked: the user can move on while the wallet waits.
const isAt = (path: string) => !!matchPath(path, window.location.pathname);

// A survey link the user has to change: every try fails the same way.
class SurveyLinkProblem extends Error {}

// A 4xx the backend would answer again: not a timeout or a rate limit.
const isLastingClientError = (error: unknown) => {
  const status = isAxiosError(error) ? error.response?.status : undefined;
  return (
    status !== undefined &&
    status >= 400 &&
    status < 500 &&
    status !== 408 &&
    status !== 429
  );
};

export type CreateGovernanceActionValues = {
  references?: { uri: string }[];
  storeData?: boolean;
  storingURL: string;
  governance_action_type?: GovernanceActionType;
  surveyTxId?: string;
} & Partial<Record<keyof GovernanceActionFieldSchemas, string>>;

export const defaulCreateGovernanceActionValues: CreateGovernanceActionValues =
  {
    references: [{ uri: "" }],
    storeData: false,
    storingURL: "",
  };

export const useCreateGovernanceActionForm = (
  setStep?: Dispatch<SetStateAction<number>>,
) => {
  // Local state
  const { formId, submission, setSubmission } = useGovernanceActionSubmission();
  const [hash, setHash] = useState<string | null>(null);
  const [json, setJson] = useState<NodeObject | null>(null);

  // DApp Connector
  const {
    buildNewInfoGovernanceAction,
    buildTreasuryGovernanceAction,
    buildNoConfidenceGovernanceAction,
    buildNewConstitutionGovernanceAction,
    buildUpdateCommitteeGovernanceAction,
    buildSignSubmitConwayCertTx,
    buildHardForkGovernanceAction,
    buildProtocolParameterChangeGovernanceAction,
  } = useCardano();

  // App Management
  const { t } = useTranslation();
  const navigate = useNavigate();
  const { openModal, closeModal } = useModal();
  const openWalletErrorModal = useWalletErrorModal();
  const { addErrorAlert } = useSnackbar();
  const { cExplorerBaseUrl, epochParams, refreshEpochParams } = useAppContext();

  // Queries
  const { validateMetadata } = useValidateMutation();

  // Form
  const {
    control,
    formState: { errors, isValid },
    getValues,
    handleSubmit,
    setValue,
    watch,
    register,
    reset,
    trigger,
  } = useFormContext<CreateGovernanceActionValues>();
  const govActionType = watch("governance_action_type");

  useEffect(() => {
    if (govActionType === GovernanceActionType.ParameterChange && epochParams) {
      setValue("protocolParameters", JSON.stringify(epochParams));
    }
  }, [govActionType, epochParams]);

  // This step, which the user can leave while it submits.
  const isStepOpen = useRef(true);
  useEffect(() => {
    isStepOpen.current = true;
    return () => {
      isStepOpen.current = false;
    };
  }, []);

  // An empty form is another action's.
  const clearForm = useCallback(() => {
    formId.current += 1;
    reset();
  }, [formId, reset]);

  // Navigation
  const backToForm = useCallback(() => {
    setStep?.(3);
    closeModal();
  }, [setStep]);

  const backToDashboard = useCallback(() => {
    if (!isAt(PATHS.dashboard)) navigate(PATHS.dashboard);
    closeModal();
  }, []);

  // Business Logic
  const validateSurveyLink = useCallback(
    async (surveyTxId?: string) => {
      const normalized = surveyTxId?.trim().toLowerCase();
      if (!normalized) return;
      if (!/^[0-9a-f]{64}$/.test(normalized)) {
        throw new SurveyLinkProblem(
          "Survey transaction hash must be 64 hexadecimal characters",
        );
      }
      const params = await refreshEpochParams();
      if (params?.epoch_no == null || params.gov_action_lifetime == null) {
        throw new Error("Current governance action lifetime is unavailable");
      }
      const { data } = await API.get<SurveyDefinitionEnvelope>(
        `/survey/definition/${normalized}/0`,
      );
      const actionExpiration =
        params.epoch_no + params.gov_action_lifetime + 1;
      let renderabilityProblem: string | null;
      try {
        renderabilityProblem = getRenderabilityProblem(
          decodeDefinition(data, { txId: normalized, index: 0 }, actionExpiration),
        );
      } catch (error) {
        throw new SurveyLinkProblem(
          error instanceof Error ? error.message : String(error),
        );
      }
      if (renderabilityProblem) throw new SurveyLinkProblem(renderabilityProblem);
    },
    [refreshEpochParams],
  );

  // The file the user stores and the hash the action anchors it by.
  const makeMetadataFile = useCallback(async () => {
    if (!govActionType) {
      throw new Error("Governance action type is not defined");
    }

    const values = getValues();
    const body = await generateMetadataBody({
      data: values,
      acceptedKeys: ["title", "motivation", "abstract", "rationale"],
    });
    if (!body) throw new Error("Could not generate governance metadata");
    if (values.surveyTxId?.trim()) {
      body.cip179 = {
        specVersion: 5,
        kind: "survey-link",
        surveyTxId: values.surveyTxId.trim().toLowerCase(),
        surveyIndex: 0,
      };
    }

    const context = values.surveyTxId?.trim()
      ? GOVERNANCE_ACTION_CONTEXT_WITH_CIP179
      : GOVERNANCE_ACTION_CONTEXT;
    const jsonld = await generateJsonld(body, context);

    const jsonHash = blake2bHex(JSON.stringify(jsonld, null, 2), undefined, 32);

    // That allows to validate metadata hash
    setHash(jsonHash);
    setJson(jsonld);

    return { jsonld, jsonHash };
  }, [getValues, govActionType]);

  const generateMetadata = useCallback(async () => {
    await validateSurveyLink(getValues().surveyTxId);
    const { jsonld } = await makeMetadataFile();
    return jsonld;
  }, [getValues, makeMetadataFile, validateSurveyLink]);

  // The confirm step makes the file as it opens. When the survey check failed
  // then, there is none yet, so Download and submit make it themselves.
  const onClickDownloadJson = useCallback(async () => {
    try {
      downloadJson(json ?? (await generateMetadata()), govActionType);
    } catch (error) {
      addErrorAlert(
        t("createGA.confirm.fileFailed", {
          reason: readSubmissionError(error).text,
        }),
        10_000,
      );
    }
  }, [addErrorAlert, generateMetadata, govActionType, json, t]);

  // The last enacted action of the type's lineage, which the ledger requires a
  // new one to name. None enacted is an answer; a failed read is not.
  const readPrevGovernanceAction = useCallback(
    async (type: GovernanceActionType) => {
      const enacted = await getEnactedProposalDetails(type).catch(() => {
        throw new Error(t("errors.prevGovernanceActionUnavailable"));
      });
      return enacted
        ? {
            prevGovernanceActionHash: enacted.hash,
            prevGovernanceActionIndex: String(enacted.index),
          }
        : {};
    },
    [t],
  );

  const buildTransaction = useCallback(
    async (data: CreateGovernanceActionValues, metadataHash: string) => {
      const commonGovActionDetails = {
        hash: metadataHash,
        url: data.storingURL,
      };
      switch (govActionType) {
        case GovernanceActionType.InfoAction:
          return buildNewInfoGovernanceAction(commonGovActionDetails);
        case GovernanceActionType.NoConfidence:
          return buildNoConfidenceGovernanceAction({
            ...commonGovActionDetails,
            ...(await readPrevGovernanceAction(govActionType)),
          });
        case GovernanceActionType.NewConstitution: {
          if (
            data.constitutionUrl === undefined ||
            data.constitutionHash === undefined
          ) {
            throw new Error(
              t("errors.invalidNewCommitteeGovernanceActionType"),
            );
          }
          // One that names no script removes the one in force. The form asks
          // for it, so this is only for a form that stops asking.
          if (!data.scriptHash?.trim()) {
            throw new Error(t("errors.guardrailsScriptMissing"));
          }

          return buildNewConstitutionGovernanceAction({
            ...commonGovActionDetails,
            constitutionUrl: data.constitutionUrl,
            constitutionHash: data.constitutionHash,
            scriptHash: data.scriptHash,
            prevGovernanceActionHash: data.prevGovernanceActionHash,
            prevGovernanceActionIndex: data.prevGovernanceActionIndex,
          });
        }
        case GovernanceActionType.NewCommittee: {
          const numerator = data.numerator?.trim();
          const denominator = data.denominator?.trim();
          const committee = data.newCommitteeHash?.trim();
          const expiryEpoch = data.newCommitteeExpiryEpoch?.trim();
          const removed = data.removeCommitteeHash?.trim();
          if (!numerator || !denominator || !committee !== !expiryEpoch) {
            throw new Error(
              t("errors.invalidUpdateCommitteeGovernanceActionType"),
            );
          }
          // An epoch can start between the form and here.
          const epochProblem =
            expiryEpoch &&
            expiryEpochProblem(expiryEpoch, await refreshEpochParams());
          if (epochProblem) throw new ExpiryEpochProblem(epochProblem);

          return buildUpdateCommitteeGovernanceAction({
            ...commonGovActionDetails,
            newCommittee:
              committee && expiryEpoch ? [{ committee, expiryEpoch }] : [],
            removeCommittee: removed ? [removed] : [],
            quorumThreshold: { numerator, denominator },
            ...(await readPrevGovernanceAction(govActionType)),
          });
        }
        case GovernanceActionType.TreasuryWithdrawals: {
          if (
            data.amount === undefined ||
            data.receivingAddress === undefined
          ) {
            throw new Error(t("errors.invalidTreasuryGovernanceActionType"));
          }

          const treasuryActionDetails = {
            ...commonGovActionDetails,
            withdrawals: [
              {
                // The form takes ada; the ledger counts lovelace.
                amount: adaToLovelace(data.amount),
                receivingAddress: data.receivingAddress,
              },
            ],
          };

          return buildTreasuryGovernanceAction(treasuryActionDetails);
        }
        case GovernanceActionType.HardForkInitiation: {
          if (
            data.major === undefined ||
            data.minor === undefined ||
            data.prevGovernanceActionHash === undefined ||
            data.prevGovernanceActionIndex === undefined
          ) {
            throw new Error(
              t("errors.invalidHardForkInitiationGovernanceActionType"),
            );
          }
          const hardForkActionDetails = {
            ...commonGovActionDetails,
            prevGovernanceActionHash: data.prevGovernanceActionHash,
            prevGovernanceActionIndex: data.prevGovernanceActionIndex,
            major: data.major,
            minor: data.minor,
          };
          return buildHardForkGovernanceAction(hardForkActionDetails);
        }

        case GovernanceActionType.ParameterChange: {
          if (
            data.protocolParameters === undefined ||
            data.prevGovernanceActionHash === undefined ||
            data.prevGovernanceActionIndex === undefined
          ) {
            throw new Error(
              t("errors.invalidParameterChangeGovernanceActionType"),
            );
          }
          const protocolParamsUpdate = JSON.parse(data.protocolParameters);
          const parameterChangeActionDetails = {
            ...commonGovActionDetails,
            protocolParamsUpdate,
            prevGovernanceActionHash: data.prevGovernanceActionHash,
            prevGovernanceActionIndex: data.prevGovernanceActionIndex,
          };
          return buildProtocolParameterChangeGovernanceAction(
            parameterChangeActionDetails,
          );
        }
        default:
          throw new Error(t("errors.invalidGovernanceActionType"));
      }
    },
    // The builders change with the wallet: Try again must use the one
    // connected now.
    [
      govActionType,
      buildNewInfoGovernanceAction,
      buildTreasuryGovernanceAction,
      buildNoConfidenceGovernanceAction,
      buildNewConstitutionGovernanceAction,
      buildUpdateCommitteeGovernanceAction,
      buildHardForkGovernanceAction,
      buildProtocolParameterChangeGovernanceAction,
      readPrevGovernanceAction,
      refreshEpochParams,
      t,
    ],
  );

  // The form is done, so it goes before the dialog opens: closing the dialog
  // any other way than by its button would leave the form ready to submit the
  // same action, and pay its deposit, again. A user who has left it already
  // stays where they are, which can be another action's form.
  const finish = useCallback((link: string, isFormOpen: boolean) => {
    if (isFormOpen) navigate(PATHS.dashboard);
    openModal({
      type: "statusModal",
      state: {
        link: `${cExplorerBaseUrl}/tx/${link}`,
        linkText: t("createGA.modals.successLink"),
        status: "success",
        title: t("createGA.modals.successTitle"),
        // The explorer link follows the message on its own line.
        message: `${t("createGA.modals.successBody")}\n`,
        buttonText: isFormOpen
          ? t("createGA.modals.backToDashboard")
          : t("createGA.modals.close"),
        dataTestId: "governance-action-submitted-modal",
        onSubmit: isFormOpen ? backToDashboard : closeModal,
      },
    });
  }, []);

  // Nothing to edit or to try again, and the user is elsewhere now. The reason
  // is given when the submission failed, and not when it was cancelled.
  const openLeftFormModal = useCallback((reason?: string) => {
    const body = t("createGA.modals.leftBody");
    openModal({
      type: "statusModal",
      state: {
        status: "warning",
        title:
          reason === undefined
            ? t("createGA.modals.cancelledTitle")
            : t("createGA.modals.failedTitle"),
        message: reason
          ? `${body}\n\n${t("createGA.modals.reason", { reason })}`
          : body,
        buttonText: t("createGA.modals.close"),
        dataTestId: "create-governance-action-error-modal",
      },
    });
  }, []);

  const showLoadingModal = useCallback(() => {
    openModal({
      type: "loadingModal",
      state: {
        title: t("modals.pendingValidation.title"),
        message: t("modals.pendingValidation.message"),
        dataTestId: "storing-information-loading",
      },
    });
  }, []);

  const onSubmit = useCallback(
    async (data: CreateGovernanceActionValues) => {
      let validation: ValidateMetadataResult<unknown> | undefined;
      let metadataHash = hash;
      // Which check failed decides what the error modal offers.
      let stage: "survey" | "metadata" | "build" | "wallet" = "survey";
      const submittedForm = formId.current;
      const isFormOpen = () => formId.current === submittedForm;

      try {
        setSubmission({ form: submittedForm, isInWallet: false });
        showLoadingModal();
        await validateSurveyLink(data.surveyTxId);
        stage = "metadata";
        metadataHash ??= (await makeMetadataFile()).jsonHash;
        validation = await validateMetadata({
          url: data.storingURL,
          hash: metadataHash,
          verifyUrl: true,
        });

        if (validation.status) {
          throw validation.status;
        }

        stage = "build";
        const govActionBuilder = await buildTransaction(data, metadataHash);
        // Leaving the form cancels it: the user was told so.
        if (!isFormOpen()) throw new Error("The form was left");
        stage = "wallet";
        setSubmission({ form: submittedForm, isInWallet: true });
        const result = await buildSignSubmitConwayCertTx({
          govActionBuilder,
          type: "createGovAction",
        });

        if (result) finish(result, isFormOpen());
      } catch (error: unknown) {
        const failure = readSubmissionError(error);
        // Only what fails the same way on every try asks for an edit alone.
        // Epoch parameters still loading, the network, a timeout or a rate
        // limit are worth another try.
        const needsEdit =
          error instanceof ExpiryEpochProblem ||
          (stage === "survey" &&
            (error instanceof SurveyLinkProblem || isLastingClientError(error)));
        const rejection = ledgerRejectionOf(failure.text);
        const reason = rejection
          ? t(`createGA.modals.rejections.${rejection}`)
          : failure.text;

        if (!isFormOpen()) {
          // Why it failed matters only once the user signed it.
          openLeftFormModal(
            stage === "wallet" && failure.kind !== "cancelled"
              ? failure.text
              : undefined,
          );
        } else if (failure.kind === "metadata") {
          openModal({
            type: "statusModal",
            state: {
              ...storageInformationErrorModals[failure.status],
              metadataAnchor: { url: data.storingURL, hash: metadataHash ?? "" },
              metadataReportId: validation?.reportId,
              metadataError: validation?.error,
              cancelText: t("modals.common.goToDashboard"),
              onSubmit: backToForm,
              onCancel: backToDashboard,
            },
          });
        } else if (needsEdit || rejection === "expiryEpoch") {
          const body = t("createGA.modals.invalidBody");
          openModal({
            type: "statusModal",
            state: {
              status: "warning",
              title: t("createGA.modals.invalidTitle"),
              message: reason
                ? `${body}\n\n${t("createGA.modals.reason", { reason })}`
                : body,
              buttonText: t("createGA.modals.edit"),
              cancelText: t("createGA.modals.close"),
              dataTestId: "create-governance-action-error-modal",
              onSubmit: backToForm,
            },
          });
        } else if (failure.kind === "insufficient") {
          openWalletErrorModal({
            error: t("errors.insufficientBalanceDescription", {
              ada: adaOrUnknown(
                epochParams?.gov_action_deposit,
                correctVoteAdaFormat,
              ),
            }),
            title: t("errors.insufficientBalanceTitle"),
            dataTestId: "create-governance-action-error-modal",
          });
        } else if (stage === "build") {
          // A builder fails on a locked wallet or the network as well as on
          // the action's fields, so this offers both ways out.
          const body = t("createGA.modals.buildFailedBody");
          openModal({
            type: "statusModal",
            state: {
              status: "warning",
              title: t("createGA.modals.buildFailedTitle"),
              message: failure.text
                ? `${body}\n\n${t("createGA.modals.reason", { reason: failure.text })}`
                : body,
              ...retryButton(data),
              cancelText: t("createGA.modals.edit"),
              dataTestId: "create-governance-action-error-modal",
              onCancel: backToForm,
            },
          });
        } else {
          const isCancelled = failure.kind === "cancelled";
          const body = isCancelled
            ? t("createGA.modals.cancelledBody")
            : t("createGA.modals.failedBody");
          openModal({
            type: "statusModal",
            state: {
              status: "warning",
              title: isCancelled
                ? t("createGA.modals.cancelledTitle")
                : t("createGA.modals.failedTitle"),
              message: reason
                ? `${body}\n\n${t("createGA.modals.reason", { reason })}`
                : body,
              ...retryButton(data),
              cancelText: isStepOpen.current
                ? t("createGA.modals.close")
                : undefined,
              dataTestId: "create-governance-action-error-modal",
            },
          });
        }
      } finally {
        // Another form's can have started since this one was left.
        setSubmission((current) =>
          (current?.form === submittedForm ? null : current),
        );
      }
    },
    [
      hash,
      makeMetadataFile,
      buildTransaction,
      buildSignSubmitConwayCertTx,
      validateSurveyLink,
      epochParams?.gov_action_deposit,
    ],
  );

  // Try again in the failure modal resubmits with the latest handler.
  const retry = useRef(onSubmit);
  retry.current = onSubmit;
  // From another step the details can be half edited, so there the user comes
  // back to submit by way of the checks and the review.
  const retryButton = (data: CreateGovernanceActionValues) => {
    if (!isStepOpen.current) {
      return { buttonText: t("createGA.modals.close"), onSubmit: closeModal };
    }
    return {
      buttonText: t("createGA.modals.tryAgain"),
      onSubmit: () => {
        // The browser's Back leaves the form with this dialog still open.
        if (isStepOpen.current) {
          closeModal();
          retry.current?.(data);
        } else {
          openLeftFormModal();
        }
      },
    };
  };

  return {
    control,
    createGovernanceAction: handleSubmit(onSubmit),
    epochParams,
    errors,
    generateMetadata,
    getValues,
    // Another form's submission can still be cancelled until the wallet is
    // asked, so it holds this form up only from then on.
    isLoading:
      submission !== null &&
      (submission.isInWallet || submission.form === formId.current),
    isValid,
    isWalletAsked: submission?.isInWallet ?? false,
    onClickDownloadJson,
    refreshEpochParams,
    register,
    reset: clearForm,
    setValue,
    trigger,
    watch,
  };
};
