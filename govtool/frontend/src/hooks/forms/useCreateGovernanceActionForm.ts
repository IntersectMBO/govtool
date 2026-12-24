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
  QuorumThreshold,
} from "@context";
import {
  adaOrUnknown,
  adaToLovelace,
  correctVoteAdaFormat,
  downloadJson,
  generateJsonld,
  generateMetadataBody,
} from "@utils";
import { useWalletErrorModal } from "@hooks";
import { ValidateMetadataResult } from "@models";
import { API } from "@services";
import {
  decodeDefinition,
  getRenderabilityProblem,
  type SurveyDefinitionEnvelope,
} from "@/cip179/core";
import { readSubmissionError } from "@/utils/submissionError";
import {
  GovernanceActionFieldSchemas,
  GovernanceActionType,
} from "@/types/governanceAction";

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
  const [isLoading, setIsLoading] = useState<boolean>(false);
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
  const { cExplorerBaseUrl, ensureEpochParams, epochParams } = useAppContext();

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
  } = useFormContext<CreateGovernanceActionValues>();
  const govActionType = watch("governance_action_type");

  useEffect(() => {
    if (govActionType === GovernanceActionType.ParameterChange && epochParams) {
      setValue("protocolParameters", JSON.stringify(epochParams));
    }
  }, [govActionType, epochParams]);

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
      // Empty until the app's first fetch lands: this joins it or asks again.
      const params =
        epochParams ?? (await ensureEpochParams().catch(() => undefined));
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
    [epochParams, ensureEpochParams],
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
      );
    }
  }, [addErrorAlert, generateMetadata, govActionType, json, t]);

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
          return buildNoConfidenceGovernanceAction(commonGovActionDetails);
        case GovernanceActionType.NewConstitution: {
          if (
            data.constitutionUrl === undefined ||
            data.constitutionHash === undefined
          ) {
            throw new Error(
              t("errors.invalidNewCommitteeGovernanceActionType"),
            );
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
          if (
            data.newCommitteeHash === undefined ||
            data.newCommitteeExpiryEpoch === undefined
          ) {
            throw new Error(
              t("errors.invalidUpdateCommitteeGovernanceActionType"),
            );
          }

          let quorumThreshold: QuorumThreshold = {
            numerator: "1",
            denominator: "2",
          };
          if (data.numerator !== undefined && data.denominator !== undefined) {
            quorumThreshold = {
              numerator: data.numerator,
              denominator: data.denominator,
            };
          }

          return buildUpdateCommitteeGovernanceAction({
            ...commonGovActionDetails,
            newCommittee: [
              {
                committee: data.newCommitteeHash,
                expiryEpoch: data.newCommitteeExpiryEpoch,
              },
            ],
            removeCommittee: data.removeCommitteeHash
              ? [data.removeCommitteeHash]
              : [],
            quorumThreshold,
            prevGovernanceActionHash: data.prevGovernanceActionHash,
            prevGovernanceActionIndex: data.prevGovernanceActionIndex,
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
      t,
    ],
  );

  // The form is done, so it goes before the dialog opens: closing the dialog
  // any other way than by its button would leave the form ready to submit the
  // same action, and pay its deposit, again.
  const finish = useCallback((link: string) => {
    if (isAt(PATHS.createGovernanceAction)) navigate(PATHS.dashboard);
    openModal({
      type: "statusModal",
      state: {
        link: `${cExplorerBaseUrl}/tx/${link}`,
        linkText: t("createGA.modals.successLink"),
        status: "success",
        title: t("createGA.modals.successTitle"),
        // The explorer link follows the message on its own line.
        message: `${t("createGA.modals.successBody")}\n`,
        buttonText: t("createGA.modals.backToDashboard"),
        dataTestId: "governance-action-submitted-modal",
        onSubmit: backToDashboard,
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

      try {
        setIsLoading(true);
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
        stage = "wallet";
        const result = await buildSignSubmitConwayCertTx({
          govActionBuilder,
          type: "createGovAction",
        });

        if (result) finish(result);
      } catch (error: unknown) {
        const failure = readSubmissionError(error);
        // Only a survey link that fails the same way on every try asks for an
        // edit alone. Epoch parameters still loading, the network, a timeout
        // or a rate limit are worth another try.
        const isSurveyLinkProblem =
          stage === "survey" &&
          (error instanceof SurveyLinkProblem || isLastingClientError(error));

        if (failure.kind === "metadata") {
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
        } else if (isSurveyLinkProblem) {
          const body = t("createGA.modals.invalidBody");
          openModal({
            type: "statusModal",
            state: {
              status: "warning",
              title: t("createGA.modals.invalidTitle"),
              message: failure.text
                ? `${body}\n\n${t("createGA.modals.reason", { reason: failure.text })}`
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
              buttonText: t("createGA.modals.tryAgain"),
              cancelText: t("createGA.modals.edit"),
              dataTestId: "create-governance-action-error-modal",
              onSubmit: () => {
                closeModal();
                retry.current?.(data);
              },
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
              message: failure.text
                ? `${body}\n\n${t("createGA.modals.reason", { reason: failure.text })}`
                : body,
              buttonText: t("createGA.modals.tryAgain"),
              cancelText: t("createGA.modals.close"),
              dataTestId: "create-governance-action-error-modal",
              onSubmit: () => {
                closeModal();
                retry.current?.(data);
              },
            },
          });
        }
      } finally {
        setIsLoading(false);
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

  return {
    control,
    createGovernanceAction: handleSubmit(onSubmit),
    errors,
    generateMetadata,
    getValues,
    isLoading,
    isValid,
    onClickDownloadJson,
    register,
    reset,
    setValue,
    watch,
  };
};
