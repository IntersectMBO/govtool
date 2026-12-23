import { Dispatch, SetStateAction, useCallback, useState } from "react";
import { useNavigate } from "react-router";
import { useTranslation } from "react-i18next";
import { useFormContext } from "react-hook-form";
import { blake2bHex } from "blakejs";
import { NodeObject } from "jsonld";
import { CertificatesBuilder } from "@emurgo/cardano-serialization-lib-asmjs";

import { DREP_CONTEXT, PATHS, storageInformationErrorModals } from "@consts";
import { useCardano, useModal, useAppContext } from "@context";
import { MetadataValidationStatus, ValidateMetadataResult } from "@models";
import {
  downloadJson,
  ellipsizeText,
  generateJsonld,
  generateMetadataBody,
} from "@utils";

import { useGetVoterInfo } from "@hooks";
import { walletErrorReason } from "@/utils/walletErrorReason";
import { DRepDataFormValues } from "@/types/dRep";
import { useValidateMutation } from "../mutations";

export const defaultRegisterAsDRepValues: DRepDataFormValues = {
  doNotList: false,
  givenName: "",
  objectives: "",
  motivations: "",
  qualifications: "",
  paymentAddress: "",
  image: "",
  linkReferences: [{ "@type": "Link", uri: "", label: "" }],
  identityReferences: [{ "@type": "Identity", uri: "", label: "" }],
  storeData: false,
  storingURL: "",
};

export const useRegisterAsdRepForm = (
  setStep?: Dispatch<SetStateAction<number>>,
  /** Takes over after signing: the page's Confirm step follows the transaction. */
  onSubmitted?: (txHash: string) => void,
) => {
  // Local state
  const [isLoading, setIsLoading] = useState<boolean>(false);
  const [hash, setHash] = useState<string | null>(null);
  const [json, setJson] = useState<NodeObject | null>(null);

  // DApp Connector
  const {
    buildDRepRegCert,
    buildDRepUpdateCert,
    buildSignSubmitConwayCertTx,
    buildVoteDelegationCert,
    dRepID,
    isStakeKeyRegistered,
    buildStakeKeyRegCert,
  } = useCardano();

  // App Management
  const { t } = useTranslation();
  const navigate = useNavigate();
  const { closeModal, openModal } = useModal();
  const { cExplorerBaseUrl } = useAppContext();

  // Queries
  const { validateMetadata } = useValidateMutation();
  const { voter } = useGetVoterInfo();

  // Form
  const {
    control,
    getValues,
    handleSubmit,
    formState: { errors, isValid },
    register,
    watch,
  } = useFormContext<DRepDataFormValues>();

  const givenName = watch("givenName");
  const isError = Object.keys(errors).length > 0;

  // Navigation
  const backToForm = useCallback(() => {
    window.scrollTo(0, 0);
    setStep?.(2);
    closeModal();
  }, [setStep]);

  const backToDashboard = useCallback(() => {
    navigate(PATHS.dashboard);
    closeModal();
  }, []);

  // Business Logic
  const generateMetadata = useCallback(async () => {
    const { linkReferences, identityReferences, ...rest } = getValues();
    const body = await generateMetadataBody({
      data: {
        ...rest,
        references: [...(linkReferences ?? []), ...(identityReferences ?? [])],
      },
      acceptedKeys: [
        "givenName",
        "objectives",
        "motivations",
        "qualifications",
        "paymentAddress",
        "doNotList",
        "image",
      ],
    });

    const jsonld = await generateJsonld(body, DREP_CONTEXT);

    const jsonHash = blake2bHex(JSON.stringify(jsonld, null, 2), undefined, 32);

    setHash(jsonHash);
    setJson(jsonld);

    return jsonld;
  }, []);

  const onClickDownloadJson = async () => {
    if (!json) return;

    downloadJson(json, ellipsizeText(givenName, 16, ""));
  };

  const createRegistrationCert = useCallback(
    async (data: DRepDataFormValues) => {
      if (!hash) return;
      const uri = data.storingURL;
      const certBuilder = CertificatesBuilder.new();

      const registerCert = voter?.isRegisteredAsSoleVoter
        ? await buildDRepUpdateCert(uri, hash)
        : await buildDRepRegCert(uri, hash);

      certBuilder.add(registerCert);

      if (!isStakeKeyRegistered()) {
        const stakeKeyRegCert = await buildStakeKeyRegCert();
        certBuilder.add(stakeKeyRegCert);
      }

      const voteDelegationCert = await buildVoteDelegationCert(dRepID);
      certBuilder.add(voteDelegationCert);

      return certBuilder;
    },
    [
      buildDRepRegCert,
      buildDRepUpdateCert,
      buildStakeKeyRegCert,
      buildVoteDelegationCert,
      dRepID,
      hash,
      isStakeKeyRegistered,
      voter?.isRegisteredAsSoleVoter,
    ],
  );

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

  const showSuccessModal = useCallback((link: string) => {
    openModal({
      type: "statusModal",
      state: {
        link: `${cExplorerBaseUrl}/tx/${link}`,
        status: "success",
        title: t("modals.registration.title"),
        message: t("modals.registration.message"),
        buttonText: t("modals.common.goToDashboard"),
        dataTestId: "governance-action-submitted-modal",
        onSubmit: backToDashboard,
      },
    });
  }, []);

  const onSubmit = useCallback(
    async (data: DRepDataFormValues) => {
      let validation: ValidateMetadataResult<unknown> | undefined;

      try {
        if (!hash) throw MetadataValidationStatus.INVALID_HASH;

        setIsLoading(true);
        showLoadingModal();

        validation = await validateMetadata({
          url: data.storingURL,
          hash,
          verifyUrl: true,
        });

        if (validation.status) {
          throw validation.status;
        }
        const registerAsDRepCert = await createRegistrationCert(data);
        const result = await buildSignSubmitConwayCertTx({
          certBuilder: registerAsDRepCert,
          type: "registerAsDrep",
        });

        if (result && onSubmitted) {
          closeModal();
          onSubmitted(result);
        } else if (result) {
          showSuccessModal(result);
        }
        // eslint-disable-next-line @typescript-eslint/no-explicit-any
      } catch (error: any) {
        if (Object.values(MetadataValidationStatus).includes(error)) {
          openModal({
            type: "statusModal",
            state: {
              ...storageInformationErrorModals[
                error as MetadataValidationStatus
              ],
              metadataAnchor: { url: data.storingURL, hash: hash ?? "" },
              metadataReportId: validation?.reportId,
              metadataError: validation?.error,
              onSubmit: backToForm,
              onCancel: backToDashboard,
            },
          });
        } else {
          // The wallet did not sign or submit: say so, keep its reason, and
          // let the user try again from where they were. The other button
          // says that it leaves, since leaving drops what the form holds.
          const reason = walletErrorReason(error);
          openModal({
            type: "statusModal",
            state: {
              status: "warning",
              title: t("drepDashboard.registrationError.title"),
              message: [
                t("drepDashboard.registrationError.body"),
                reason && t("drepDashboard.registrationError.reason", { reason }),
              ].filter(Boolean).join(" "),
              buttonText: t("drepDashboard.registrationError.retry"),
              onSubmit: closeModal,
              cancelText: t("drepDashboard.registrationError.backToDashboard"),
              onCancel: backToDashboard,
              dataTestId: "registration-transaction-error-modal",
            },
          });
        }
      } finally {
        setIsLoading(false);
      }
    },
    [buildSignSubmitConwayCertTx, createRegistrationCert, hash, onSubmitted],
  );

  return {
    control,
    errors,
    generateMetadata,
    getValues,
    isError,
    isRegistrationAsDRepLoading: isLoading,
    isValid,
    onClickDownloadJson,
    register,
    registerAsDrep: handleSubmit(onSubmit),
    watch,
  };
};
