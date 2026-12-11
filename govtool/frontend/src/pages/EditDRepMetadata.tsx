import { useEffect, useState } from "react";
import { useLocation, useNavigate } from "react-router";
import { FormProvider, useForm } from "react-hook-form";
import { CircularProgress } from "@mui/material";

import { PATHS } from "@consts";
import { useModal } from "@context";
import {
  useTranslation,
  defaultEditDRepInfoValues,
  useGetVoterInfo,
} from "@hooks";
import { CenteredBoxPageWrapper } from "@molecules";
import {
  EditDRepStorageInformation,
  EditDRepStoreDataInfo,
  EditDRepForm,
} from "@organisms";
import { checkIsWalletConnected } from "@utils";

export const EditDRepMetadata = () => {
  const [step, setStep] = useState<number>(1);
  const [loadUserData, setLoadUserData] = useState(true);
  const navigate = useNavigate();
  const { t } = useTranslation();
  const { closeModal, openModal } = useModal();
  const { key, state } = useLocation();
  const { voter } = useGetVoterInfo({ enabled: !state });

  const methods = useForm({
    mode: "onChange",
    defaultValues: defaultEditDRepInfoValues,
  });
  // The form resets to the DRep's current profile once it loads, so dirty
  // means the user changed something.
  const { isDirty } = methods.formState;

  // Without a path, back to where the user came from: the first entry of a
  // session (the page opened directly) has the key "default".
  const leave = (to?: string) => {
    closeModal();
    if (to) navigate(to);
    else if (key !== "default") navigate(-1);
    else navigate(PATHS.dashboard);
  };

  const onLeave = (to?: string) => {
    if (!isDirty) {
      leave(to);
      return;
    }
    openModal({
      type: "statusModal",
      state: {
        status: "warning",
        title: t("editMetadata.cancel.title"),
        message: t("editMetadata.cancel.description"),
        buttonText: t("editMetadata.cancel.confirm"),
        cancelText: t("editMetadata.cancel.keepEditing"),
        dataTestId: "cancel-edit-drep-info-modal",
        onSubmit: () => leave(to),
      },
    });
  };

  useEffect(() => {
    if (!checkIsWalletConnected()) {
      navigate(PATHS.home);
      return;
    }
    if (voter && !voter?.isRegisteredAsDRep) navigate(PATHS.dashboard);
  }, [voter]);

  return (
    <CenteredBoxPageWrapper
      pageTitle={t("editMetadata.pageTitle")}
      onClickBackToDashboard={onLeave}
      hideBackLink
      showVotingPower
      stepper={{
        steps: [
          t("flow.steps.profile"),
          t("flow.steps.prepareFile"),
          t("flow.steps.publish"),
        ],
        current: step,
      }}
    >
      {!voter || !voter.isRegisteredAsDRep ? (
        <CircularProgress />
      ) : (
        <FormProvider {...methods}>
          {step === 1 && (
            <EditDRepForm
              onClickCancel={() => onLeave()}
              setStep={setStep}
              loadUserData={loadUserData}
              setLoadUserData={setLoadUserData}
            />
          )}
          {step === 2 && <EditDRepStoreDataInfo setStep={setStep} />}
          {step === 3 && <EditDRepStorageInformation setStep={setStep} />}
        </FormProvider>
      )}
    </CenteredBoxPageWrapper>
  );
};
