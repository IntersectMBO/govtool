import { useEffect, useState } from "react";
import { useNavigate } from "react-router";
import { FormProvider, useForm } from "react-hook-form";
import { CircularProgress } from "@mui/material";

import { PATHS } from "@consts";
import { useCardano, useModal } from "@context";
import {
  useTranslation,
  defaultRegisterAsDRepValues,
  useGetVoterInfo,
  useGetDRepDetailsQuery,
} from "@hooks";
import { CenteredBoxPageWrapper } from "@molecules";
import {
  DRepStorageInformation,
  DRepStoreDataInfo,
  RegisterAsDRepForm,
  ReRegisterIntro,
  RolesAndResponsibilities,
  WrongRouteInfo,
} from "@organisms";
import { checkIsWalletConnected } from "@utils";
import { lastRole } from "@/utils/drepDashboard";
import { RegistrationConfirmation } from "@/components/organisms/RegisterAsDRepSteps/RegistrationConfirmation";

/** After Publish: the submitted registration until Cardano confirms it. */
const CONFIRM_STEP = 5;

export const RegisterAsdRep = () => {
  const { dRepID } = useCardano();
  const [step, setStep] = useState<number>(1);
  // Set once the wallet submitted the registration: step 5 follows it.
  const [submittedTx, setSubmittedTx] = useState<string>();
  const isConfirming = step === CONFIRM_STEP && !!submittedTx;
  const navigate = useNavigate();
  const { t } = useTranslation();
  const { closeModal, openModal } = useModal();
  const { voter } = useGetVoterInfo();
  const { dRep } = useGetDRepDetailsQuery(dRepID);

  const methods = useForm({
    mode: "onChange",
    defaultValues: defaultRegisterAsDRepValues,
  });

  // To the top nav link the user chose, or the dashboard.
  const leave = (to?: string) => {
    navigate(to ?? PATHS.dashboard);
    closeModal();
  };
  const backToDashboard = () => leave();

  // Leaving drops what the form holds, so it asks first and offers the way
  // back into the registration.
  const confirmLeave = (to?: string) =>
    openModal({
      type: "statusModal",
      state: {
        status: "warning",
        title: t("modals.registration.cancelTitle"),
        message: t("modals.registration.cancelDescription"),
        buttonText: t("modals.registration.leave"),
        onSubmit: () => leave(to),
        cancelText: t("modals.registration.continue"),
        dataTestId: "cancel-registration-modal",
      },
    });

  useEffect(() => {
    if (!checkIsWalletConnected()) {
      navigate(PATHS.home);
    }
  }, []);

  // A DRep that retired, not a direct voter that was once a DRep: becoming
  // a DRep from direct voting is an update, with no deposit to ask for.
  const isReturningNow =
    !!voter && !voter.isRegisteredAsDRep && lastRole(voter) === "drep";
  // Kept for the whole flow: once this registration lands the voter info no
  // longer reads as a returning DRep, and the stepper must not grow a step.
  const [wasReturning, setWasReturning] = useState(false);
  const isReturningDRep = isReturningNow || wasReturning;

  useEffect(() => {
    // A returning DRep starts at "Register as a DRep again", then the form;
    // not once this registration landed and the voter info caught up.
    if (isReturningNow) {
      setWasReturning(true);
      setStep((current) => (current === CONFIRM_STEP ? current : 0));
    }
  }, [isReturningNow]);

  const pageTitle = t("registration.becomeADRep");

  if (!voter)
    return (
      <CenteredBoxPageWrapper onClickBackToDashboard={leave} pageTitle={pageTitle} hideBox>
        <CircularProgress />
      </CenteredBoxPageWrapper>
    );

  if (voter.isRegisteredAsDRep && !isConfirming)
    return (
      <CenteredBoxPageWrapper onClickBackToDashboard={leave} pageTitle={pageTitle}>
        <WrongRouteInfo
          title={t(`registration.alreadyRegistered.title`)}
          description={t(`registration.alreadyRegistered.description`)}
          primaryButtonText={t("registration.alreadyRegistered.viewDetails")}
          onPrimaryButton={() => {
            if (dRep) {
              navigate(
                PATHS.dRepDirectoryDRep.replace(":dRepId", dRep.view),
                { state: { enteredFromWithinApp: true } },
              );
            }
          }}
        />
      </CenteredBoxPageWrapper>
    );

  return (
    <CenteredBoxPageWrapper
      frameless={isConfirming}
      pageTitle={pageTitle}
      // Nothing is lost once the registration is submitted.
      onClickBackToDashboard={isConfirming ? leave : confirmLeave}
      stepper={step === 0 ? undefined : {
        // A returning DRep starts at the form; the steps count from there.
        steps: (isReturningDRep
          ? []
          : [t("flow.steps.understand")]
        ).concat([
          t("flow.steps.profile"),
          t("flow.steps.prepareFile"),
          t("flow.steps.publish"),
          t("flow.steps.confirm"),
        ]),
        current: isReturningDRep ? step - 1 : step,
      }}
    >
      {step === 0 && (
        <ReRegisterIntro onCancel={() => confirmLeave()} onContinue={() => setStep(2)} />
      )}
      {step === 1 && !isReturningDRep && (
        <RolesAndResponsibilities setStep={setStep} />
      )}
      <FormProvider {...methods}>
        {step === 2 && (
          <RegisterAsDRepForm
            isReturningDRep={isReturningDRep}
            setStep={setStep}
          />
        )}
        {step === 3 && <DRepStoreDataInfo setStep={setStep} />}
        {step === 4 && (
          <DRepStorageInformation
            onSubmitted={(txHash) => {
              setSubmittedTx(txHash);
              setStep(CONFIRM_STEP);
            }}
            setStep={setStep}
          />
        )}
      </FormProvider>
      {isConfirming && (
        <RegistrationConfirmation
          name={methods.getValues("givenName")}
          onBackToDashboard={backToDashboard}
          onTryAgain={() => setStep(4)}
          onViewProfile={(dRepId) =>
            navigate(PATHS.dRepDirectoryDRep.replace(":dRepId", dRepId), {
              state: { enteredFromWithinApp: true },
            })}
          txHash={submittedTx}
        />
      )}
    </CenteredBoxPageWrapper>
  );
};
