import { Dispatch, SetStateAction, useEffect, useRef } from "react";
import { useLocation } from "react-router";
import { Box, CircularProgress } from "@mui/material";

import { useCardano } from "@context";
import {
  defaultEditDRepInfoValues,
  useEditDRepInfoForm,
  useGetDRepDetailsQuery,
  useTranslation,
} from "@hooks";
import { CenteredBoxBottomButtons, DRepDataForm, LoadFailed } from "@molecules";
import { DRepData } from "@/models";

export const EditDRepForm = ({
  onClickCancel,
  setStep,
  loadUserData,
  setLoadUserData,
}: {
  onClickCancel: () => void;
  setStep: Dispatch<SetStateAction<number>>;
  loadUserData: boolean;
  setLoadUserData: Dispatch<SetStateAction<boolean>>;
}) => {
  const { state } = useLocation();
  const { t } = useTranslation();
  const { dRepID } = useCardano();
  const { control, errors, isError, register, watch, reset } =
    useEditDRepInfoForm();
  const { dRep: yourselfDRep, isLoading: isDRepLoading, isLoadFailed } =
    useGetDRepDetailsQuery(dRepID, {
      enabled: !state,
    });
  // The stored metadata is applied to the form exactly once, before the form
  // is shown: a prefill landing after the user has started typing would
  // overwrite their input and clear its errors.
  const prefilled = useRef(false);
  const isWaitingForPrefill = loadUserData && !state && isDRepLoading;

  const onClickContinue = () => {
    setStep(2);
    setLoadUserData(false);
  };

  const isContinueButtonDisabled = !watch("givenName") || isError;

  useEffect(() => {
    // Not after a failed read: its defaults would stand in for the profile.
    if (loadUserData && !isWaitingForPrefill && !isLoadFailed && !prefilled.current) {
      prefilled.current = true;
      const data: DRepData = state ?? yourselfDRep;

      reset({
        ...data,
        objectives: data?.objectives ?? defaultEditDRepInfoValues.objectives,
        motivations: data?.motivations ?? defaultEditDRepInfoValues.motivations,
        qualifications:
          data?.qualifications ?? defaultEditDRepInfoValues.qualifications,
        paymentAddress:
          data?.paymentAddress ?? defaultEditDRepInfoValues.paymentAddress,
        image: data?.image ?? defaultEditDRepInfoValues.image,
        linkReferences:
          Array.isArray(data?.linkReferences) && data.linkReferences.length > 0
            ? data.linkReferences
            : defaultEditDRepInfoValues.linkReferences,
        identityReferences:
          Array.isArray(data?.identityReferences) && data.identityReferences.length > 0
            ? data.identityReferences
            : defaultEditDRepInfoValues.identityReferences,
      });
    }
  }, [yourselfDRep, loadUserData, isWaitingForPrefill, isLoadFailed]);

  // An empty form saved here would replace the stored profile with nothing.
  if (loadUserData && !state && isLoadFailed) return <LoadFailed />;

  if (isWaitingForPrefill) {
    return (
      <Box sx={{ display: "flex", justifyContent: "center" }}>
        <CircularProgress />
      </Box>
    );
  }

  return (
    <Box sx={{ display: "flex", flexDirection: "column", gap: 8 }}>
      <DRepDataForm
        control={control}
        errors={errors}
        register={register}
        watch={watch}
      />
      <CenteredBoxBottomButtons
        onActionButton={onClickContinue}
        disableActionButton={isContinueButtonDisabled}
        onBackButton={onClickCancel}
        backButtonText={t("cancel")}
      />
    </Box>
  );
};
