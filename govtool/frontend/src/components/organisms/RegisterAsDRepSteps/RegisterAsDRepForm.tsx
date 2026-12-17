import { Dispatch, SetStateAction } from "react";
import { Box } from "@mui/material";

import { useRegisterAsdRepForm, useTranslation } from "@hooks";
import { CenteredBoxBottomButtons, DRepDataForm } from "@molecules";

export const RegisterAsDRepForm = ({
  isReturningDRep = false,
  onClickCancel,
  setStep,
}: {
  /** A retired DRep skipped the first step, so going back leaves instead. */
  isReturningDRep?: boolean;
  onClickCancel: () => void;
  setStep: Dispatch<SetStateAction<number>>;
}) => {
  const { t } = useTranslation();
  const { control, errors, isError, register, watch } = useRegisterAsdRepForm();

  const onClickContinue = () => setStep(3);

  const onClickBack = () => setStep(1);

  const isContinueButtonDisabled = !watch("givenName") || isError;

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
        onBackButton={isReturningDRep ? onClickCancel : onClickBack}
        backButtonText={isReturningDRep ? t("cancel") : t("back")}
      />
    </Box>
  );
};
