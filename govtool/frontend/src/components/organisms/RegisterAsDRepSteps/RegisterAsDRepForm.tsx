import { Dispatch, SetStateAction } from "react";
import { Box } from "@mui/material";

import { useRegisterAsdRepForm, useTranslation } from "@hooks";
import { CenteredBoxBottomButtons, DRepDataForm } from "@molecules";

export const RegisterAsDRepForm = ({
  isReturningDRep = false,
  setStep,
}: {
  /** A retired DRep starts at "Register as a DRep again" (step 0), so Back goes there. */
  isReturningDRep?: boolean;
  setStep: Dispatch<SetStateAction<number>>;
}) => {
  const { t } = useTranslation();
  const { control, errors, isError, register, watch } = useRegisterAsdRepForm();

  const onClickContinue = () => setStep(3);

  const onClickBack = () => setStep(isReturningDRep ? 0 : 1);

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
        onBackButton={onClickBack}
        backButtonText={t("back")}
      />
    </Box>
  );
};
