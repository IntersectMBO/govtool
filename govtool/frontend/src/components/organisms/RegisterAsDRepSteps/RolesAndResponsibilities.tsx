import { Dispatch, SetStateAction } from "react";
import { Trans } from "react-i18next";
import { Link } from "@mui/material";

import { Typography } from "@atoms";
import { useScreenDimension, useTranslation } from "@hooks";
import { CenteredBoxBottomButtons } from "@molecules";
import { useAppContext } from "@context";
import { adaOrUnknown, correctVoteAdaFormat, openInNewTab } from "@utils";
import { LINKS } from "@/consts/links";

export const RolesAndResponsibilities = ({
  setStep,
}: {
  setStep: Dispatch<SetStateAction<number>>;
}) => {
  const { t } = useTranslation();
  const { isMobile } = useScreenDimension();

  const { epochParams } = useAppContext();

  const onClickContinue = () => setStep(2);

  const openLearnMoreAboutDrep = () => openInNewTab(LINKS.DREPS);

  return (
    <>
      <Typography sx={{ textAlign: "center" }} variant="headline4">
        {t("registration.rolesAndResponsibilitiesTitle")}
      </Typography>
      <Typography
        fontWeight={400}
        sx={{
          pb: isMobile ? 4 : 6,
          pt: 4,
          textAlign: "center",
          whiteSpace: "pre-line",
        }}
        variant="body1"
      >
        <Trans
          components={[
            <Link
              key="1"
              onClick={openLearnMoreAboutDrep}
              sx={{ cursor: "pointer" }}
            />,
          ]}
          i18nKey="registration.rolesAndResponsibilitiesDescription"
          values={{
            deposit: adaOrUnknown(
              epochParams?.drep_deposit,
              correctVoteAdaFormat,
            ),
          }}
        />
      </Typography>
      <CenteredBoxBottomButtons
        onActionButton={onClickContinue}
        backButtonText={t("cancel")}
      />
    </>
  );
};
