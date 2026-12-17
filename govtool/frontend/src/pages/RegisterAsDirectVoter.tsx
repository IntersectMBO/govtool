import { useCallback, useEffect, useState } from "react";
import { useNavigate } from "react-router";
import { Trans } from "react-i18next";
import { CircularProgress, Link } from "@mui/material";

import { Typography } from "@atoms";
import { PATHS } from "@consts";
import { useAppContext, useCardano } from "@context";
import {
  useGetVoterInfo,
  useScreenDimension,
  useTranslation,
  useWalletErrorModal,
} from "@hooks";
import { CenteredBoxBottomButtons, CenteredBoxPageWrapper } from "@molecules";
import {
  adaOrUnknown,
  checkIsWalletConnected,
  correctAdaFormat,
  openInNewTab,
} from "@utils";
import { WrongRouteInfo } from "@organisms";
import { CertificatesBuilder } from "@emurgo/cardano-serialization-lib-asmjs";
import { DirectVoterRegistrationDialog } from "@/components/organisms/DirectVoterRegistrationDialog";

export const RegisterAsDirectVoter = () => {
  const { epochParams } = useAppContext();
  const navigate = useNavigate();
  const [isLoading, setIsLoading] = useState(false);
  // Set once the wallet submitted the registration: the dialog follows it.
  const [submittedTx, setSubmittedTx] = useState<string>();
  const { t } = useTranslation();
  const { isMobile } = useScreenDimension();
  const { voter } = useGetVoterInfo();
  const openWalletErrorModal = useWalletErrorModal();
  const {
    buildStakeKeyRegCert,
    buildSignSubmitConwayCertTx,
    buildDRepRegCert,
    buildDRepUpdateCert,
    buildVoteDelegationCert,
    dRepID,
    isStakeKeyRegistered,
    pendingTransaction,
  } = useCardano();
  // This visit's registration, or one still pending from an earlier visit,
  // kept once seen so the dialog stays when it lands and stops pending.
  const pendingTx = pendingTransaction?.registerAsDirectVoter?.transactionHash;
  const followedTx = submittedTx ?? pendingTx;
  useEffect(() => {
    if (pendingTx) setSubmittedTx((current) => current ?? pendingTx);
  }, [pendingTx]);

  const onRegister = useCallback(async () => {
    setIsLoading(true);

    try {
      const certBuilder = CertificatesBuilder.new();

      const registerCert = voter?.isRegisteredAsDRep
        ? await buildDRepUpdateCert()
        : await buildDRepRegCert();
      certBuilder.add(registerCert);

      if (!isStakeKeyRegistered()) {
        const stakeKeyRegCert = await buildStakeKeyRegCert();
        certBuilder.add(stakeKeyRegCert);
      }

      const voteDelegationCert = await buildVoteDelegationCert(dRepID);
      certBuilder.add(voteDelegationCert);

      const result = await buildSignSubmitConwayCertTx({
        certBuilder,
        type: "registerAsDirectVoter",
      });
      if (result) setSubmittedTx(result);
      // eslint-disable-next-line @typescript-eslint/no-explicit-any
    } catch (error: any) {
      openWalletErrorModal({
        error: error?.message ? error.message : JSON.stringify(error),
        buttonText: t("modals.common.goToDashboard"),
        onSumbit: () => navigate(PATHS.dashboard),
        dataTestId: "registration-transaction-error-modal",
      });
    } finally {
      setIsLoading(false);
    }
  }, [
    buildSignSubmitConwayCertTx,
    buildDRepRegCert,
    buildStakeKeyRegCert,
    dRepID,
    isStakeKeyRegistered,
    voter?.isRegisteredAsDRep,
  ]);

  useEffect(() => {
    if (!checkIsWalletConnected()) {
      navigate(PATHS.home);
    }
  }, []);

  const pageTitle = t("directVoter.becomeDirectVoter");
  // To the top nav link the user chose, or the dashboard; the frame then
  // shows the nav every wallet flow shows.
  const leave = (to?: string) => navigate(to ?? PATHS.dashboard);

  if (!voter)
    return (
      <CenteredBoxPageWrapper onClickBackToDashboard={leave} pageTitle={pageTitle} hideBox>
        <CircularProgress />
      </CenteredBoxPageWrapper>
    );

  // Not while the dialog follows this registration: it lands mid-way.
  if (voter?.isRegisteredAsSoleVoter && !followedTx)
    return (
      <CenteredBoxPageWrapper onClickBackToDashboard={leave} pageTitle={pageTitle}>
        <WrongRouteInfo
          title={t(`directVoter.alreadyRegistered.title`)}
          description={t(`directVoter.alreadyRegistered.description`)}
        />
      </CenteredBoxPageWrapper>
    );

  return (
    <CenteredBoxPageWrapper onClickBackToDashboard={leave} pageTitle={pageTitle}>
      <Typography component="h1" sx={{ mt: 1 }} variant="headline4">
        {t("directVoter.registerHeading")}
      </Typography>
      <Typography
        fontWeight={400}
        sx={{
          mb: 7,
          mt: isMobile ? 4 : 10,
          whiteSpace: "pre-line",
        }}
        variant="body1"
      >
        <Trans
          i18nKey="directVoter.registerDescription"
          components={[
            <Link
              onClick={() =>
                openInNewTab(
                  "https://docs.gov.tools/cardano-govtool/faqs/direct-voter-vs-drep",
                )
              }
              sx={{ cursor: "pointer" }}
              key="0"
            />,
          ]}
          values={{
            deposit: adaOrUnknown(epochParams?.drep_deposit, correctAdaFormat),
          }}
        />
      </Typography>
      <CenteredBoxBottomButtons
        onActionButton={onRegister}
        isLoadingActionButton={isLoading}
        backButtonText={t("cancel")}
      />
      {followedTx && (
        <DirectVoterRegistrationDialog
          onBackToDashboard={() => navigate(PATHS.dashboard)}
          // Back on this page would offer a second registration while the
          // first is pending; the dashboard card follows it instead.
          onClose={() => navigate(PATHS.dashboard)}
          // Nothing is pending once a registration was not confirmed, so the
          // page can offer Register again.
          onTryAgain={() => setSubmittedTx(undefined)}
          onViewGovernanceActions={() => navigate(PATHS.governanceActions)}
          txHash={followedTx}
        />
      )}
    </CenteredBoxPageWrapper>
  );
};
