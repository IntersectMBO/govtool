import { useEffect, useState } from "react";
import { useTranslation } from "react-i18next";
import { useQueryClient } from "@tanstack/react-query";
import { Box, ButtonBase, CircularProgress, Dialog } from "@mui/material";
import { Check, ExternalLink, Info, TriangleAlert, X } from "lucide-react";

import { TransactionProgress } from "@/components/molecules/TransactionProgress";
import {
  focusRing,
  outlinedButton,
  solidButton,
  StatusIcon,
} from "@/components/organisms/RegisterAsDRepSteps/RegistrationConfirmation";
import { ds, RADIUS } from "@/consts/designTokens";
import { QUERY_KEYS } from "@/consts/queryKeys";
import { useAppContext } from "@/context/appContext";
import { useCardano } from "@/context/wallet";
import { useGetVoterInfo } from "@/hooks/queries/useGetVoterInfoQuery";
import type { VoterInfo } from "@/models";
import { openInNewTab } from "@/utils/openInNewTab";
import { registrationProgress, type RegistrationProgress } from "@/utils/registrationProgress";

type ViewProps = {
  progress: RegistrationProgress;
  txLink: string;
  onBackToDashboard: () => void;
  onViewGovernanceActions: () => void;
  onTryAgain: () => void;
  /** Dismisses the dialog and stays on the page. */
  onClose: () => void;
};

const Title = ({ children }: { children: string }) => (
  <Box component="h2" id="direct-voter-registration-title" sx={{ color: ds.gray["900"], fontSize: 22, fontWeight: 600, lineHeight: "30px", m: 0 }}>
    {children}
  </Box>
);

const Body = ({ children }: { children: React.ReactNode }) => (
  <Box component="p" sx={{ color: ds.gray["600"], fontSize: 15, lineHeight: "22px", m: 0 }}>
    {children}
  </Box>
);

const Divider = () => (
  <Box aria-hidden sx={{ alignSelf: "stretch", borderTop: `1px dashed ${ds.gray["200"]}`, my: 0.5 }} />
);

/**
 * A direct voter registration after the wallet signed it: submitted while
 * Cardano confirms it, then "You're registered as a Direct Voter", or what
 * to do when it was not confirmed. confirm-modal-button always goes to the
 * dashboard, and the waiting state keeps registration-transaction-submitted-modal,
 * as the E2E specs expect.
 */
export const DirectVoterRegistrationDialogView = ({
  progress,
  txLink,
  onBackToDashboard,
  onViewGovernanceActions,
  onTryAgain,
  onClose,
}: ViewProps) => {
  const { t } = useTranslation();
  const isWaiting = progress === "waiting" || progress === "takingLonger";
  const testId = {
    waiting: "registration-transaction-submitted-modal",
    takingLonger: "registration-transaction-submitted-modal",
    confirmed: "direct-voter-registered-modal",
    notConfirmed: "registration-not-confirmed-modal",
  }[progress];

  return (
    <Dialog
      aria-labelledby="direct-voter-registration-title"
      onClose={onClose}
      open
      PaperProps={{ sx: { borderRadius: `${RADIUS.xl}px`, maxWidth: 520, width: "100%" } }}
    >
      <Box data-testid={testId} sx={{ alignItems: "center", display: "flex", flexDirection: "column", gap: 1.5, p: { xxs: 3, md: 4 }, position: "relative", textAlign: "center" }}>
        <ButtonBase
          aria-label={t("close")}
          onClick={onClose}
          sx={{ backgroundColor: ds.gray["100"], borderRadius: "50%", color: ds.gray["700"], height: 32, position: "absolute", right: 16, top: 16, width: 32, ...focusRing }}
        >
          <X aria-hidden size={16} />
        </ButtonBase>

        {progress === "confirmed" && (
          <>
            <StatusIcon tone="success">
              <Check color={ds.success["600"]} size={36} strokeWidth={2.5} />
            </StatusIcon>
            <Box sx={{ color: ds.success["700"], fontSize: 14, fontWeight: 600 }}>
              {t("directVoter.registered.pill")}
            </Box>
            <Title>{t("directVoter.registered.title")}</Title>
            <Body>{t("directVoter.registered.body")}</Body>
            <Divider />
            <Box sx={{ alignSelf: "stretch", display: "flex", flexDirection: { xxs: "column", sm: "row" }, gap: 1.5 }}>
              <ButtonBase onClick={onViewGovernanceActions} sx={{ ...outlinedButton, backgroundColor: ds.gray["50"] }}>
                {t("directVoter.registered.viewGovernanceActions")}
              </ButtonBase>
              <ButtonBase data-testid="confirm-modal-button" onClick={onBackToDashboard} sx={solidButton(ds.primary["600"], ds.primary["700"])}>
                {t("registration.confirm.backToDashboard")}
              </ButtonBase>
            </Box>
          </>
        )}

        {progress === "notConfirmed" && (
          <>
            <StatusIcon tone="error">
              <TriangleAlert color={ds.error["600"]} size={32} strokeWidth={2} />
            </StatusIcon>
            <Title>{t("registration.confirm.notConfirmedTitle")}</Title>
            <Body>{t("registration.confirm.notConfirmedBody")}</Body>
            <ButtonBase onClick={() => openInNewTab(txLink)} sx={{ color: ds.primary["600"], fontFamily: "inherit", fontSize: 14, fontWeight: 600, gap: 0.5, ...focusRing }}>
              {t("registration.confirm.viewTransaction")}
              <ExternalLink aria-hidden size={14} />
            </ButtonBase>
            <Divider />
            <Box sx={{ alignSelf: "stretch", display: "flex", flexDirection: { xxs: "column", sm: "row" }, gap: 1.5 }}>
              <ButtonBase onClick={onTryAgain} sx={outlinedButton}>
                {t("registration.confirm.tryAgain")}
              </ButtonBase>
              <ButtonBase data-testid="confirm-modal-button" onClick={onBackToDashboard} sx={solidButton(ds.error["600"], ds.error["700"])}>
                {t("registration.confirm.cancel")}
              </ButtonBase>
            </Box>
          </>
        )}

        {isWaiting && (
          <>
            <StatusIcon tone="waiting">
              <CircularProgress size={36} sx={{ color: ds.orange["500"] }} thickness={4} />
            </StatusIcon>
            <Title>{t("registration.confirm.submittedTitle")}</Title>
            <Body>
              {`${t("registration.confirm.submittedBody")} `}
              <Box component="a" href={txLink} rel="noopener noreferrer" sx={{ color: ds.primary["600"], fontWeight: 600 }} target="_blank">
                {t("registration.confirm.trackLink")}
              </Box>
              .
            </Body>
            <Box role="status" sx={{ alignSelf: "stretch", mt: 0.5 }}>
              <TransactionProgress isConfirmed={false} />
            </Box>
            {progress === "takingLonger" && (
              <Box sx={{ alignSelf: "stretch", backgroundColor: ds.primary["25"], border: `1px solid ${ds.primary["100"]}`, borderRadius: `${RADIUS.md}px`, color: ds.gray["700"], display: "flex", fontSize: 13, gap: 1, lineHeight: "20px", p: 1.5, textAlign: "left" }}>
                <Info aria-hidden color={ds.primary["600"]} size={18} style={{ flexShrink: 0 }} />
                {t("registration.confirm.takingLonger")}
              </Box>
            )}
            <Divider />
            <Box sx={{ alignSelf: "stretch", display: "flex", flexDirection: { xxs: "column", sm: "row" }, gap: 1.5 }}>
              <ButtonBase data-testid="confirm-modal-button" onClick={onBackToDashboard} sx={outlinedButton}>
                {t("registration.confirm.backToDashboard")}
              </ButtonBase>
              <ButtonBase onClick={() => openInNewTab(txLink)} sx={solidButton(ds.primary["600"], ds.primary["700"])}>
                {t("registration.confirm.viewTransaction")}
              </ButtonBase>
            </Box>
          </>
        )}
      </Box>
    </Dialog>
  );
};

/**
 * The dialog wired to the wallet: it follows the registration the
 * pending-transaction context tracks, through the voter info entry keyed by
 * this transaction, then the live one.
 */
export const DirectVoterRegistrationDialog = ({
  txHash,
  onBackToDashboard,
  onViewGovernanceActions,
  onClose,
  onTryAgain,
}: {
  txHash: string;
  onBackToDashboard: () => void;
  onViewGovernanceActions: () => void;
  onClose: () => void;
  /** After a registration that was not confirmed: stays to register again. */
  onTryAgain: () => void;
}) => {
  const { dRepID, pendingTransaction } = useCardano();
  const { cExplorerBaseUrl } = useAppContext();
  const queryClient = useQueryClient();
  const { voter } = useGetVoterInfo();
  const [submittedAt] = useState(() => Date.now());
  const [now, setNow] = useState(() => Date.now());

  const isPending = pendingTransaction.registerAsDirectVoter?.transactionHash === txHash;
  const settled = queryClient.getQueryData<VoterInfo>([
    QUERY_KEYS.useGetDRepInfoKey,
    txHash,
    dRepID,
  ]);
  const isRegistered =
    !!settled?.isRegisteredAsSoleVoter || (!isPending && !!voter?.isRegisteredAsSoleVoter);
  const progress = registrationProgress({ isPending, isRegistered, waitedMs: now - submittedAt });

  useEffect(() => {
    if (progress !== "waiting") return undefined;
    const timer = setInterval(() => setNow(Date.now()), 5_000);
    return () => clearInterval(timer);
  }, [progress]);

  return (
    <DirectVoterRegistrationDialogView
      onBackToDashboard={onBackToDashboard}
      onClose={onClose}
      onTryAgain={onTryAgain}
      onViewGovernanceActions={onViewGovernanceActions}
      progress={progress}
      txLink={`${cExplorerBaseUrl}/tx/${encodeURIComponent(txHash)}`}
    />
  );
};
