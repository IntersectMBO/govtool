import { ReactNode, useEffect, useRef, useState } from "react";
import { useTranslation } from "react-i18next";
import { useQueryClient } from "@tanstack/react-query";
import { Box, ButtonBase, CircularProgress } from "@mui/material";
import { BadgeCheck, CircleCheck, Copy, ExternalLink, Info, TriangleAlert } from "lucide-react";

import { TransactionProgress } from "@/components/molecules/TransactionProgress";
import { ds, FONT_FAMILY, PILL_TONES, RADIUS } from "@/consts/designTokens";
import { QUERY_KEYS } from "@/consts/queryKeys";
import { useAppContext } from "@/context/appContext";
import { useSnackbar } from "@/context/snackbar";
import { useCardano } from "@/context/wallet";
import { useGetVoterInfo } from "@/hooks/queries/useGetVoterInfoQuery";
import type { VoterInfo } from "@/models";
import { copyToClipboard } from "@/utils/clipboard";
import { encodeCIP129Identifier } from "@/utils/cip129identifier";
import { formatUtc } from "@/utils/governanceActivity";
import { openInNewTab } from "@/utils/openInNewTab";
import { registrationProgress, type RegistrationProgress } from "@/utils/registrationProgress";

export const focusRing = { "&.Mui-focusVisible, &:focus-visible": { outline: `2px solid ${ds.primary["600"]}`, outlineOffset: 2 } };

// Side by side they share the row; stacked on phones each keeps its height.
const pillButton = {
  borderRadius: `${RADIUS.pill}px`,
  flex: { xxs: "0 0 auto", sm: "1 1 0" },
  fontFamily: "inherit",
  fontSize: 15,
  fontWeight: 600,
  height: 48,
  px: 2,
  ...focusRing,
};

export const outlinedButton = {
  ...pillButton,
  backgroundColor: "#FFFFFF",
  border: `1px solid ${ds.gray["200"]}`,
  color: ds.gray["800"],
  "&:hover": { backgroundColor: ds.gray["50"] },
};

export const solidButton = (bg: string, hover: string) => ({
  ...pillButton,
  backgroundColor: bg,
  color: "#FFFFFF",
  "&:hover": { backgroundColor: hover },
});

export const StatusIcon = ({ tone, children }: { tone: "success" | "waiting" | "error"; children: ReactNode }) => {
  const bg = { success: ds.success["50"], waiting: ds.orange["50"], error: ds.error["50"] }[tone];
  return (
    <Box aria-hidden sx={{ alignItems: "center", backgroundColor: bg, borderRadius: "50%", display: "flex", height: 88, justifyContent: "center", width: 88 }}>
      {children}
    </Box>
  );
};

const Pill = ({ tone, children }: { tone: "success" | "warning"; children: ReactNode }) => (
  <Box component="span" sx={{ alignItems: "center", backgroundColor: PILL_TONES[tone].bg, borderRadius: `${RADIUS.pill}px`, color: PILL_TONES[tone].text, display: "inline-flex", fontSize: 13, fontWeight: 600, gap: 0.75, px: 1.25, py: 0.5 }}>
    <Box aria-hidden sx={{ backgroundColor: "currentColor", borderRadius: "50%", height: 6, width: 6 }} />
    {children}
  </Box>
);

const Heading = ({ children }: { children: ReactNode }) => (
  <Box component="h1" sx={{ color: ds.gray["900"], fontSize: { xxs: 28, md: 36 }, fontWeight: 600, letterSpacing: "-0.6px", lineHeight: { xxs: "34px", md: "44px" }, m: 0, textAlign: "center" }}>
    {children}
  </Box>
);

const Lead = ({ children }: { children: ReactNode }) => (
  <Box component="p" sx={{ color: ds.gray["600"], fontSize: 15, lineHeight: "22px", m: 0, maxWidth: 460, textAlign: "center" }}>
    {children}
  </Box>
);

const Row = ({ label, children }: { label: string; children: ReactNode }) => (
  <Box sx={{ alignItems: "baseline", display: "grid", gap: 2, gridTemplateColumns: { xxs: "1fr", sm: "180px 1fr" } }}>
    <Box component="span" sx={{ color: ds.gray["600"], fontSize: 14 }}>{label}</Box>
    <Box component="span" sx={{ color: ds.gray["900"], fontSize: 14, fontWeight: 600, wordBreak: "break-word" }}>{children}</Box>
  </Box>
);

type ViewProps = {
  progress: RegistrationProgress;
  /** CIP-129. */
  dRepId: string;
  name?: string;
  confirmedAt?: Date;
  /** The registration transaction on the explorer. */
  txLink: string;
  onBackToDashboard: () => void;
  onViewProfile: () => void;
  onTryAgain: () => void;
};

/**
 * The DRep registration's Confirm step: the submitted transaction while
 * Cardano confirms it, then "You're now a DRep", or what to do when it was
 * not confirmed. The dashboard button keeps confirm-modal-button and the
 * waiting panel governance-action-submitted-modal, which the E2E specs read.
 */
export const RegistrationConfirmationView = ({
  progress,
  dRepId,
  name,
  confirmedAt,
  txLink,
  onBackToDashboard,
  onViewProfile,
  onTryAgain,
}: ViewProps) => {
  const { t } = useTranslation();
  const { addErrorAlert, addSuccessAlert } = useSnackbar();
  const copyId = async () => {
    if (await copyToClipboard(dRepId)) addSuccessAlert(t("alerts.copiedToClipboard"));
    else addErrorAlert(t("alerts.copyFailed"));
  };
  const backButton = (label: string) => (
    <ButtonBase data-testid="confirm-modal-button" onClick={onBackToDashboard} sx={outlinedButton}>
      {label}
    </ButtonBase>
  );
  const column = { alignItems: "center", display: "flex", flexDirection: "column", gap: 2, mx: "auto", maxWidth: 690, width: "100%" } as const;

  if (progress === "confirmed") {
    return (
      <Box data-testid="registration-confirmed" sx={column}>
        <StatusIcon tone="success">
          <BadgeCheck color={ds.success["600"]} size={40} strokeWidth={2} />
        </StatusIcon>
        <Pill tone="success">{t("registration.confirm.confirmedPill")}</Pill>
        <Heading>{t("registration.confirm.confirmedTitle")}</Heading>
        <Lead>{t("registration.confirm.confirmedBody")}</Lead>
        <Box sx={{ backgroundColor: "#FFFFFF", border: `1px solid ${ds.gray["200"]}`, borderRadius: `${RADIUS.lg}px`, display: "flex", flexDirection: "column", gap: 2, mt: 1, p: { xxs: 2, md: 3 }, width: "100%" }}>
          <Box>
            <Box sx={{ color: ds.gray["700"], fontSize: 14, fontWeight: 600, mb: 1 }}>{t("registration.confirm.dRepIdLabel")}</Box>
            <Box sx={{ alignItems: "center", backgroundColor: ds.gray["50"], borderRadius: `${RADIUS.md}px`, display: "flex", gap: 1, pl: 2, pr: 0.75, py: 0.75 }}>
              <Box component="span" data-testid="registration-drep-id" sx={{ color: ds.gray["900"], flex: 1, fontFamily: FONT_FAMILY.mono, fontSize: 13, minWidth: 0, overflow: "hidden", textOverflow: "ellipsis", whiteSpace: "nowrap" }} title={dRepId}>
                {dRepId}
              </Box>
              <ButtonBase onClick={copyId} sx={{ backgroundColor: "#FFFFFF", border: `1px solid ${ds.gray["200"]}`, borderRadius: `${RADIUS.sm}px`, color: ds.gray["900"], flexShrink: 0, fontFamily: "inherit", fontSize: 14, fontWeight: 600, gap: 0.75, height: 36, px: 1.5, ...focusRing }}>
                <Copy aria-hidden size={15} />
                {t("registration.confirm.copy")}
              </ButtonBase>
            </Box>
          </Box>
          {name && <Row label={t("registration.confirm.nameLabel")}>{name}</Row>}
          {confirmedAt && (
            <Row label={t("registration.confirm.confirmedLabel")}>
              {formatUtc(confirmedAt.toISOString(), "dateTime")}
            </Row>
          )}
        </Box>
        <Box sx={{ backgroundColor: ds.success["50"], border: `1px solid ${ds.success["200"]}`, borderRadius: `${RADIUS.md}px`, display: "flex", gap: 1.5, p: 2, width: "100%" }}>
          <CircleCheck aria-hidden color={ds.success["700"]} size={20} style={{ flexShrink: 0 }} />
          <Box>
            <Box sx={{ color: ds.gray["900"], fontSize: 14, fontWeight: 600 }}>{t("registration.confirm.readyTitle")}</Box>
            <Box sx={{ color: ds.gray["600"], fontSize: 13, lineHeight: "20px", mt: 0.5 }}>{t("registration.confirm.readyBody")}</Box>
          </Box>
        </Box>
        <Box sx={{ display: "flex", flexDirection: { xxs: "column", sm: "row" }, gap: 2, mt: 1, width: "100%" }}>
          {backButton(t("registration.confirm.backToDashboard"))}
          <ButtonBase onClick={onViewProfile} sx={solidButton(ds.primary["600"], ds.primary["700"])}>
            {t("registration.confirm.viewProfile")}
          </ButtonBase>
        </Box>
      </Box>
    );
  }

  if (progress === "notConfirmed") {
    return (
      <Box data-testid="registration-not-confirmed" sx={column}>
        <StatusIcon tone="error">
          <TriangleAlert color={ds.error["600"]} size={36} strokeWidth={2} />
        </StatusIcon>
        <Heading>{t("registration.confirm.notConfirmedTitle")}</Heading>
        <Lead>{t("registration.confirm.notConfirmedBody")}</Lead>
        <ButtonBase onClick={() => openInNewTab(txLink)} sx={{ color: ds.primary["600"], fontFamily: "inherit", fontSize: 14, fontWeight: 600, gap: 0.5, ...focusRing }}>
          {t("registration.confirm.viewTransaction")}
          <ExternalLink aria-hidden size={14} />
        </ButtonBase>
        <Box sx={{ display: "flex", flexDirection: { xxs: "column", sm: "row" }, gap: 2, mt: 1, width: "100%" }}>
          <ButtonBase onClick={onTryAgain} sx={outlinedButton}>
            {t("registration.confirm.tryAgain")}
          </ButtonBase>
          <ButtonBase data-testid="confirm-modal-button" onClick={onBackToDashboard} sx={solidButton(ds.error["600"], ds.error["700"])}>
            {t("registration.confirm.cancel")}
          </ButtonBase>
        </Box>
      </Box>
    );
  }

  return (
    <Box data-testid="governance-action-submitted-modal" sx={column}>
      <StatusIcon tone="waiting">
        <CircularProgress size={40} sx={{ color: ds.orange["500"] }} thickness={4} />
      </StatusIcon>
      <Pill tone="warning">{t("registration.confirm.waitingPill")}</Pill>
      <Heading>{t("registration.confirm.submittedTitle")}</Heading>
      <Lead>
        {`${t("registration.confirm.submittedBody")} `}
        <Box component="a" href={txLink} rel="noopener noreferrer" sx={{ color: ds.primary["600"], fontWeight: 600 }} target="_blank">
          {t("registration.confirm.trackLink")}
        </Box>
        .
      </Lead>
      <Box role="status" sx={{ mt: 1, width: "100%" }}>
        <TransactionProgress isConfirmed={false} />
      </Box>
      {progress === "takingLonger" && (
        <Box data-testid="registration-taking-longer" sx={{ backgroundColor: ds.primary["25"], border: `1px solid ${ds.primary["100"]}`, borderRadius: `${RADIUS.md}px`, color: ds.gray["700"], display: "flex", fontSize: 13, gap: 1, lineHeight: "20px", p: 1.5, width: "100%" }}>
          <Info aria-hidden color={ds.primary["600"]} size={18} style={{ flexShrink: 0 }} />
          {t("registration.confirm.takingLonger")}
        </Box>
      )}
      <Box sx={{ display: "flex", flexDirection: { xxs: "column", sm: "row" }, gap: 2, mt: 1, width: "100%" }}>
        {backButton(t("registration.confirm.backToDashboard"))}
        <ButtonBase onClick={() => openInNewTab(txLink)} sx={solidButton(ds.primary["600"], ds.primary["700"])}>
          {t("registration.confirm.viewTransaction")}
        </ButtonBase>
      </Box>
    </Box>
  );
};

/**
 * The Confirm step wired to the wallet: it follows the registration the
 * pending-transaction context tracks, reading the voter info entry keyed by
 * this transaction (refetched until it shows the DRep), then the live one.
 */
export const RegistrationConfirmation = ({
  txHash,
  name,
  onBackToDashboard,
  onViewProfile,
  onTryAgain,
}: {
  txHash: string;
  name?: string;
  onBackToDashboard: () => void;
  onViewProfile: (dRepId: string) => void;
  onTryAgain: () => void;
}) => {
  const { dRepID, pendingTransaction } = useCardano();
  const { cExplorerBaseUrl } = useAppContext();
  const queryClient = useQueryClient();
  const { voter } = useGetVoterInfo();
  const [submittedAt] = useState(() => Date.now());
  const [now, setNow] = useState(() => Date.now());
  const confirmedAt = useRef<Date | undefined>(undefined);

  const isPending = pendingTransaction.registerAsDrep?.transactionHash === txHash;
  const settled = queryClient.getQueryData<VoterInfo>([
    QUERY_KEYS.useGetDRepInfoKey,
    txHash,
    dRepID,
  ]);
  const isRegistered = !!settled?.isRegisteredAsDRep || (!isPending && !!voter?.isRegisteredAsDRep);
  const progress = registrationProgress({ isPending, isRegistered, waitedMs: now - submittedAt });
  if (progress === "confirmed" && !confirmedAt.current) confirmedAt.current = new Date();

  useEffect(() => {
    if (progress !== "waiting") return undefined;
    const timer = setInterval(() => setNow(Date.now()), 5_000);
    return () => clearInterval(timer);
  }, [progress]);

  const dRepId = dRepID ? encodeCIP129Identifier({ txID: `22${dRepID}`, bech32Prefix: "drep" }) : "";

  return (
    <RegistrationConfirmationView
      confirmedAt={confirmedAt.current}
      dRepId={dRepId}
      name={name}
      onBackToDashboard={onBackToDashboard}
      onTryAgain={onTryAgain}
      onViewProfile={() => onViewProfile(dRepId)}
      progress={progress}
      txLink={`${cExplorerBaseUrl}/tx/${encodeURIComponent(txHash)}`}
    />
  );
};
