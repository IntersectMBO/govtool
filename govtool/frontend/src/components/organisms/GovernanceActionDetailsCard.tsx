import { useCallback, useState } from "react";
import { Box } from "@mui/material";

import { Button } from "@atoms";
import { SECURITY_RELEVANT_PARAMS_MAP } from "@consts";
import { useAppContext, useFeatureFlag } from "@context";
import { useTranslation } from "@hooks";
import { StatCard, VoteActionForm, VotesSubmitted } from "@molecules";
import { GovernanceActionDetailsCardData } from "@organisms";
import {
  MetadataIssue,
  MetadataValidationStatus,
  ProposalData,
  ProposalVote,
} from "@models";
import { ds, PILL_TONES, RADIUS, SHADOWS } from "@/consts/designTokens";
import { actionPhase, timeLeft } from "@/utils/governanceActionFormat";
import { useGetGovernanceActionRecordQuery } from "@/hooks/queries/useGetGovernanceActionRecordQuery";

type GovernanceActionDetailsCardProps = {
  isDashboard?: boolean;
  isDataMissing?: MetadataValidationStatus;
  metadataIssues?: MetadataIssue[];
  isInProgress?: boolean;
  isValidating?: boolean;
  /** The action's document is being read for its authors. */
  isDocumentLoading?: boolean;
  isVoter?: boolean;
  onMetadataRecovered?: () => void;
  vote?: ProposalVote | null;
  proposal: ProposalData;
};

const VOTE_PANEL_ID = "vote-panel";

const StatusPill = ({ tone, label }: { tone: keyof typeof PILL_TONES; label: string }) => (
  <Box
    component="span"
    data-testid="governance-action-status"
    sx={{
      alignItems: "center",
      backgroundColor: PILL_TONES[tone].bg,
      border: `1px solid ${PILL_TONES[tone].border}`,
      borderRadius: `${RADIUS.xs}px`,
      color: PILL_TONES[tone].text,
      display: "inline-flex",
      fontSize: 12,
      fontWeight: 500,
      gap: 0.5,
      lineHeight: "18px",
      px: 0.75,
    }}
  >
    <Box aria-hidden component="span" sx={{ backgroundColor: "currentColor", borderRadius: "50%", height: 6, width: 6 }} />
    {label}
  </Box>
);

/**
 * A governance action's page body: title block, the voting groups' totals and
 * the time left, the reasoning beside the action's information, and the vote
 * form for a connected voter.
 */
export const GovernanceActionDetailsCard = ({
  isDataMissing,
  metadataIssues,
  isInProgress,
  isVoter,
  isValidating,
  isDocumentLoading,
  onMetadataRecovered,
  vote,
  proposal,
}: GovernanceActionDetailsCardProps) => {
  const { t } = useTranslation();
  const [isVoteSubmitted, setIsVoteSubmitted] = useState<boolean>(false);
  const { areDRepVoteTotalsDisplayed } = useFeatureFlag();
  const { epochParams } = useAppContext();

  const isSecurityGroup = useCallback(
    () =>
      Object.values(SECURITY_RELEVANT_PARAMS_MAP).some(
        (paramKey) =>
          proposal.protocolParams?.[
            paramKey as keyof typeof proposal.protocolParams
          ] !== null,
      ),
    [proposal.protocolParams],
  );
  // How the action ended: its row's status where the row carries one, else
  // its record, read once for this page and never polled. A failed read
  // leaves the phase to the expiry epoch, as before.
  const { governanceAction: record, isGovernanceActionLoading: isRecordLoading } =
    useGetGovernanceActionRecordQuery(
      proposal.status ? "" : `${proposal.txHash}#${proposal.index}`,
    );
  // A decided action, or one that has reached its expiry epoch, takes no more
  // votes.
  const phase = actionPhase(
    { ...proposal, status: proposal.status ?? record?.status },
    typeof epochParams?.epoch_no === "number" ? epochParams.epoch_no : undefined,
  );
  const showVoteForm =
    !!isVoter &&
    phase === "live" &&
    !isRecordLoading &&
    areDRepVoteTotalsDisplayed(proposal.type, isSecurityGroup());
  // A decided or closed action takes no more votes, so nothing counts down.
  const isVotingOpen = phase === "live";
  const left = isVotingOpen ? timeLeft(proposal.expiryDate) : undefined;

  let statusPill = <StatusPill label={t("govActions.details.votingOpen")} tone="success" />;
  if (isInProgress) {
    statusPill = <StatusPill label={t("govActions.details.voteInProgress")} tone="warning" />;
  } else if (phase === "closed") {
    statusPill = <StatusPill label={t("govActions.card.closed")} tone="neutral" />;
  } else if (phase !== "live") {
    statusPill = (
      <StatusPill
        label={t(`govActions.card.phase.${phase}`)}
        tone={phase === "enacted" || phase === "ratified" ? "primary" : "neutral"}
      />
    );
  } else if (isVoteSubmitted) {
    statusPill = <StatusPill label={t("govActions.voteSubmitted")} tone="success" />;
  }

  const dataProps = {
    isDataMissing,
    isDocumentLoading,
    isValidating,
    isVotingOpen,
    metadataIssues,
    onMetadataRecovered,
    proposal,
  };

  return (
    <Box
      data-testid="governance-action-details-card"
      sx={{ display: "flex", flexDirection: "column", gap: 3, mt: 1.5, width: "100%" }}
    >
      <Box
        sx={{
          alignItems: { md: "flex-start" },
          display: "flex",
          flexDirection: { xxs: "column", md: "row" },
          gap: 2,
          justifyContent: "space-between",
        }}
      >
        <GovernanceActionDetailsCardData {...dataProps} section="header" statusPill={statusPill} />
        {showVoteForm && (
          <Button
            dataTestId="vote-on-action-button"
            onClick={() => {
              const panel = document.getElementById(VOTE_PANEL_ID);
              panel?.scrollIntoView({ behavior: "smooth", block: "start" });
              panel?.focus({ preventScroll: true });
            }}
            size="large"
            sx={{ alignSelf: { xxs: "flex-start", md: "center" }, flexShrink: 0 }}
          >
            {t("govActions.details.voteOnAction")}
          </Button>
        )}
      </Box>

      <Box
        sx={{
          alignItems: "stretch",
          display: "grid",
          gap: 2,
          gridTemplateColumns: { xxs: "1fr", lg: "minmax(0, 1fr) 240px" },
        }}
      >
        <VotesSubmitted type={proposal.type} votes={proposal} />
        <Box sx={{ display: "grid", gap: 2, gridTemplateColumns: { xxs: "1fr 1fr", lg: "1fr" } }}>
          <StatCard
            caption={
              isVotingOpen && proposal.expiryEpochNo !== undefined
                ? t("govActions.details.closesAtEpoch", { epoch: proposal.expiryEpochNo })
                : undefined
            }
            dataTestId="time-remaining-stat"
            label={t("govActions.details.timeRemaining")}
            value={left ?? (isVotingOpen ? "—" : t("govActions.card.closed"))}
            valueColor={left ? ds.error["600"] : ds.gray["900"]}
          />
          {typeof epochParams?.epoch_no === "number" && (
            <StatCard
              dataTestId="current-epoch-stat"
              label={t("govActions.details.currentEpoch")}
              value={epochParams.epoch_no}
            />
          )}
        </Box>
      </Box>

      <Box
        sx={{
          alignItems: "start",
          display: "grid",
          gap: 2.5,
          gridTemplateColumns: { xxs: "1fr", md: "minmax(0, 1fr) 360px" },
        }}
      >
        <GovernanceActionDetailsCardData {...dataProps} section="main" />
        <Box sx={{ display: "flex", flexDirection: "column", gap: 2.5, minWidth: 0 }}>
          {showVoteForm && (
            <Box
              aria-label={t("govActions.details.voteOnAction")}
              component="section"
              id={VOTE_PANEL_ID}
              tabIndex={-1}
              sx={{
                backgroundColor: "#FFFFFF",
                border: `1px solid ${isInProgress ? "#FFCBAD" : ds.gray["200"]}`,
                borderRadius: `${RADIUS.lg}px`,
                boxShadow: SHADOWS.card,
                p: { xxs: 2, md: 2.75 },
                scrollMarginTop: "96px",
                "&:focus-visible": { outline: `2px solid ${ds.primary["600"]}`, outlineOffset: 2 },
              }}
            >
              <VoteActionForm
                isInProgress={isInProgress}
                previousVote={vote}
                proposal={proposal}
                setIsVoteSubmitted={setIsVoteSubmitted}
              />
            </Box>
          )}
          <GovernanceActionDetailsCardData {...dataProps} section="side" />
        </Box>
      </Box>
    </Box>
  );
};
