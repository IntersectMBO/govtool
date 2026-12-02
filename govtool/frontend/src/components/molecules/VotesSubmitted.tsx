import { useCallback, useEffect } from "react";
import { Box } from "@mui/material";

import { IMAGES, SECURITY_RELEVANT_PARAMS_MAP } from "@consts";
import { Typography, VotePill } from "@atoms";
import {
  useGetNetworkMetrics,
  useGetNetworkTotalStake,
  useTranslation,
} from "@hooks";
import {
  getGovActionVotingThreshold,
  correctAdaFormatWithSuffix,
} from "@utils";
import { SubmittedVotesData } from "@models";
import { useFeatureFlag, useAppContext } from "@/context";
import { GovernanceActionType } from "@/types/governanceAction";

type Props = {
  type: GovernanceActionType;
  votes: SubmittedVotesData;
};

export const VotesSubmitted = ({ votes }: Props) => {
  const { type, protocolParams } = votes;
  // A null figure is one the backend could not get from its data source: that
  // group shows as unavailable rather than as no votes.
  const isDRepUnavailable = [
    votes.dRepYesVotes,
    votes.dRepNoVotes,
    votes.dRepAbstainVotes,
  ].includes(null);
  const isSPOUnavailable = [
    votes.poolYesVotes,
    votes.poolNoVotes,
    votes.poolAbstainVotes,
  ].includes(null);
  const isCCUnavailable = [
    votes.ccYesVotes,
    votes.ccNoVotes,
    votes.ccAbstainVotes,
  ].includes(null);
  const dRepYesVotes = votes.dRepYesVotes ?? 0;
  const dRepNoVotes = votes.dRepNoVotes ?? 0;
  const dRepAbstainVotes = votes.dRepAbstainVotes ?? 0;
  const poolYesVotes = votes.poolYesVotes ?? 0;
  const poolNoVotes = votes.poolNoVotes ?? 0;
  const poolAbstainVotes = votes.poolAbstainVotes ?? 0;
  const ccYesVotes = votes.ccYesVotes ?? 0;
  const ccNoVotes = votes.ccNoVotes ?? 0;
  const ccAbstainVotes = votes.ccAbstainVotes ?? 0;

  const isSecurityGroup = useCallback(
    () =>
      Object.values(SECURITY_RELEVANT_PARAMS_MAP).some(
        (paramKey) =>
          protocolParams?.[paramKey as keyof typeof protocolParams] !== null,
      ),
    [protocolParams],
  );

  const {
    areDRepVoteTotalsDisplayed,
    areSPOVoteTotalsDisplayed,
    areCCVoteTotalsDisplayed,
    isFeatureAvailable,
  } = useFeatureFlag();

  // Whole-feature gate. Every number in the committee block — the member count,
  // each percentage denominator and the quorum threshold — comes from
  // /network/metrics, the backend's `dashboard.metrics` feature. A backend
  // without it would leave this block with no denominator at all. Fails OPEN
  // while capabilities are unknown.
  const areCommitteeMetricsAvailable = isFeatureAvailable("dashboard.metrics");
  const { t } = useTranslation();
  const {
    networkTotalStake,
    fetchNetworkTotalStake,
    isNetworkTotalStakeFetched,
  } = useGetNetworkTotalStake();
  const { networkMetrics, fetchNetworkMetrics, isNetworkMetricsFetched } =
    useGetNetworkMetrics();
  const { epochParams } = useAppContext();

  // Independent requests: neither waits for the other to answer.
  useEffect(() => {
    fetchNetworkTotalStake();
    fetchNetworkMetrics();
  }, []);

  // Unknown while /network/metrics loads or when it fails. Taking the size as
  // 0 showed a negative "not voted" count at 100% and a 0% threshold.
  const noOfCommitteeMembers = networkMetrics?.noOfCommitteeMembers;
  const ccThreshold = networkMetrics?.quorumDenominator
    ? (
        networkMetrics.quorumNumerator / networkMetrics.quorumDenominator
      ).toPrecision(2)
    : undefined;

  // Coming from be
  // Equal to: total active drep stake + auto no-confidence stake, less the
  // stake that abstained on this action. Unknown while /network/total-stake
  // loads, when it fails, or when the backend has no DRep total (null): the
  // shares are then left out, since dividing by the abstain stake alone gave
  // negative shares and a not-voted figure above 100%.
  const dRepStakeTotal = networkTotalStake?.totalStakeControlledByDReps;
  const totalStakeControlledByDReps =
    typeof dRepStakeTotal === "number" && dRepStakeTotal > dRepAbstainVotes
      ? dRepStakeTotal - dRepAbstainVotes
      : undefined;

  // Governance action abstain votes + auto abstain votes. Without the auto
  // abstain stake the figure would be too low, so it is shown as unknown.
  const alwaysAbstain = networkTotalStake?.alwaysAbstainVotingPower;
  const totalAbstainVotes =
    typeof alwaysAbstain === "number"
      ? dRepAbstainVotes + alwaysAbstain
      : undefined;

  // TODO: Move this logic to backend

  // DRep votes
  const dRepYesVotesPercentage = totalStakeControlledByDReps
    ? (dRepYesVotes / totalStakeControlledByDReps) * 100
    : undefined;

  const dRepNoVotesPercentage = totalStakeControlledByDReps
    ? (dRepNoVotes / totalStakeControlledByDReps) * 100
    : undefined;

  // The total and the yes and no figures all include the always-no-confidence
  // stake (D153), so what is left of the non-abstaining stake did not vote.
  const dRepNotVotedVotes = totalStakeControlledByDReps
    ? totalStakeControlledByDReps - dRepYesVotes - dRepNoVotes
    : undefined;
  const dRepNotVotedVotesPercentage =
    100 - (dRepYesVotesPercentage ?? 0) - (dRepNoVotesPercentage ?? 0);

  // SPO/Pool votes
  const poolYesVotesPercentage =
    typeof poolYesVotes === "number" &&
    typeof networkTotalStake?.totalStakeControlledBySPOs === "number" &&
    networkTotalStake.totalStakeControlledBySPOs > 0
      ? (poolYesVotes / networkTotalStake.totalStakeControlledBySPOs) * 100
      : undefined;

  const poolNoVotesPercentage =
    typeof poolNoVotes === "number" &&
    typeof networkTotalStake?.totalStakeControlledBySPOs === "number" &&
    networkTotalStake.totalStakeControlledBySPOs > 0
      ? (poolNoVotes / networkTotalStake.totalStakeControlledBySPOs) * 100
      : undefined;

  const poolNotVotedVotes =
    typeof networkTotalStake?.totalStakeControlledBySPOs === "number"
      ? networkTotalStake.totalStakeControlledBySPOs -
        (poolYesVotes + poolNoVotes + poolAbstainVotes)
      : undefined;

  const poolNotVotedVotesPercentage =
    100 -
    (typeof poolYesVotesPercentage === "number" ? poolYesVotesPercentage : 0) -
    (typeof poolNoVotesPercentage === "number" ? poolNoVotesPercentage : 0);

  // Constitutional Commission votes
  const ccYesVotesPercentage = noOfCommitteeMembers
    ? (ccYesVotes / noOfCommitteeMembers) * 100
    : undefined;

    const ccNoVotesPercentage = noOfCommitteeMembers
    ? (ccNoVotes / noOfCommitteeMembers) * 100
    : undefined;

    const ccNotVotedVotes = noOfCommitteeMembers
    ? noOfCommitteeMembers - ccYesVotes - ccNoVotes - ccAbstainVotes
    : undefined;

    const ccNotVotedVotesPercentage =
    100 - (ccYesVotesPercentage ?? 0) - (ccNoVotesPercentage ?? 0);

  // Why a role shows no percentages. Nothing is said while its totals load;
  // a total that could not be read and one that does not exceed the abstain
  // stake are different facts.
  const totalsMissing = t("govActions.voteSharesUnavailable");
  let dRepSharesNote: string | undefined;
  if (isNetworkTotalStakeFetched && dRepYesVotesPercentage === undefined) {
    dRepSharesNote =
      typeof dRepStakeTotal === "number"
        ? t("govActions.voteSharesNotAboveAbstain")
        : totalsMissing;
  }
  const poolSharesNote =
    isNetworkTotalStakeFetched &&
    typeof networkTotalStake?.totalStakeControlledBySPOs !== "number"
      ? totalsMissing
      : undefined;
  const ccSharesNote =
    isNetworkMetricsFetched && typeof noOfCommitteeMembers !== "number"
      ? totalsMissing
      : undefined;

  return (
    <Box
      sx={{
        display: "flex",
        flexDirection: "column",
        flex: 1,
      }}
    >
      <img
        alt="ga icon"
        src={IMAGES.govActionListImage}
        width="64px"
        height="64px"
        style={{ marginBottom: "24px" }}
      />
      <Typography
        sx={{
          fontSize: "22px",
          fontWeight: "600",
          lineHeight: "28px",
        }}
      >
        {t("govActions.voteSubmitted")}
      </Typography>
      <Typography
        sx={{
          fontSize: "22px",
          fontWeight: "500",
          lineHeight: "28px",
          mb: 3,
        }}
      >
        {t("govActions.forGovAction")}
      </Typography>
      <Box
        sx={{
          display: "flex",
          flexDirection: "column",
          gap: 4.5,
        }}
      >
        {areDRepVoteTotalsDisplayed(type, isSecurityGroup()) &&
          isDRepUnavailable && <UnavailableVotesGroup type="dReps" />}
        {areDRepVoteTotalsDisplayed(type, isSecurityGroup()) &&
          !isDRepUnavailable && (
            <VotesGroup
              type="dReps"
              yesVotes={dRepYesVotes}
              yesVotesPercentage={dRepYesVotesPercentage}
              noVotes={dRepNoVotes}
              noVotesPercentage={dRepNoVotesPercentage}
              abstainVotes={totalAbstainVotes}
              notVotedVotes={dRepNotVotedVotes}
              notVotedPercentage={dRepNotVotedVotesPercentage}
              sharesNote={dRepSharesNote}
              threshold={getGovActionVotingThreshold({
                govActionType: type,
                protocolParams,
                voterType: "dReps",
                epochParams,
              })}
            />
          )}
        {areSPOVoteTotalsDisplayed(type, isSecurityGroup()) &&
          isSPOUnavailable && <UnavailableVotesGroup type="sPos" />}
        {areSPOVoteTotalsDisplayed(type, isSecurityGroup()) &&
          !isSPOUnavailable && (
            <VotesGroup
              type="sPos"
              yesVotes={poolYesVotes}
              yesVotesPercentage={poolYesVotesPercentage}
              noVotes={poolNoVotes}
              noVotesPercentage={poolNoVotesPercentage}
              abstainVotes={poolAbstainVotes}
              notVotedVotes={poolNotVotedVotes}
              notVotedPercentage={poolNotVotedVotesPercentage}
              sharesNote={poolSharesNote}
              threshold={getGovActionVotingThreshold({
                govActionType: type,
                protocolParams,
                voterType: "sPos",
                epochParams,
              })}
            />
          )}
        {areCCVoteTotalsDisplayed(type) &&
          areCommitteeMetricsAvailable &&
          isCCUnavailable && <UnavailableVotesGroup type="ccCommittee" />}
        {areCCVoteTotalsDisplayed(type) &&
          areCommitteeMetricsAvailable &&
          !isCCUnavailable && (
            <VotesGroup
              type="ccCommittee"
              yesVotes={ccYesVotes}
              noVotes={ccNoVotes}
              abstainVotes={ccAbstainVotes}
              yesVotesPercentage={ccYesVotesPercentage}
              noVotesPercentage={ccNoVotesPercentage}
              notVotedVotes={ccNotVotedVotes}
              notVotedPercentage={ccNotVotedVotesPercentage}
              sharesNote={ccSharesNote}
              threshold={
                type !== GovernanceActionType.InfoAction &&
                ccThreshold !== undefined
                  ? Number(ccThreshold)
                  : null
              }
            />
          )}
      </Box>
    </Box>
  );
};

export type VoterType = "ccCommittee" | "dReps" | "sPos";

/** A group that votes on the action but whose totals are not known. */
const UnavailableVotesGroup = ({ type }: { type: VoterType }) => {
  const { t } = useTranslation();
  return (
    <Box
      sx={{ display: "flex", flexDirection: "column", gap: "12px" }}
      data-testid={`submitted-votes-${type}-unavailable`}
    >
      <Typography
        sx={{ fontSize: "18px", fontWeight: "600", lineHeight: "24px" }}
      >
        {t(`govActions.${type}`)}
      </Typography>
      <Typography sx={{ fontSize: 14 }}>
        {t("govActions.voteTotalsUnavailable")}
      </Typography>
    </Box>
  );
};

type VotesGroupProps = {
  type: VoterType;
  yesVotes: number;
  yesVotesPercentage?: number;
  noVotes: number;
  noVotesPercentage?: number;
  notVotedVotes?: number;
  notVotedPercentage?: number;
  /** Undefined when a figure it adds up is unknown. */
  abstainVotes?: number;
  threshold?: number | null;
  /** Why no share can be computed, shown under the votes. */
  sharesNote?: string;
};

const VotesGroup = ({
  type,
  yesVotes,
  yesVotesPercentage,
  noVotes,
  noVotesPercentage,
  notVotedVotes,
  notVotedPercentage,
  abstainVotes,
  threshold,
  sharesNote,
}: VotesGroupProps) => {
  const { t } = useTranslation();
  return (
    <Box
      sx={{
        display: "flex",
        flexDirection: "column",
        gap: "12px",
      }}
      data-testid={`submitted-votes-${type}`}
    >
      <Typography
        sx={{
          fontSize: "18px",
          fontWeight: "600",
          lineHeight: "24px",
        }}
      >
        {t(`govActions.${type}`)}
      </Typography>
      {threshold !== undefined && threshold !== null && (
        <Box display="flex" flexDirection="row" flex={1} alignItems="center">
          <Typography
            sx={{
              marginRight: 1,
              fontSize: 12,
              lineHeight: "16px",
              fontWeight: "400",
              color: "rgba(36, 34, 50, 1)",
            }}
          >
            {t("govActions.threshold")}
          </Typography>
          <Typography
            sx={{
              fontSize: 12,
              lineHeight: "16px",
              color: "neutralGray",
            }}
          >
            {threshold * 100}%
          </Typography>
        </Box>
      )}
      <Vote
        type={type}
        vote="yes"
        percentage={yesVotesPercentage}
        value={yesVotes}
      />
      <Vote type={type} vote="abstain" value={abstainVotes} />
      <Vote
        type={type}
        vote="no"
        percentage={noVotesPercentage}
        value={noVotes}
      />
      {typeof notVotedVotes === "number" && (
        <Vote
          type={type}
          vote="notVoted"
          percentage={notVotedPercentage}
          value={notVotedVotes}
        />
      )}
      {sharesNote && (
        <Typography
          data-testid={`submitted-votes-${type}-shares-unavailable`}
          sx={{ fontSize: 12, lineHeight: "16px", color: "neutralGray" }}
        >
          {sharesNote}
        </Typography>
      )}
    </Box>
  );
};

type VoteProps = {
  type: VoterType;
  vote: VoteType;
  /** Undefined when unknown, shown as a dash rather than 0. */
  value?: number;
  percentage?: number;
};
const Vote = ({ type, vote, value, percentage }: VoteProps) => (
  <Box
    sx={{
      alignItems: "center",
      display: "flex",
      flexWrap: "wrap",
      columnGap: 1.5,
    }}
  >
    <VotePill vote={vote} width={115} isCC={type === "ccCommittee"} />
    <Box
      display="flex"
      flexDirection="row"
      flex={1}
      justifyContent="space-between"
    >
      <Typography
        data-testid={`submitted-votes-${type}-${vote}`}
        sx={{
          fontSize: 16,
          wordBreak: "break-all",
          lineHeight: "24px",
          fontWeight: "500",
        }}
      >
        {value === undefined
          ? "—"
          : type !== "ccCommittee"
          ? `₳ ${correctAdaFormatWithSuffix(value)}`
          : value}
      </Typography>
      {vote !== "abstain" && typeof percentage === "number" && (
        <Typography
          data-testid={`submitted-votes-${type}-${vote}-percentage`}
          sx={{
            ml: 1,
            fontSize: 16,
            lineHeight: "24px",
            fontWeight: "500",
            color: "neutralGray",
          }}
        >
          {typeof percentage === "number" ? `${percentage.toFixed(2)}%` : ""}
        </Typography>
      )}
    </Box>
  </Box>
);
