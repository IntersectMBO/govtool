import { useEffect, useState } from "react";
import { useNavigate, useLocation, useParams } from "react-router";
import { Box, CircularProgress, Link, Typography } from "@mui/material";
import { ChevronLeft } from "lucide-react";

import { GOV_ACTION_HISTORY_PATHS, PATHS } from "@consts";
import { useCardano } from "@context";
import {
  useGetProposalQuery,
  useGetVoterInfo,
  useTranslation,
} from "@hooks";
import {
  getFullGovActionId,
  getGovActionsTypePath,
  getShortenedGovActionId,
  isProposalNotFound,
  parseGovActionCIP129Id,
} from "@utils";
import { GovernanceActionDetailsCard } from "@organisms";
import { Breadcrumbs, LoadFailed } from "@molecules";
import { PageContainer } from "@/components/atoms/PageContainer";
import {
  MetadataIssue,
  MetadataStandard,
  MetadataValidationStatus,
  ProposalData,
  ProposalVote,
} from "@/models";
import { useValidateMutation } from "@/hooks/mutations";
import { ds } from "@/consts/designTokens";

type DashboardGovernanceActionDetailsState = {
  proposal?: ProposalData;
  vote?: ProposalVote;
  openedFromCategoryPage?: boolean;
};

// TODO: Refactor: GovernanceActionDetals and DashboardGovernanceActionDetails are almost identical
// and should be unified
// Each action gets its own page state: moving from one action's page to
// another (search, a notification, back and forward) keeps the route
// mounted, and state kept from the first action would show it beside the
// second one's vote.
export const DashboardGovernanceActionDetails = () => {
  const { proposalId = "" } = useParams();
  return <DashboardGovernanceActionDetailsPage key={proposalId} />;
};

const DashboardGovernanceActionDetailsPage = () => {
  const { voter } = useGetVoterInfo();
  const { pendingTransaction, isEnableLoading } = useCardano();
  const { state: untypedState } = useLocation();
  const state = untypedState as DashboardGovernanceActionDetailsState | null;
  const navigate = useNavigate();
  const { t } = useTranslation();
  // The CIP-129 gov_action1… id.
  const { proposalId = "" } = useParams();
  const parsedId = parseGovActionCIP129Id(proposalId);
  const [isValidating, setIsValidating] = useState(true);
  const [metadataStatus, setMetadataStatus] = useState<
    MetadataValidationStatus | undefined
  >();
  const [isMetadataValid, setIsMetadataValid] = useState<boolean | undefined>();
  const [metadataIssues, setMetadataIssues] = useState<MetadataIssue[]>();
  const fullProposalId =
    parsedId && getFullGovActionId(parsedId.txHash, parsedId.index);
  const shortenedGovActionId = parsedId
    ? getShortenedGovActionId(proposalId, "")
    : proposalId;

  const needsProposal = !state?.proposal || !state?.vote;
  // A row opened from a list carries its document, and so its authors, only
  // when the backend held it. Without one the action is read again for it,
  // while the page shows the row it was given.
  const needsDocument = !needsProposal && state?.proposal?.json == null;
  const { data, isLoading, error } = useGetProposalQuery(
    fullProposalId ?? "",
    !!fullProposalId && (needsProposal || needsDocument),
  );
  // TODO: Refactor this mess with proposals and metadata validation
  // once authors are existing in all CIP-108 metadata
  const [extendedProposal, setExtendedProposal] = useState<ProposalData>(
    (data ?? state)?.proposal as ProposalData,
  );

  useEffect(() => {
    if (!data?.proposal) return;
    const extendedProposalIndex = extendedProposal ? extendedProposal.index : -1;
    if (data.proposal.index !== extendedProposalIndex) {
      setExtendedProposal(data.proposal);
    } else if (needsDocument) {
      // Only the document and its authors: the text on the page is the one
      // already checked against the anchor.
      const { json, authors } = data.proposal;
      setExtendedProposal((prevProposal) => ({
        ...prevProposal,
        json,
        authors,
      }));
    }
  }, [data?.proposal, isMetadataValid]);
  // A row's own vote, which a read made only for its document must not
  // replace: a vote just cast may not have reached the backend yet.
  const vote = (needsProposal ? data ?? state : state)?.vote;

  const { validateMetadata } = useValidateMutation();
  // Bumped when a retry resolves the metadata, to validate it again.
  const [validationRevision, setValidationRevision] = useState(0);

  useEffect(() => {
    if (!extendedProposal?.url) return;

    const validate = async () => {
      setIsValidating(true);

      const { status, metadata, valid, issues } = await validateMetadata({
        standard: MetadataStandard.CIP108,
        url: extendedProposal?.url,
        hash: extendedProposal?.metadataHash ?? "",
      });

      if (metadata) {
        setExtendedProposal((prevProposal) => ({
          ...(prevProposal || {}),
          ...(metadata as Pick<
            ProposalData,
            "title" | "abstract" | "motivation" | "rationale"
          >),
        }));
      }

      setMetadataStatus(status);
      setMetadataIssues(issues);
      setIsValidating(false);
      setIsMetadataValid(valid);
    };
    validate();
  }, [
    extendedProposal?.url,
    extendedProposal?.metadataHash,
    validationRevision,
  ]);

  useEffect(() => {
    if (isProposalNotFound(error) && fullProposalId) {
      // In place of this page, which would send Back here forward again.
      navigate(
        GOV_ACTION_HISTORY_PATHS.governanceActionHistoryDetail.replace(
          ":id",
          proposalId,
        ),
        { replace: true },
      );
    }
  }, [error]);

  return (
    <PageContainer sx={{ display: "flex", flex: 1, flexDirection: "column", pt: { xxs: 2, md: 3 } }}>
      <Breadcrumbs
        elementOne={t("govActions.pageTitle")}
        elementOnePath={PATHS.governanceActions}
        elementTwo={extendedProposal?.title || t("govActions.card.untitled")}
        isDataMissing={metadataStatus ?? null}
      />
      <Link
        data-testid="back-to-list-link"
        sx={{
          alignItems: "center",
          alignSelf: "flex-start",
          color: ds.gray["600"],
          cursor: "pointer",
          display: "flex",
          fontSize: 13,
          gap: 0.5,
          mt: 1,
          textDecoration: "none",
          "&:hover": { color: ds.primary["600"] },
        }}
        onClick={() =>
          navigate(
            state?.openedFromCategoryPage && state.proposal?.type
              ? getGovActionsTypePath(state.proposal.type)
              : PATHS.governanceActions,
            {
              state: {
                isVotedListOnLoad: !!vote,
              },
            },
          )
        }
      >
        <ChevronLeft aria-hidden size={16} />
        {t("back")}
      </Link>
      <Box display="flex" flex={1} justifyContent="center">
        {(isLoading && needsProposal) || isEnableLoading ? (
          <Box
            sx={{
              alignItems: "center",
              display: "flex",
              flex: 1,
              justifyContent: "center",
            }}
          >
            <CircularProgress />
          </Box>
        ) : extendedProposal ? (
          <GovernanceActionDetailsCard
            proposal={extendedProposal}
            vote={vote}
            isVoter={
              voter?.isRegisteredAsDRep || voter?.isRegisteredAsSoleVoter
            }
            isDataMissing={metadataStatus}
            metadataIssues={metadataIssues}
            isInProgress={
              pendingTransaction.vote?.resourceId ===
              fullProposalId?.replace("#", "")
            }
            isDashboard
            isValidating={isValidating}
            isDocumentLoading={needsDocument && isLoading}
            onMetadataRecovered={() =>
              setValidationRevision((value) => value + 1)
            }
          />
        ) : error && !isProposalNotFound(error) ? (
          // A failed read, not an action that does not exist.
          <LoadFailed />
        ) : (
          <Box mt={4} display="flex" flexWrap="wrap">
            <Typography fontWeight={300}>
              {t("govActions.withIdNotExist.partOne")}
              &nbsp;
            </Typography>
            <Typography fontWeight="bold">
              {` ${shortenedGovActionId} `}
            </Typography>
            <Typography fontWeight={300}>
              &nbsp;
              {t("govActions.withIdNotExist.partTwo")}
            </Typography>
          </Box>
        )}
      </Box>
    </PageContainer>
  );
};
