import { useEffect, useState } from "react";
import { useNavigate, useLocation, useParams } from "react-router";
import { Box, CircularProgress, Link } from "@mui/material";
import { ChevronLeft } from "lucide-react";

import { Background, PageContainer, Typography } from "@atoms";
import { GOV_ACTION_HISTORY_PATHS, PATHS } from "@consts";
import {
  useGetProposalQuery,
  useTranslation,
} from "@hooks";
import { Footer, TopNav, GovernanceActionDetailsCard } from "@organisms";
import {
  getFullGovActionId,
  getGovActionsTypePath,
  getShortenedGovActionId,
  isProposalNotFound,
  parseGovActionCIP129Id,
} from "@utils";
import { Breadcrumbs, LoadFailed } from "@molecules";
import {
  MetadataIssue,
  MetadataStandard,
  MetadataValidationStatus,
  ProposalData,
} from "@/models";
import { useValidateMutation } from "@/hooks/mutations";
import { ds } from "@/consts/designTokens";

type GovernanceActionDetailsState = {
  proposal?: ProposalData;
  openedFromCategoryPage?: boolean;
};

// TODO: Refactor: GovernanceActionDetals and DashboardGovernanceActionDetails are almost identical
// and should be unified
// Each action gets its own page state: moving from one action's page to
// another (search, a notification, back and forward) keeps the route
// mounted, and state kept from the first action would show it beside the
// second one's vote.
export const GovernanceActionDetails = () => {
  const { proposalId = "" } = useParams();
  return <GovernanceActionDetailsPage key={proposalId} />;
};

const GovernanceActionDetailsPage = () => {
  const { state: untypedState } = useLocation();
  const state = untypedState as GovernanceActionDetailsState | null;
  const navigate = useNavigate();
  const { t } = useTranslation();
  // The CIP-129 gov_action1… id.
  const { proposalId = "" } = useParams();
  const parsedId = parseGovActionCIP129Id(proposalId);

  const fullProposalId =
    parsedId && getFullGovActionId(parsedId.txHash, parsedId.index);
  const shortenedGovActionId = parsedId
    ? getShortenedGovActionId(proposalId, "")
    : proposalId;

  // A row opened from a list carries its document, and so its authors, only
  // when the backend held it. Without one the action is read again for it,
  // while the page shows the row it was given.
  const needsDocument = !!state?.proposal && state.proposal.json == null;
  const { data, isLoading, error } = useGetProposalQuery(
    fullProposalId ?? "",
    !!fullProposalId && (!state?.proposal || needsDocument),
  );
  // TODO: Refactor this mess with proposals and metadata validation
  // once authors are existing in all CIP-108 metadata
  const [extendedProposal, setExtendedProposal] = useState<ProposalData>(
    (data ?? state)?.proposal as ProposalData,
  );

  useEffect(() => {
    if (!data?.proposal) return;
    if (needsDocument) {
      // Only the document and its authors: the text on the page is the one
      // already checked against the anchor.
      const { json, authors } = data.proposal;
      setExtendedProposal((prevProposal) => ({
        ...prevProposal,
        json,
        authors,
      }));
    } else {
      setExtendedProposal(data.proposal);
    }
  }, [data?.proposal]);

  const [metadataStatus, setMetadataStatus] = useState<
    MetadataValidationStatus | undefined
  >();
  const [metadataIssues, setMetadataIssues] = useState<MetadataIssue[]>();
  const { validateMetadata } = useValidateMutation();
  // Bumped when a retry resolves the metadata, to validate it again.
  const [validationRevision, setValidationRevision] = useState(0);

  useEffect(() => {
    if (!extendedProposal?.url) return;

    const validate = async () => {
      const { status, metadata, issues } = await validateMetadata({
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
    };
    validate();
  }, [extendedProposal?.url, validationRevision]);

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
    <Background>
      <Box
        display="flex"
        flexDirection="column"
        justifyContent="flex-start"
        minHeight="100vh"
      >
        <TopNav />
        <PageContainer component="main" sx={{ display: "flex", flex: 1, flexDirection: "column", pt: { xxs: 2, md: 3 } }}>
          <Box display="flex" flex={1} flexDirection="column" width="100%">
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
                )
              }
            >
              <ChevronLeft aria-hidden size={16} />
              {t("back")}
            </Link>
            {isLoading && !state?.proposal ? (
              <Box
                alignItems="center"
                display="flex"
                flex={1}
                justifyContent="center"
              >
                <CircularProgress />
              </Box>
            ) : extendedProposal ? (
              <Box data-testid="governance-action-details">
                <GovernanceActionDetailsCard
                  isDataMissing={metadataStatus}
                  isDocumentLoading={needsDocument && isLoading}
                  metadataIssues={metadataIssues}
                  onMetadataRecovered={() =>
                    setValidationRevision((value) => value + 1)
                  }
                  proposal={extendedProposal}
                />
              </Box>
            ) : error && !isProposalNotFound(error) ? (
              // A failed read, not an action that does not exist.
              <LoadFailed />
            ) : (
              <Box display="flex" flexWrap="wrap" mt={4}>
                <Typography fontWeight={300}>
                  {t("govActions.withIdNotExist.partOne")}
                  &nbsp;
                </Typography>
                <Typography fontWeight={500}>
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
        <Footer />
      </Box>
    </Background>
  );
};
