import { ReactNode, useMemo, useState, useEffect } from "react";
import { Box, Tabs, Tab, styled, Skeleton, Link } from "@mui/material";
import CheckCircleOutlineIcon from "@mui/icons-material/CheckCircleOutline";
import CancelOutlinedIcon from "@mui/icons-material/CancelOutlined";
import InfoOutlinedIcon from "@mui/icons-material/InfoOutlined";

import { CopyButton, ExternalModalButton, Tooltip, Typography } from "@atoms";
import {
  GovernanceActionCardElement,
  GovernanceActionDetailsCardLinks,
  DataMissingInfoBox,
  DataMissingHeader,
  GovernanceActionsDatesBox,
  MetadataFailureDetails,
  MetadataWarningInfoBox,
  GovernanceActionDetailsDiffView,
  GovernanceActionNewCommitteeDetailsTabContent,
  GovernanceActionCardTreasuryWithdrawalElement,
  GovernanceActionNewConstitutionDetailsTabContent,
} from "@molecules";
import { useScreenDimension, useTranslation } from "@hooks";
import {
  getProposalTypeNoEmptySpaces,
  getProposalTypeLabel,
  filterUpdatableProtocolParams,
  filterOutNullParams,
  getFullGovActionId,
  getGovActionShareLink,
  mapArrayToObjectByKeys,
  getGovActionCIP129Id,
  validateSignature,
  formatDisplayDate,
} from "@utils";
import { MetadataIssue, MetadataValidationStatus, ProposalData } from "@models";
import { Trans } from "react-i18next";
import { errorRed, successGreen } from "@/consts";
import { GovernanceActionType } from "@/types/governanceAction";
import { useAppContext } from "@/context";
import { theme } from "@/theme";
import { ds, FONT_FAMILY, RADIUS, SHADOWS } from "@/consts/designTokens";
import { timeLeft } from "@/utils/governanceActionFormat";

type TabPanelProps = {
  children?: React.ReactNode;
  index: number;
  value: number;
};

const CustomTabPanel = ({ children, value, index }: TabPanelProps) =>
  value === index && <Box sx={{ overflow: "auto" }}>{children}</Box>;

type StyledTabProps = {
  label: string;
  isMobile: boolean;
};

// eslint-disable-next-line @typescript-eslint/no-unused-vars
const StyledTab = styled(({ isMobile, ...props }: StyledTabProps) => (
  <Tab disableRipple {...props} />
))(({ isMobile }) => ({
  textTransform: "none",
  fontWeight: 500,
  fontSize: 14,
  minHeight: 48,
  width: !isMobile ? "auto" : "50%",
  color: ds.gray["500"],
  "&.Mui-selected": {
    color: ds.primary["600"],
    fontWeight: 600,
  },
}));

type GovernanceActionDetailsCardDataProps = {
  isDataMissing?: MetadataValidationStatus;
  /** Errors are listed with the failure; warnings alone get their own box. */
  metadataIssues?: MetadataIssue[];
  isValidating?: boolean;
  /** The action's document is being read for its authors. */
  isDocumentLoading?: boolean;
  /** Voting is open, so the header counts down; a decided or closed action shows no countdown. */
  isVotingOpen?: boolean;
  /** Called when a retry makes the anchored metadata resolve. */
  onMetadataRecovered?: () => void;
  proposal: ProposalData;
  /** Which part of the page to render: title block, reasoning column or side card. */
  section?: "header" | "main" | "side";
  /** The status pill shown beside the type in the header. */
  statusPill?: ReactNode;
};

const detailsCardSx = {
  backgroundColor: "#FFFFFF",
  border: `1px solid ${ds.gray["200"]}`,
  borderRadius: `${RADIUS.lg}px`,
  boxShadow: SHADOWS.card,
  minWidth: 0,
  p: { xxs: 2, md: 2.75 },
};

export const GovernanceActionDetailsCardData = ({
  isDataMissing,
  metadataIssues,
  isValidating,
  isDocumentLoading,
  isVotingOpen = true,
  onMetadataRecovered,
  section = "main",
  statusPill,
  proposal: {
    abstract,
    authors,
    json: jsonContent,
    createdDate,
    createdEpochNo,
    details,
    expiryDate,
    expiryEpochNo,
    index,
    motivation,
    prevGovActionIndex,
    prevGovActionTxHash,
    rationale,
    references,
    title,
    txHash,
    url,
    type,
    protocolParams,
    metadataHash,
  },
}: GovernanceActionDetailsCardDataProps) => {
  const { epochParams } = useAppContext();
  const { t } = useTranslation();
  const { isMobile } = useScreenDimension();

  const mappedArraysToObjectsProtocolParams = useMemo(
    () =>
      mapArrayToObjectByKeys(protocolParams, [
        "PlutusV1",
        "PlutusV2",
        "PlutusV3",
      ]),
    [protocolParams],
  );

  const updatableProtocolParams = useMemo(
    () =>
      filterUpdatableProtocolParams(
        epochParams,
        mappedArraysToObjectsProtocolParams,
        ["id", "registered_tx_id", "key"],
      ),
    [epochParams, mappedArraysToObjectsProtocolParams],
  );

  const nonNullProtocolParams = useMemo(
    () =>
      filterOutNullParams(mappedArraysToObjectsProtocolParams, [
        "id",
        "registered_tx_id",
        "key",
      ]),
    [updatableProtocolParams, mappedArraysToObjectsProtocolParams],
  );

  const [selectedTab, setSelectedTab] = useState<number>(0);

  const handleChange = (_event: React.SyntheticEvent, newValue: number) => {
    setSelectedTab(newValue);
  };

  const label = getProposalTypeLabel(type);
  const govActionId = getFullGovActionId(txHash, index);
  const cip129GovernanceActionId = getGovActionCIP129Id(txHash, index);
  // Index 0 is an action's first proposal, not a missing one.
  const prevGovActionId =
    prevGovActionIndex !== null && prevGovActionIndex !== undefined && prevGovActionTxHash
      ? getFullGovActionId(prevGovActionTxHash, prevGovActionIndex)
      : null;

  const govActionLinkToShare = getGovActionShareLink(
    window.location.origin,
    cip129GovernanceActionId,
  );

  const isItMLabsWithdrawal =
    type === GovernanceActionType.TreasuryWithdrawals &&
    cip129GovernanceActionId ===
      "gov_action18nefry4qacd80xzs2srjahxm2e4vz3c8wvrr03rrtk8mdqfuknysq66459t";

  const tabs = useMemo(
    () =>
      [
        {
          label: "Reasoning",
          dataTestId: "reasoning-tab",
          content: (
            <ReasoningTabContent
              abstract={abstract}
              motivation={motivation}
              rationale={rationale}
            />
          ),
          visible:
            !isDataMissing && (!!abstract || !!motivation || !!rationale),
        },
        {
          label: "Parameters",
          dataTestId: "parameters-tab",
          content: (
            <GovernanceActionDetailsDiffView
              oldJson={updatableProtocolParams}
              newJson={nonNullProtocolParams}
            />
          ),
          visible:
            (type === GovernanceActionType.ParameterChange ||
              type === GovernanceActionType.NewConstitution) &&
            !!protocolParams &&
            !!epochParams,
        },
        {
          label: "Details",
          dataTestId: "hardfork-details-tab",
          content: (
            <HardforkDetailsTabContent
              details={details}
              prevGovActionId={prevGovActionId}
            />
          ),
          visible:
            type === GovernanceActionType.HardForkInitiation && !!details,
        },
        {
          label: "Parameters",
          dataTestId: "parameters-tab",
          content: (
            <GovernanceActionNewCommitteeDetailsTabContent details={details} />
          ),
          visible: type === GovernanceActionType.NewCommittee && !!details,
        },
        {
          label: "Details",
          dataTestId: "parameters-tab",
          content: (
            <GovernanceActionNewConstitutionDetailsTabContent
              details={details}
            />
          ),
          visible:
            type === GovernanceActionType.NewConstitution &&
            !!details &&
            !!details?.anchor,
        },
      ].filter((tab) => tab.visible),
    [
      abstract,
      motivation,
      rationale,
      epochParams,
      protocolParams,
      type,
      isDataMissing,
    ],
  );

  const left = isVotingOpen ? timeLeft(expiryDate) : undefined;

  if (section === "header") {
    return (
      <Box data-testid="governance-action-details-header" sx={{ display: "flex", flexDirection: "column", gap: 1, minWidth: 0 }}>
        <Box sx={{ alignItems: "center", display: "flex", flexWrap: "wrap", gap: 1 }}>
          {isValidating ? (
            <Skeleton height="22px" variant="rounded" width="120px" />
          ) : (
            <Box
              component="span"
              data-testid={`${getProposalTypeNoEmptySpaces(label)}-type`}
              sx={{ backgroundColor: "#FFFFFF", border: `1px solid ${ds.gray["200"]}`, borderRadius: `${RADIUS.xs}px`, color: ds.gray["900"], fontSize: 12, fontWeight: 500, lineHeight: "18px", px: 0.75 }}
            >
              {label}
            </Box>
          )}
          {statusPill}
        </Box>
        <DataMissingHeader
          isDataMissing={isDataMissing}
          isValidating={isValidating}
          shareLink={govActionLinkToShare}
          title={title || t("govActions.card.untitled")}
          titleStyle={{ ...(!isDataMissing && { color: ds.gray["900"] }), fontSize: { xxs: 26, md: 32 }, letterSpacing: "-0.6px", lineHeight: { xxs: "32px", md: "40px" } }}
        />
        <Box sx={{ alignItems: "center", color: ds.gray["600"], display: "flex", flexWrap: "wrap", fontSize: 13, gap: 0.75, lineHeight: "18px", mt: -1.5 }}>
          {left && (
            <>
              <Box component="span" sx={{ color: ds.error["600"], fontFamily: FONT_FAMILY.mono, fontSize: 12, fontWeight: 500, textTransform: "uppercase" }}>
                {t("govActions.details.votingEndsIn", { time: left })}
              </Box>
              <Box aria-hidden component="span">·</Box>
            </>
          )}
          <span>
            {t("govActions.details.submittedOn", {
              date: formatDisplayDate(createdDate, "d MMM yyyy"),
              epoch: createdEpochNo,
            })}
          </span>
        </Box>
      </Box>
    );
  }

  if (section === "side") {
    return (
      <Box
        component="section"
        data-testid="action-information"
        sx={{ ...detailsCardSx, display: "flex", flexDirection: "column" }}
      >
        <Typography component="h2" sx={{ color: ds.gray["900"], fontSize: 16, fontWeight: 600, lineHeight: "24px", mb: 2 }}>
          {t("govActions.details.actionInformation")}
        </Typography>
        <GovernanceActionCardElement
          label={t("govActions.cip129GovernanceActionId")}
          text={cip129GovernanceActionId}
          dataTestId={`${cip129GovernanceActionId}-id`}
          isCopyButton
          isSliderCard
          isValidating={isValidating}
        />
        <GovernanceActionCardElement
          label={t("govActions.governanceActionId")}
          text={govActionId}
          isCopyButton
          isSliderCard
          dataTestId={`${govActionId}-id`}
          isValidating={isValidating}
        />
        {/* NewConstitution metadata hash and url is visible in details tab */}
        {!isValidating && type !== GovernanceActionType.NewConstitution && (
          <>
            <GovernanceActionCardElement
              label={t("govActions.anchorURL")}
              text={url}
              dataTestId="anchor-url"
              isLinkButton
              isSliderCard
              isValidating={isValidating}
            />
            <GovernanceActionCardElement
              label={t("govActions.anchorHash")}
              text={metadataHash}
              dataTestId="anchor-hash"
              isCopyButton
              isSliderCard
              isValidating={isValidating}
            />
          </>
        )}
        <GovernanceActionCardElement
          label={t("govActions.authors.title")}
          textVariant="longText"
          dataTestId="authors"
          isSliderCard
          isValidating={isValidating || isDocumentLoading}
        >
          <Box sx={{ display: "flex", gap: 2, flexWrap: "wrap" }}>
            {/* With none to list, a document that did not load leaves the
                authors unknown, which is not the same as a document that
                lists none. */}
            {(authors ?? []).length <= 0
              ? t(
                  jsonContent == null
                    ? "govActions.authors.notLoaded"
                    : "govActions.authors.noDataAvailable",
                )
              : (authors ?? []).map((author) => (
                <Box
                  key={author.publicKey}
                  sx={{ display: "flex", gap: 0.5, alignItems: "center" }}
                >
                  <AuthorSignatureStatus
                    signature={author.signature}
                    publicKey={author.publicKey}
                    algorithm={author.witnessAlgorithm}
                    jsonContent={jsonContent}
                    forceValidStatus={isItMLabsWithdrawal}
                  />
                  <span>{author.name}</span>
                  <Tooltip
                    heading={`${t("govActions.authors.witnessAlgorithm")}: ${
                        author.witnessAlgorithm
                      }`}
                    paragraphOne={`${t("govActions.authors.publicKey")}: ${
                        author.publicKey
                      }`}
                    paragraphTwo={`${t("govActions.authors.signature")}: ${
                        author.signature
                      }`}
                    placement="bottom-end"
                    arrow
                  >
                    <InfoOutlinedIcon fontSize="small" />
                  </Tooltip>
                </Box>
                ))}
            {isItMLabsWithdrawal && authors && authors.length > 0 && <AuthorsVerificationInfoBox />}
          </Box>
        </GovernanceActionCardElement>
        <GovernanceActionsDatesBox
          createdDate={createdDate}
          expiryDate={expiryDate}
          expiryEpochNo={expiryEpochNo}
          createdEpochNo={createdEpochNo}
          isSliderCard
          isValidating={isValidating}
        />
      </Box>
    );
  }

  return (
    <Box sx={{ display: "flex", flexDirection: "column", gap: 2.5, minWidth: 0 }}>
      <Box component="section" data-testid="governance-action-reasoning" sx={{ ...detailsCardSx, overflow: "hidden", p: 0 }}>
        <Box sx={{ px: { xxs: 2, md: 2.75 }, pt: tabs.length > 1 ? 0 : { xxs: 2, md: 2.75 } }}>
          {/* The action's metadata fails the same whether or not this wallet has
              voted on it, so neither the box nor the diagnostics hide on a vote. */}
          <DataMissingInfoBox
            isDataMissing={isDataMissing}
            isValidating={isValidating}
            issues={metadataIssues}
            reportAction={
              !!url &&
              !!metadataHash && (
                // Anyone may retry a governance action's metadata (D125).
                <MetadataFailureDetails
                  anchor={{ url, hash: metadataHash }}
                  canRetry
                  onRecovered={onMetadataRecovered}
                />
              )
            }
          />
          {!isDataMissing && !isValidating && (
            <MetadataWarningInfoBox issues={metadataIssues} />
          )}
          {isDataMissing &&
            (isValidating ? (
              <Skeleton height="24px" width="128px" variant="text" />
            ) : (
              <ExternalModalButton
                url={url}
                label={t("govActions.seeExternalData")}
              />
            ))}
        </Box>
        {tabs.length > 1 && (
          <Tabs
            aria-label={t("govActions.details.sections")}
            onChange={handleChange}
            sx={{
              borderBottom: `1px solid ${ds.gray["200"]}`,
              minHeight: 48,
              px: { xxs: 1, md: 1.5 },
              "& .MuiTabs-indicator": { backgroundColor: ds.primary["600"], height: 2 },
            }}
            value={selectedTab}
          >
            {tabs.map((tab) => (
              <StyledTab
                key={tab.label}
                data-testid={tab.dataTestId}
                label={tab.label}
                isMobile={isMobile}
              />
            ))}
          </Tabs>
        )}
        <Box sx={{ p: { xxs: 2, md: 2.75 }, pt: tabs.length > 1 ? { xxs: 2, md: 2.75 } : 0 }}>
          {tabs.length === 1 && tabs[0].content}
          {tabs.length > 1 &&
            tabs.map((tab, tabIndex) => (
              <CustomTabPanel
                key={tab.label}
                value={selectedTab}
                index={tabIndex}
              >
                {tab.content}
              </CustomTabPanel>
            ))}
          {!isValidating &&
            details &&
            type === GovernanceActionType.TreasuryWithdrawals &&
            Array.isArray(details) &&
            details.map((withdrawal) => (
              <GovernanceActionCardTreasuryWithdrawalElement
                key={withdrawal.receivingAddress}
                receivingAddress={withdrawal.receivingAddress}
                amount={withdrawal.amount}
              />
            ))}
          {!tabs.length && !isDataMissing && !isValidating && (
            <Typography sx={{ color: ds.gray["500"], fontSize: 14 }}>
              {t("govActions.details.noReasoning")}
            </Typography>
          )}
        </Box>
      </Box>
      {!!references?.length && (
        <Box component="section" sx={detailsCardSx}>
          <GovernanceActionDetailsCardLinks links={references} />
        </Box>
      )}
    </Box>
  );
};

const ReasoningTabContent = ({
  abstract,
  motivation,
  rationale,
  isValidating,
}: Pick<ProposalData, "abstract" | "motivation" | "rationale"> & {
  isValidating?: boolean;
}) => {
  const { t } = useTranslation();

  return (
    <>
      <GovernanceActionCardElement
        label={t("govActions.abstract")}
        text={abstract}
        textVariant="longText"
        dataTestId="abstract"
        isMarkdown
        isValidating={isValidating}
      />
      <GovernanceActionCardElement
        label={t("govActions.motivation")}
        text={motivation}
        textVariant="longText"
        dataTestId="motivation"
        isMarkdown
        isValidating={isValidating}
      />
      <GovernanceActionCardElement
        label={t("govActions.rationale")}
        text={rationale}
        textVariant="longText"
        dataTestId="rationale"
        isMarkdown
        isValidating={isValidating}
      />
    </>
  );
};

const HardforkDetailsTabContent = ({
  details,
  prevGovActionId,
}: Pick<ProposalData, "details"> & {
  prevGovActionId: string | null;
}) => {
  const { epochParams } = useAppContext();
  const { t } = useTranslation();

  return (
    <Box sx={{ display: "flex", flexDirection: "column", gap: 3, pb: 3 }}>
      <Box sx={{ display: "flex", flexDirection: "column", gap: 1.5 }}>
        <Typography variant="body2">
          {t("govActions.hardforkDetails.currentVersion")}
        </Typography>
        <Typography variant="body2">
          {epochParams
            ? `${epochParams.protocol_major}.${epochParams.protocol_minor}`
            : "-"}
        </Typography>
      </Box>
      <Box sx={{ display: "flex", flexDirection: "column", gap: 1.5 }}>
        <Typography variant="body2">
          {t("govActions.hardforkDetails.proposedVersion")}
        </Typography>
        <Typography variant="body2">
          {details ? `${details.major}.${details.minor}` : "-"}
        </Typography>
      </Box>
      <Box sx={{ display: "flex", flexDirection: "column", gap: 1.5 }}>
        <Typography variant="body2">
          {t("govActions.hardforkDetails.previousGAId")}
        </Typography>
        {prevGovActionId ? (
          <Box sx={{ display: "flex", gap: 1 }}>
            <Typography
              variant="body1"
              sx={{
                fontWeight: 400,
                maxWidth: 283,
                whiteSpace: "nowrap",
                overflow: "hidden",
                textOverflow: "ellipsis",
                color: "primaryBlue",
              }}
            >
              {prevGovActionId}
            </Typography>
            <CopyButton text={prevGovActionId} variant="blueThin" />
          </Box>
        ) : (
          <Typography variant="body2">-</Typography>
        )}
      </Box>
    </Box>
  );
};

const AuthorSignatureStatus = ({
  algorithm,
  publicKey,
  signature,
  jsonContent,
  forceValidStatus = false,
}: {
  algorithm?: string;
  publicKey?: string;
  signature?: string;
  jsonContent?: Record<string, unknown>;
  forceValidStatus: boolean;
}) => {
  const { t } = useTranslation();

  const [isSignatureValid, setIsSignatureValid] = useState<boolean | null>(
    null,
  );

  useEffect(() => {
    let cancelled = false;
    async function checkSignature() {
      const args = {
        jsonContent,
        algorithm,
        publicKey,
        signature,
      };
      const result = await validateSignature(args);
      if (!cancelled) setIsSignatureValid(result);
    }
    if (forceValidStatus) {
      return setIsSignatureValid(true);
    }
    checkSignature();
    return () => {
      cancelled = true;
    };
  }, [algorithm, jsonContent, publicKey, signature]);

  if (isSignatureValid === null) {
    return <Skeleton variant="text" width={16} />;
  }
  return (
    <Tooltip
      heading={
        isSignatureValid
          ? t("govActions.authors.singatureVerified")
          : t("govActions.authors.signatureNotVerified")
      }
      placement="bottom-end"
      arrow
    >
      {isSignatureValid ? (
        <CheckCircleOutlineIcon
          sx={{ color: successGreen.c500 }}
          fontSize="small"
        />
      ) : (
        <CancelOutlinedIcon sx={{ color: errorRed.c500 }} fontSize="small" />
      )}
    </Tooltip>
  );
};

const AuthorsVerificationInfoBox = () => {
  const { t } = useTranslation();
  const {
    palette: { lightBlue, secondaryBlue },
  } = theme;

  return (
    <Box
      sx={{
        display: "flex",
        gap: 1,
        backgroundColor: lightBlue,
        p: 2,
        borderRadius: "5px",
      }}
    >
      <InfoOutlinedIcon fontSize="small" style={{ color: secondaryBlue }} />
      <Box sx={{ display: "flex", flexDirection: "column", gap: 2 }}>
        <Typography variant="body2">
          {t("govActions.safeModeInfoBox.title")}
        </Typography>
        <Typography variant="body2">
          {t("govActions.safeModeInfoBox.line1")}
        </Typography>
        <Typography variant="body2">
          <Trans
            i18nKey="govActions.safeModeInfoBox.line2"
            components={[<span style={{ fontWeight: 700 }} key="0" />]}
          />
        </Typography>
        <Link
          href="https://docs.gov.tools/cardano-govtool/faqs/how-was-the-author-of-withdraw-ara45-217-for-mlabs-core...-ga-verified"
          target="_blank"
          rel="noopener noreferrer"
          sx={{ fontSize: "14px" }}
        >
          {t("govActions.safeModeInfoBox.link")}
        </Link>
      </Box>
    </Box>
  );
};
