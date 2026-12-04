import React, { FC, useEffect, useState } from "react";
import { Trans, useTranslation } from "react-i18next";
import { Box, CircularProgress } from "@mui/material";

import { Typography } from "@atoms";
import { DREP_DIRECTORY_FILTERS } from "@consts";
import {
  useCardano,
  useDataActionsBar,
  useFeatureFlag,
  usePagination,
} from "@context";
import {
  useDelegateTodRep,
  useGetAdaHolderCurrentDelegationQuery,
  useGetAdaHolderVotingPowerQuery,
  useGetDRepDetailsQuery,
  useGetDRepListPaginatedQuery,
} from "@hooks";
import {
  DataActionsBar,
  EmptyStateDrepDirectory,
  LoadFailed,
  SearchNotReady,
} from "@molecules";
import { AutomatedVotingOptions, DRepCard } from "@organisms";
import {
  isSameDRep,
  uniqBy,
  parseBoolean,
  adaOrUnknown,
  correctDRepDirectoryFormat,
} from "@utils";
import { DRepData, DRepListSort, DRepStatus } from "@models";
import {
  AutomatedVotingOptionCurrentDelegation,
  AutomatedVotingOptionDelegationId,
} from "@/types/automatedVotingOptions";
import usePrevious from "@/hooks/usePrevious";
import { PaginationFooter } from "@/components/molecules/PaginationFooter";
import { useUpdateEffect } from "@/hooks/useUpdateEffect";

interface DRepDirectoryContentProps {
  isConnected?: boolean;
}

const Loader = () => (
  <Box
    sx={{
      display: "flex",
      flex: 1,
      height: "100%",
      alignItems: "center",
      justifyContent: "center",
    }}
  >
    <CircularProgress />
  </Box>
);

export const DRepDirectoryContent: FC<DRepDirectoryContentProps> = ({
  isConnected,
}) => {
  const { dRepID: myDRepId, pendingTransaction, stakeKey } = useCardano();
  const { dRepDirectorySort } = useFeatureFlag();
  const { t } = useTranslation();

  const {
    searchText,
    debouncedSearchText,
    setSearchText,
    lastPath,
    ...dataActionsBarProps
  } = useDataActionsBar();

  const SEED_STORAGE_KEY = "drep_directory_sorting_seed";

  const makeSeed = () =>
      (globalThis.crypto?.randomUUID?.() as string | undefined) ??
      Math.random().toString(36).slice(2);

  const getStoredSeed = () => {
    if (typeof window === "undefined") return "";
    return sessionStorage.getItem(SEED_STORAGE_KEY) || "";
  };

  const [sortingSeed, setSortingSeed] = useState<string>(() => getStoredSeed());

  useEffect(() => {
    if (lastPath && !lastPath.includes("/dreps")) {
      const newSeed = makeSeed();
      setSortingSeed(newSeed);
      sessionStorage.setItem(SEED_STORAGE_KEY, newSeed);
    }
  }, [sortingSeed]);

  const { page, pageSize, setPage, setPageSize } = usePagination();

  const { chosenFilters, chosenSorting, setChosenFilters, setChosenSorting } =
    dataActionsBarProps;

  const [inProgressDelegationDRepData, setInProgressDelegationDRepData] =
    useState<DRepData | undefined>(undefined);

  useEffect(() => {
    if (!lastPath.includes("/dreps")) {
      setChosenFilters([DRepStatus.Active]);
      setSearchText("");
    }
  }, []);

  // GovTool forces `Activity` on mount and keeps it across navigation, so it is
  // the selection most likely to be gated away: Koios directory rows omit
  // activity. Pick an allowed fallback, or clear the selection if no ordering
  // is available, rather than sending a key the backend cannot honour.
  useEffect(() => {
    if (!dRepDirectorySort.isAvailable) {
      if (chosenSorting) setChosenSorting("");
      return;
    }
    if (
      !chosenSorting ||
      dRepDirectorySort.isSelectionStale(chosenSorting)
    ) {
      setChosenSorting(
        dRepDirectorySort.fallbackSelection(DRepListSort.Activity) ?? "",
      );
    }
  }, [chosenSorting, setChosenSorting, dRepDirectorySort]);

  useUpdateEffect(() => {
    setPage(1);
  }, [debouncedSearchText, chosenSorting, JSON.stringify(chosenFilters)]);

  const { delegate, isDelegating } = useDelegateTodRep();

  const { votingPower, isVotingPowerUnavailable } =
    useGetAdaHolderVotingPowerQuery(stakeKey);
  const { currentDelegation, isCurrentDelegationUnavailable } =
    useGetAdaHolderCurrentDelegationQuery(stakeKey);
  const inProgressDelegation = pendingTransaction.delegate?.resourceId;
  const prevInProgressDelegation = usePrevious(inProgressDelegation);

  const { dRep: myDrep } = useGetDRepDetailsQuery(currentDelegation?.dRepView, {
    enabled: !!inProgressDelegation || !!currentDelegation,
  });

  const {
    dRepData: dRepList,
    isFetching,
    isPreviousData: isPrev,
    total,
    baselineTotalForStatus,
    isSearchNotReady,
    isLoadFailed,
  } = useGetDRepListPaginatedQuery(
    {
      page: page - 1,
      pageSize,
      searchPhrase: debouncedSearchText,
      sorting: chosenSorting as DRepListSort,
      status: chosenFilters as DRepStatus[],
      sortingSeed,
      listed: true,
    },
    { enabled: !!chosenSorting },
  );

  const showSearchSummary =
    !isSearchNotReady &&
    searchText !== "" &&
    (!isFetching || !isPrev) &&
    total !== baselineTotalForStatus;

  useEffect(() => {
    if (!inProgressDelegation && prevInProgressDelegation) {
      setInProgressDelegationDRepData(undefined);
    }
  }, [prevInProgressDelegation, inProgressDelegation]);

  if (
    (stakeKey && votingPower === undefined && !isVotingPowerUnavailable) ||
    // A failed read shows its message below rather than an endless loader.
    (!dRepList && !isSearchNotReady && !isLoadFailed) ||
    // Without the wallet's delegation the directory still lists the DReps; it
    // only cannot mark the one this wallet delegates to.
    (isConnected &&
      currentDelegation === undefined &&
      !isCurrentDelegationUnavailable)
  ) {
    return <Loader />;
  }

  const ada = adaOrUnknown(votingPower, correctDRepDirectoryFormat);

  const filteredDoNotListDReps = uniqBy(
    (dRepList ?? []).filter((dRep) => {
      if (typeof dRep.doNotList === "string") {
        return !parseBoolean(dRep.doNotList);
      }
      return !dRep.doNotList;
    }),
    "view",
  );

  const isAnAutomatedVotingOptionChosen =
    currentDelegation?.dRepView &&
    (currentDelegation?.dRepView ===
      AutomatedVotingOptionCurrentDelegation.drep_always_abstain ||
      currentDelegation?.dRepView ===
        AutomatedVotingOptionCurrentDelegation.drep_always_no_confidence);

  const scaleWrapSx = isConnected
    ? ({
        width: "100%",
        transform: { xs: "scale(0.9)", sm: "scale(0.9)", md: "none" },
        transformOrigin: { xs: "top center", sm: "top center", md: "initial" },
        ml: { xs: 0.25, sm: 0.25, md: 0 },
      } as const)
    : ({
        width: "100%",
        transform: { xs: "scale(0.9)", sm: "scale(0.9)", md: "none" },
        transformOrigin: { xs: "top left", sm: "top left", md: "initial" },
        ml: { xs: 0.25, sm: 0.25, md: 0 },
      } as const);

  return (
    <Box
      display="flex"
      flex={1}
      flexDirection="column"
      gap={4}
      sx={{ width: "100%", maxWidth: "100vw" }}
    >
      {myDrep &&
        !inProgressDelegation &&
        currentDelegation &&
        currentDelegation?.dRepHash !== myDRepId && (
          <div>
            <Typography variant="title2" sx={{ mb: 2 }}>
              <Trans i18nKey="dRepDirectory.myDelegation" values={{ ada }} />
            </Typography>
            <Box>
              <Box sx={scaleWrapSx}>
                <DRepCard
                  dRep={myDrep}
                  isConnected={!!isConnected}
                  isInProgress={isSameDRep(myDrep, inProgressDelegation)}
                  isMe={isSameDRep(myDrep, myDRepId)}
                />
              </Box>
            </Box>
          </div>
        )}

      {inProgressDelegation &&
        inProgressDelegation !== myDRepId &&
        inProgressDelegationDRepData && (
          <Box>
            <Box sx={scaleWrapSx}>
              <DRepCard
                dRep={inProgressDelegationDRepData}
                isConnected={!!isConnected}
                isMe={isSameDRep(inProgressDelegationDRepData, myDRepId)}
                isInProgress
              />
            </Box>
          </Box>
        )}

      {isConnected && (
        <div>
          <Typography variant="title2" sx={{ mb: 2 }}>
            {t("dRepDirectory.delegationOptions")}
          </Typography>
          <AutomatedVotingOptions
            currentDelegation={
              !pendingTransaction.delegate && isAnAutomatedVotingOptionChosen
                ? currentDelegation?.dRepView
                : undefined
            }
            delegate={delegate}
            delegationInProgress={
              inProgressDelegation &&
              (inProgressDelegation ===
                AutomatedVotingOptionDelegationId.abstain ||
                inProgressDelegation ===
                  AutomatedVotingOptionDelegationId.no_confidence)
                ? inProgressDelegation
                : undefined
            }
            isConnected={!!isConnected}
            isDelegationLoading={isDelegating}
            votingPower={ada.toString()}
            pendingTransaction={pendingTransaction}
            txHash={
              !pendingTransaction.delegate && isAnAutomatedVotingOptionChosen
                ? currentDelegation?.txHash
                : undefined
            }
          />
        </div>
      )}

      <>
        <Typography fontSize={18} fontWeight={500} sx={{ mb: 3 }}>
          {t("dRepDirectory.listTitle")}
        </Typography>
        <DataActionsBar
          {...dataActionsBarProps}
          searchText={searchText}
          setSearchText={setSearchText}
          filterOptions={DREP_DIRECTORY_FILTERS}
          filtersTitle={t("dRepDirectory.filterTitle")}
          sortOptions={dRepDirectorySort.options}
          isSorting={dRepDirectorySort.isAvailable}
          placeholder={t("dRepDirectory.searchBarPlaceholder")}
        />

        {showSearchSummary && (
          <Typography fontSize={16} fontWeight={500}>
            <Trans
              i18nKey="dRepDirectory.searchSummary"
              defaults="Found {{found}} DRep{{multiple}} out of a total of <total>{{total}}</total>"
              values={{
                found: total ?? "",
                multiple: total && total > 1 ? "s" : "",
                total: baselineTotalForStatus ?? "",
              }}
              components={{
                total:
                  baselineTotalForStatus === undefined ? (
                    <CircularProgress
                      size={16}
                      sx={{ mx: 0.5, verticalAlign: "middle" }}
                    />
                  ) : (
                    <React.Fragment />
                  ),
              }}
            />
          </Typography>
        )}
        <Box
          component="ul"
          display="flex"
          flexDirection="column"
          gap={3}
          mt={showSearchSummary ? 0 : 4}
          p={0}
          sx={{
            flex: 1,
            width: "100%",
            maxWidth: "100%",
          }}
        >
          {isSearchNotReady ? (
            <SearchNotReady />
          ) : isLoadFailed ? (
            <LoadFailed />
          ) : (
            filteredDoNotListDReps?.length === 0 && <EmptyStateDrepDirectory />
          )}
          {filteredDoNotListDReps?.map((dRep) => (
            <Box key={dRep.view} component="li" sx={{ listStyle: "none" }}>
              <Box>
                <Box sx={scaleWrapSx}>
                  <DRepCard
                    dRep={dRep}
                    isConnected={!!isConnected}
                    isDelegationLoading={
                      isDelegating === dRep.view || isDelegating === dRep.drepId
                    }
                    isMe={isSameDRep(dRep, myDRepId)}
                    isMyDrep={isSameDRep(dRep, currentDelegation?.dRepView)}
                    onDelegate={() => {
                      setInProgressDelegationDRepData(dRep);
                      delegate(dRep.drepId);
                    }}
                  />
                </Box>
              </Box>
            </Box>
          ))}
        </Box>

        <Box
          sx={{
            width: "100%",
            transform: { xs: "scale(0.85)", sm: "scale(0.85)", md: "none" },
            transformOrigin: {
              xs: "top rigth",
              sm: "top rigth",
              md: "initial",
            },
          }}
        >
          <PaginationFooter
            page={page}
            total={total || 0}
            pageSize={pageSize}
            onPageChange={setPage}
            onPageSizeChange={(n) => {
              setPageSize(n);
              setPage(1);
            }}
          />
        </Box>
      </>
    </Box>
  );
};
