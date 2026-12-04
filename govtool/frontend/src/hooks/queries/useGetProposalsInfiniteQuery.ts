import { useInfiniteQuery } from "@tanstack/react-query";

import { QUERY_KEYS } from "@consts";
import { useCardano } from "@context";
import { ProposalData } from "@models";
import { getProposals, GetProposalsArguments } from "@services";
import { hasLoadFailed, isSearchNotReady } from "@utils";

export const useGetProposalsInfiniteQuery = ({
  filters = [],
  pageSize = 10,
  searchPhrase,
  sorting = "",
}: GetProposalsArguments) => {
  const { dRepID, isEnabled, pendingTransaction } = useCardano();

  const fetchProposals = async ({ pageParam = 0 }) => {
    const data = await getProposals({
      dRepID,
      filters,
      page: pageParam,
      pageSize,
      searchPhrase,
      sorting,
    });

    return data;
  };

  const {
    data,
    error,
    isLoading,
    fetchNextPage,
    hasNextPage,
    isFetching,
    isFetchingNextPage,
  } = useInfiniteQuery({
    queryKey: [
      QUERY_KEYS.useGetProposalsInfiniteKey,
      dRepID,
      filters,
      isEnabled,
      pendingTransaction.vote?.transactionHash,
      searchPhrase,
      sorting,
    ],
    queryFn: fetchProposals,
    initialPageParam: 0,
    getNextPageParam: (lastPage) => {
      if (lastPage.elements.length === 0) {
        return undefined;
      }
      return lastPage.page + 1;
    },
    refetchInterval: 20000,
  });

  const proposals = data?.pages.flatMap(
    (page) => page.elements,
  ) as ProposalData[];

  return {
    proposalsfetchNextPage: fetchNextPage,
    proposalsHaveNextPage: hasNextPage,
    isProposalsFetching: isFetching,
    isProposalsFetchingNextPage: isFetchingNextPage,
    isProposalsLoading: isLoading,
    isSearchNotReady: isSearchNotReady(error),
    isLoadFailed: hasLoadFailed(error, data),
    proposals,
  };
};
