import { useQuery } from "@tanstack/react-query";

import { QUERY_KEYS } from "@consts";
import { useCardano } from "@context";
import { getProposal } from "@services";
import { isProposalNotFound } from "@/utils/isProposalNotFound";
import { shouldRetryQuery } from "@/utils/queryRetry";

export const useGetProposalQuery = (proposalId: string, enabled?: boolean) => {
  const { dRepID } = useCardano();

  const { data, isLoading, refetch, isRefetching, error } = useQuery({
    queryKey: [QUERY_KEYS.useGetProposalKey, dRepID, proposalId],
    queryFn: () => getProposal(proposalId, dRepID),
    staleTime: Infinity,
    enabled,
    // An action that is not live stays so; retrying only keeps the page empty
    // (about 7 s) before it opens the action's outcome. Other failures follow
    // the app's rule.
    retry: (failureCount, failure) =>
      !isProposalNotFound(failure) && shouldRetryQuery(failureCount, failure),
  });

  return {
    data,
    isLoading,
    refetch,
    isFetching: isRefetching,
    error,
  };
};
