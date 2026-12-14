import { useQuery } from "@tanstack/react-query";

import { QUERY_KEYS } from "@consts";
import { useCardano } from "@context";
import { getDRepVotesById } from "@services";

/**
 * The votes a DRep cast, for its profile; `dRepId` is its CIP-105 view. Read
 * again once the wallet's own vote stops pending, so a vote just cast shows.
 */
export const useGetDRepVotesByIdQuery = (dRepId?: string) => {
  const { pendingTransaction } = useCardano();
  const { data, isLoading, isError } = useQuery({
    queryKey: [
      QUERY_KEYS.useGetDRepVotesByIdKey,
      pendingTransaction?.vote?.transactionHash,
      // Last, so a pending transaction's key [key, hash] still prefixes it.
      dRepId,
    ],
    queryFn: () => getDRepVotesById(dRepId ?? ""),
    enabled: !!dRepId,
  });

  return {
    dRepVotes: data,
    areDRepVotesLoading: isLoading,
    isDRepVotesError: isError,
  };
};
