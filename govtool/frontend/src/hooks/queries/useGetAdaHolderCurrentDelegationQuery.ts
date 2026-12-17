import { useQuery } from "@tanstack/react-query";

import { getAdaHolderCurrentDelegation } from "@services";
import { QUERY_KEYS } from "@consts";
import { useCardano } from "@context";

export const useGetAdaHolderCurrentDelegationQuery = (stakeKey: string | undefined) => {
  const { pendingTransaction } = useCardano();

  const { data, error, isLoading } = useQuery({
    queryKey: [
      QUERY_KEYS.getAdaHolderCurrentDelegationKey,
      pendingTransaction.delegate?.transactionHash,
      // Last, so a pending transaction's key [key, hash] still prefixes it;
      // a switched stake key then reads its own delegation.
      stakeKey,
    ],
    queryFn: () => getAdaHolderCurrentDelegation({ stakeKey }),
    enabled: !!stakeKey,
  });

  return {
    currentDelegation: data,
    isCurrentDelegationLoading: isLoading,
    // A read that failed, as opposed to one still loading.
    isCurrentDelegationUnavailable: !!error && data === undefined,
  };
};
