import { useQuery } from "@tanstack/react-query";

import { getNetworkTotalStake } from "@services";
import { QUERY_KEYS } from "@consts";

export const useGetNetworkTotalStake = () => {
  const {
    data: networkTotalStake,
    refetch: fetchNetworkTotalStake,
    // True once a fetch has answered or failed, so a caller can tell a total
    // that is still loading from one that could not be read.
    isFetched: isNetworkTotalStakeFetched,
  } = useQuery({
    queryKey: [QUERY_KEYS.useGetNetworkTotalStakeKey],
    queryFn: () => getNetworkTotalStake(),
    enabled: false,
  });

  return {
    networkTotalStake,
    fetchNetworkTotalStake,
    isNetworkTotalStakeFetched,
  };
};
