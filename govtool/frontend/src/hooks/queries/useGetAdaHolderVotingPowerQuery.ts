import { useQuery } from "@tanstack/react-query";

import { getAdaHolderVotingPower } from "@services";
import { QUERY_KEYS } from "@consts";

const REFRESH_TIME = 20 * 1000;

export const useGetAdaHolderVotingPowerQuery = (stakeKey?: string) => {
  const { data, error, isLoading } = useQuery({
    queryKey: [QUERY_KEYS.getAdaHolderVotingPowerKey],
    queryFn: () => getAdaHolderVotingPower({ stakeKey }),
    enabled: !!stakeKey,
    refetchInterval: REFRESH_TIME,
  });

  return {
    votingPower: data,
    powerIsLoading: isLoading,
    // The backend answers 503 or 501 when it cannot read the figure; show it
    // as unknown rather than wait for it or call it 0.
    isVotingPowerUnavailable: !!error && data === undefined,
  };
};
