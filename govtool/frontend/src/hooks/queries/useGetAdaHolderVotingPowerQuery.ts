import { useQuery } from "@tanstack/react-query";

import { getAdaHolderVotingPower } from "@services";
import { QUERY_KEYS } from "@consts";

const REFRESH_TIME = 20 * 1000;

type Options = {
  /** Milliseconds between reads, or false to read once (the bell does). */
  refetchInterval?: number | false;
};

export const useGetAdaHolderVotingPowerQuery = (
  stakeKey?: string,
  { refetchInterval = REFRESH_TIME }: Options = {},
) => {
  const { data, error, isLoading } = useQuery({
    // The stake key is in the key: /my/stake-key switches it without a reload.
    queryKey: [QUERY_KEYS.getAdaHolderVotingPowerKey, stakeKey],
    queryFn: () => getAdaHolderVotingPower({ stakeKey }),
    enabled: !!stakeKey,
    refetchInterval,
  });

  return {
    votingPower: data,
    powerIsLoading: isLoading,
    // The backend answers 503 or 501 when it cannot read the figure; show it
    // as unknown rather than wait for it or call it 0.
    isVotingPowerUnavailable: !!error && data === undefined,
  };
};
