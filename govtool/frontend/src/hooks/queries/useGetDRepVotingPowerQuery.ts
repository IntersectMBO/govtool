import { useQuery } from "@tanstack/react-query";

import { QUERY_KEYS } from "@consts";
import { useCardano } from "@context";
import { getDRepVotingPower } from "@services";
import { VoterInfo } from "@/models";

export const useGetDRepVotingPowerQuery = (voter?: VoterInfo) => {
  const { dRepID } = useCardano();

  const { data, error, isLoading } = useQuery({
    queryKey: [
      QUERY_KEYS.useGetDRepVotingPowerKey,
      dRepID,
      voter?.isRegisteredAsDRep,
      voter?.isRegisteredAsSoleVoter,
    ],
    queryFn: () => getDRepVotingPower({ dRepID }),
    enabled:
      !!dRepID &&
      (!!voter?.isRegisteredAsDRep || !!voter?.isRegisteredAsSoleVoter),
  });

  return {
    dRepVotingPower: data,
    isDRepVotingPowerLoading: isLoading,
    // A read that failed, as opposed to one still loading: show the figure as
    // unknown rather than waiting for it.
    isDRepVotingPowerUnavailable: !!error && data === undefined,
  };
};
