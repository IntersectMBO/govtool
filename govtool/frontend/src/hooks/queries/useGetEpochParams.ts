import { useCallback } from "react";
import { useQuery, useQueryClient } from "@tanstack/react-query";

import { getEpochParams } from "@services";
import { QUERY_KEYS } from "@consts";
import { EpochParams } from "@/models";
import { GovernanceActionsAPI } from "@/services/GovernanceActionsAPI";

const queryKey = [QUERY_KEYS.useGetEpochParamsKey];
const RECENT_MS = 60_000;

export const useGetEpochParams = () => {
  const queryClient = useQueryClient();
  const { data: epochParams, refetch: fetchEpochParams } = useQuery({
    queryKey,
    queryFn: () => getEpochParams(),
    enabled: false,
  });

  /**
   * Resolves the params from the query cache, joining an in-flight fetch or
   * starting one. Callers that need the params now (building a transaction)
   * use this instead of the rendered value, which is empty until the
   * bootstrap fetch lands.
   */
  const ensureEpochParams = useCallback(
    () => queryClient.ensureQueryData({ queryKey, queryFn: () => getEpochParams() }),
    [queryClient],
  );

  /**
   * The params read again unless they are a minute old at most, for what
   * depends on the current epoch: the app reads them once, and a tab can stay
   * open for days. A failed read answers with the ones at hand, and never
   * opens the error page over the form that asked.
   */
  const refreshEpochParams = useCallback(
    () =>
      queryClient
        .fetchQuery({
          queryKey,
          queryFn: () => getEpochParams(GovernanceActionsAPI),
          retry: false,
          staleTime: RECENT_MS,
        })
        .catch(() => queryClient.getQueryData<EpochParams>(queryKey)),
    [queryClient],
  );

  return {
    epochParams,
    fetchEpochParams,
    ensureEpochParams,
    refreshEpochParams,
  };
};
