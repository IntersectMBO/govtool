import { useQuery } from "@tanstack/react-query";

import { getNetworkMetrics } from "@services";
import { QUERY_KEYS } from "@consts";

export const useGetNetworkMetrics = () => {
  const {
    data: networkMetrics,
    refetch: fetchNetworkMetrics,
    // True once a fetch has answered or failed.
    isFetched: isNetworkMetricsFetched,
  } = useQuery({
    queryKey: [QUERY_KEYS.useGetNetworkMetricsKey],
    queryFn: () => getNetworkMetrics(),
    enabled: false,
  });

  return { networkMetrics, fetchNetworkMetrics, isNetworkMetricsFetched };
};
