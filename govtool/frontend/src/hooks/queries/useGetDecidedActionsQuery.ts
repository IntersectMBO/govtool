import { useMemo } from "react";

import { useDRepDashboardActions } from "@/hooks/queries/useDRepDashboard";
import { decidedByLatest } from "@/utils/governanceActivity";

/**
 * Every ratified, enacted or expired governance action, most recently decided
 * first. It reads the whole action list the governance pages already share,
 * since the backend sorts only by submission: a page of the newest
 * submissions would leave out an older action decided last.
 */
export const useGetDecidedActionsQuery = () => {
  const { actions, isLoading, isError } = useDRepDashboardActions();
  const decidedActions = useMemo(
    () => (actions ? decidedByLatest(actions) : []),
    [actions],
  );

  return {
    decidedActions,
    areDecidedActionsLoading: isLoading,
    isDecidedActionsError: isError,
  };
};
