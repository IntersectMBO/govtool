import { useEffect } from "react";
import { useNavigate } from "react-router";
import { isAxiosError } from "axios";

import { GOV_ACTION_HISTORY_PATHS } from "@consts";
import { isProposalNotFound } from "@/utils/isProposalNotFound";
import { useGetGovernanceActionRecordQuery } from "@/hooks/queries/useGetGovernanceActionRecordQuery";

/**
 * Opens an action's outcome in place of its page when the backend no longer
 * has it live. `proposalId` is its CIP-129 id and `error` the live read's.
 *
 * Only an action with a record has an outcome to open. One without, such as
 * an action the backend has not indexed yet, stays on its own page, so coming
 * Back to it or reloading asks for it again.
 */
export const useEndedActionOutcome = (proposalId: string, error: unknown) => {
  const navigate = useNavigate();
  // The outcome page reads the same query, so this costs no extra request.
  const { governanceAction, isGovernanceActionLoading, governanceActionError } =
    useGetGovernanceActionRecordQuery(
      isProposalNotFound(error) ? proposalId : "",
    );
  const hasOutcome = !!governanceAction;

  useEffect(() => {
    if (!hasOutcome) return;
    // In place of this page, which would send Back here forward again.
    navigate(
      GOV_ACTION_HISTORY_PATHS.governanceActionHistoryDetail.replace(
        ":id",
        proposalId,
      ),
      { replace: true },
    );
  }, [hasOutcome, proposalId]);

  return {
    /** The outcome is being looked up, or is about to open. */
    isOutcomeLoading: isGovernanceActionLoading || hasOutcome,
    /** The lookup failed, which does not mean there is no such action. */
    hasOutcomeFailed:
      !!governanceActionError &&
      !(
        isAxiosError(governanceActionError) &&
        governanceActionError.response?.status === 404
      ),
  };
};
