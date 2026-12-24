import { EnactedProposalDetails } from "@/models";
import { GovernanceActionType } from "@/types/governanceAction";
import { GovernanceActionsAPI } from "../GovernanceActionsAPI";

// Read while a governance action is being built, so a failure goes to the
// caller, not to the error page.
export const getEnactedProposalDetails = async (
  type: GovernanceActionType,
) => {
  const response = await GovernanceActionsAPI.get<EnactedProposalDetails | null>(
    "/proposal/enacted-details",
    { params: { type } },
  );

  return response.data;
};
