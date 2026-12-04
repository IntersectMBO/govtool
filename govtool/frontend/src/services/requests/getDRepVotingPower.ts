import { API } from "../API";

export const getDRepVotingPower = async ({ dRepID }: { dRepID: string }) => {
  // null: the DRep has no figure in the newest snapshot yet (D179).
  const response = await API.get<number | null>(
    `/drep/get-voting-power/${dRepID}`,
  );
  return response.data;
};
