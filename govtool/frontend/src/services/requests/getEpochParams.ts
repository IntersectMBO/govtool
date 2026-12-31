import { EpochParams } from "@/models";

import { API } from "../API";

export const getEpochParams = async (api = API) => {
  const response = await api.get<EpochParams>("/epoch/params");

  return response.data;
};
