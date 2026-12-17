import {
  type Infinite,
  type DRepStatus,
  type DRepListSort,
  DRepData,
} from "@models";
// Not API: a failed list read is the page's to show, not the error page's.
import { GovernanceActionsAPI } from "../GovernanceActionsAPI";
import { dRepSearchPhraseProcessor, mapDtoToDrep } from "@/utils";

export type GetDRepListArguments = {
  filters?: string[];
  page?: number;
  pageSize?: number;
  sorting?: DRepListSort;
  status?: DRepStatus[];
  searchPhrase?: string;
  sortingSeed?: string;
  /** The directory's view: the backend leaves out DReps that asked not to be listed. */
  listed?: boolean;
};

export const getDRepList = async ({
  sorting,
  filters = [],
  page = 0,
  pageSize = 10,
  searchPhrase: rawSearchPhrase = "",
  status = [],
  sortingSeed = "",
  listed = false,
}: GetDRepListArguments): Promise<Infinite<DRepData>> => {
  const searchPhrase = await dRepSearchPhraseProcessor(rawSearchPhrase);

  const response = await GovernanceActionsAPI.get<Infinite<DRepData>>("/drep/list", {
    params: {
      page,
      pageSize,
      ...(searchPhrase && { search: searchPhrase }),
      ...(filters.length && { type: filters }),
      ...(sorting && { sort: sorting }),
      ...(status.length && { status }),
      ...(sortingSeed && { seed: sortingSeed }),
      ...(listed && { listed: true }),
    },
  });

  const validatedResponse = {
    ...response.data,
    elements: await Promise.all(
      response.data.elements.map(async (drep) => mapDtoToDrep(drep)),
    ),
  };

  return validatedResponse;
};
