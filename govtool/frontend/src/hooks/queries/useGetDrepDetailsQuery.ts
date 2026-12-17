import { useGetDRepListInfiniteQuery } from "./useGetDRepListInfiniteQuery";

export const useGetDRepDetailsQuery = (
  dRepId: string | null | undefined,
  options?: { enabled?: boolean },
) => {
  // Without an id the read would be the directory's own, with no search: its
  // first row is any DRep in the list's random order, not the one asked for.
  const { dRepData, isDRepListLoading, isLoadFailed } =
    useGetDRepListInfiniteQuery(
      { searchPhrase: dRepId ?? undefined },
      { enabled: !!dRepId && (options?.enabled ?? true) },
    );

  return {
    dRep: dRepId ? dRepData?.[0] : undefined,
    isLoading: !!dRepId && isDRepListLoading,
    isLoadFailed: !!dRepId && isLoadFailed,
  };
};
