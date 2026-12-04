import { AxiosError } from "axios";

import { isSearchNotReady, SEARCH_NOT_READY_RETRIES } from "./searchNotReady";

/**
 * Whether react-query asks again after a failed read. A 501 says the backend's
 * data provider cannot serve the read at all, so asking again only keeps a
 * spinner up for the backoff (about 7 s) before the page says so. A search the
 * backend cannot run yet is asked for about a minute; anything else three
 * times, as react-query does by default.
 */
export const shouldRetryQuery = (
  failureCount: number,
  error: unknown,
): boolean => {
  if (isSearchNotReady(error)) return failureCount < SEARCH_NOT_READY_RETRIES;
  if (error instanceof AxiosError && error.response?.status === 501) {
    return false;
  }
  return failureCount < 3;
};
