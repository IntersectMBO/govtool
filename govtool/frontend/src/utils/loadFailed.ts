import { isSearchNotReady } from "./searchNotReady";

/**
 * A read failed (a 501, 503, timeout or network error) and nothing loaded
 * before it, so a list or page must say it could not load rather than show
 * its empty state as if nothing existed. A refresh that fails after a
 * successful load keeps what loaded, and search-not-ready has its own message.
 */
export const hasLoadFailed = (error: unknown, data: unknown): boolean =>
  !!error && data === undefined && !isSearchNotReady(error);
