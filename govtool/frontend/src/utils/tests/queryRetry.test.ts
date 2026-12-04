import { AxiosError, AxiosHeaders } from "axios";
import { describe, expect, it } from "vitest";

import { shouldRetryQuery } from "../queryRetry";
import { SEARCH_NOT_READY_RETRIES } from "../searchNotReady";

const answered = (status: number, data: unknown = {}) =>
  new AxiosError("failed", String(status), undefined, undefined, {
    status,
    statusText: "",
    headers: {},
    config: { headers: new AxiosHeaders() },
    data,
  });

describe("shouldRetryQuery", () => {
  it("never retries a 501: the provider cannot serve it, and a retry will not change that", () => {
    expect(shouldRetryQuery(0, answered(501))).toBe(false);
  });

  it("retries other failures three times", () => {
    const unavailable = answered(503, { errorType: "ProviderUnavailableError" });
    expect(shouldRetryQuery(2, unavailable)).toBe(true);
    expect(shouldRetryQuery(3, unavailable)).toBe(false);
    expect(shouldRetryQuery(0, new Error("network"))).toBe(true);
  });

  it("keeps asking a search the backend cannot run yet for about a minute", () => {
    const notReady = answered(503, { errorType: "ServiceUnavailableError" });
    expect(shouldRetryQuery(SEARCH_NOT_READY_RETRIES - 1, notReady)).toBe(true);
    expect(shouldRetryQuery(SEARCH_NOT_READY_RETRIES, notReady)).toBe(false);
  });
});
