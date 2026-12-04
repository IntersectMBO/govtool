import { AxiosError, AxiosHeaders } from "axios";
import { describe, expect, it } from "vitest";

import { hasLoadFailed } from "../loadFailed";

const httpError = (status: number, errorType: string) =>
  new AxiosError("failed", undefined, undefined, undefined, {
    status,
    statusText: "",
    headers: {},
    config: { headers: new AxiosHeaders() },
    data: { errorType },
  });

describe("hasLoadFailed", () => {
  it("is true for a failed read with nothing loaded, a 501 included", () => {
    expect(hasLoadFailed(httpError(501, "NotImplementedError"), undefined)).toBe(
      true,
    );
    expect(hasLoadFailed(new Error("Network Error"), undefined)).toBe(true);
  });

  it("keeps showing what loaded before a later refresh failed", () => {
    expect(hasLoadFailed(httpError(503, "ProviderUnavailableError"), [])).toBe(
      false,
    );
  });

  it("leaves search-not-ready to its own message", () => {
    expect(
      hasLoadFailed(httpError(503, "ServiceUnavailableError"), undefined),
    ).toBe(false);
  });

  it("is false without an error", () => {
    expect(hasLoadFailed(null, undefined)).toBe(false);
  });
});
