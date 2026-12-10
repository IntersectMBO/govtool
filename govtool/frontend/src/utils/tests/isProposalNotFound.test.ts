import { AxiosError, AxiosHeaders } from "axios";
import { describe, expect, it } from "vitest";

import { isProposalNotFound } from "../isProposalNotFound";

const httpError = (status: number, data: unknown) =>
  new AxiosError("failed", undefined, undefined, undefined, {
    status,
    statusText: "",
    headers: {},
    config: { headers: new AxiosHeaders() },
    data,
  });

describe("isProposalNotFound", () => {
  it("recognises the backend's 404 for an action it does not have live", () => {
    expect(
      isProposalNotFound(
        httpError(404, { message: "Proposal with id: ab#0 not found" }),
      ),
    ).toBe(true);
  });

  it("treats any other failure as a failed read", () => {
    expect(
      isProposalNotFound(
        httpError(501, { errorType: "NotImplementedError", message: "x" }),
      ),
    ).toBe(false);
    // A body without a message used to throw inside the page's effect.
    expect(isProposalNotFound(httpError(502, "Bad Gateway"))).toBe(false);
    expect(isProposalNotFound(new Error("Network Error"))).toBe(false);
  });
});
