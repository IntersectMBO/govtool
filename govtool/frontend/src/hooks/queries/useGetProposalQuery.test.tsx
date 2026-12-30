import { ReactNode } from "react";
import { beforeEach, describe, expect, it, vi } from "vitest";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";
import { AxiosError, AxiosHeaders } from "axios";

import { shouldRetryQuery } from "@/utils/queryRetry";
import { useGetProposalQuery } from "./useGetProposalQuery";

const mocks = vi.hoisted(() => ({ read: vi.fn() }));

vi.mock("@services", () => ({ getProposal: mocks.read }));
vi.mock("@context", () => ({ useCardano: () => ({ dRepID: "" }) }));

const ID = `${"ab".repeat(32)}#0`;

const failure = (status: number, data: unknown = {}) =>
  new AxiosError("failed", String(status), undefined, undefined, {
    config: { headers: new AxiosHeaders() },
    data,
    headers: {},
    status,
    statusText: "",
  });

const renderProposal = () => {
  // The app's rule, with no delay between tries so a retried read settles
  // within the test.
  const client = new QueryClient({
    defaultOptions: { queries: { retry: shouldRetryQuery, retryDelay: 0 } },
  });
  const wrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={client}>{children}</QueryClientProvider>
  );
  return renderHook(() => useGetProposalQuery(ID, true), { wrapper });
};

describe("useGetProposalQuery", () => {
  beforeEach(() => {
    mocks.read.mockReset();
  });

  it("does not retry an action that is not live, so its outcome opens at once", async () => {
    mocks.read.mockRejectedValue(
      failure(404, { message: `Proposal with id: ${ID} not found` }),
    );
    const { result } = renderProposal();
    await waitFor(() => expect(result.current.error).toBeTruthy());
    expect(mocks.read).toHaveBeenCalledTimes(1);
  });

  it("does not retry a 501", async () => {
    mocks.read.mockRejectedValue(failure(501));
    const { result } = renderProposal();
    await waitFor(() => expect(result.current.error).toBeTruthy());
    expect(mocks.read).toHaveBeenCalledTimes(1);
  });

  it("retries a failure that may pass", async () => {
    mocks.read.mockRejectedValue(failure(503));
    const { result } = renderProposal();
    await waitFor(() => expect(result.current.error).toBeTruthy());
    expect(mocks.read).toHaveBeenCalledTimes(4);
  });
});
