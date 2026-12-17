import { ReactNode } from "react";
import { beforeEach, describe, expect, it, vi } from "vitest";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";
import { AxiosError, AxiosHeaders } from "axios";

import { useGetGovernanceActionRecordQuery } from "./useGetGovernanceActionRecordQuery";

const mocks = vi.hoisted(() => ({ read: vi.fn() }));

vi.mock("@services", () => ({ getGovernanceActionRecord: mocks.read }));

const failure = (status: number) =>
  new AxiosError("failed", String(status), undefined, undefined, {
    config: { headers: new AxiosHeaders() },
    data: {},
    headers: {},
    status,
    statusText: "",
  });

const renderRecord = () => {
  // No delay between tries, so a retried read settles within the test.
  const client = new QueryClient({ defaultOptions: { queries: { retryDelay: 0 } } });
  const wrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={client}>{children}</QueryClientProvider>
  );
  return renderHook(() => useGetGovernanceActionRecordQuery(`${"ab".repeat(32)}#0`), { wrapper });
};

describe("useGetGovernanceActionRecordQuery", () => {
  beforeEach(() => {
    mocks.read.mockReset();
  });

  it("does not retry a 501, so the page stops waiting at once", async () => {
    mocks.read.mockRejectedValue(failure(501));
    const { result } = renderRecord();
    await waitFor(() => expect(result.current.governanceActionError).toBeTruthy());
    expect(mocks.read).toHaveBeenCalledTimes(1);
  });

  it("does not retry an unknown id", async () => {
    mocks.read.mockRejectedValue(failure(404));
    const { result } = renderRecord();
    await waitFor(() => expect(result.current.governanceActionError).toBeTruthy());
    expect(mocks.read).toHaveBeenCalledTimes(1);
  });

  it("retries a failure that may pass", async () => {
    mocks.read.mockRejectedValue(failure(503));
    const { result } = renderRecord();
    await waitFor(() => expect(result.current.governanceActionError).toBeTruthy());
    expect(mocks.read).toHaveBeenCalledTimes(4);
  });
});
