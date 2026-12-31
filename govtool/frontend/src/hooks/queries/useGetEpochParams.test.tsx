import { ReactNode } from "react";
import { act, renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import { API } from "@/services/API";
import { GovernanceActionsAPI } from "@/services/GovernanceActionsAPI";

import { useGetEpochParams } from "./useGetEpochParams";

vi.mock("@/services/API", () => ({ API: { get: vi.fn() } }));
vi.mock("@/services/GovernanceActionsAPI", () => ({
  GovernanceActionsAPI: { get: vi.fn() },
}));

const A_WHILE = 2 * 60 * 1000;

describe("useGetEpochParams, in a tab left open across an epoch", () => {
  const open = async () => {
    // The app retries a failed query by default.
    const client = new QueryClient({
      defaultOptions: { queries: { retry: 3, retryDelay: 0 } },
    });
    const { result } = renderHook(() => useGetEpochParams(), {
      wrapper: ({ children }: { children: ReactNode }) => (
        <QueryClientProvider client={client}>{children}</QueryClientProvider>
      ),
    });
    await act(async () => {
      await result.current.fetchEpochParams();
    });
    await waitFor(() => expect(result.current.epochParams?.epoch_no).toBe(600));
    return result;
  };

  beforeEach(() => {
    vi.clearAllMocks();
    vi.useFakeTimers({ toFake: ["Date"] });
    vi.mocked(API.get).mockResolvedValue({ data: { epoch_no: 600 } });
    vi.mocked(GovernanceActionsAPI.get).mockResolvedValue({ data: { epoch_no: 601 } });
  });
  afterEach(() => {
    vi.useRealTimers();
  });

  it("reads the new epoch, for every reader of the parameters", async () => {
    const result = await open();
    vi.setSystemTime(Date.now() + A_WHILE);
    await act(async () => {
      expect((await result.current.refreshEpochParams())?.epoch_no).toBe(601);
    });
    await waitFor(() => expect(result.current.epochParams?.epoch_no).toBe(601));
  });

  it("does not read again what it just read", async () => {
    const result = await open();
    await act(async () => {
      expect((await result.current.refreshEpochParams())?.epoch_no).toBe(600);
    });
    expect(GovernanceActionsAPI.get).not.toHaveBeenCalled();
  });

  it("keeps what it has when the read fails, away from the shared 500 redirect", async () => {
    const result = await open();
    vi.mocked(GovernanceActionsAPI.get).mockRejectedValue(new Error("500"));

    vi.setSystemTime(Date.now() + A_WHILE);
    await act(async () => {
      expect((await result.current.refreshEpochParams())?.epoch_no).toBe(600);
    });
    expect(GovernanceActionsAPI.get).toHaveBeenCalledTimes(1);
    expect(API.get).toHaveBeenCalledTimes(1);
    expect(result.current.epochParams?.epoch_no).toBe(600);
  });
});
