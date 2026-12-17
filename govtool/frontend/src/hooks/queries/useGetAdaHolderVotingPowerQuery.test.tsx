import { ReactNode } from "react";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import { useGetAdaHolderVotingPowerQuery } from "./useGetAdaHolderVotingPowerQuery";

const mocks = vi.hoisted(() => ({ getAdaHolderVotingPower: vi.fn() }));
vi.mock("@services", () => ({
  getAdaHolderVotingPower: mocks.getAdaHolderVotingPower,
}));

const render = (
  options?: Parameters<typeof useGetAdaHolderVotingPowerQuery>[1],
) => {
  const client = new QueryClient({
    defaultOptions: { queries: { retry: false } },
  });
  const wrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={client}>{children}</QueryClientProvider>
  );
  return renderHook(
    () => useGetAdaHolderVotingPowerQuery("stake_test1", options),
    { wrapper },
  );
};

beforeEach(() => vi.clearAllMocks());
afterEach(() => vi.useRealTimers());

describe("useGetAdaHolderVotingPowerQuery", () => {
  it("reports a failed read as unavailable, not as 0", async () => {
    // The backend answers 503 when it cannot read the figure.
    mocks.getAdaHolderVotingPower.mockRejectedValue(new Error("503"));
    const hook = render();
    await waitFor(() =>
      expect(hook.result.current.isVotingPowerUnavailable).toBe(true),
    );
    expect(hook.result.current.votingPower).toBeUndefined();
  });

  it("reads the new stake key's figure after a switch, not the old key's", async () => {
    // /my/stake-key switches keys without a reload, and the bell reads once.
    mocks.getAdaHolderVotingPower.mockImplementation(async ({ stakeKey }) => {
      if (stakeKey === "stake_test1") return 1;
      return 2;
    });
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    const wrapper = ({ children }: { children: ReactNode }) => (
      <QueryClientProvider client={client}>{children}</QueryClientProvider>
    );
    const hook = renderHook(
      ({ stakeKey }) => useGetAdaHolderVotingPowerQuery(stakeKey, { refetchInterval: false }),
      { initialProps: { stakeKey: "stake_test1" }, wrapper },
    );
    await waitFor(() => expect(hook.result.current.votingPower).toBe(1));

    hook.rerender({ stakeKey: "stake_test2" });
    await waitFor(() => expect(hook.result.current.votingPower).toBe(2));
  });

  it("reports a figure it read, a real 0 included", async () => {
    mocks.getAdaHolderVotingPower.mockResolvedValue(0);
    const hook = render();
    await waitFor(() => expect(hook.result.current.votingPower).toBe(0));
    expect(hook.result.current.isVotingPowerUnavailable).toBe(false);
  });

  describe("polling", () => {
    const calls = () => mocks.getAdaHolderVotingPower.mock.calls.length;

    it("reads the figure again every 20 seconds by default", async () => {
      vi.useFakeTimers();
      mocks.getAdaHolderVotingPower.mockResolvedValue(5);
      render();
      await vi.waitFor(() => expect(calls()).toBe(1));

      await vi.advanceTimersByTimeAsync(20_000);
      expect(calls()).toBe(2);
    });

    it("reads it once for a caller that turns polling off", async () => {
      vi.useFakeTimers();
      mocks.getAdaHolderVotingPower.mockResolvedValue(5);
      render({ refetchInterval: false });
      await vi.waitFor(() => expect(calls()).toBe(1));

      await vi.advanceTimersByTimeAsync(5 * 60_000);
      expect(calls()).toBe(1);
    });
  });
});
