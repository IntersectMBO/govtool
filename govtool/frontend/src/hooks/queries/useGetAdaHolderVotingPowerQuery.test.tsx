import { ReactNode } from "react";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import { useGetAdaHolderVotingPowerQuery } from "./useGetAdaHolderVotingPowerQuery";

const mocks = vi.hoisted(() => ({ getAdaHolderVotingPower: vi.fn() }));
vi.mock("@services", () => ({
  getAdaHolderVotingPower: mocks.getAdaHolderVotingPower,
}));

const render = () => {
  const client = new QueryClient({
    defaultOptions: { queries: { retry: false } },
  });
  const wrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={client}>{children}</QueryClientProvider>
  );
  return renderHook(() => useGetAdaHolderVotingPowerQuery("stake_test1"), {
    wrapper,
  });
};

beforeEach(() => vi.clearAllMocks());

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

  it("reports a figure it read, a real 0 included", async () => {
    mocks.getAdaHolderVotingPower.mockResolvedValue(0);
    const hook = render();
    await waitFor(() => expect(hook.result.current.votingPower).toBe(0));
    expect(hook.result.current.isVotingPowerUnavailable).toBe(false);
  });
});
