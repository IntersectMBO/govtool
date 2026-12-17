import { ReactNode } from "react";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import { useGetAdaHolderCurrentDelegationQuery } from "./useGetAdaHolderCurrentDelegationQuery";

const mocks = vi.hoisted(() => ({
  pendingTransaction: {} as Record<string, unknown>,
  getAdaHolderCurrentDelegation: vi.fn(async ({ stakeKey }: { stakeKey?: string }) => ({
    dRepHash: null,
    dRepView: `drep-of-${stakeKey}`,
    isDRepScriptBased: false,
    txHash: "",
  })),
}));
vi.mock("@context", () => ({
  useCardano: () => ({ pendingTransaction: mocks.pendingTransaction }),
}));
vi.mock("@services", () => ({
  getAdaHolderCurrentDelegation: mocks.getAdaHolderCurrentDelegation,
}));

const render = (stakeKey: string) => {
  // The app's defaults: a remounted query does not refetch on its own.
  const client = new QueryClient({
    defaultOptions: {
      queries: { retry: false, refetchOnWindowFocus: false, refetchOnMount: false },
    },
  });
  const wrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={client}>{children}</QueryClientProvider>
  );
  return renderHook(({ key }) => useGetAdaHolderCurrentDelegationQuery(key), {
    initialProps: { key: stakeKey },
    wrapper,
  });
};

beforeEach(() => {
  vi.clearAllMocks();
  mocks.pendingTransaction = {};
});

describe("useGetAdaHolderCurrentDelegationQuery", () => {
  it("reads the new stake key's delegation after a switch, not the old one's", async () => {
    const hook = render("stakeA");
    await waitFor(() =>
      expect(hook.result.current.currentDelegation?.dRepView).toBe("drep-of-stakeA"),
    );

    hook.rerender({ key: "stakeB" });
    await waitFor(() =>
      expect(hook.result.current.currentDelegation?.dRepView).toBe("drep-of-stakeB"),
    );
    expect(mocks.getAdaHolderCurrentDelegation).toHaveBeenCalledTimes(2);
    expect(mocks.getAdaHolderCurrentDelegation).toHaveBeenLastCalledWith({ stakeKey: "stakeB" });
  });
});
