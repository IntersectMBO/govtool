import { ReactNode } from "react";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import { useGetDRepVotesByIdQuery } from "./useGetDRepVotesByIdQuery";

const mocks = vi.hoisted(() => ({
  pendingTransaction: {} as Record<string, unknown>,
  getDRepVotesById: vi.fn(async () => []),
}));
vi.mock("@context", () => ({
  useCardano: () => ({ pendingTransaction: mocks.pendingTransaction }),
}));
vi.mock("@services", () => ({ getDRepVotesById: mocks.getDRepVotesById }));

const render = () => {
  // The app's defaults: a remounted query does not refetch on its own.
  const client = new QueryClient({
    defaultOptions: {
      queries: { retry: false, refetchOnWindowFocus: false, refetchOnMount: false },
    },
  });
  const wrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={client}>{children}</QueryClientProvider>
  );
  return renderHook(() => useGetDRepVotesByIdQuery("drep1me"), { wrapper });
};

beforeEach(() => {
  vi.clearAllMocks();
  mocks.pendingTransaction = {};
});

describe("useGetDRepVotesByIdQuery", () => {
  it("reads the votes again once the wallet's vote stops pending", async () => {
    mocks.pendingTransaction = { vote: { transactionHash: "h" } };
    const hook = render();
    await waitFor(() => expect(mocks.getDRepVotesById).toHaveBeenCalledTimes(1));

    mocks.pendingTransaction = { vote: null };
    hook.rerender();
    await waitFor(() => expect(mocks.getDRepVotesById).toHaveBeenCalledTimes(2));
    expect(mocks.getDRepVotesById).toHaveBeenLastCalledWith("drep1me");
  });
});
