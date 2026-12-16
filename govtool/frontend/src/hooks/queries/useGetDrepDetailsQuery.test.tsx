import { ReactNode } from "react";
import { renderHook } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import { QUERY_KEYS } from "@/consts";
import { useGetDRepDetailsQuery } from "./useGetDrepDetailsQuery";

const mocks = vi.hoisted(() => ({ getDRepList: vi.fn() }));
vi.mock("@services", () => ({ getDRepList: mocks.getDRepList }));
vi.mock("@context", () => ({ useCardano: () => ({ pendingTransaction: {} }) }));

const someoneElse = { drepId: "aa".repeat(28), view: "drep1someoneelse", givenName: "Someone else" };

describe("useGetDRepDetailsQuery", () => {
  it("names no DRep without an id, even with the whole list cached", () => {
    const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
    // The directory's own read with no search: the list in random order.
    client.setQueryData(
      [QUERY_KEYS.useGetDRepListInfiniteKey, "noPendingTransaction", "", "", "", ""],
      { pages: [{ elements: [someoneElse], page: 0, pageSize: 10, total: 1 }], pageParams: [0] },
    );
    const wrapper = ({ children }: { children: ReactNode }) => (
      <QueryClientProvider client={client}>{children}</QueryClientProvider>
    );

    const hook = renderHook(
      () => useGetDRepDetailsQuery(undefined, { enabled: true }),
      { wrapper },
    );

    expect(hook.result.current.dRep).toBeUndefined();
    expect(mocks.getDRepList).not.toHaveBeenCalled();
  });
});
