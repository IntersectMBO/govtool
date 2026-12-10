import { ReactNode } from "react";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { useGetProposalsPageQuery } from "./useGetProposalsPageQuery";

const mocks = vi.hoisted(() => ({ getProposals: vi.fn() }));
vi.mock("@services", () => ({ getProposals: mocks.getProposals }));
vi.mock("@context", () => ({
  useCardano: () => ({
    dRepID: "drep_hex",
    isEnabled: true,
    pendingTransaction: {},
  }),
}));

const wrapper = ({ children }: { children: ReactNode }) => (
  <QueryClientProvider
    client={new QueryClient({ defaultOptions: { queries: { retry: false } } })}
  >
    {children}
  </QueryClientProvider>
);

describe("useGetProposalsPageQuery", () => {
  beforeEach(() => {
    mocks.getProposals.mockReset();
    mocks.getProposals.mockResolvedValue({ elements: [], total: 0 });
  });

  it("asks for the actions the connected DRep has not voted on yet", async () => {
    renderHook(() => useGetProposalsPageQuery({ page: 1 }), { wrapper });
    await waitFor(() => expect(mocks.getProposals).toHaveBeenCalled());
    expect(mocks.getProposals.mock.calls[0][0]).toMatchObject({ dRepID: "drep_hex" });
  });

  it("asks for every live action when the list is not the DRep's own", async () => {
    // /proposal/list drops the actions a DRep id has voted on.
    renderHook(() => useGetProposalsPageQuery({ page: 1, forDRep: false }), { wrapper });
    await waitFor(() => expect(mocks.getProposals).toHaveBeenCalled());
    expect(mocks.getProposals.mock.calls[0][0].dRepID).toBeUndefined();
  });

  it("reports a failed read with nothing loaded, so the list does not look empty", async () => {
    mocks.getProposals.mockRejectedValue(new Error("503"));
    const { result } = renderHook(() => useGetProposalsPageQuery({ page: 1 }), { wrapper });
    await waitFor(() => expect(result.current.isLoadFailed).toBe(true));
    expect(result.current.proposals).toBeUndefined();
  });
});
