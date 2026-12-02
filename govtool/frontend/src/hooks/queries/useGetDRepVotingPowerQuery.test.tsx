import { ReactNode } from "react";
import { renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import type { VoterInfo } from "@/models";

import { useGetDRepVotingPowerQuery } from "./useGetDRepVotingPowerQuery";

const mocks = vi.hoisted(() => ({ getDRepVotingPower: vi.fn() }));
vi.mock("@services", () => ({
  getDRepVotingPower: mocks.getDRepVotingPower,
}));
vi.mock("@context", () => ({
  useCardano: () => ({ dRepID: "drep_hex" }),
}));

const voter = { isRegisteredAsDRep: true } as VoterInfo;

const render = () => {
  const client = new QueryClient({
    defaultOptions: { queries: { retry: false } },
  });
  const wrapper = ({ children }: { children: ReactNode }) => (
    <QueryClientProvider client={client}>{children}</QueryClientProvider>
  );
  return renderHook(() => useGetDRepVotingPowerQuery(voter), { wrapper });
};

beforeEach(() => vi.clearAllMocks());

describe("useGetDRepVotingPowerQuery", () => {
  it("reports a failed read as unavailable, so the chip stops loading", async () => {
    mocks.getDRepVotingPower.mockRejectedValue(new Error("503"));
    const hook = render();
    await waitFor(() =>
      expect(hook.result.current.isDRepVotingPowerUnavailable).toBe(true),
    );
    expect(hook.result.current.dRepVotingPower).toBeUndefined();
  });

  it("reports a figure it read, a real 0 included", async () => {
    mocks.getDRepVotingPower.mockResolvedValue(0);
    const hook = render();
    await waitFor(() => expect(hook.result.current.dRepVotingPower).toBe(0));
    expect(hook.result.current.isDRepVotingPowerUnavailable).toBe(false);
  });
});
