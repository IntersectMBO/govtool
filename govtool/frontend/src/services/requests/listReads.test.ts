import { beforeEach, describe, expect, it, vi } from "vitest";

const { safeGet, redirectingGet } = vi.hoisted(() => ({
  safeGet: vi.fn(),
  redirectingGet: vi.fn(),
}));

// GovernanceActionsAPI leaves a failure to the page; API sends a 500 to the error page.
vi.mock("../GovernanceActionsAPI", () => ({ GovernanceActionsAPI: { get: safeGet } }));
vi.mock("../API", () => ({ API: { get: redirectingGet } }));
vi.mock("@/utils", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@/utils")>()),
  dRepSearchPhraseProcessor: async (phrase: string) => phrase,
  mapDtoToDrep: async (drep: unknown) => drep,
}));

// eslint-disable-next-line import/first
import { getProposals } from "./getProposals";
// eslint-disable-next-line import/first
import { getDRepList } from "./getDRepList";

describe("list reads", () => {
  beforeEach(() => {
    safeGet
      .mockReset()
      .mockResolvedValue({ data: { elements: [], page: 0, pageSize: 7, total: 0 } });
    redirectingGet.mockReset();
  });

  it("reads the proposal list without the error-page redirect", async () => {
    await getProposals({});
    expect(safeGet).toHaveBeenCalledWith("/proposal/list", expect.anything());
    expect(redirectingGet).not.toHaveBeenCalled();
  });

  it("reads the DRep list without the error-page redirect", async () => {
    await getDRepList({});
    expect(safeGet).toHaveBeenCalledWith("/drep/list", expect.anything());
    expect(redirectingGet).not.toHaveBeenCalled();
  });
});
