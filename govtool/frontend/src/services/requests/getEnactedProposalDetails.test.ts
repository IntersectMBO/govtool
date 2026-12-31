import { beforeEach, describe, expect, it, vi } from "vitest";

import { GovernanceActionType } from "@/types/governanceAction";
import { API } from "../API";
import { GovernanceActionsAPI } from "../GovernanceActionsAPI";
import { getEnactedProposalDetails } from "./getEnactedProposalDetails";

vi.mock("../API", () => ({ API: { get: vi.fn() } }));
vi.mock("../GovernanceActionsAPI", () => ({
  GovernanceActionsAPI: { get: vi.fn() },
}));

describe("getEnactedProposalDetails", () => {
  beforeEach(() => {
    vi.resetAllMocks();
  });

  it("asks for the type's last enacted action, away from the shared 500 redirect", async () => {
    const enacted = { hash: "ab".repeat(32), index: 0 };
    vi.mocked(GovernanceActionsAPI.get).mockResolvedValue({ data: enacted });

    await expect(
      getEnactedProposalDetails(GovernanceActionType.NewCommittee),
    ).resolves.toBe(enacted);
    expect(GovernanceActionsAPI.get).toHaveBeenCalledWith(
      "/proposal/enacted-details",
      { params: { type: "NewCommittee" } },
    );
    expect(API.get).not.toHaveBeenCalled();
  });
});
