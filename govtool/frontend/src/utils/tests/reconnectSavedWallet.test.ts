import { describe, expect, it, vi } from "vitest";

import { reconnectSavedWallet } from "../reconnectSavedWallet";

describe("reconnectSavedWallet", () => {
  it("enables the saved wallet", async () => {
    const enable = vi.fn().mockResolvedValue({ status: "OK", stakeKey: true });
    await reconnectSavedWallet(enable, "lace");
    expect(enable).toHaveBeenCalledWith("lace");
  });

  it("settles when the wallet refuses, so nothing reaches Sentry", async () => {
    const enable = vi
      .fn()
      .mockRejectedValue({ status: "ERROR", error: "user canceled connection" });
    await expect(reconnectSavedWallet(enable, "lace")).resolves.toBeUndefined();
  });
});
