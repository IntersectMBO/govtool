import { beforeEach, describe, expect, it, vi } from "vitest";

import { encodeCIP129Identifier } from "../cip129identifier";
import { dRepSearchPhraseProcessor } from "../drepSearchPhraseProcessor";

const getAdaHandleCIP105DRepId = vi.hoisted(() => vi.fn());
vi.mock("@/services/AdaHandle", () => ({
  adaHandleService: { getAdaHandleCIP105DRepId },
}));

const KEY_HASH = "ab".repeat(28);

describe("dRepSearchPhraseProcessor", () => {
  beforeEach(() => {
    getAdaHandleCIP105DRepId.mockReset().mockResolvedValue("");
  });

  it("asks handle.me nothing about a DRep id", async () => {
    const cip105 = encodeCIP129Identifier({ txID: KEY_HASH, bech32Prefix: "drep" });
    const cip105Script = encodeCIP129Identifier({ txID: KEY_HASH, bech32Prefix: "drep_script" });
    const cip129 = encodeCIP129Identifier({ txID: `22${KEY_HASH}`, bech32Prefix: "drep" });

    await expect(dRepSearchPhraseProcessor(KEY_HASH)).resolves.toBe(KEY_HASH);
    await expect(dRepSearchPhraseProcessor(cip105)).resolves.toBe(KEY_HASH);
    await expect(dRepSearchPhraseProcessor(cip105Script)).resolves.toBe(KEY_HASH);
    await expect(dRepSearchPhraseProcessor(cip129)).resolves.toBe(KEY_HASH);
    // A DRep's public key: 32 bytes, so neither length of id.
    const publicKey = "cd".repeat(32);
    const drepVk = encodeCIP129Identifier({ txID: publicKey, bech32Prefix: "drep_vk" });
    await expect(dRepSearchPhraseProcessor(drepVk)).resolves.toBe(publicKey);
    expect(getAdaHandleCIP105DRepId).not.toHaveBeenCalled();
  });

  it("reads an upper-case DRep id, and asks handle.me nothing about a phrase starting with drep in any case", async () => {
    const cip105 = encodeCIP129Identifier({ txID: KEY_HASH, bech32Prefix: "drep" });
    await expect(dRepSearchPhraseProcessor(cip105.toUpperCase())).resolves.toBe(KEY_HASH);
    await Promise.all(
      ["DRep Alice", "DReps", "Drep", "DREP"].map((phrase) =>
        expect(dRepSearchPhraseProcessor(phrase)).resolves.toBe(phrase)),
    );
    expect(getAdaHandleCIP105DRepId).not.toHaveBeenCalled();
  });

  it("resolves a handle to the DRep it names", async () => {
    getAdaHandleCIP105DRepId.mockResolvedValue("drep1resolved");
    await expect(dRepSearchPhraseProcessor("$someone")).resolves.toBe("drep1resolved");
    expect(getAdaHandleCIP105DRepId).toHaveBeenCalledWith("$someone");
  });

  it("keeps a phrase that names no handle", async () => {
    await expect(dRepSearchPhraseProcessor("treasury")).resolves.toBe("treasury");
  });
});
