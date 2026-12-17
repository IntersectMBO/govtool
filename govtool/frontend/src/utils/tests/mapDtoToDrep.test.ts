import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import type { DRepData } from "@/models";

import { mapDtoToDrep } from "../mapDtoToDrep";

const row = (imageUrl: string | null) => ({ view: "drep1abc", isScriptBased: false, imageUrl }) as unknown as DRepData;

describe("mapDtoToDrep", () => {
  const fetchSpy = vi.fn();
  beforeEach(() => {
    fetchSpy.mockReset();
    vi.stubGlobal("fetch", fetchSpy);
  });
  afterEach(() => vi.unstubAllGlobals());

  it("requests nothing from the host a DRep chose for its image", async () => {
    const dRep = await mapDtoToDrep(row("https://dreps.example/me.png"));
    expect(fetchSpy).not.toHaveBeenCalled();
    // A page that shows the picture still has its address.
    expect(dRep.image).toBe("https://dreps.example/me.png");
  });

  it("requests nothing from the IPFS gateway either", async () => {
    const dRep = await mapDtoToDrep(row("ipfs://bafy"));
    expect(fetchSpy).not.toHaveBeenCalled();
    expect(dRep.image).toBeNull();
  });
});
