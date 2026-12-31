import { describe, expect, it } from "vitest";

import { encodeCIP129Identifier } from "../cip129identifier";
import { decodeColdCredential } from "../coldCredential";

const hash = "a1".repeat(28);
const encode = (bytes: string, bech32Prefix = "cc_cold") =>
  encodeCIP129Identifier({ txID: bytes, bech32Prefix });

describe("decodeColdCredential", () => {
  it("reads a key's and a script's ID", () => {
    expect(decodeColdCredential(encode(`12${hash}`))).toEqual({ hash, isScript: false });
    expect(decodeColdCredential(` ${encode(`13${hash}`)}\n`)).toEqual({ hash, isScript: true });
    // A member of the mainnet committee.
    expect(
      decodeColdCredential("cc_cold1zvt0am7zyhsx7adreytlf2js4nlaua33agp42usl9tqj2ssazjmn9")?.isScript,
    ).toBe(true);
  });

  it.each([
    ["nothing", ""],
    ["a bare hash", hash],
    ["a mistyped ID", `${encode(`12${hash}`).slice(0, -1)}q`],
    ["a hot credential's ID", encode(`02${hash}`, "cc_hot")],
    ["a DRep's ID", encode(`22${hash}`, "drep")],
    ["an ID without its header byte", encode(hash)],
    ["an ID with another kind's header byte", encode(`22${hash}`)],
  ])("refuses %s", (_, id) => {
    expect(decodeColdCredential(id)).toBeNull();
  });
});
