import { bech32 } from "bech32";
import { Buffer } from "buffer";

const HEADER = { key: 0x12, script: 0x13 };

/**
 * Reads a committee member's cold credential ID (CIP-129, `cc_cold1…`), or
 * null when it is not one. A bare hash is refused: it does not say whether it
 * is a key's or a script's, and naming the wrong one names another member.
 */
export const decodeColdCredential = (
  id: string,
): { hash: string; isScript: boolean } | null => {
  try {
    const { prefix, words } = bech32.decode(id.trim());
    const bytes = Buffer.from(bech32.fromWords(words));
    if (prefix !== "cc_cold" || bytes.length !== 29) return null;
    if (bytes[0] !== HEADER.key && bytes[0] !== HEADER.script) return null;
    return {
      hash: bytes.subarray(1).toString("hex"),
      isScript: bytes[0] === HEADER.script,
    };
  } catch {
    return null;
  }
};
