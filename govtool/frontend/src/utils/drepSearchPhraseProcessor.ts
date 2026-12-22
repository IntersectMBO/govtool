import { adaHandleService } from "@/services/AdaHandle";
import { decodeCIP129Identifier } from "./cip129identifier";

// A DRep credential's key or script hash: 28 bytes.
const CREDENTIAL_HEX = /^[0-9a-f]{56}$/i;
// The phrases searchDReps treats as ids, in any case, as it does.
const DREP_PREFIX = /^drep/i;

/**
 * Processes the search phrase for dRep and returns the dRep ID.
 * If the phrase starts with "drep" in any case (drep_script included),
 * it decodes the CIP129 identifier and extracts the transaction ID.
 * If the DRep ID starts with "22" or "23", it returns the ID without the prefix.
 * A phrase that is already a DRep id (a credential's 28 bytes) is returned as
 * hex without asking handle.me; anything else is looked up as an ADA handle.
 * If any error occurs during processing, it returns the original phrase.
 *
 * @param phrase - The search phrase to be processed.
 * @returns The dRep ID extracted from the search phrase or the original phrase if an error occurs.
 */
export const dRepSearchPhraseProcessor = async (phrase: string) => {
  let drepIDPhrase = phrase;

  try {
    // A phrase that starts with "drep" (DREP1…, "DRep Alice") is an id or
    // nothing: one that does not decode is searched as typed, and never sent
    // to handle.me. bech32 is one case throughout, so upper case reads too.
    if (DREP_PREFIX.test(drepIDPhrase)) {
      const { txID } = decodeCIP129Identifier(drepIDPhrase.toLowerCase());

      drepIDPhrase = txID;
    }
    if (drepIDPhrase.length === 58) {
      return drepIDPhrase.slice(2);
    }
    if (CREDENTIAL_HEX.test(drepIDPhrase)) {
      return drepIDPhrase;
    }

    const adaHandleCIP105DRepId =
      await adaHandleService.getAdaHandleCIP105DRepId(phrase);
    if (adaHandleCIP105DRepId) {
      return adaHandleCIP105DRepId;
    }

    return drepIDPhrase;
  } catch {
    return phrase;
  }
};
