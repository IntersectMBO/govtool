import { adaHandleService } from "@/services/AdaHandle";
import { decodeCIP129Identifier } from "./cip129identifier";

// A DRep credential's key or script hash: 28 bytes.
const CREDENTIAL_HEX = /^[0-9a-f]{56}$/i;
// CIP-129 puts a header byte ("22" key, "23" script) before the hash.
const CIP129_HEX_LENGTH = 58;
const withoutHeader = (id: string) => (id.length === CIP129_HEX_LENGTH ? id.slice(2) : id);
// The phrases searchDReps treats as ids, in any case, as it does.
const DREP_PREFIX = /^drep/i;

/**
 * Processes the search phrase for dRep and returns the dRep ID.
 * If the phrase starts with "drep" in any case (drep_script included),
 * it decodes the CIP129 identifier and extracts the transaction ID.
 * If the DRep ID starts with "22" or "23", it returns the ID without the prefix.
 * Neither such a phrase (a drep_vk key included) nor a credential's 28 bytes in
 * hex is sent to handle.me; anything else is looked up as an ADA handle.
 * If any error occurs during processing, it returns the original phrase.
 *
 * @param phrase - The search phrase to be processed.
 * @returns The dRep ID extracted from the search phrase or the original phrase if an error occurs.
 */
export const dRepSearchPhraseProcessor = async (phrase: string) => {
  try {
    // A phrase that starts with "drep" (DREP1…, "DRep Alice") is an id or
    // nothing: one that does not decode is searched as typed, and never sent
    // to handle.me. bech32 is one case throughout, so upper case reads too.
    if (DREP_PREFIX.test(phrase)) {
      const { txID } = decodeCIP129Identifier(phrase.toLowerCase());
      return withoutHeader(txID);
    }
    if (phrase.length === CIP129_HEX_LENGTH) {
      return withoutHeader(phrase);
    }
    if (CREDENTIAL_HEX.test(phrase)) {
      return phrase;
    }

    const adaHandleCIP105DRepId =
      await adaHandleService.getAdaHandleCIP105DRepId(phrase);
    return adaHandleCIP105DRepId || phrase;
  } catch {
    return phrase;
  }
};
