import { adaHandleService } from "@/services/AdaHandle";
import { decodeCIP129Identifier } from "./cip129identifier";

// A DRep credential's key or script hash: 28 bytes.
const CREDENTIAL_HEX = /^[0-9a-f]{56}$/i;

/**
 * Processes the search phrase for dRep and returns the dRep ID.
 * If the phrase starts with "drep_script" or "drep",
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
    if (
      drepIDPhrase.startsWith("drep_script") ||
      drepIDPhrase.startsWith("drep")
    ) {
      const { txID } = decodeCIP129Identifier(drepIDPhrase);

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
