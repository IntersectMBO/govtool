import type { MetadataValidationStatus } from "@models";

type DRepDocumentFields = {
  givenName?: string | null;
  objectives?: string | null;
  motivations?: string | null;
  qualifications?: string | null;
};

/**
 * The name and summary a DRep's CIP-119 document gives, or neither once the
 * document failed its check: GovTool shows no text from such a document, as
 * the directory card does. While the check runs, the text shows.
 */
export const trustedDRepText = (
  dRep: DRepDocumentFields,
  status: MetadataValidationStatus | undefined,
): { givenName?: string; summary?: string } =>
  (status
    ? { givenName: undefined, summary: undefined }
    : {
      givenName: dRep.givenName || undefined,
      summary: dRep.objectives || dRep.motivations || dRep.qualifications || undefined,
    });

/**
 * As trustedDRepText, but nothing until the check answered either: for places
 * that show the text without the directory card's skeleton meanwhile (Home's
 * leaderboard, global search), so a name never shows from a document that
 * then fails its check.
 */
export const checkedDRepText = (
  dRep: DRepDocumentFields,
  status: MetadataValidationStatus | undefined,
  isValidating: boolean,
): { givenName?: string; summary?: string } =>
  (isValidating ? { givenName: undefined, summary: undefined } : trustedDRepText(dRep, status));
