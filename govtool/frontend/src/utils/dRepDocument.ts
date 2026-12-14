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
