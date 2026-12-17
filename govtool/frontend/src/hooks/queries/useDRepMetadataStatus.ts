import { useQuery } from "@tanstack/react-query";

import { MUTATION_KEYS } from "@consts";
import {
  MetadataStandard,
  MetadataValidationStatus,
  ValidateMetadataResult,
} from "@models";
import { postValidate } from "@services";

/**
 * A DRep's CIP-119 document check: status is set when it failed, and then no
 * text from the document may show (utils/dRepDocument.ts trustedDRepText).
 */
export const useDRepMetadataStatus = (
  url: string | null | undefined,
  hash: string | null | undefined,
) => {
  const { data, isPending, isError } = useQuery({
    // validateMetadata's key (hash, url, whether the url was fetched afresh),
    // so a document a directory card already checked costs no request.
    queryKey: [MUTATION_KEYS.postValidateKey, hash ?? "", url, false],
    queryFn: (): Promise<ValidateMetadataResult<unknown>> =>
      postValidate<unknown>({
        standard: MetadataStandard.CIP119,
        url: url as string,
        hash: hash ?? "",
      }),
    enabled: !!url,
  });

  // A request that failed is not a result: the text stays hidden, as for any
  // failed check, and the query keeps no data, so the next view asks again.
  const status = isError ? MetadataValidationStatus.INTERNAL_ERROR : data?.status;
  return { status, isValidating: !!url && isPending };
};
