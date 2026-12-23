import { DRepData } from "@/models";
import { fixViewForScriptBasedDRep } from "./dRep";

/**
 * A /drep/list row as the pages read it. No request leaves the browser here:
 * a DRep's image loads only where a page shows it, from the address the DRep
 * chose. An ipfs:// image is left out, as it always was on screen: loading it
 * through the IPFS gateway (utils/ipfsGateway.ts) would send each visitor there.
 */
export const mapDtoToDrep = async (dto: DRepData): Promise<DRepData> => {
  // DBSync contains wrong representation of DRep view for script based DReps
  const view = fixViewForScriptBasedDRep(dto.view, dto.isScriptBased);
  const isIPFSImage = dto.imageUrl?.startsWith("ipfs://") || false;
  return {
    ...dto,
    view,
    image: isIPFSImage ? null : dto.imageUrl,
  };
};
