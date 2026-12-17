import { Network } from "@/models";

/** Days per epoch on the networks whose genesis GovTool knows. */
const EPOCH_DAYS: Partial<Record<Network, number>> = {
  [Network.mainnet]: 5,
  [Network.preprod]: 5,
  [Network.preview]: 1,
};

export type VotingWindow = {
  /** The last epoch in which the action takes votes. */
  lastEpoch: number;
  /** The shortest the window can be, for a network with a known epoch length. */
  minDays?: number;
};

/**
 * How long an action submitted in `currentEpoch` stays open for voting. The
 * ledger lets it expire after epoch `currentEpoch + lifetime` and refuses
 * votes only after that, so the window is the rest of the submission epoch
 * plus `lifetime` whole epochs: at least `lifetime` epochs long.
 */
export const votingWindow = (
  currentEpoch: number | null | undefined,
  lifetime: number | null | undefined,
  network: Network,
): VotingWindow | undefined => {
  if (typeof currentEpoch !== "number" || typeof lifetime !== "number") {
    return undefined;
  }
  const lastEpoch = currentEpoch + lifetime;
  const epochDays = EPOCH_DAYS[network];
  return epochDays === undefined
    ? { lastEpoch }
    : { lastEpoch, minDays: lifetime * epochDays };
};
