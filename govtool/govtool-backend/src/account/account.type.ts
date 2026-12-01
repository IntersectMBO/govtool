export type AccountInfoRow = {
  id: number | string;
  view: string;
  is_script_based: boolean;
  is_registered: boolean;
};

export type AccountInfoResponse = {
  /** Null under every provider: the contract carries no internal row id. */
  id: number | null;
  view: string;
  isRegistered: boolean;
  isScriptBased: boolean;
};

/** One governance delegation the account made. */
export type DelegationHistoryRow = {
  /** `dRepId` is the CIP-129 id, null for the two predefined targets. */
  target: {
    type: 'drep' | 'abstain' | 'noConfidence';
    dRepId: string | null;
  };
  /** `time` is null where the provider does not date the event. */
  at: { epoch: number; time: string | null };
  txHash: string;
};

/** GET /account/{stakeKey}/delegation-history: newest first, 1-based pages. */
export type DelegationHistoryResponse = {
  elements: DelegationHistoryRow[];
  page: number;
  pageSize: number;
  total: number;
};
