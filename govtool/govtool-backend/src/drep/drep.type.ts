import type { ApiInteger } from 'src/common/integer';

/**
 * Legacy wire shapes for the `/drep/*` routes.
 *
 * The raw db-sync row types that used to live here moved to
 * `@govtool/provider-dbsync` (`src/rows`).
 */

import { ProposalResponse } from 'src/proposal/proposal.type';
export type DRepVotingPowerListResponse = {
  view: string;
  /** NULL for the predefined options, which have no credential hash. */
  hashRaw: string | null;
  /** Null when there is no figure: a predefined option the provider has no
   *  figure for, or a DRep with none in the newest snapshot (D179). */
  votingPower: ApiInteger | null;
  givenName: string | null;
};

export const drepStatuses = ['Active', 'Inactive', 'Retired'] as const;
export type DRepStatus = (typeof drepStatuses)[number];
export type DRepType = 'DRep' | 'SoleVoter';

export const drepListSorts = [
  'Random',
  'VotingPower',
  'Activity',
  'RegistrationDate',
  'Status',
  'Delegators',
] as const;
export type DRepListSort = (typeof drepListSorts)[number];

export type DRepInfoResponse = {
  isScriptBased: boolean;
  isRegisteredAsDRep: boolean;
  wasRegisteredAsDRep: boolean;
  isRegisteredAsSoleVoter: boolean;
  wasRegisteredAsSoleVoter: boolean;
  deposit: ApiInteger | null;
  url: string | null;
  dataHash: string | null;
  votingPower: ApiInteger | null;
  dRepRegisterTxHash: string | null;
  dRepRetireTxHash: string | null;
  soleVoterRegisterTxHash: string | null;
  soleVoterRetireTxHash: string | null;
  paymentAddress: string | null;
  givenName: string | null;
  objectives: string | null;
  motivations: string | null;
  qualifications: string | null;
  imageUrl: string | null;
  imageHash: string | null;
};

export type DRepListItem = {
  isScriptBased: boolean;
  drepId: string;
  view: string;
  url: string | null;
  metadataHash: string | null;
  deposit: ApiInteger;
  votingPower: ApiInteger | null;
  status: DRepStatus;
  type: DRepType;
  /** The newest registration or update certificate, as the Haskell backend
   *  dated a row; the registration-date sort orders by it. */
  latestTxHash: string | null;
  latestRegistrationDate: string;
  /**
   * The DRep's LATEST registration certificate: its ISO time (null when the
   * provider does not date it) and transaction. An update never moves it; a
   * registration after retiring does. Participation on the dashboard counts
   * from here, whereas the provider's `activity`, behind the Activity sort,
   * counts from the first registration. Not in the Haskell body (D185).
   */
  registrationDate: string | null;
  /** Never null: every DRep has a registration. */
  registrationTxHash: string;
  /**
   * The epoch of that same certificate. Never null: the contract dates every
   * certificate by its epoch, so this is set where `registrationDate` is not.
   */
  registrationEpoch: number;
  /**
   * Stake addresses delegated to the DRep, from the provider (db-sync and
   * Koios count them); null where it supplies none. Not in the Haskell body.
   */
  delegatorCount: number | null;
  metadataError: string | null;
  /**
   * CIP-119 `doNotList` from the DRep's document; the directory hides such a
   * DRep. False until the document is read.
   */
  doNotList: boolean;
  paymentAddress: string | null;
  givenName: string | null;
  objectives: string | null;
  motivations: string | null;
  qualifications: string | null;
  imageUrl: string | null;
  imageHash: string | null;
  identityReferences: unknown;
  linkReferences: unknown;
};

export type DRepListResponse = {
  page: number;
  pageSize: number;
  total: number;
  elements: DRepListItem[];
};

export type VoteParams = {
  proposalId: string;
  drepId: string;
  vote: string;
  url: string | null;
  metadataHash: string | null;
  epochNo: number;
  date: string;
  txHash: string;
};

export type VoteResponse = {
  vote: VoteParams;
  proposal: ProposalResponse;
};

export type DRepListParams = {
  page?: number;
  pageSize?: number;
  search?: string;
  status: DRepStatus[];
  sort?: DRepListSort;
  seed?: string;
  /**
   * The directory's view: leave out DReps whose document asks not to be
   * listed (CIP-119 `doNotList`), before the total and the page.
   */
  listed?: boolean;
};
