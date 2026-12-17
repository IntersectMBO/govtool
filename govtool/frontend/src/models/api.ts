import { GovernanceActionType } from "@/types/governanceAction";
import type {
  GovernanceActionStatus,
  GovernanceActionVoteAggregate,
} from "./governanceActions";

export type EpochParams = {
  block_id: number | null;
  coins_per_utxo_size: number | null;
  collateral_percent: number | null;
  committee_max_term_length: number | null;
  committee_min_size: number | null;
  cost_model_id: number | null;
  /** The joined cost-model row; `costs` feeds the script data hash. */
  cost_model: { costs: Record<string, number[]> } | null;
  decentralisation: number | null;
  drep_activity: number | null;
  drep_deposit: number | null;
  dvt_committee_no_confidence: number | null;
  dvt_committee_normal: number | null;
  dvt_hard_fork_initiation: number | null;
  dvt_motion_no_confidence: number | null;
  dvt_p_p_economic_group: number | null;
  dvt_p_p_gov_group: number | null;
  dvt_p_p_network_group: number | null;
  dvt_p_p_technical_group: number | null;
  dvt_treasury_withdrawal: number | null;
  dvt_update_to_constitution: number | null;
  epoch_no: number | null;
  extra_entropy: null;
  gov_action_deposit: number | null;
  gov_action_lifetime: number | null;
  id: number;
  influence: number | null;
  key_deposit: number | null;
  max_bh_size: number | null;
  max_block_ex_mem: number | null;
  max_block_ex_steps: number | null;
  max_block_size: number | null;
  max_collateral_inputs: number | null;
  max_epoch: number | null;
  max_tx_ex_mem: number | null;
  max_tx_ex_steps: number | null;
  max_tx_size: number | null;
  max_val_size: number | null;
  min_fee_a: number | null;
  min_fee_b: number | null;
  min_fee_ref_script_cost_per_byte: number | null;
  min_pool_cost: number | null;
  min_utxo_value: number | null;
  monetary_expand_rate: number | null;
  nonce: string | null;
  optimal_pool_count: number | null;
  pool_deposit: number | null;
  price_mem: number | null;
  price_step: number | null;
  protocol_major: number | null;
  protocol_minor: number | null;
  pvt_committee_no_confidence: number | null;
  pvt_committee_normal: number | null;
  pvt_hard_fork_initiation: number | null;
  pvt_motion_no_confidence: number | null;
  pvtpp_security_group: number | null;
  treasury_growth_rate: number | null;
};

export type TransactionStatus = {
  transactionConfirmed: boolean;
  votingProcedure:
    | {
        committee_voter: number | null;
        drep_voter: number | null;
        gov_action_proposal_id: number;
        id: number;
        index: number;
        invalid: boolean | null;
        pool_voter: number | null;
        tx_id: number;
        vote: Vote;
        voter_role: "DRep" | "Pool" | "Committee";
        voting_anchor_id: number | null;
      }[]
    | [];
};

export enum Network {
  samchonet = "sanchonet",
  preview = "preview",
  testnet = "testnet",
  preprod = "preprod",
  mainnet = "mainnet",
}

export type NetworkInfo = {
  currentTime: string;
  currentEpoch: number;
  currentBlock: number;
  networkName: Network;
};

/** Each figure is null when the backend's data source does not have it. */
export type NetworkTotalStake = {
  totalStakeControlledByDReps: number | null;
  totalStakeControlledBySPOs: number | null;
  alwaysAbstainVotingPower: number | null;
  alwaysNoConfidenceVotingPower: number | null;
};

/** A counter the backend does not have is null, never 0 (D179). */
export type NetworkMetrics = {
  uniqueDelegators: number | null;
  totalDelegations: number | null;
  totalGovernanceActions: number | null;
  totalDRepVotes: number | null;
  totalRegisteredDReps: number | null;
  totalDRepDistr: number | null;
  totalActiveDReps: number | null;
  totalInactiveDReps: number | null;
  totalActiveCIP119CompliantDReps: number | null;
  totalRegisteredDirectVoters: number | null;
  noOfCommitteeMembers: number;
  quorumNumerator: number;
  quorumDenominator: number;
};

export type VoterInfo = {
  dRepRegisterTxHash: string | null;
  dRepRetireTxHash: string | null;
  /** null when the provider does not know it; shown as "—", never 0. */
  deposit: number | null;
  givenName: string | null;
  imageHash: string | null;
  imageUrl: string | null;
  isRegisteredAsDRep: boolean;
  isRegisteredAsSoleVoter: boolean;
  motivations: string | null;
  objectives: string | null;
  paymentAddress: string | null;
  qualifications: string | null;
  soleVoterRegisterTxHash: string | null;
  soleVoterRetireTxHash: string | null;
  url: string | null;
  votingPower: number | null;
  wasRegisteredAsDRep: boolean;
  wasRegisteredAsSoleVoter: boolean;
};

export enum DRepStatus {
  Active = "Active",
  Inactive = "Inactive",
  Retired = "Retired",
  Yourself = "Yourself",
}

export enum DRepListSort {
  Activity = "Activity",
  VotingPower = "VotingPower",
  RegistrationDate = "RegistrationDate",
  Status = "Status",
  Random = "Random",
  Delegators = "Delegators",
}

type Reference = {
  "@type": "Identity" | "Links";
  label: string;
  uri: string;
};

export type DrepDataDTO = {
  deposit: number;
  drepId: string;
  isScriptBased: boolean;
  /** The newest registration or update certificate's date. */
  latestRegistrationDate: string;
  /**
   * The latest registration certificate's date and transaction, without the
   * updates after it. Absent from backends that predate them; read through
   * registrationDateOf (utils/drepDashboard.ts).
   */
  registrationDate?: string | null;
  /** That certificate's epoch, known even where its date is not. */
  registrationEpoch?: number | null;
  registrationTxHash?: string | null;
  latestTxHash?: string;
  metadataHash?: string;
  status: DRepStatus;
  type: "DRep" | "SoleVoter";
  url?: string;
  view: string;
  /**
   * null when there is no figure in the newest snapshot: the DRep registered
   * since, or the provider reported no amount. Shown as "—", never 0 (D179).
   */
  votingPower: number | null;
  /** Current delegators, where the backend's provider counts them; else null. */
  delegatorCount?: number | null;
  imageUrl: string | null;
  identityReferences: Reference[];
  linkReferences: Reference[];
  // either base64 for IPFS image or URL for regular image
  image: string | null;
};

export type DRepData = DrepDataDTO & {
  paymentAddress: string | null;
  givenName: string;
  objectives: string | null;
  motivations: string | null;
  qualifications: string | null;
  doNotList: boolean;
  imageUrl: string | null;
  // either base64 for IPFS image or URL for regular image
  image: string | null;
};

export type Vote = "yes" | "no" | "abstain";

export type ProposalVote = {
  date: string;
  drepId: string;
  epochNo: number;
  metadataHash: string;
  proposalId: string;
  txHash: string;
  url: string;
  vote: Vote;
};

/** A `null` figure is one the backend could not get from its data source. */
export type SubmittedVotesData = {
  dRepYesVotes: number | null;
  dRepNoVotes: number | null;
  dRepAbstainVotes: number | null;
  ccYesVotes: number | null;
  ccNoVotes: number | null;
  ccAbstainVotes: number | null;
  poolYesVotes: number | null;
  poolNoVotes: number | null;
  poolAbstainVotes: number | null;
  type: GovernanceActionType;
  protocolParams: EpochParams | null;
};

export type ProposalData = {
  createdDate: string;
  createdEpochNo: number;
  details?: ActionDetailsType;
  expiryDate?: string;
  expiryEpochNo?: number;
  id: string;
  index: number;
  metadataHash: string;
  txHash: string;
  type: GovernanceActionType;
  url: string;
  prevGovActionIndex: number | null;
  prevGovActionTxHash: string | null;
  abstract?: string;
  motivation?: string;
  rationale?: string;
  references?: Reference[];
  title?: string;
  protocolParams: EpochParams | null;
  authors?: {
    name?: string;
    witnessAlgorithm?: string;
    publicKey?: string;
    signature?: string;
  }[];
  json?: Record<string, unknown>;
  /**
   * Each role's tally, once /proposal/list rows carry it (no backend sends it
   * yet); empty where the provider has none.
   */
  voteAggregates?: GovernanceActionVoteAggregate[];
  /** How the action ended, once /drep/getVotes rows carry it; no backend sends it yet. */
  status?: GovernanceActionStatus;
} & SubmittedVotesData;

export type NewConstitutionAnchor = {
  dataHash: string;
  url: string;
};

export type VotedProposal = {
  vote: ProposalVote | null;
  proposal: ProposalData;
};

export type CurrentDelegation = {
  dRepHash: string | null;
  dRepView: string | null;
  isDRepScriptBased: boolean;
  /** "" when the backend's provider cannot tell the transaction. */
  txHash: string;
} | null;

export type Infinite<T> = {
  elements: T[];
  page: number;
  pageSize: number;
  total: number;
};

type DRepVotingPower = {
  view: string;
  hashRaw: string;
  /** Null for a predefined option the backend has no figure for. */
  votingPower: number | null;
  givenName: string | null;
};

export type DRepVotingPowerListResponse = DRepVotingPower[];

export type Account = {
  id: number;
  view: string;
  isRegistered: boolean;
  isScriptBased: boolean;
};

/**
 * `GET /proposal/enacted-details`: the last enacted action of a type's
 * lineage, which a new action of that lineage must name as its previous
 * action. Null when nothing of the lineage has been enacted.
 */
export type EnactedProposalDetails = {
  id: number | null;
  txId: number | null;
  index: number;
  description: unknown;
  hash: string;
};
