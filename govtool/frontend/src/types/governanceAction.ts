import { RegisterOptions } from "react-hook-form";
import en from "@/i18n/locales/en.json";

export enum GovernanceActionType {
  ParameterChange = "ParameterChange",
  HardForkInitiation = "HardForkInitiation",
  TreasuryWithdrawals = "TreasuryWithdrawals",
  NoConfidence = "NoConfidence",
  NewCommittee = "NewCommittee",
  NewConstitution = "NewConstitution",
  InfoAction = "InfoAction",
}

export enum GovernanceActionField {
  Input = "Input",
  TextArea = "TextArea",
}

export type FieldSchema = {
  component: GovernanceActionField | [GovernanceActionField];
  labelI18nKey: NestedKeys<typeof en>;
  placeholderI18nKey: NestedKeys<typeof en>;
  tipI18nKey?: NestedKeys<typeof en>;
  /** The input's test id stem, where the label would make an awkward one. */
  testId?: string;
  /** May stay empty; Continue waits for every field without it. */
  optional?: boolean;
  rules?: Omit<RegisterOptions, "valueAsNumber" | "valueAsDate" | "setValueAs">;
  maxLength?: number;
};

// Following properties are based on [CIP-108](https://github.com/Ryun1/CIPs/blob/governance-metadata-actions/CIP-0108/README.md)
// Which is an extension of [CIP-100](https://github.com/cardano-foundation/CIPs/tree/master/CIP-0100)
// That classifies `body` parameter of the metadata
export type SharedGovernanceActionFieldSchema = {
  title: FieldSchema;
  abstract: FieldSchema;
  motivation: FieldSchema;
  rationale: FieldSchema;
};

export type TreasuryGovernanceActionFieldSchema = Partial<{
  receivingAddress: FieldSchema;
  amount: FieldSchema;
}>;
export type NewCommitteeActionFieldSchema = Partial<{
  prevGovernanceActionHash: FieldSchema;
  prevGovernanceActionIndex: FieldSchema;
  numerator: FieldSchema;
  denominator: FieldSchema;
  newCommitteeHash: FieldSchema;
  newCommitteeExpiryEpoch: FieldSchema;
  removeCommitteeHash: FieldSchema;
}>;
export type HardForkInitiationActionFieldSchema = Partial<{
  prevGovernanceActionHash: FieldSchema;
  prevGovernanceActionIndex: FieldSchema;
  major: FieldSchema;
  minor: FieldSchema;
}>;
export type NewConstitutionActionFieldSchema = Partial<{
  prevGovernanceActionHash: FieldSchema;
  prevGovernanceActionIndex: FieldSchema;
  constitutionUrl: FieldSchema;
  constitutionHash: FieldSchema;
  scriptHash: FieldSchema;
}>;
export type ProtocolParameterActionFieldSchema = Partial<{
  prevGovernanceActionHash: FieldSchema;
  prevGovernanceActionIndex: FieldSchema;
  protocolParameters: FieldSchema;
}>;

export type GovernanceActionFieldSchemas =
  | SharedGovernanceActionFieldSchema &
      TreasuryGovernanceActionFieldSchema &
      NewCommitteeActionFieldSchema &
      HardForkInitiationActionFieldSchema &
      NewConstitutionActionFieldSchema &
      ProtocolParameterActionFieldSchema;

export type GovernanceActionFields = Record<
  | GovernanceActionType.InfoAction
  | GovernanceActionType.TreasuryWithdrawals
  | GovernanceActionType.NoConfidence
  | GovernanceActionType.NewCommittee
  | GovernanceActionType.NewConstitution
  | GovernanceActionType.HardForkInitiation
  | GovernanceActionType.ParameterChange,
  GovernanceActionFieldSchemas
>;
