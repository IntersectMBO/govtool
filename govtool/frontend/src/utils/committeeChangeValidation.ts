import I18n from "@/i18n";
import { EpochParams } from "@/models";
import { decodeColdCredential } from "./coldCredential";

// The Committee Change form's checks. A member to add (an ID and the epoch its
// term ends) and a member to remove are both optional.

type CommitteeChangeValues = {
  denominator?: string;
  newCommitteeHash?: string;
  newCommitteeExpiryEpoch?: string;
};

const message = (key: string, values?: { epoch: number }) =>
  I18n.t(`createGovernanceAction.fields.validations.${key}`, values);

export const wholeNumberValidation = (value?: string): string | true => {
  const isWhole = /^\d{1,9}$/.test(value?.trim() ?? "") && Number(value) > 0;
  return isWhole || message("wholeNumber");
};

/** The ledger takes a quorum of at most 1. */
export const quorumNumeratorValidation = (
  value: string,
  { denominator }: CommitteeChangeValues,
): string | true => {
  if (denominator?.trim() && Number(value) > Number(denominator)) {
    return message("quorumAboveOne");
  }
  return wholeNumberValidation(value);
};

export const newMemberValidation = (
  value: string | undefined,
  { newCommitteeExpiryEpoch }: CommitteeChangeValues,
): string | true => {
  if (!value?.trim()) {
    return newCommitteeExpiryEpoch?.trim() ? message("memberMissing") : true;
  }
  return !!decodeColdCredential(value) || message("coldCredential");
};

export const expiryEpochValidation = (
  value: string | undefined,
  { newCommitteeHash }: CommitteeChangeValues,
): string | true => {
  if (!value?.trim()) {
    return newCommitteeHash?.trim() ? message("expiryEpochMissing") : true;
  }
  return wholeNumberValidation(value);
};

/**
 * The epochs a new member's term can end in. The ledger refuses an action with
 * one that has started, and never ratifies one with a term above its limit. It
 * counts that limit from the epoch it ratifies in, which is at most the one
 * after the action's last voting epoch.
 */
export const expiryEpochRange = (
  params:
    | Pick<
        EpochParams,
        "committee_max_term_length" | "epoch_no" | "gov_action_lifetime"
      >
    | undefined,
): { first?: number; last?: number } => {
  const {
    committee_max_term_length: maxTerm,
    epoch_no: epoch,
    gov_action_lifetime: lifetime,
  } = params ?? {};
  if (epoch == null) return { first: undefined, last: undefined };
  return {
    first: epoch + 1,
    last:
      maxTerm == null || lifetime == null
        ? undefined
        : epoch + lifetime + 1 + maxTerm,
  };
};

/** An expiry epoch the user has to change: every try fails the same way. */
export class ExpiryEpochProblem extends Error {}

/** What is wrong with an entered expiry epoch in the epoch `params` are of. */
export const expiryEpochProblem = (
  value: string | undefined,
  params: Parameters<typeof expiryEpochRange>[0],
): string | undefined => {
  const { first, last } = expiryEpochRange(params);
  if (!value?.trim() || first === undefined) return undefined;
  if (Number(value) < first) {
    return message("expiryEpochStarted", { epoch: first - 1 });
  }
  return last !== undefined && Number(value) > last
    ? message("expiryEpochTooLate", { epoch: last })
    : undefined;
};

/** The ledger refuses a change that adds and removes the same member. */
export const removedMemberValidation = (
  value: string | undefined,
  { newCommitteeHash }: CommitteeChangeValues,
): string | true => {
  if (!value?.trim()) return true;
  const removed = decodeColdCredential(value);
  if (!removed) return message("coldCredential");
  const added = decodeColdCredential(newCommitteeHash ?? "");
  return added?.hash === removed.hash && added.isScript === removed.isScript
    ? message("memberAddedAndRemoved")
    : true;
};
