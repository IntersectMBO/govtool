import { describe, expect, it } from "vitest";

import { encodeCIP129Identifier } from "../cip129identifier";
import {
  expiryEpochRange,
  expiryEpochValidation,
  newMemberValidation,
  quorumNumeratorValidation,
  removedMemberValidation,
  wholeNumberValidation,
} from "../committeeChangeValidation";

const member = (header: string) =>
  encodeCIP129Identifier({ txID: header + "a1".repeat(28), bech32Prefix: "cc_cold" });
const key = member("12");
const script = member("13");

describe("wholeNumberValidation", () => {
  it.each(["1", " 2 ", "999999999"])("takes %j", (value) => {
    expect(wholeNumberValidation(value)).toBe(true);
  });

  it.each([undefined, "", " ", "0", "-1", "1.5", "1,5", "1e3", "0x2", "1000000000"])(
    "refuses %j",
    (value) => {
      expect(wholeNumberValidation(value)).toMatch(/whole number/);
    },
  );
});

describe("quorumNumeratorValidation", () => {
  it("takes a quorum of up to the whole committee", () => {
    expect(quorumNumeratorValidation("2", { denominator: "3" })).toBe(true);
    expect(quorumNumeratorValidation("3", { denominator: "3" })).toBe(true);
    expect(quorumNumeratorValidation("9", { denominator: " 10 " })).toBe(true);
  });

  it("waits for a denominator before it compares", () => {
    expect(quorumNumeratorValidation("2", {})).toBe(true);
    expect(quorumNumeratorValidation("2", { denominator: " " })).toBe(true);
    expect(quorumNumeratorValidation("2", { denominator: "x" })).toBe(true);
  });

  it("refuses more than the whole committee, by value and not by text", () => {
    expect(quorumNumeratorValidation("4", { denominator: "3" })).toMatch(/no higher/);
    expect(quorumNumeratorValidation("10", { denominator: "9" })).toMatch(/no higher/);
    expect(quorumNumeratorValidation("1.5", { denominator: "2" })).toMatch(/whole number/);
  });
});

describe("expiryEpochRange", () => {
  const params = { epoch_no: 600, gov_action_lifetime: 6, committee_max_term_length: 146 };

  it("runs from the next epoch to the longest term an approval could still allow", () => {
    expect(expiryEpochRange(params)).toEqual({ first: 601, last: 753 });
  });

  it("limits nothing it does not know", () => {
    const unknown = { first: undefined, last: undefined };
    const noLast = { first: 601, last: undefined };
    expect(expiryEpochRange(undefined)).toEqual(unknown);
    expect(expiryEpochRange({ ...params, epoch_no: null })).toEqual(unknown);
    expect(expiryEpochRange({ ...params, committee_max_term_length: null })).toEqual(noLast);
    expect(expiryEpochRange({ ...params, gov_action_lifetime: null })).toEqual(noLast);
  });
});

describe("a member to add", () => {
  it("may be left out, epoch and all", () => {
    expect(newMemberValidation(undefined, {})).toBe(true);
    expect(newMemberValidation(" ", { newCommitteeExpiryEpoch: "" })).toBe(true);
    expect(expiryEpochValidation(undefined, {})).toBe(true);
    expect(expiryEpochValidation("", { newCommitteeHash: " " })).toBe(true);
  });

  it("needs its ID and its epoch together", () => {
    expect(newMemberValidation("", { newCommitteeExpiryEpoch: "700" })).toMatch(/member/);
    expect(expiryEpochValidation("", { newCommitteeHash: key })).toMatch(/term ends/);
    expect(newMemberValidation(key, { newCommitteeExpiryEpoch: "700" })).toBe(true);
    expect(expiryEpochValidation("700", { newCommitteeHash: key })).toBe(true);
  });

  it("takes only a cold credential ID and a whole epoch", () => {
    expect(newMemberValidation("a1".repeat(28), {})).toMatch(/cc_cold1/);
    expect(expiryEpochValidation("700.5", { newCommitteeHash: key })).toMatch(/whole number/);
  });
});

describe("a member to remove", () => {
  it("may be left out", () => {
    expect(removedMemberValidation(undefined, { newCommitteeHash: key })).toBe(true);
  });

  it("takes only a cold credential ID", () => {
    expect(removedMemberValidation(script, {})).toBe(true);
    expect(removedMemberValidation("a1".repeat(28), {})).toMatch(/cc_cold1/);
  });

  it("cannot be the member being added, though a key and a script can share a hash", () => {
    expect(removedMemberValidation(key.toUpperCase(), { newCommitteeHash: ` ${key}` })).toMatch(
      /being added/,
    );
    expect(removedMemberValidation(script, { newCommitteeHash: key })).toBe(true);
  });
});
