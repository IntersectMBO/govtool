import i18n from "@/i18n";
import { GOVERNANCE_ACTION_FIELDS } from "@/consts/governanceAction/fields";
import { GovernanceActionType } from "@/types/governanceAction";
import { adaAmountValidation, adaToLovelace, formatAdaAmount } from "..";

describe("adaToLovelace", () => {
  it.each([
    ["1000", "1000000000"],
    ["1.5", "1500000"],
    ["0.000001", "1"],
    ["9000000", "9000000000000"],
    ["007.25", "7250000"],
    [" 12 ", "12000000"],
    // The forum stores its amounts as numbers.
    [929, "929000000"],
    [1.005, "1005000"],
  ])("reads %s ada as %s lovelace", (ada, lovelace) => {
    expect(adaToLovelace(ada)).toBe(lovelace);
  });

  it.each(["1.0000001", "1,5", "1,000", "-1", "abc", "", "1e6", "."])(
    "refuses %s rather than guessing",
    (ada) => {
      expect(() => adaToLovelace(ada)).toThrow();
    },
  );
});

describe("adaAmountValidation", () => {
  const message = i18n.t("createGovernanceAction.fields.validations.adaAmount");

  it.each(["1000", "1.5", "0.000001", "45000000000"])("accepts %s", (ada) => {
    expect(adaAmountValidation(ada)).toBe(true);
  });

  it.each(["1.0000001", "1,5", "1,000", "-1", "abc", "0", "0.0", "45000000000.000001", "1e6"])(
    "refuses %s",
    (ada) => {
      expect(adaAmountValidation(ada)).toBe(message);
    },
  );

  it("is the treasury withdrawal amount's check", () => {
    const { amount } = GOVERNANCE_ACTION_FIELDS[GovernanceActionType.TreasuryWithdrawals];
    expect(amount?.rules?.validate).toBe(adaAmountValidation);
  });

  it("keeps amount-input as the field's test id, whatever its label says", () => {
    const { amount } = GOVERNANCE_ACTION_FIELDS[GovernanceActionType.TreasuryWithdrawals];
    expect(amount?.testId).toBe("amount");
  });
});

describe("formatAdaAmount", () => {
  it.each([
    ["9000000", "₳ 9,000,000"],
    ["1000.5", "₳ 1,000.5"],
    ["0.000001", "₳ 0.000001"],
    ["007", "₳ 7"],
  ])("shows %s as %s", (ada, shown) => {
    expect(formatAdaAmount(ada)).toBe(shown);
  });

  it("shows text it cannot read as it is", () => {
    expect(formatAdaAmount("abc")).toBe("abc");
  });
});
