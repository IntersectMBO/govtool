import I18n from "@/i18n";

/** Whole ada, then up to six decimals after a dot: one lovelace is 0.000001 ada. */
const ADA_AMOUNT = /^(\d+)(?:\.(\d{1,6}))?$/;

/** ada's total supply, which no treasury withdrawal can exceed. */
const MAX_SUPPLY_LOVELACE = BigInt("45000000000000000");

/**
 * The lovelace string of an amount in ada, typed or as the forum stores it (a
 * number), worked out on the digits so no float rounding reaches the ledger.
 * Throws on anything else, a comma included: "1,000" could mean one thousand
 * or one.
 */
export const adaToLovelace = (ada: string | number): string => {
  const match = ADA_AMOUNT.exec(String(ada).trim());
  if (!match) throw new Error(`Invalid ada amount: ${ada}`);
  const lovelace = `${match[1]}${(match[2] ?? "").padEnd(6, "0")}`;
  return lovelace.replace(/^0+(?=\d)/, "");
};

/** A form check for an ada amount above 0 and within ada's supply. */
export const adaAmountValidation = (value: string): string | true => {
  let lovelace: bigint;
  try {
    lovelace = BigInt(adaToLovelace(value));
  } catch {
    return I18n.t("createGovernanceAction.fields.validations.adaAmount");
  }
  if (lovelace <= BigInt(0) || lovelace > MAX_SUPPLY_LOVELACE) {
    return I18n.t("createGovernanceAction.fields.validations.adaAmount");
  }
  return true;
};

/** An amount typed in ada as the review shows it: "9000000" is "₳ 9,000,000". */
export const formatAdaAmount = (ada: string): string => {
  const match = ADA_AMOUNT.exec(ada.trim());
  if (!match) return ada;
  const whole = match[1]
    .replace(/^0+(?=\d)/, "")
    .replace(/\B(?=(\d{3})+(?!\d))/g, ",");
  return `₳ ${whole}${match[2] ? `.${match[2]}` : ""}`;
};
