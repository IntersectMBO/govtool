/** How long "waiting" lasts before the Confirm step says it is taking longer. */
export const TAKING_LONGER_AFTER_MS = 60_000;

export type RegistrationProgress = "waiting" | "takingLonger" | "confirmed" | "notConfirmed";

/**
 * What a submitted DRep registration's Confirm step shows. The
 * pending-transaction context clears the registration once the voter info
 * shows it, or gives up after a few minutes; the voter info keeps reading for
 * a while after that, so a late registration still turns "confirmed".
 */
export const registrationProgress = ({
  isPending,
  isRegistered,
  waitedMs,
}: {
  /** This registration is still the wallet's pending transaction. */
  isPending: boolean;
  /** The voter info shows the wallet registered as a DRep. */
  isRegistered: boolean;
  /** Time since the transaction was submitted. */
  waitedMs: number;
}): RegistrationProgress => {
  if (isRegistered) return "confirmed";
  if (isPending) return waitedMs > TAKING_LONGER_AFTER_MS ? "takingLonger" : "waiting";
  return "notConfirmed";
};
