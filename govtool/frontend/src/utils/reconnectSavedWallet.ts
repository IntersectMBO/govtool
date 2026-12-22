// Reconnects the wallet saved from an earlier visit. When that fails, enable in
// useCardano has already disconnected the wallet, told the user why and sent
// anything but an expected refusal to Sentry, then rethrows; left unhandled,
// that rejection would reach Sentry again, refusals included.
export const reconnectSavedWallet = async (
  enable: (walletName: string) => Promise<unknown>,
  walletName: string,
): Promise<void> => {
  try {
    await enable(walletName);
  } catch {
    // Already shown to the user, and reported unless expected.
  }
};
