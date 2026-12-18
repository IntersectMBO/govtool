// Reconnects the wallet saved from an earlier visit. When the wallet refuses
// (wrong network, a cancelled prompt, no account set), the enable wrapper in
// useCardano has already disconnected it and told the user why, then rethrows;
// left unhandled, that rejection only reaches Sentry as noise.
export const reconnectSavedWallet = async (
  enable: (walletName: string) => Promise<unknown>,
  walletName: string,
): Promise<void> => {
  try {
    await enable(walletName);
  } catch {
    // Already shown to the user.
  }
};
