// What GovTool keeps in this browser about a wallet, besides the wallet's name
// and stake key (context/wallet.tsx): notification state and settings
// (utils/notifications.ts, per stake key), the DRep dashboard's dismissed
// welcome (per DRep id) and the global search's recent searches.
export const WALLET_STORAGE_PREFIXES = {
  notifications: "govtool_notifications_",
  notificationPreferences: "govtool_notification_prefs_",
  dRepWelcomeDismissed: "govtool_drep_welcome_dismissed_",
} as const;

export const RECENT_SEARCHES_KEY = "govtool_recent_searches";

/**
 * Removes all of it, for every wallet that used this browser, so the next
 * person at a shared computer cannot read it after a disconnect.
 */
export const clearWalletStorage = () => {
  try {
    const prefixes = Object.values(WALLET_STORAGE_PREFIXES);
    Object.keys(localStorage)
      .filter(
        (key) => key === RECENT_SEARCHES_KEY || prefixes.some((prefix) => key.startsWith(prefix)),
      )
      .forEach((key) => localStorage.removeItem(key));
  } catch {
    // Storage blocked: there is nothing to clear.
  }
};
