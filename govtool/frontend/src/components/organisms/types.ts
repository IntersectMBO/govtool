import { Dispatch, SetStateAction } from "react";
import type { NavEntry } from "./topNavItems";

export type DrawerMobileProps = {
  isDrawerOpen: boolean;
  setIsDrawerOpen: Dispatch<SetStateAction<boolean>>;
  isConnectButton: boolean;
  isConnected: boolean;
  navEntries: NavEntry[];
  onConnect: () => void;
  /** In a wallet flow: called with the link's path instead of following it. */
  onNavigateAway?: (to?: string) => void;
};
