import { useEffect } from "react";
import { useCardano } from "@context";
import { WALLET_LS_KEY } from "@utils";

export const useWalletConnectionListener = () => {
  const { disconnectWallet } = useCardano();

  useEffect(() => {
    const handleStorageChange = (event: StorageEvent) => {
      if (event.key === `${WALLET_LS_KEY}_name` && event.newValue === null) {
        // The other tab cleared the stored data if the user disconnected
        // there. If its connection only failed, the data stays.
        disconnectWallet({ keepStorage: true });
      }
    };

    window.addEventListener("storage", handleStorageChange);

    return () => {
      window.removeEventListener("storage", handleStorageChange);
    };
  }, []);
};
