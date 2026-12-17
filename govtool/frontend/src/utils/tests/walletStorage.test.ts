import { beforeEach, describe, expect, it } from "vitest";

import { saveRecentSearch } from "../globalSearch";
import { DEFAULT_PREFERENCES, emptyStore, savePreferences, saveStore } from "../notifications";
import { clearWalletStorage, WALLET_STORAGE_PREFIXES } from "../walletStorage";

describe("clearWalletStorage", () => {
  beforeEach(() => localStorage.clear());

  it("removes what this browser keeps about any wallet, and nothing else", () => {
    ["e1aa", "e1bb"].forEach((stakeKey) => {
      saveStore(stakeKey, emptyStore("2026-12-01T00:00:00Z"));
      savePreferences(stakeKey, DEFAULT_PREFERENCES);
    });
    localStorage.setItem(`${WALLET_STORAGE_PREFIXES.dRepWelcomeDismissed}drep1abc`, "1");
    saveRecentSearch({ query: "treasury", kind: "keyword" });
    localStorage.setItem("pending_transaction_e1aa", "{}");
    localStorage.setItem("list_view:/dreps", "{}");

    clearWalletStorage();

    expect(Object.keys(localStorage).sort()).toEqual([
      "list_view:/dreps",
      "pending_transaction_e1aa",
    ]);
  });
});
