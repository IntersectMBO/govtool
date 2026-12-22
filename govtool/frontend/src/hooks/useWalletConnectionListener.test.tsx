import { renderHook } from "@testing-library/react";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { useWalletConnectionListener } from "./useWalletConnectionListener";

const disconnectWallet = vi.hoisted(() => vi.fn());
vi.mock("@context", () => ({ useCardano: () => ({ disconnectWallet }) }));
vi.mock("@utils", () => ({ WALLET_LS_KEY: "wallet_data" }));

const storageEvent = (key: string, newValue: string | null) =>
  window.dispatchEvent(new StorageEvent("storage", { key, newValue }));

describe("useWalletConnectionListener", () => {
  beforeEach(() => disconnectWallet.mockReset());

  it("disconnects with another tab, leaving the stored data to that tab", () => {
    renderHook(() => useWalletConnectionListener());
    storageEvent("wallet_data_name", null);
    // The other tab cleared it if the user disconnected there; if its
    // connection only failed, the data stays.
    expect(disconnectWallet).toHaveBeenCalledWith({ keepStorage: true });
  });

  it("ignores every other change", () => {
    renderHook(() => useWalletConnectionListener());
    storageEvent("wallet_data_name", "eternl");
    storageEvent("something_else", null);
    expect(disconnectWallet).not.toHaveBeenCalled();
  });
});
