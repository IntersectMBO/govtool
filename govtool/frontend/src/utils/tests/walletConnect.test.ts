import { describe, expect, it } from "vitest";

import en from "@/i18n/locales/en.json";
import { classifyWalletError, isExpectedWalletError, networkLabel } from "../walletConnect";

describe("classifyWalletError", () => {
  it("reads the network mismatch message", () => {
    expect(
      classifyWalletError(
        "Error: You are trying to connect with a wallet connected to testnet. Please adjust your wallet settings to connect to mainnet or select a different wallet.",
      ),
    ).toEqual({ kind: "network", walletNetwork: "testnet", requiredNetwork: "mainnet" });
  });

  it("knows a declined request", () => {
    ["user declined", "User rejected the request", "Refused", "user canceled connection"].forEach((text) =>
      expect(classifyWalletError(text).kind).toBe("declined"));
  });

  it("does not read maintenance as a declined request", () => {
    expect(classifyWalletError("Action canceled due to maintenance mode.").kind).toBe("generic");
  });

  it("knows a wallet without the needed extensions", () => {
    expect(classifyWalletError("Your wallet does not support CIP-30 extensions.").kind).toBe("unsupported");
    expect(classifyWalletError("Your wallet did not enable the needed CIP-95 functions during connection.").kind)
      .toBe("unsupported");
  });

  it("falls back to a generic failure", () => {
    expect(classifyWalletError("No addresses found")).toEqual({ kind: "generic" });
    expect(classifyWalletError(undefined)).toEqual({ kind: "generic" });
  });
});

describe("isExpectedWalletError", () => {
  it("expects refusals, account states and unsupported wallets", () => {
    [
      en.errors.tryingConnectTo
        .replace("{{networkFrom}}", "testnet")
        .replace("{{networkTo}}", "mainnet"),
      new Error(en.errors.noAddressesFound),
      new Error(en.errors.walletNoCIP30Support),
      new Error(en.errors.walletNoCIP30Nor90Support),
      new Error(en.errors.walletNoCIP90FunctionsEnabled),
      { code: -3, info: "no thanks" },
      { code: -4 },
      "user canceled connection",
      new Error("User Rejected"),
      "account changed",
      "no account set",
    ].forEach((cause) => expect(isExpectedWalletError(cause)).toBe(true));
  });

  it("does not expect bugs or wallet internal errors", () => {
    [
      new TypeError("Cannot read properties of undefined (reading 'cip95')"),
      { code: -2, info: "requestStakingCredHex is null" },
      new Error("Action canceled due to maintenance mode."),
      new Error("connection refused"),
      new Error('Permission denied to access property "enable"'),
      new Error("request rejected by the server"),
      undefined,
    ].forEach((cause) => expect(isExpectedWalletError(cause)).toBe(false));
  });
});

describe("networkLabel", () => {
  it("names each network", () => {
    expect(networkLabel("mainnet")).toBe("Cardano Mainnet");
    expect(networkLabel("preprod")).toBe("Cardano Preprod");
    expect(networkLabel("preview")).toBe("Cardano Preview");
    expect(networkLabel("sanchonet")).toBe("SanchoNet");
    expect(networkLabel("testnet")).toBe("Cardano Testnet");
  });
});
