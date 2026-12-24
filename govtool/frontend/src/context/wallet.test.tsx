import { act, renderHook, waitFor } from "@testing-library/react";
import * as CSL from "@emurgo/cardano-serialization-lib-asmjs";
import { blake2b } from "blakejs";
import {
  encodeMetadata,
  type MetadatumMap,
  type SurveyResponse,
} from "cip-179";

import { getEnactedProposalDetails } from "@services";
import { useDelegateTodRep } from "@/hooks/useDelegateToDrep";
import { COMPILED_GUARDRAIL_SCRIPT } from "@/consts/guardrailScript";
import { encodeCIP129Identifier } from "@/utils/cip129identifier";
import en from "@/i18n/locales/en.json";
import { CardanoProvider, useCardano } from "./wallet";

const mocks = vi.hoisted(() => ({
  storage: new Map<string, unknown>(),
  pending: vi.fn(() => false),
  update: vi.fn(),
  transactionStatus: vi.fn(async () => ({ transactionConfirmed: true })),
  walletErrorModal: vi.fn(),
  maintenance: vi.fn(),
  openModal: vi.fn(),
  setItem: vi.fn(),
  captureException: vi.fn(),
  useCardano: (() => undefined) as () => unknown,
  appContext: {
    epochParams: undefined as unknown,
    ensureEpochParams: vi.fn(async (): Promise<unknown> => undefined),
  },
}));
vi.mock("@/config/env", () => ({ env: { VITE_NETWORK_FLAG: "0" } }));
vi.mock("@utils", async () => ({
  generateAnchor: (
    await vi.importActual<typeof import("@/utils/generateAnchor")>("@/utils/generateAnchor")
  ).generateAnchor,
  setProtocolParameterUpdate: (
    await vi.importActual<typeof import("@/utils/setProtocolParameterUpdate")>("@/utils/setProtocolParameterUpdate")
  ).setProtocolParameterUpdate,
  PROTOCOL_PARAMS_KEY: "params",
  NETWORK_INFO_KEY: "network",
  WALLET_LS_KEY: "wallet",
  checkIsMaintenanceOn: mocks.maintenance,
  getItemFromLocalStorage: (key: string) => mocks.storage.get(key),
  setItemToLocalStorage: (key: string, value: unknown) => {
    mocks.setItem(key);
    mocks.storage.set(key, value);
  },
  removeItemFromLocalStorage: (key: string) => mocks.storage.delete(key),
  getPubDRepID: async () => ({
    dRepID: key.to_public().hash().to_hex(),
    dRepKey: key.to_public().to_hex(),
  }),
}));
vi.mock("@hooks", () => ({
  useTranslation: () => ({ t: (key: string) => key }),
  useGetVoterInfo: () => ({ voter: undefined }),
  useWalletErrorModal: () => mocks.walletErrorModal,
}));
vi.mock("@services", () => ({
  getEnactedProposalDetails: vi.fn().mockResolvedValue(null),
  getTransactionStatus: mocks.transactionStatus,
}));
vi.mock("@consts", async () => ({
  PATHS: { home: "/" },
  ...(await vi.importActual<typeof import("@/consts/guardrailScript")>("@/consts/guardrailScript")),
}));
vi.mock(".", () => ({
  useAppContext: () => ({ networkName: "Preview", ...mocks.appContext }),
  useModal: () => ({ openModal: mocks.openModal, closeModal: vi.fn() }),
  useSnackbar: () => ({ addSuccessAlert: vi.fn() }),
  useCardano: () => mocks.useCardano(),
}));
vi.mock("react-router", () => ({ useNavigate: () => vi.fn() }));
vi.mock("./pendingTransaction", () => ({
  usePendingTransaction: () => ({
    isPendingTransaction: mocks.pending,
    updateTransaction: mocks.update,
    pendingTransaction: {},
  }),
}));
vi.mock("@sentry/react", () => ({
  addBreadcrumb: vi.fn(),
  setTag: vi.fn(),
  captureException: mocks.captureException,
}));

// Public deterministic test key and fabricated UTxO; never use on a live network.
const key = CSL.PrivateKey.from_normal_bytes(new Uint8Array(32).fill(7));
const credential = CSL.Credential.from_keyhash(key.to_public().hash());
const address = CSL.BaseAddress.new(0, credential, credential).to_address();
const rewardAddress = CSL.RewardAddress.new(0, credential).to_address();
const utxo = CSL.TransactionUnspentOutput.new(
  CSL.TransactionInput.new(CSL.TransactionHash.from_hex("33".repeat(32)), 0),
  CSL.TransactionOutput.new(
    address,
    CSL.Value.new(CSL.BigNum.from_str("5000000000")),
  ),
);
const actionHash = "44".repeat(32);
const response: SurveyResponse = {
  specVersion: 5,
  surveyRef: { txId: new Uint8Array(32), index: 1 },
  role: 0,
  credential: { type: "key", keyHash: key.to_public().hash().to_bytes() },
  answers: {
    type: "public",
    answers: [{ type: "singleChoice", questionIndex: 0, optionIndex: 0 }],
  },
};
const metadata = (value: SurveyResponse): MetadatumMap => {
  const encoded = encodeMetadata({ type: "responses", responses: [value] });
  if (!(encoded instanceof Map)) throw new Error("Expected metadata map");
  return encoded;
};

mocks.useCardano = useCardano;

const connect = async ({ registered = true } = {}) => {
  let unsigned: CSL.Transaction | undefined;
  let signed: CSL.Transaction | undefined;
  const api = {
    getChangeAddress: async () => address.to_hex(),
    getUsedAddresses: async () => [address.to_hex()],
    getUnusedAddresses: async () => [],
    getExtensions: async () => [{ cip: 95 }],
    getNetworkId: async () => 0,
    getUtxos: async () => [utxo.to_hex()],
    getRewardAddresses: vi.fn(async () => [rewardAddress.to_hex()]),
    cip95: {
      getRegisteredPubStakeKeys: vi.fn(async () => (
        registered ? [key.to_public().to_hex()] : []
      )),
      getUnregisteredPubStakeKeys: async () => (
        registered ? [] : [key.to_public().to_hex()]
      ),
    },
    signTx: vi.fn(async (hex: string, partial: boolean) => {
      expect(partial).toBe(true);
      unsigned = CSL.Transaction.from_hex(hex);
      const hash = CSL.TransactionHash.from_bytes(
        blake2b(unsigned.body().to_bytes(), undefined, 32),
      );
      const witnesses = CSL.TransactionWitnessSet.new();
      const vkeys = CSL.Vkeywitnesses.new();
      vkeys.add(CSL.make_vkey_witness(hash, key));
      witnesses.set_vkeys(vkeys);
      return witnesses.to_hex();
    }),
    submitTx: vi.fn(async (hex: string) => {
      signed = CSL.Transaction.from_hex(hex);
      return "55".repeat(32);
    }),
  };
  vi.stubGlobal("cardano", {
    fixture: {
      supportedExtensions: [{ cip: 95 }],
      enable: async () => api,
      isEnabled: async () => true,
    },
  });
  // The delegation hook reads the same provider through the mocked context.
  const hook = renderHook(
    () => ({ ...useCardano(), delegation: useDelegateTodRep() }),
    { wrapper: CardanoProvider },
  );
  await act(async () => {
    await hook.result.current.enable("fixture");
  });
  expect(hook.result.current.isEnabled).toBe(true);
  return {
    hook,
    api,
    transactions: () => {
      if (!unsigned || !signed)
        throw new Error("Expected signTx and submitTx calls");
      return { unsigned, signed };
    },
  };
};

const params = {
  min_fee_a: 44,
  min_fee_b: 155381,
  pool_deposit: 500000000,
  key_deposit: 2000000,
  coins_per_utxo_size: 4310,
  max_val_size: 5000,
  max_tx_size: 16384,
};

beforeEach(() => {
  vi.clearAllMocks();
  mocks.pending.mockReturnValue(false);
  mocks.transactionStatus.mockResolvedValue({ transactionConfirmed: true });
  mocks.storage.clear();
  mocks.storage.set("network_fixture", true);
  mocks.appContext.epochParams = params;
  mocks.appContext.ensureEpochParams.mockResolvedValue(params);
  vi.spyOn(console, "log").mockImplementation(() => {});
});
afterEach(() => {
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

const checkSigned = (unsigned: CSL.Transaction, signed: CSL.Transaction) => {
  expect(signed.body().to_hex()).toBe(unsigned.body().to_hex());
  expect(signed.auxiliary_data()?.to_hex()).toBe(
    unsigned.auxiliary_data()?.to_hex(),
  );
  const auxiliary = signed.auxiliary_data();
  expect(signed.body().auxiliary_data_hash()?.to_hex()).toBe(
    auxiliary ? CSL.hash_auxiliary_data(auxiliary).to_hex() : undefined,
  );
  const witness = signed.witness_set().vkeys()!.get(0);
  expect(
    witness
      .vkey()
      .public_key()
      .verify(
        blake2b(signed.body().to_bytes(), undefined, 32),
        witness.signature(),
      ),
  ).toBe(true);
};

describe("wallet transaction submission", () => {
  it.each([
    ["ordinary vote", undefined],
    ["empty metadata", new Map()],
    ["public survey", metadata(response)],
    [
      "sealed survey",
      metadata({
        ...response,
        answers: { type: "sealed", ciphertext: new Uint8Array(97).fill(42) },
      }),
    ],
    ["unrelated metadata", new Map([[674n, "message"]])],
  ] as const)(
    "preserves body, metadata and witnesses for %s",
    async (_name, transactionMetadata) => {
      const wallet = await connect();
      const votingBuilder = await wallet.hook.result.current.buildVote(
        "yes",
        actionHash,
        2,
      );
      await act(async () => {
        await wallet.hook.result.current.buildSignSubmitConwayCertTx({
          votingBuilder,
          type: "vote",
          resourceId: "fixture",
          transactionMetadata,
        });
      });
      const { unsigned, signed } = wallet.transactions();
      expect(!!unsigned.auxiliary_data()).toBe(!!transactionMetadata?.size);
      checkSigned(unsigned, signed);
      const voter = CSL.Voter.new_drep_credential(credential);
      const action = CSL.GovernanceActionId.new(
        CSL.TransactionHash.from_hex(actionHash),
        2,
      );
      expect(
        signed.body().voting_procedures()?.get(voter, action)?.vote_kind(),
      ).toBe(1);
      expect(wallet.api.submitTx).toHaveBeenCalledTimes(1);
      expect(mocks.update).toHaveBeenCalledTimes(1);
    },
  );

  it("preserves a certificate transaction without auxiliary data", async () => {
    const wallet = await connect();
    const certBuilder = CSL.Certificate.new_stake_registration(
      CSL.StakeRegistration.new(credential),
    );
    await act(async () => {
      await wallet.hook.result.current.buildSignSubmitConwayCertTx({
        certBuilder,
        type: "registerAsDrep",
      });
    });
    const { unsigned, signed } = wallet.transactions();
    checkSigned(unsigned, signed);
    expect(signed.body().certs()?.get(0).to_hex()).toBe(certBuilder.to_hex());
    expect(signed.auxiliary_data()).toBeUndefined();
  });

  it("does not submit or mark a transaction pending when the wallet rejects signing", async () => {
    const wallet = await connect();
    wallet.api.signTx.mockRejectedValueOnce(new Error("User declined"));
    const votingBuilder = await wallet.hook.result.current.buildVote(
      "no",
      actionHash,
      2,
    );
    await expect(
      wallet.hook.result.current.buildSignSubmitConwayCertTx({
        votingBuilder,
        type: "vote",
        resourceId: "fixture",
        transactionMetadata: metadata(response),
      }),
    ).rejects.toThrow("User declined");
    expect(wallet.api.submitTx).not.toHaveBeenCalled();
    expect(mocks.update).not.toHaveBeenCalled();
  });

  it("preserves a governance-action proposal without survey metadata", async () => {
    const wallet = await connect();
    const govActionBuilder = CSL.VotingProposalBuilder.new();
    const proposal = CSL.VotingProposal.new(
      CSL.GovernanceAction.new_info_action(CSL.InfoAction.new()),
      CSL.Anchor.new(
        CSL.URL.new("https://example.com/action.jsonld"),
        CSL.AnchorDataHash.from_hex("66".repeat(32)),
      ),
      CSL.RewardAddress.new(0, credential),
      CSL.BigNum.from_str("1000000000"),
    );
    govActionBuilder.add(proposal);
    await act(async () => {
      await wallet.hook.result.current.buildSignSubmitConwayCertTx({
        govActionBuilder,
        type: "createGovAction",
      });
    });
    const { unsigned, signed } = wallet.transactions();
    checkSigned(unsigned, signed);
    expect(signed.body().voting_proposals()?.get(0).to_hex()).toBe(
      proposal.to_hex(),
    );
    expect(signed.auxiliary_data()).toBeUndefined();
  });
});

describe("stake key registration across delegations", () => {
  const connectDelegator = async (options?: { registered: boolean }) => {
    const wallet = await connect(options);
    const delegate = async (target: string) => {
      await act(async () => {
        await wallet.hook.result.current.delegation.delegate(target);
      });
    };
    return { ...wallet, delegate };
  };
  const registrations = (hex: string) => {
    const certs = CSL.Transaction.from_hex(hex).body().certs();
    let count = 0;
    for (let i = 0; i < (certs?.len() ?? 0); i++) {
      if (certs?.get(i).as_stake_registration()) count++;
    }
    return count;
  };
  const submitted = (api: Awaited<ReturnType<typeof connect>>["api"]) =>
    api.submitTx.mock.calls.map(([hex]) => registrations(hex));

  it("registers an unregistered key once, then delegates without registering again", async () => {
    const wallet = await connectDelegator({ registered: false });
    await wallet.delegate("abstain");
    // The wallet's CIP-95 list still lags after the first transaction.
    await wallet.delegate("no_confidence");
    await wallet.delegate(key.to_public().hash().to_hex());

    expect(mocks.walletErrorModal).not.toHaveBeenCalled();
    expect(submitted(wallet.api)).toEqual([1, 0, 0]);
    expect(wallet.hook.result.current.isStakeKeyRegistered()).toBe(true);
  });

  it("registers again when the registering transaction never confirmed", async () => {
    mocks.transactionStatus.mockResolvedValue({ transactionConfirmed: false });
    const wallet = await connectDelegator({ registered: false });
    await wallet.delegate("abstain");
    await waitFor(() =>
      expect(wallet.hook.result.current.isStakeKeyRegistered()).toBe(false),
    );
    await wallet.delegate("abstain");

    expect(submitted(wallet.api)).toEqual([1, 1]);
  });

  it("never registers a key the wallet reports as registered", async () => {
    const wallet = await connectDelegator({ registered: true });
    await wallet.delegate("abstain");
    await wallet.delegate("no_confidence");

    expect(mocks.walletErrorModal).not.toHaveBeenCalled();
    expect(submitted(wallet.api)).toEqual([0, 0]);
    expect(mocks.transactionStatus).not.toHaveBeenCalled();
  });
});

describe("delegating to a DRep by its hash", () => {
  // A key DRep and a script DRep can share these 28 bytes; only the kind
  // tells them apart.
  const hash = "ab".repeat(28);
  const delegatedDRep = (hex: string) => {
    const certs = CSL.Transaction.from_hex(hex).body().certs();
    for (let i = 0; i < (certs?.len() ?? 0); i++) {
      const delegation = certs?.get(i).as_vote_delegation();
      if (delegation) return delegation.drep();
    }
    throw new Error("No vote delegation certificate");
  };

  it.each([
    ["a key-hash DRep", false, CSL.DRepKind.KeyHash],
    ["a script-hash DRep", true, CSL.DRepKind.ScriptHash],
  ] as const)("signs %s", async (_name, isScriptBased, kind) => {
    const wallet = await connect({ registered: true });
    await act(async () => {
      await wallet.hook.result.current.delegation.delegate(hash, { isScriptBased });
    });

    expect(mocks.walletErrorModal).not.toHaveBeenCalled();
    const dRep = delegatedDRep(wallet.api.submitTx.mock.calls[0][0]);
    expect(dRep.kind()).toBe(kind);
    expect(
      (isScriptBased ? dRep.to_script_hash() : dRep.to_key_hash())?.to_hex(),
    ).toBe(hash);
  });
});

describe("a wallet that fails to connect", () => {
  const connectFailing = async (enable: () => Promise<unknown>) => {
    vi.spyOn(console, "error").mockImplementation(() => {});
    vi.stubGlobal("cardano", {
      fixture: { supportedExtensions: [{ cip: 95 }], enable },
    });
    const { result } = renderHook(() => useCardano(), {
      wrapper: CardanoProvider,
    });
    let error: unknown;
    await act(async () => {
      error = await result.current.enable("fixture").catch((e) => e);
    });
    return { result, error };
  };
  const shownMessage = () => mocks.openModal.mock.lastCall?.[0].state.message;

  it.each([
    ["a refusal", { code: -3, info: "no thanks" }, "no thanks"],
    ["a changed account", { code: -4, info: "account changed" }, "account changed"],
    ["a cancelled prompt", new Error("user canceled connection"), "user canceled connection"],
  ])("shows %s without reporting it", async (_name, reason, message) => {
    await connectFailing(() => Promise.reject(reason));
    expect(shownMessage()).toBe(message);
    expect(mocks.captureException).not.toHaveBeenCalled();
  });

  it("does not report a wallet on the wrong network", async () => {
    await connectFailing(async () => ({
      getChangeAddress: async () => address.to_hex(),
      getUsedAddresses: async () => [address.to_hex()],
      getExtensions: async () => [{ cip: 95 }],
      getNetworkId: () => Promise.reject(new Error(
        en.errors.tryingConnectTo
          .replace("{{networkFrom}}", "testnet")
          .replace("{{networkTo}}", "mainnet"),
      )),
    }));
    expect(mocks.captureException).not.toHaveBeenCalled();
  });

  it("shows and reports a bug once, even one that names CIP-95", async () => {
    const bug = new TypeError("Cannot read properties of undefined (reading 'cip95')");
    const { result } = await connectFailing(() => Promise.reject(bug));
    expect(shownMessage()).toBe(bug.message);
    expect(mocks.captureException).toHaveBeenCalledExactlyOnceWith(bug);
    expect(result.current.isEnableLoading).toBeNull();
  });

  it("explains and reports a failed maintenance check, and lets the user try again", async () => {
    const failure = new Error("Action canceled due to maintenance mode.");
    mocks.maintenance.mockRejectedValueOnce(failure);
    const { result } = await connectFailing(async () => ({}));
    expect(shownMessage()).toBe(failure.message);
    expect(mocks.captureException).toHaveBeenCalledExactlyOnceWith(failure);
    expect(result.current.isEnableLoading).toBeNull();
  });
});

describe("a wallet that connected", () => {
  it("stays connected when the network notice cannot be saved", async () => {
    const quota = new Error("QuotaExceededError");
    mocks.storage.delete("network_fixture");
    mocks.setItem.mockImplementation((storageKey: string) => {
      if (storageKey === "network_fixture") throw quota;
    });
    const wallet = await connect();
    expect(wallet.hook.result.current.isEnabled).toBe(true);
    expect(mocks.openModal).not.toHaveBeenCalledWith(
      expect.objectContaining({
        state: expect.objectContaining({ dataTestId: "wallet-connection-error-modal" }),
      }),
    );
    expect(mocks.captureException).toHaveBeenCalledExactlyOnceWith(quota);
    mocks.setItem.mockReset();
  });
});

describe("a transaction with nothing to submit", () => {
  it("is refused before the wallet signs, even with an unregistered stake key", async () => {
    const wallet = await connect({ registered: false });
    await expect(
      act(() =>
        wallet.hook.result.current.buildSignSubmitConwayCertTx({
          type: "createGovAction",
        })),
    ).rejects.toThrow("errors.appCannotCreateTransaction");

    expect(wallet.api.signTx).not.toHaveBeenCalled();
    expect(wallet.api.submitTx).not.toHaveBeenCalled();
    expect(mocks.update).not.toHaveBeenCalled();
  });

  it("stops at a governance action builder that failed, before the wallet signs", async () => {
    const wallet = await connect();
    // A locked wallet refuses its reward address, so no proposal can be made.
    Object.assign(wallet.api, {
      getRewardAddresses: vi.fn(async () => {
        throw new Error("Wallet is locked");
      }),
    });
    const { current } = wallet.hook.result;
    // What the create form does: build, then submit what was built.
    await expect(
      act(async () => {
        const govActionBuilder = await current.buildNewInfoGovernanceAction({
          hash: "ab".repeat(32),
          url: "https://example.com/action.jsonld",
        });
        await current.buildSignSubmitConwayCertTx({
          govActionBuilder,
          type: "createGovAction",
        });
      }),
    ).rejects.toThrow("Wallet is locked");

    expect(wallet.api.signTx).not.toHaveBeenCalled();
    expect(wallet.api.submitTx).not.toHaveBeenCalled();
    expect(mocks.update).not.toHaveBeenCalled();
  });
});

describe("wallet disconnect", () => {
  it("clears what the browser kept about the wallet, whatever starts the disconnect", async () => {
    const wallet = await connect();
    localStorage.setItem("govtool_notifications_e1ab", "{}");
    localStorage.setItem("govtool_recent_searches", "[]");
    localStorage.setItem("list_view:/dreps", "{}");
    await act(async () => {
      await wallet.hook.result.current.disconnectWallet();
    });
    expect(localStorage.getItem("govtool_notifications_e1ab")).toBeNull();
    expect(localStorage.getItem("govtool_recent_searches")).toBeNull();
    expect(localStorage.getItem("list_view:/dreps")).toBe("{}");
    localStorage.clear();
  });

  it("keeps it when a connection fails", async () => {
    localStorage.setItem("govtool_notification_prefs_e1ab", "{}");
    vi.stubGlobal("cardano", {
      fixture: {
        supportedExtensions: [{ cip: 95 }],
        enable: async () => {
          throw Object.assign(new Error("refused"), { info: "User declined" });
        },
      },
    });
    const { result } = renderHook(() => useCardano(), { wrapper: CardanoProvider });
    await act(async () => {
      await expect(result.current.enable("fixture")).rejects.toMatchObject({ status: "ERROR" });
    });
    expect(result.current.isEnabled).toBe(false);
    expect(localStorage.getItem("govtool_notification_prefs_e1ab")).toBe("{}");
    localStorage.clear();
  });

  it("clears the DRep identity so the next wallet cannot inherit it", async () => {
    const wallet = await connect();
    expect(wallet.hook.result.current.dRepID).toBe(
      key.to_public().hash().to_hex(),
    );
    await act(async () => {
      await wallet.hook.result.current.disconnectWallet();
    });
    expect(wallet.hook.result.current.isEnabled).toBe(false);
    expect(wallet.hook.result.current.dRepID).toBe("");
    expect(wallet.hook.result.current.pubDRepKey).toBe("");
  });
});

describe("protocol parameters on a first visit", () => {
  const vote = async (wallet: Awaited<ReturnType<typeof connect>>) => {
    const votingBuilder = await wallet.hook.result.current.buildVote(
      "yes",
      actionHash,
      2,
    );
    await act(async () => {
      await wallet.hook.result.current.buildSignSubmitConwayCertTx({
        votingBuilder,
        type: "vote",
        resourceId: "fixture",
      });
    });
  };

  it("builds once the params arrive from the app context after mount", async () => {
    // Empty localStorage and a bootstrap fetch that has not landed yet.
    mocks.appContext.epochParams = undefined;
    mocks.appContext.ensureEpochParams.mockReturnValue(new Promise(() => {}));
    const wallet = await connect();

    mocks.appContext.epochParams = params;
    wallet.hook.rerender();
    await vote(wallet);

    checkSigned(wallet.transactions().unsigned, wallet.transactions().signed);
    expect(mocks.appContext.ensureEpochParams).not.toHaveBeenCalled();
    expect(wallet.api.submitTx).toHaveBeenCalledTimes(1);
  });

  it("waits for the params fetch when a transaction starts before it lands", async () => {
    mocks.appContext.epochParams = undefined;
    mocks.appContext.ensureEpochParams.mockImplementation(
      () =>
        new Promise((resolve) => {
          setTimeout(() => resolve(params), 10);
        }),
    );
    const wallet = await connect();

    await vote(wallet);

    expect(mocks.appContext.ensureEpochParams).toHaveBeenCalled();
    expect(wallet.api.submitTx).toHaveBeenCalledTimes(1);
  });

  it("uses the app context, not a stale localStorage copy", async () => {
    mocks.storage.set("params", { ...params, key_deposit: 9000000 });
    const wallet = await connect({ registered: false });

    await act(async () => {
      await wallet.hook.result.current.delegation.delegate("abstain");
    });

    const [hex] = wallet.api.submitTx.mock.calls[0];
    const registration = CSL.Transaction.from_hex(hex)
      .body()
      .certs()
      ?.get(0)
      .as_stake_registration();
    expect(registration?.coin()?.to_str()).toBe("2000000");
  });

  it("fails without submitting when the params cannot be fetched", async () => {
    mocks.appContext.epochParams = undefined;
    mocks.appContext.ensureEpochParams.mockResolvedValue(undefined);
    const wallet = await connect();
    const votingBuilder = await wallet.hook.result.current.buildVote(
      "yes",
      actionHash,
      2,
    );

    await expect(
      wallet.hook.result.current.buildSignSubmitConwayCertTx({
        votingBuilder,
        type: "vote",
        resourceId: "fixture",
      }),
    ).rejects.toThrow("errors.appCannotCreateTransaction");
    expect(wallet.api.signTx).not.toHaveBeenCalled();
    expect(wallet.api.submitTx).not.toHaveBeenCalled();
  });
});

describe("a new constitution", () => {
  const constitutionUrl =
    "ipfs://bafkreifnwj6zpu3ixa4siz2lndqybyc5wnnt3jkwyutci4e2tmbnj3xrdm";
  const constitutionHash =
    "ca41a91f399259bcefe57f9858e91f6d00e1a38d6d9c63d4052914ea7bd70cb2";

  it.each([
    ["the script it is given", "ef".repeat(28)],
    ["no script when given none", undefined],
  ])("carries its document's hash, its previous action and %s", async (_, scriptHash) => {
    mocks.appContext.epochParams = { ...params, gov_action_deposit: 1000000000 };
    const wallet = await connect();
    const govActionBuilder =
      await wallet.hook.result.current.buildNewConstitutionGovernanceAction({
        hash: "66".repeat(32),
        url: "https://example.com/constitution.jsonld",
        constitutionUrl,
        constitutionHash,
        prevGovernanceActionHash: actionHash,
        prevGovernanceActionIndex: "0",
        scriptHash: scriptHash as string,
      });
    await act(async () => {
      await wallet.hook.result.current.buildSignSubmitConwayCertTx({
        govActionBuilder,
        type: "createGovAction",
      });
    });

    const { signed } = wallet.transactions();
    const action = signed
      .body()
      .voting_proposals()
      ?.get(0)
      .governance_action()
      .as_new_constitution_action();
    const constitution = action?.constitution();
    expect(constitution?.anchor().url().url()).toBe(constitutionUrl);
    expect(constitution?.anchor().anchor_data_hash().to_hex()).toBe(
      constitutionHash,
    );
    expect(constitution?.script_hash()?.to_hex()).toBe(scriptHash);
    expect(action?.gov_action_id()?.transaction_id().to_hex()).toBe(actionHash);
    expect(action?.gov_action_id()?.index()).toBe(0);
  });
});

describe("guardrail script state", () => {
  type Wallet = Awaited<ReturnType<typeof connect>>;
  const guardrailScriptHash = CSL.PlutusScript.from_bytes_v3(
    Buffer.from(COMPILED_GUARDRAIL_SCRIPT, "hex"),
  )
    .hash()
    .to_hex();

  beforeEach(() => {
    mocks.appContext.epochParams = {
      ...params,
      gov_action_deposit: 1000000000,
    };
    vi.mocked(getEnactedProposalDetails).mockResolvedValue({
      description: { guardrailsScriptHash: guardrailScriptHash },
    } as unknown as Awaited<ReturnType<typeof getEnactedProposalDetails>>);
    vi.spyOn(console, "error").mockImplementation(() => {});
  });
  afterEach(() => {
    vi.mocked(getEnactedProposalDetails).mockResolvedValue(null);
  });

  const buildTreasury = (wallet: Wallet) =>
    wallet.hook.result.current.buildTreasuryGovernanceAction({
      hash: "66".repeat(32),
      url: "https://example.com/treasury.jsonld",
      withdrawals: [
        { receivingAddress: rewardAddress.to_bech32(), amount: "1000000" },
      ],
    });

  const proposeTreasury = async (wallet: Wallet) => {
    const govActionBuilder = await buildTreasury(wallet);
    expect(govActionBuilder?.has_plutus_scripts()).toBe(true);
    return wallet.hook.result.current.buildSignSubmitConwayCertTx({
      govActionBuilder,
      type: "createGovAction",
    });
  };

  const proposeParameterChange = async (wallet: Wallet) => {
    const govActionBuilder =
      await wallet.hook.result.current.buildProtocolParameterChangeGovernanceAction(
        {
          prevGovernanceActionHash: "",
          prevGovernanceActionIndex: "",
          hash: "66".repeat(32),
          url: "https://example.com/parameters.jsonld",
          protocolParamsUpdate: { maxTxSize: 16000 },
        },
      );
    expect(console.error).not.toHaveBeenCalled();
    expect(govActionBuilder?.has_plutus_scripts()).toBe(true);
    return wallet.hook.result.current.buildSignSubmitConwayCertTx({
      govActionBuilder,
      type: "createGovAction",
    });
  };

  const vote = async (wallet: Wallet) => {
    const votingBuilder = await wallet.hook.result.current.buildVote(
      "yes",
      actionHash,
      2,
    );
    await act(async () => {
      await wallet.hook.result.current.buildSignSubmitConwayCertTx({
        votingBuilder,
        type: "vote",
        resourceId: "fixture",
      });
    });
  };

  const scriptParts = (hex: string) => {
    const tx = CSL.Transaction.from_hex(hex);
    return {
      scripts: tx.witness_set().plutus_scripts()?.len() ?? 0,
      redeemers: tx.witness_set().redeemers()?.len() ?? 0,
      collateral: tx.body().collateral()?.len() ?? 0,
    };
  };
  const budget = (hex: string) => {
    const units = CSL.Transaction.from_hex(hex)
      .witness_set()
      .redeemers()!
      .get(0)
      .ex_units();
    return {
      mem: Number(units.mem().to_str()),
      steps: Number(units.steps().to_str()),
    };
  };
  const noScript = { scripts: 0, redeemers: 0, collateral: 0 };
  const lastSubmitted = (wallet: Wallet) =>
    wallet.api.submitTx.mock.calls.at(-1)![0];

  it("leaves no script on a vote after a treasury proposal's signing was declined", async () => {
    const wallet = await connect();
    wallet.api.signTx.mockRejectedValueOnce(new Error("User declined"));
    await expect(proposeTreasury(wallet)).rejects.toThrow("User declined");
    expect(scriptParts(wallet.api.signTx.mock.calls[0][0])).toEqual({
      scripts: 1,
      redeemers: 1,
      collateral: 1,
    });

    await vote(wallet);

    expect(scriptParts(lastSubmitted(wallet))).toEqual(noScript);
    expect(
      CSL.Transaction.from_hex(lastSubmitted(wallet))
        .body()
        .script_data_hash(),
    ).toBeUndefined();
  });

  it("leaves no script on a vote after the treasury builder failed", async () => {
    const wallet = await connect();
    wallet.api.getRewardAddresses.mockRejectedValueOnce(
      new Error("No reward address"),
    );
    // Swallowed or thrown, the failed builder gives the caller nothing to submit.
    expect(await buildTreasury(wallet).catch(() => undefined)).toBeUndefined();

    await vote(wallet);

    expect(scriptParts(lastSubmitted(wallet))).toEqual(noScript);
  });

  it("gives each of two treasury proposals exactly one redeemer", async () => {
    const wallet = await connect();
    await act(async () => {
      await proposeTreasury(wallet);
    });
    await act(async () => {
      await proposeTreasury(wallet);
    });

    expect(
      wallet.api.submitTx.mock.calls.map(([hex]) => scriptParts(hex)),
    ).toEqual([
      { scripts: 1, redeemers: 1, collateral: 1 },
      { scripts: 1, redeemers: 1, collateral: 1 },
    ]);
  });

  it("adds up a treasury proposal's amounts for a repeated address", async () => {
    const wallet = await connect();
    const repeatedAddress = rewardAddress.to_bech32();
    const otherAddress = CSL.RewardAddress.new(
      0,
      CSL.Credential.from_keyhash(CSL.Ed25519KeyHash.from_hex("77".repeat(28))),
    ).to_address();
    const govActionBuilder =
      await wallet.hook.result.current.buildTreasuryGovernanceAction({
        hash: "66".repeat(32),
        url: "https://example.com/treasury.jsonld",
        withdrawals: [
          { receivingAddress: repeatedAddress, amount: "2500500000" },
          { receivingAddress: otherAddress.to_bech32(), amount: "3000000" },
          { receivingAddress: repeatedAddress, amount: "7000000" },
          // The same address: bech32 may be written in upper case.
          { receivingAddress: repeatedAddress.toUpperCase(), amount: "1" },
          // And the forum saved proposals with spaces around an address.
          { receivingAddress: ` ${repeatedAddress} `, amount: "2" },
        ],
      });
    await act(async () => {
      await wallet.hook.result.current.buildSignSubmitConwayCertTx({
        govActionBuilder,
        type: "createGovAction",
      });
    });

    const withdrawals = CSL.Transaction.from_hex(lastSubmitted(wallet))
      .body()
      .voting_proposals()!
      .get(0)
      .governance_action()
      .as_treasury_withdrawals_action()!
      .withdrawals();
    const amountOf = (target: CSL.Address) =>
      withdrawals.get(CSL.RewardAddress.from_address(target)!)?.to_str();
    expect(withdrawals.len()).toBe(2);
    expect(amountOf(rewardAddress)).toBe("2507500003");
    expect(amountOf(otherAddress)).toBe("3000000");
  });

  it("attaches the guardrail script its policy hash names to a parameter change proposal", async () => {
    const wallet = await connect();
    await act(async () => {
      await proposeParameterChange(wallet);
    });

    const [[hex]] = wallet.api.submitTx.mock.calls;
    const tx = CSL.Transaction.from_hex(hex);
    const action = tx
      .body()
      .voting_proposals()
      ?.get(0)
      .governance_action()
      .as_parameter_change_action();
    expect(action?.protocol_param_updates().max_tx_size()).toBe(16000);
    const policyHash = action?.policy_hash()?.to_hex();
    expect(policyHash).toBe(guardrailScriptHash);
    expect(scriptParts(hex)).toEqual({
      scripts: 1,
      redeemers: 1,
      collateral: 1,
    });
    const scriptHash = tx.witness_set().plutus_scripts()?.get(0).hash();
    expect(scriptHash?.to_hex()).toBe(policyHash);
    expect(tx.body().script_data_hash()).toBeDefined();
  });

  it("stops a treasury withdrawal or a parameter change when the constitution could not be read", async () => {
    const wallet = await connect();
    vi.mocked(getEnactedProposalDetails).mockRejectedValue(new Error("500"));

    await expect(buildTreasury(wallet)).rejects.toThrow(
      "errors.guardrailScriptUnavailable",
    );
    await expect(proposeParameterChange(wallet)).rejects.toThrow(
      "errors.guardrailScriptUnavailable",
    );
    expect(wallet.api.signTx).not.toHaveBeenCalled();
  });

  it("attaches the script when no constitution was enacted, and none when it names none", async () => {
    const wallet = await connect();
    vi.mocked(getEnactedProposalDetails).mockResolvedValue(null);
    expect((await buildTreasury(wallet))?.has_plutus_scripts()).toBe(true);

    vi.mocked(getEnactedProposalDetails).mockResolvedValue({
      description: { guardrailsScriptHash: null },
    } as unknown as Awaited<ReturnType<typeof getEnactedProposalDetails>>);
    expect((await buildTreasury(wallet))?.has_plutus_scripts()).toBe(false);
  });

  it("budgets the script for the action it checks", async () => {
    // The script the costs below were measured on; measure again if it changes.
    expect(guardrailScriptHash).toBe(
      "fa24fb305126805cf2164c161d852a0e7330cf988f1fe558cf7d4a64",
    );
    const wallet = await connect();
    await act(async () => {
      await proposeTreasury(wallet);
    });
    const treasury = budget(lastSubmitted(wallet));
    expect(treasury.mem).toBeGreaterThanOrEqual(345409);
    expect(treasury.steps).toBeGreaterThanOrEqual(78557292);

    await act(async () => {
      await proposeParameterChange(wallet);
    });
    // Every parameter changed at once, with the values that cost the most.
    const parameterChange = budget(lastSubmitted(wallet));
    expect(parameterChange.mem).toBeGreaterThanOrEqual(3030000);
    expect(parameterChange.steps).toBeGreaterThanOrEqual(615000000);
  });

  it("leaves no script on a vote after a parameter change proposal's signing was declined", async () => {
    const wallet = await connect();
    wallet.api.signTx.mockRejectedValueOnce(new Error("User declined"));
    await expect(proposeParameterChange(wallet)).rejects.toThrow(
      "User declined",
    );

    await vote(wallet);

    expect(scriptParts(lastSubmitted(wallet))).toEqual(noScript);
  });

  it("gives parameter changes after a treasury proposal exactly one redeemer each", async () => {
    const wallet = await connect();
    await act(async () => {
      await proposeTreasury(wallet);
    });
    await act(async () => {
      await proposeParameterChange(wallet);
    });
    await act(async () => {
      await proposeParameterChange(wallet);
    });

    expect(
      wallet.api.submitTx.mock.calls.map(([hex]) => scriptParts(hex)),
    ).toEqual([
      { scripts: 1, redeemers: 1, collateral: 1 },
      { scripts: 1, redeemers: 1, collateral: 1 },
      { scripts: 1, redeemers: 1, collateral: 1 },
    ]);
  });
});

describe("committee change", () => {
  const coldId = (kind: "key" | "script", hash: string) =>
    encodeCIP129Identifier({
      txID: (kind === "key" ? "12" : "13") + hash,
      bech32Prefix: "cc_cold",
    });
  const quorumThreshold = { numerator: "2", denominator: "3" };
  const anchor = { hash: "66".repeat(32), url: "https://example.com/a.jsonld" };

  beforeEach(() => {
    mocks.appContext.epochParams = { ...params, gov_action_deposit: 1000000000 };
    vi.spyOn(console, "error").mockImplementation(() => {});
  });

  type Wallet = Awaited<ReturnType<typeof connect>>;
  type CommitteeChange = Parameters<
    Wallet["hook"]["result"]["current"]["buildUpdateCommitteeGovernanceAction"]
  >[0];

  const propose = async (wallet: Wallet, change: Partial<CommitteeChange>) => {
    const govActionBuilder =
      await wallet.hook.result.current.buildUpdateCommitteeGovernanceAction({
        ...anchor,
        quorumThreshold,
        ...change,
      });
    await act(async () => {
      await wallet.hook.result.current.buildSignSubmitConwayCertTx({
        govActionBuilder,
        type: "createGovAction",
      });
    });
    return CSL.Transaction.from_hex(wallet.api.submitTx.mock.calls.at(-1)![0])
      .body()
      .voting_proposals()!
      .get(0)
      .governance_action()
      .as_new_committee_action()!;
  };
  const credentials = (list: CSL.Credentials) =>
    Array.from({ length: list.len() }, (_, index) => list.get(index)).map(
      (member) => ({
        key: member.to_keyhash()?.to_hex(),
        script: member.to_scripthash()?.to_hex(),
      }),
    );

  it("carries every member to add and to remove, keys and scripts apart, after the last enacted action", async () => {
    const wallet = await connect();
    const action = await propose(wallet, {
      newCommittee: [
        { committee: coldId("key", "a1".repeat(28)), expiryEpoch: "700" },
        { committee: coldId("script", "a2".repeat(28)), expiryEpoch: "710" },
      ],
      removeCommittee: [
        coldId("key", "b1".repeat(28)),
        ` ${coldId("script", "b2".repeat(28))} `,
      ],
      prevGovernanceActionHash: actionHash,
      prevGovernanceActionIndex: "0",
    });

    const added = action.committee().members_keys();
    expect(credentials(added)).toEqual(
      expect.arrayContaining([
        { key: "a1".repeat(28), script: undefined },
        { key: undefined, script: "a2".repeat(28) },
      ]),
    );
    expect(added.len()).toBe(2);
    expect(
      action
        .committee()
        .get_member_epoch(
          CSL.Credential.from_scripthash(CSL.ScriptHash.from_hex("a2".repeat(28))),
        ),
    ).toBe(710);
    expect(credentials(action.members_to_remove())).toEqual([
      { key: "b1".repeat(28), script: undefined },
      { key: undefined, script: "b2".repeat(28) },
    ]);
    expect(action.committee().quorum_threshold().to_js_value()).toEqual(quorumThreshold);
    expect(action.gov_action_id()?.transaction_id().to_hex()).toBe(actionHash);
    expect(action.gov_action_id()?.index()).toBe(0);
  });

  it("can change the quorum alone, with no committee action enacted before", async () => {
    const wallet = await connect();
    const action = await propose(wallet, {});

    expect(action.committee().members_keys().len()).toBe(0);
    expect(action.members_to_remove().len()).toBe(0);
    expect(action.gov_action_id()).toBeUndefined();
  });

  it.each([
    ["to add", (id: string) => ({ newCommittee: [{ committee: id, expiryEpoch: "700" }] })],
    ["to remove", (id: string) => ({ removeCommittee: [id] })],
  ])("fails before the wallet signs when a member %s is not a cold credential ID", async (_, change) => {
    const wallet = await connect();
    const mistyped = `${coldId("key", "a1".repeat(28)).slice(0, -1)}q`;

    await expect(propose(wallet, change(mistyped))).rejects.toThrow(/coldCredential/);
    // A bare hash does not say whether it is a key's or a script's.
    await expect(propose(wallet, change("a1".repeat(28)))).rejects.toThrow(/coldCredential/);
    expect(wallet.api.signTx).not.toHaveBeenCalled();
  });
});
