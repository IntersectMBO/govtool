import { ReactNode } from "react";
import { act, renderHook, waitFor } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { QUERY_KEYS } from "@/consts/queryKeys";
import { DRepStatus } from "@/models";

import { useNotifications } from "./useNotifications";

const STAKE = "e1aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa";

const mocks = vi.hoisted(() => ({
  cardano: {} as Record<string, unknown>,
  signData: vi.fn(),
  requestNotificationsNonce: vi.fn(),
  signInToNotifications: vi.fn(),
  config: undefined as unknown,
  page: { items: [], total: 0, unread: 0, counts: {} } as Record<string, unknown>,
  getNotificationsPage: vi.fn(),
  markNotificationsRead: vi.fn(),
  getNotificationPreferences: vi.fn(),
  saveNotificationPreferences: vi.fn(),
  getGovernanceActionRecord: vi.fn(),
  dRepStatus: "Retired",
  delegation: {} as Record<string, unknown>,
  votes: {} as Record<string, unknown>,
  live: {} as Record<string, unknown>,
  actions: {} as Record<string, unknown>,
  votingPowerArgs: [] as unknown[][],
  actionsArgs: [] as unknown[][],
  documentStatus: undefined as string | undefined,
  dRepView: "drep1hazel",
}));

vi.mock("@context", () => ({
  useCardano: () => mocks.cardano,
}));

vi.mock("@/services/requests/notifications", () => ({
  getNotificationsConfig: async () => mocks.config,
  getNotificationsPage: mocks.getNotificationsPage,
  markNotificationsRead: mocks.markNotificationsRead,
  markAllNotificationsRead: vi.fn(),
  getNotificationPreferences: mocks.getNotificationPreferences,
  saveNotificationPreferences: mocks.saveNotificationPreferences,
  requestNotificationsNonce: mocks.requestNotificationsNonce,
  signInToNotifications: mocks.signInToNotifications,
  getClosingProposals: async () => ({ elements: [], total: 0 }),
}));

vi.mock("@/hooks/queries/useGetVoterInfoQuery", () => ({
  useGetVoterInfo: () => ({ voter: { isRegisteredAsDRep: false, isRegisteredAsSoleVoter: false } }),
}));
vi.mock("@/services/requests/governanceActions", () => ({
  getGovernanceActionRecord: mocks.getGovernanceActionRecord,
}));

vi.mock("@/hooks/queries/useGetAdaHolderCurrentDelegationQuery", () => ({
  useGetAdaHolderCurrentDelegationQuery: () => mocks.delegation,
}));
vi.mock("@/hooks/queries/useDRepMetadataStatus", () => ({
  useDRepMetadataStatus: () => ({ status: mocks.documentStatus, isValidating: false }),
}));
vi.mock("@/hooks/queries/useGetDrepDetailsQuery", () => ({
  useGetDRepDetailsQuery: (id?: string) => ({
    dRep: id ? { view: mocks.dRepView, status: mocks.dRepStatus, givenName: "Hazel Pool" } : undefined,
  }),
}));
vi.mock("@/hooks/queries/useGetAdaHolderVotingPowerQuery", () => ({
  useGetAdaHolderVotingPowerQuery: (...args: unknown[]) => {
    mocks.votingPowerArgs.push(args);
    return { votingPower: 5 };
  },
}));
vi.mock("@/hooks/queries/useGetDRepVotesByIdQuery", () => ({
  useGetDRepVotesByIdQuery: () => mocks.votes,
}));
vi.mock("@/hooks/queries/useGetLiveProposalsQuery", () => ({
  useGetLiveProposalsQuery: () => mocks.live,
}));
// The whole action list, which the decided outcomes come from.
vi.mock("@/hooks/queries/useDRepDashboard", () => ({
  useDRepDashboardActions: (...args: unknown[]) => {
    mocks.actionsArgs.push(args);
    return mocks.actions;
  },
}));

const client = () => new QueryClient({ defaultOptions: { queries: { retry: false } } });
const wrapper = ({ children }: { children: ReactNode }) => (
  <QueryClientProvider client={client()}>{children}</QueryClientProvider>
);
const REMOTE = { version: 1, channels: { inApp: true, email: false }, events: [], frequencies: [] };
const tokenStorageKey = `govtool_notifications_token_${STAKE}`;
const storeKey = `govtool_notifications_${STAKE}`;
const prefsKey = `govtool_notification_prefs_${STAKE}`;
const TOKEN = JSON.stringify({ token: "tok", expiresAt: "2999-01-01T00:00:00Z" });
const DAY = 24 * 60 * 60 * 1000;
const daysAgo = (days: number) => new Date(Date.now() - days * DAY).toISOString();
const unavailable = Object.assign(new Error("503"), { response: { status: 503 } });

describe("useNotifications", () => {
  beforeEach(() => {
    localStorage.clear();
    sessionStorage.clear();
    mocks.config = undefined;
    mocks.cardano = {
      isEnabled: true,
      stakeKey: STAKE,
      dRepID: "drep1me",
      walletApi: { signData: mocks.signData },
      pendingTransaction: {},
    };
    mocks.signData.mockReset();
    mocks.requestNotificationsNonce.mockReset();
    mocks.signInToNotifications.mockReset();
    mocks.dRepStatus = DRepStatus.Retired;
    mocks.getNotificationsPage.mockReset();
    mocks.markNotificationsRead.mockReset();
    mocks.getNotificationPreferences.mockReset();
    mocks.saveNotificationPreferences.mockReset();
    mocks.getGovernanceActionRecord.mockReset();
    mocks.delegation = {
      currentDelegation: { dRepHash: "h", dRepView: "drep1hazel", isDRepScriptBased: false, txHash: "tx-hazel" },
      isCurrentDelegationLoading: false,
      isCurrentDelegationUnavailable: false,
    };
    mocks.votes = { dRepVotes: [], isDRepVotesError: false };
    mocks.live = { liveProposals: [], isLiveProposalsError: false, liveProposalsUpdatedAt: 1 };
    mocks.actions = { actions: [], isError: false };
    mocks.votingPowerArgs = [];
    mocks.actionsArgs = [];
    mocks.documentStatus = undefined;
    mocks.dRepView = "drep1hazel";
  });

  it("works out notifications in the browser while no service runs", async () => {
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.mode).toBe("local"));
    await waitFor(() => expect(result.current.items).toHaveLength(1));
    expect(result.current.items[0]).toMatchObject({ kind: "drepChange", read: false });
    expect(result.current.unread).toBe(1);
    expect(result.current.capabilities.email).toBe(false);
    expect(result.current.isError).toBe(false);
  });

  it("names the delegated DRep only from a document that passed its check", async () => {
    const named = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(named.result.current.items).toHaveLength(1));
    expect(named.result.current.items[0].data).toMatchObject({ dRepName: "Hazel Pool" });
    named.unmount();

    mocks.documentStatus = "INVALID_HASH";
    const unnamed = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(unnamed.result.current.items).toHaveLength(1));
    expect(unnamed.result.current.items[0].data).toMatchObject({ dRepName: null });
  });

  it("says nothing about a DRep the wallet does not delegate to", async () => {
    // A search for the delegated DRep that answers with another one.
    mocks.dRepView = "drep1someoneelse";
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.mode).toBe("local"));
    await waitFor(() => expect(result.current.isLoading).toBe(false));
    expect(result.current.items.filter((item) => item.kind === "drepChange")).toEqual([]);
  });

  it("reads the voting power once rather than polling it from the bell", async () => {
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.mode).toBe("local"));
    expect(mocks.votingPowerArgs.at(-1)).toEqual([STAKE, { refetchInterval: false }]);
  });

  it("reads outcomes from the action list, dropped actions included, with no request per action", async () => {
    const txHash = "d".repeat(64);
    mocks.dRepStatus = DRepStatus.Active;
    mocks.actions = {
      isError: false,
      actions: [{
        id: "d1",
        tx_hash: txHash,
        index: 0,
        type: "TreasuryWithdrawals",
        title: "Dropped one",
        time: daysAgo(20),
        status: {
          ratified_epoch: null,
          enacted_epoch: null,
          dropped_epoch: 5,
          expired_epoch: null,
        },
        status_times: {
          ratified_time: null,
          enacted_time: null,
          dropped_time: daysAgo(2),
          expired_time: null,
        },
      }],
    };
    mocks.votes = {
      isDRepVotesError: false,
      dRepVotes: [{
        vote: { vote: "yes", date: daysAgo(10) },
        proposal: { txHash, index: 0, type: "TreasuryWithdrawals", title: "Dropped one" },
      }],
    };
    mocks.getGovernanceActionRecord.mockResolvedValue((mocks.actions.actions as unknown[])[0]);
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() =>
      expect(result.current.items.map((item) => item.id)).toContain(`activity-${txHash}#0-dropped`));
    expect(mocks.getGovernanceActionRecord).not.toHaveBeenCalled();
  });

  it.each([
    ["delegation", () => {
      mocks.delegation = { currentDelegation: undefined, isCurrentDelegationUnavailable: true };
    }],
    ["live", () => {
      mocks.live = { liveProposals: [], isLiveProposalsError: true, liveProposalsUpdatedAt: 0 };
    }],
    ["decided", () => {
      mocks.actions = { actions: undefined, isError: true };
    }],
    ["votes", () => {
      mocks.votes = { dRepVotes: undefined, isDRepVotesError: true };
    }],
  ])("reports a failed %s read in local mode as an error", async (_, fail) => {
    fail();
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.mode).toBe("local"));
    await waitFor(() => expect(result.current.isError).toBe(true));
  });

  it("reads the failed routes again on retry in local mode", async () => {
    mocks.actions = { actions: undefined, isError: true };
    const shared = client();
    const refetch = vi.spyOn(shared, "refetchQueries");
    const sharedWrapper = ({ children }: { children: ReactNode }) => (
      <QueryClientProvider client={shared}>{children}</QueryClientProvider>
    );
    const { result } = renderHook(() => useNotifications(), { wrapper: sharedWrapper });
    await waitFor(() => expect(result.current.isError).toBe(true));
    refetch.mockClear();
    act(() => result.current.retry());
    expect(refetch).toHaveBeenCalledWith(
      expect.objectContaining({ queryKey: [QUERY_KEYS.drepDashboardActionsKey] }),
    );
  });

  it("waits for a saved wallet to reconnect rather than reporting none", async () => {
    localStorage.setItem("wallet_data_stake_key", JSON.stringify(STAKE));
    localStorage.setItem("wallet_data_name", JSON.stringify("eternl"));
    mocks.cardano = { ...mocks.cardano, isEnabled: false, stakeKey: undefined };
    const { result } = renderHook(() => useNotifications(), { wrapper });
    expect(result.current.mode).toBe("off");
    expect(result.current.isLoading).toBe(true);
  });

  it("saves no preferences without a stake key", async () => {
    mocks.cardano = { ...mocks.cardano, isEnabled: false, stakeKey: undefined };
    const { result } = renderHook(() => useNotifications(), { wrapper });
    expect(result.current.isLoading).toBe(false);
    await expect(result.current.savePreferences(result.current.preferences)).rejects.toThrow();
    expect(Object.keys(localStorage).filter((key) => key.startsWith("govtool_notification_prefs"))).toEqual([]);
  });

  it("says the preferences are ready once read in this browser", async () => {
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.preferencesStatus).toBe("ready"));
  });

  it("refuses to save preferences the service has not answered with yet", async () => {
    mocks.config = REMOTE;
    sessionStorage.setItem(tokenStorageKey, TOKEN);
    mocks.getNotificationsPage.mockResolvedValue({ items: [], total: 0, unread: 0, counts: {} });
    mocks.getNotificationPreferences.mockReturnValue(new Promise(() => {}));
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.needsSignIn).toBe(false));
    await waitFor(() => expect(mocks.getNotificationPreferences).toHaveBeenCalled());
    expect(result.current.preferencesStatus).toBe("loading");
    await expect(result.current.savePreferences(result.current.preferences)).rejects.toThrow();
    expect(mocks.saveNotificationPreferences).not.toHaveBeenCalled();
  });

  it("reports preferences the service could not read, saves none, and reads them again on retry", async () => {
    mocks.config = REMOTE;
    sessionStorage.setItem(tokenStorageKey, TOKEN);
    mocks.getNotificationsPage.mockResolvedValue({ items: [], total: 0, unread: 0, counts: {} });
    mocks.getNotificationPreferences.mockRejectedValue(unavailable);
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.preferencesStatus).toBe("error"));
    await expect(result.current.savePreferences(result.current.preferences)).rejects.toThrow();
    expect(mocks.saveNotificationPreferences).not.toHaveBeenCalled();

    mocks.getNotificationPreferences.mockResolvedValue({
      channels: { inApp: false, email: { enabled: false, address: null } },
      events: {},
    });
    act(() => result.current.retryPreferences());
    await waitFor(() => expect(result.current.preferencesStatus).toBe("ready"));
    expect(result.current.preferences.channels.inApp).toBe(false);
  });

  it("keeps read state in this browser", async () => {
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.items).toHaveLength(1));
    await act(() => result.current.markRead([result.current.items[0].id], true));
    await waitFor(() => expect(result.current.unread).toBe(0));
    const second = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(second.result.current.items).toHaveLength(1));
    expect(second.result.current.items[0].read).toBe(true);
  });

  it("leaves out an event switched off in the preferences", async () => {
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.items).toHaveLength(1));
    await waitFor(() => expect(result.current.preferencesStatus).toBe("ready"));
    await act(() =>
      result.current.savePreferences({
        ...result.current.preferences,
        events: { ...result.current.preferences.events, drepChange: "off" },
      }),
    );
    await waitFor(() => expect(result.current.items).toHaveLength(0));
  });

  it("asks for a wallet sign-in once a service runs, without showing local data", async () => {
    mocks.config = {
      version: 1,
      channels: { inApp: true, email: true },
      events: [],
      frequencies: [],
    };
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.mode).toBe("remote"));
    expect(result.current.needsSignIn).toBe(true);
    expect(result.current.items).toEqual([]);
    expect(result.current.capabilities.email).toBe(true);
    expect(mocks.getNotificationsPage).not.toHaveBeenCalled();
  });

  it("reads no action list while a service works the notifications out", async () => {
    mocks.config = REMOTE;
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.mode).toBe("remote"));
    expect(mocks.actionsArgs.at(-1)).toEqual([{ enabled: false }]);
  });

  it("reads the action list in local mode", async () => {
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.mode).toBe("local"));
    expect(mocks.actionsArgs.at(-1)).toEqual([{ enabled: true }]);
  });

  it("reads the service's feed with a stored token and marks items read there", async () => {
    mocks.config = {
      version: 1,
      channels: { inApp: true, email: false },
      events: [],
      frequencies: [],
    };
    sessionStorage.setItem(
      `govtool_notifications_token_${STAKE}`,
      JSON.stringify({ token: "tok", expiresAt: "2999-01-01T00:00:00Z" }),
    );
    mocks.getNotificationsPage.mockResolvedValue({
      items: [{
        id: "n1",
        kind: "system",
        createdAt: "2026-10-01T00:00:00Z",
        read: false,
        data: { title: "Hi", body: "b", url: null },
      }],
      total: 1,
      unread: 1,
      counts: { all: 1, unread: 1, governanceActions: 0, delegation: 0, drep: 0, myActivity: 0 },
    });
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.items).toHaveLength(1));
    expect(result.current.needsSignIn).toBe(false);
    expect(mocks.getNotificationsPage).toHaveBeenCalledWith("tok", {
      page: 1,
      pageSize: 7,
      filter: "all",
      sort: "newest",
    });
    await act(() => result.current.markRead(["n1"], true));
    expect(mocks.markNotificationsRead).toHaveBeenCalledWith("tok", ["n1"], true);
  });

  it("records no delegation change while a delegation transaction is pending", async () => {
    localStorage.setItem(
      storeKey,
      JSON.stringify({ since: "2026-01-01T00:00:00Z", readIds: [], firstSeen: {}, lastDelegation: "drep1previous", history: [] }),
    );
    mocks.cardano = { ...mocks.cardano, pendingTransaction: { delegate: { transactionHash: "tx" } } };
    const { result, rerender } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.items).toHaveLength(1));
    expect(result.current.items.map((item) => item.kind)).toEqual(["drepChange"]);
    mocks.cardano = { ...mocks.cardano, pendingTransaction: {} };
    rerender();
    await waitFor(() => expect(result.current.items).toHaveLength(2));
    expect(result.current.items.map((item) => item.id)).toContain("delegation-tx-hazel");
  });

  it("signs in once for the bell and the centre, with the wallet's signature", async () => {
    mocks.config = REMOTE;
    mocks.requestNotificationsNonce.mockResolvedValue({ nonce: "hi", expiresAt: "2999-01-01T00:00:00Z" });
    mocks.signData.mockResolvedValue({ signature: "sig", key: "key" });
    mocks.signInToNotifications.mockResolvedValue({ token: "tok", expiresAt: "2999-01-01T00:00:00Z" });
    mocks.getNotificationsPage.mockResolvedValue({ items: [], total: 0, unread: 0, counts: {} });
    const shared = client();
    const sharedWrapper = ({ children }: { children: ReactNode }) => (
      <QueryClientProvider client={shared}>{children}</QueryClientProvider>
    );
    const bell = renderHook(() => useNotifications({ pageSize: 4 }), { wrapper: sharedWrapper });
    const center = renderHook(() => useNotifications(), { wrapper: sharedWrapper });
    await waitFor(() => expect(center.result.current.needsSignIn).toBe(true));
    await act(() => center.result.current.signIn());
    expect(mocks.signData).toHaveBeenCalledWith(STAKE, "6869");
    expect(mocks.signInToNotifications).toHaveBeenCalledWith(
      expect.objectContaining({ nonce: "hi", signature: "sig", key: "key" }),
    );
    await waitFor(() => expect(bell.result.current.needsSignIn).toBe(false));
    expect(sessionStorage.getItem(tokenStorageKey)).toContain("tok");
  });

  it("asks to sign in again when the service rejects the token", async () => {
    mocks.config = REMOTE;
    sessionStorage.setItem(tokenStorageKey, JSON.stringify({ token: "old", expiresAt: "2999-01-01T00:00:00Z" }));
    mocks.getNotificationsPage.mockRejectedValue(Object.assign(new Error("401"), { response: { status: 401 } }));
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.needsSignIn).toBe(true));
    expect(result.current.isError).toBe(false);
  });

  it("does not save preferences in this browser while a service runs but no one is signed in", async () => {
    mocks.config = REMOTE;
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.needsSignIn).toBe(true));
    await expect(result.current.savePreferences(result.current.preferences)).rejects.toThrow();
    expect(localStorage.getItem(prefsKey)).toBeNull();
  });

  it("leaves out malformed or repeated items from the service", async () => {
    mocks.config = REMOTE;
    sessionStorage.setItem(tokenStorageKey, JSON.stringify({ token: "tok", expiresAt: "2999-01-01T00:00:00Z" }));
    const good = { id: "a", kind: "system", createdAt: "2026-10-01T00:00:00Z", read: false, data: { title: "T", body: "B", url: null } };
    mocks.getNotificationsPage.mockResolvedValue({
      items: [good, good, { id: "b", kind: "delegationChange", createdAt: "x", read: false, data: {} }, { id: "c", kind: "poll" }],
      total: 4,
      unread: 1,
      counts: {},
    });
    const { result } = renderHook(() => useNotifications(), { wrapper });
    await waitFor(() => expect(result.current.items.map((item) => item.id)).toEqual(["a"]));
  });
});
