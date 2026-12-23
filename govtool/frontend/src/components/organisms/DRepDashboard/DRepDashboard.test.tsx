import { bech32 } from "bech32";
import { beforeEach, describe, expect, it, vi } from "vitest";
import { cleanup, fireEvent, render, screen, within } from "@testing-library/react";
import { MemoryRouter, Route, Routes, useLocation } from "react-router";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";

import "@/i18n";
import type { GovernanceActionRecord, VotedProposal, VoterInfo } from "@/models";

import { DRepDashboard } from "./DRepDashboard";
import { RepresentationCard } from "./OverviewTab";
import type { DashboardData } from "./types";

const NO_STATUS = {
  ratified_epoch: null,
  enacted_epoch: null,
  dropped_epoch: null,
  expired_epoch: null,
};
const NO_TIMES = {
  ratified_time: null,
  enacted_time: null,
  dropped_time: null,
  expired_time: null,
};

const query = (over: Record<string, unknown> = {}) => ({
  isServed: false,
  data: undefined,
  isLoading: false,
  isError: false,
  refetch: vi.fn(),
  ...over,
});

const mocks = vi.hoisted(() => ({
  app: {} as Record<string, unknown>,
  forum: false,
  dRep: undefined as Record<string, unknown> | undefined,
  votes: [] as unknown[] | undefined,
  actions: [] as unknown[] | undefined,
  delegators: {} as Record<string, unknown>,
  history: {} as Record<string, unknown>,
  delegationHistory: {} as Record<string, unknown>,
  documentStatus: undefined as string | undefined,
  growth: {} as Record<string, unknown>,
  discussions: {} as Record<string, unknown>,
  rationale: { voteContextText: "Because it funds tooling.", isLoading: false, valid: true },
  votesError: false,
}));

vi.mock("@/context/appContext", () => ({ useAppContext: () => mocks.app }));
vi.mock("@/context/featureFlag", () => ({
  useFeatureFlag: () => ({ isProposalDiscussionForumEnabled: mocks.forum }),
}));
vi.mock("@/context/snackbar", () => ({ useSnackbar: () => ({ addSuccessAlert: vi.fn() }) }));
vi.mock("@/components/molecules/Share", () => ({ Share: () => null }));
vi.mock("@/hooks/queries/useDRepMetadataStatus", () => ({
  useDRepMetadataStatus: () => ({ status: mocks.documentStatus, isValidating: false }),
}));
vi.mock("@/hooks/queries/useGetDrepDetailsQuery", () => ({
  useGetDRepDetailsQuery: () => ({ dRep: mocks.dRep, isLoading: mocks.dRep === undefined }),
}));
vi.mock("@/hooks/queries/useGetAdaHolderCurrentDelegationQuery", () => ({
  useGetAdaHolderCurrentDelegationQuery: () => ({ currentDelegation: null }),
}));
vi.mock("@/hooks/queries/useGetAdaHolderVotingPowerQuery", () => ({
  useGetAdaHolderVotingPowerQuery: () => ({ votingPower: 5_000_000 }),
}));
vi.mock("@/hooks/queries/useGetVoteContextTextFromFile", () => ({
  useGetVoteContextTextFromFile: () => mocks.rationale,
}));
vi.mock("@/hooks/queries/useDRepDashboard", () => ({
  useDRepDashboardVotes: () => ({
    votes: mocks.votesError ? undefined : mocks.votes,
    isLoading: false,
    isError: mocks.votesError,
    refetch: vi.fn(),
    dataUpdatedAt: Date.now(),
  }),
  useDRepDashboardActions: () => ({
    actions: mocks.actions,
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
    dataUpdatedAt: Date.now(),
  }),
  useDRepDelegators: () => mocks.delegators,
  useDRepHistory: () => mocks.history,
  useDelegationHistory: () => mocks.delegationHistory,
  useDRepVotingPowerHistory: () => mocks.growth,
  useDRepDiscussions: () => mocks.discussions,
}));

const STAKE_HEX = `e1${"ab".repeat(28)}`;

const voter = {
  givenName: "Jordan",
  isRegisteredAsDRep: true,
  votingPower: 2_000_000_000,
  url: "https://example.com/drep.jsonld",
  paymentAddress: null,
  dRepRegisterTxHash: "regtx",
  objectives: "Transparency",
  motivations: null,
  qualifications: null,
} as unknown as VoterInfo;

const record = (id: string, over: Partial<GovernanceActionRecord> = {}) =>
  ({
    id: `${id}#0`,
    tx_hash: id,
    index: 0,
    type: "InfoAction",
    title: `Action ${id}`,
    epoch_no: 9,
    time: "2026-11-01T00:00:00Z",
    status: NO_STATUS,
    status_times: NO_TIMES,
    ...over,
  }) as GovernanceActionRecord;

const voted = (id: string, vote: "yes" | "no" | "abstain", epoch = 10, url = "https://r.example/x.json") =>
  ({
    vote: { vote, epochNo: epoch, date: "2026-11-10T00:00:00Z", url, metadataHash: "hash", txHash: `v${id}`, drepId: "d", proposalId: id },
    proposal: { txHash: id, index: 0, type: "InfoAction", title: `Action ${id}`, createdDate: "2026-11-08T00:00:00Z" },
  }) as unknown as VotedProposal;

const ProfileStub = () => {
  const { state } = useLocation();
  return <div data-testid="profile-stub">{JSON.stringify(state)}</div>;
};

const dashboard = (pending: Record<string, unknown> = {}) => (
  <DRepDashboard
    actionCards={<div>action cards</div>}
    dRepID={"cd".repeat(28)}
    pendingTransaction={pending as never}
    stakeKey={STAKE_HEX}
    voter={voter}
    walletCard={<div>wallet card</div>}
  />
);

const tree = (path: string, client: QueryClient, pending: Record<string, unknown> = {}) => (
  <QueryClientProvider client={client}>
    <MemoryRouter initialEntries={[path]}>
      <Routes>
        <Route element={dashboard(pending)} path="/dashboard" />
        <Route element={<ProfileStub />} path="/dreps/:dRepId" />
      </Routes>
    </MemoryRouter>
  </QueryClientProvider>
);

const renderAt = (path = "/dashboard", client = new QueryClient()) => render(tree(path, client));

beforeEach(() => {
  window.localStorage.clear();
  mocks.app = {
    epochParams: { epoch_no: 10 },
    cExplorerBaseUrl: "https://cexplorer.io",
    capabilitiesStatus: "ready",
    featureSet: { unavailable: {} },
  };
  mocks.forum = false;
  mocks.votesError = false;
  mocks.dRep = {
    view: "drep1example",
    status: "Active",
    registrationDate: "2025-03-15T00:00:00Z",
    latestRegistrationDate: "2025-09-01T00:00:00Z",
    metadataHash: "meta",
    identityReferences: [],
    linkReferences: [],
  };
  mocks.votes = [voted("a", "yes"), voted("b", "no", 9)];
  mocks.actions = [
    record("a", { status: { ...NO_STATUS, ratified_epoch: 11, enacted_epoch: 12 } }),
    record("b"),
  ];
  mocks.delegators = query();
  mocks.history = query();
  mocks.delegationHistory = query();
  mocks.documentStatus = undefined;
  mocks.growth = query();
  mocks.discussions = query({ isForumEnabled: false });
});

describe("DRepDashboard", () => {
  it("welcomes a DRep with no votes, and remembers a dismissal", () => {
    mocks.votes = [];
    mocks.dRep = { ...mocks.dRep, registrationDate: new Date().toISOString() };
    const { unmount } = renderAt();
    expect(screen.getByTestId("dashboard-role-pill")).toHaveTextContent("New DRep");
    fireEvent.click(screen.getByTestId("drep-dashboard-welcome-dismiss"));
    expect(screen.queryByTestId("drep-dashboard-welcome")).not.toBeInTheDocument();
    unmount();
    renderAt();
    expect(screen.queryByTestId("drep-dashboard-welcome")).not.toBeInTheDocument();
    expect(screen.getByTestId("drep-recent-votes-empty")).toBeInTheDocument();
  });

  it("dates the registration by its certificate and never by an update's", () => {
    renderAt();
    expect(screen.getByText("March 15, 2025")).toBeInTheDocument();
    cleanup();

    // A backend without the registration fields sends only the newest
    // certificate's date, which an update moves.
    mocks.dRep = { ...mocks.dRep, registrationDate: undefined };
    renderAt();
    expect(screen.queryByText("September 1, 2025")).toBeNull();
    expect(screen.queryByText(/^Registered:/)).toBeNull();
  });

  it("does not call a long-registered DRep new for not having voted", () => {
    mocks.votes = [];
    renderAt();
    expect(screen.getByTestId("dashboard-role-pill")).toHaveTextContent("DRep");
    expect(screen.getByTestId("dashboard-role-pill")).not.toHaveTextContent("New");
    expect(screen.queryByTestId("drep-dashboard-welcome")).not.toBeInTheDocument();
  });

  it("opens the public profile with its back button", () => {
    renderAt();
    fireEvent.click(screen.getByTestId("view-drep-details-button"));
    expect(screen.getByTestId("profile-stub")).toHaveTextContent("enteredFromWithinApp");
  });

  it("shows the epoch table when the DRep's vote on a still open action predates it", () => {
    mocks.app = { ...mocks.app, epochParams: { epoch_no: 20 } };
    mocks.votes = [voted("c", "yes", 11)];
    mocks.actions = [record("c")];
    renderAt("/dashboard?tab=activity");
    const table = screen.getByTestId("drep-activity-epochs");
    expect(within(table).queryByText("No activity data yet")).not.toBeInTheDocument();
    expect(within(table).getAllByText("100%")).toHaveLength(8);
  });

  it("keeps the epoch table empty when the votes carry no epoch", () => {
    mocks.votes = [voted("c", "yes", 0)];
    mocks.actions = [record("c")];
    renderAt("/dashboard?tab=activity");
    const table = screen.getByTestId("drep-activity-epochs");
    expect(within(table).getByText("No activity data yet")).toBeInTheDocument();
  });

  it("holds the activity figures until the DRep record has loaded", () => {
    mocks.dRep = undefined;
    renderAt("/dashboard?tab=activity");
    expect(screen.queryByTestId("drep-activity-participation")).not.toBeInTheDocument();
  });

  it("shows recent votes with their outcome, and links to the full history", () => {
    renderAt();
    expect(screen.getByTestId("dashboard-role-pill")).toHaveTextContent("DRep");
    expect(screen.queryByTestId("drep-dashboard-welcome")).not.toBeInTheDocument();
    const rows = screen.getAllByTestId("drep-recent-vote-row");
    expect(rows).toHaveLength(2);
    expect(within(rows[0]).getByText("Enacted")).toBeInTheDocument();
    expect(screen.getByTestId("drep-recent-votes-view-all")).toHaveAttribute("href", "/dashboard?tab=governance");
    expect(screen.getByTestId("dRep-id-display-card-dashboard")).toHaveTextContent("drep1example");
    expect(screen.getByTestId("retire-button")).toHaveAttribute("href", "/my/drep/retire");
  });

  it("hides the discussions tab while the forum is off", () => {
    renderAt("/dashboard?tab=discussions");
    expect(screen.queryByTestId("drep-dashboard-tab-discussions")).not.toBeInTheDocument();
    expect(screen.getByTestId("drep-dashboard-panel-overview")).toBeInTheDocument();
  });

  it("totals the votes, filters by outcome and opens a rationale", () => {
    renderAt("/dashboard?tab=governance");
    expect(screen.getByTestId("drep-voting-history-totals")).toHaveTextContent(
      "2 Total Votes · Yes: 1 (50%) · No: 1 (50%) · Abstain: 0 (0%)",
    );
    expect(screen.getAllByTestId("drep-vote-row")).toHaveLength(2);

    fireEvent.click(screen.getByTestId("drep-votes-status"));
    fireEvent.click(screen.getByTestId("enacted-radio"));
    expect(screen.getAllByTestId("drep-vote-row")).toHaveLength(1);

    fireEvent.click(screen.getByTestId("drep-vote-view-rationale"));
    expect(screen.getByTestId("drep-rationale-text")).toHaveTextContent("Because it funds tooling.");
  });

  it("totals no votes after the votes failed to load", () => {
    mocks.votesError = true;
    renderAt("/dashboard?tab=governance");
    expect(screen.getByTestId("drep-voting-history-totals")).toHaveTextContent("—");
    expect(screen.getByTestId("drep-voting-history-totals")).not.toHaveTextContent("0 Total Votes");
  });

  it("draws no voting power trend until the backend serves the history", () => {
    renderAt();
    expect(screen.queryByTestId("drep-voting-power-bars")).toBeNull();
  });

  it("says delegators are unavailable until the backend serves them", () => {
    renderAt("/dashboard?tab=governance");
    fireEvent.click(screen.getByTestId("drep-activity-tab-delegators"));
    expect(screen.getByTestId("drep-delegators-unavailable")).toBeInTheDocument();
    expect(screen.queryByTestId("drep-delegation-distribution")).not.toBeInTheDocument();
  });

  it("lists delegators and their share once served", () => {
    mocks.delegators = query({
      isServed: true,
      data: {
        elements: [
          { stakeAddress: "stake1uxone", votingPower: "500000000", delegatedAt: { epoch: 9, time: "2026-03-15T00:00:00Z" } },
          { stakeAddress: "stake1uxtwo", votingPower: "300000000", delegatedAt: null },
        ],
        total: 2,
        page: 1,
        pageSize: 12,
      },
    });
    renderAt("/dashboard?tab=governance");
    expect(screen.getByTestId("drep-delegation-distribution")).toHaveTextContent(
      "Top 2 delegators hold 40.0% of your total voting power.",
    );
    fireEvent.click(screen.getByTestId("drep-activity-tab-delegators"));
    expect(screen.getAllByTestId("drep-delegator-row")).toHaveLength(2);
  });

  it("dates a delegator by its epoch when the delegation has no time", () => {
    mocks.delegators = query({
      isServed: true,
      data: {
        elements: [
          { stakeAddress: "stake1uxone", votingPower: "500000000", delegatedAt: { epoch: 9, time: null } },
          { stakeAddress: "stake1uxtwo", votingPower: "300000000", delegatedAt: null },
        ],
        total: 2,
        page: 1,
        pageSize: 12,
      },
    });
    renderAt("/dashboard?tab=governance");
    fireEvent.click(screen.getByTestId("drep-activity-tab-delegators"));
    const rows = screen.getAllByTestId("drep-delegator-row");
    expect(rows[0]).toHaveTextContent("Epoch 9");
    expect(rows[1]).toHaveTextContent("–");
  });

  it("calls a past delegation to this DRep Yourself, though history ids are CIP-129", () => {
    // A key DRep's CIP-129 id: header byte 0x22, then the 28-byte key hash.
    const cip129 = (hash: string) =>
      bech32.encode("drep", bech32.toWords(Buffer.concat([Buffer.from([0x22]), Buffer.from(hash, "hex")])));
    mocks.delegationHistory = query({
      isServed: true,
      data: {
        elements: [
          { target: { type: "drep", dRepId: cip129("ef".repeat(28)) }, at: { epoch: 10, time: "2026-06-01T00:00:00Z" }, txHash: "t2" },
          { target: { type: "drep", dRepId: cip129("cd".repeat(28)) }, at: { epoch: 8, time: null }, txHash: "t1" },
        ],
        total: 2,
        page: 1,
        pageSize: 100,
      },
    });
    renderAt("/dashboard?tab=governance");
    fireEvent.click(screen.getByTestId("drep-activity-tab-delegations"));
    const rows = screen.getAllByTestId("drep-delegation-row");
    expect(rows[0]).not.toHaveTextContent("Yourself");
    expect(rows[1]).toHaveTextContent("Yourself");
    // An undated delegation shows its epoch, as the History Log does.
    expect(rows[1]).toHaveTextContent("Epoch 8");
  });

  it("names a past DRep only from a document that passed its check", () => {
    const cip129 = (hash: string) =>
      bech32.encode("drep", bech32.toWords(Buffer.concat([Buffer.from([0x22]), Buffer.from(hash, "hex")])));
    mocks.dRep = { ...mocks.dRep, givenName: "Robin" };
    mocks.delegationHistory = query({
      isServed: true,
      data: {
        elements: [
          { target: { type: "drep", dRepId: cip129("ef".repeat(28)) }, at: { epoch: 10, time: null }, txHash: "t2" },
        ],
        total: 1,
        page: 1,
        pageSize: 100,
      },
    });
    const showRow = () => {
      renderAt("/dashboard?tab=governance");
      fireEvent.click(screen.getByTestId("drep-activity-tab-delegations"));
      return screen.getAllByTestId("drep-delegation-row")[0];
    };
    expect(showRow()).toHaveTextContent("Robin");
    cleanup();

    mocks.documentStatus = "INVALID_HASH";
    expect(showRow()).not.toHaveTextContent("Robin");
  });

  it("lists only the wallet's own submissions, once records carry a return address", async () => {
    const own = bech32.encode("stake", bech32.toWords((STAKE_HEX.match(/../g) ?? []).map((h) => parseInt(h, 16))));
    renderAt("/dashboard?tab=governance");
    fireEvent.click(screen.getByTestId("drep-activity-tab-proposals"));
    expect(screen.getByTestId("drep-proposals-unknown")).toBeInTheDocument();

    mocks.actions = [
      record("a", { deposit_return_address: own }),
      record("b", { deposit_return_address: "stake1someoneelse" }),
    ];
    renderAt("/dashboard?tab=governance");
    fireEvent.click(screen.getAllByTestId("drep-activity-tab-proposals")[1]);
    expect(screen.getAllByTestId("drep-proposal-row")).toHaveLength(1);
  });

  it("exports the votes as CSV", async () => {
    const created: Blob[] = [];
    URL.createObjectURL = vi.fn((blob: Blob) => {
      created.push(blob);
      return "blob:x";
    });
    URL.revokeObjectURL = vi.fn();
    const click = vi.spyOn(HTMLAnchorElement.prototype, "click").mockImplementation(() => {});
    renderAt("/dashboard?tab=governance");
    fireEvent.click(screen.getByTestId("drep-dashboard-export-csv"));
    expect(click).toHaveBeenCalled();
    const text = await new Promise<string>((resolve) => {
      const reader = new FileReader();
      reader.onload = () => resolve(String(reader.result));
      reader.readAsText(created[0]);
    });
    expect(text.split("\r\n")[0]).toBe("Governance action,Action ID,Type,Vote,Epoch,Voted at,Outcome,Rationale URL");
    expect(text).toContain("Action a,");
    click.mockRestore();
  });

  it("shows the latest registration, with a note, before history is served", () => {
    renderAt("/dashboard?tab=history");
    const rows = screen.getAllByTestId("drep-history-row");
    expect(rows).toHaveLength(1);
    expect(rows[0]).toHaveTextContent("Registered");
    expect(screen.getByTestId("drep-history-partial")).toBeInTheDocument();
    fireEvent.click(screen.getByTestId("drep-history-open"));
    expect(screen.getByTestId("drep-history-dialog-hash")).toHaveTextContent("regtx");
  });

  it("reads the served history, and offers a retry when it fails", () => {
    const refetch = vi.fn();
    mocks.history = query({ isServed: true, isError: true, refetch });
    const { unmount } = renderAt("/dashboard?tab=history");
    fireEvent.click(within(screen.getByTestId("drep-history-error")).getByRole("button"));
    expect(refetch).toHaveBeenCalled();
    unmount();

    mocks.history = query({
      isServed: true,
      data: {
        elements: [
          { kind: "retired", status: "retired", at: { epoch: 9, time: "2026-09-12T09:08:00Z" }, txHash: "t2", anchor: null },
          { kind: "statusChanged", status: "inactive", at: { epoch: 8, time: "2026-09-01T18:45:00Z" }, txHash: null, anchor: null },
        ],
        total: 2,
        page: 1,
        pageSize: 100,
      },
    });
    renderAt("/dashboard?tab=history");
    const rows = screen.getAllByTestId("drep-history-row");
    expect(rows[0]).toHaveTextContent("Retired");
    expect(rows[1]).toHaveTextContent("Participation threshold not met");
    expect(screen.queryByTestId("drep-history-partial")).not.toBeInTheDocument();
  });

  it("dates an undated history row by its epoch, and keeps it in epoch order", () => {
    mocks.history = query({
      isServed: true,
      data: {
        elements: [
          { kind: "retired", status: "retired", at: { epoch: 9, time: "2026-09-12T09:08:00Z" }, txHash: "t2", anchor: null },
          { kind: "statusChanged", status: "inactive", at: { epoch: 10, time: null }, txHash: null, anchor: null },
        ],
        total: 2,
        page: 1,
        pageSize: 100,
      },
    });
    renderAt("/dashboard?tab=history");
    const rows = screen.getAllByTestId("drep-history-row");
    expect(rows[0]).toHaveTextContent("Epoch 10");
    expect(rows[0]).not.toHaveTextContent("1970");
    expect(rows[1]).toHaveTextContent("Retired");
    fireEvent.click(rows[0]);
    expect(screen.getByTestId("drep-history-dialog")).toHaveTextContent("Epoch 10");
    expect(screen.getByTestId("drep-history-dialog")).not.toHaveTextContent("1970");
  });

  it("shows a voting power with no figure as unknown, not 0", () => {
    const data = {
      voter: { ...voter, votingPower: null },
      dRep: { ...mocks.dRep, votingPower: null },
      dRepID: "cd".repeat(28),
    } as unknown as DashboardData;
    render(
      <QueryClientProvider client={new QueryClient()}>
        <MemoryRouter><RepresentationCard data={data} /></MemoryRouter>
      </QueryClientProvider>,
    );
    expect(screen.getByTestId("drep-representation-voting-power")).toHaveTextContent("₳ —");
  });

  it("reports participation from the registration epoch and the voting streak", () => {
    mocks.dRep = { ...mocks.dRep, registrationDate: null, registrationEpoch: 8 };
    renderAt("/dashboard?tab=activity");
    expect(screen.getByTestId("drep-activity-participation")).toHaveTextContent("100%");
    expect(screen.getByTestId("drep-activity-participation")).toHaveTextContent(
      "2 of 2 actions since registering in epoch 8",
    );
    expect(screen.getByTestId("drep-activity-streak")).toHaveTextContent("2 Epochs");
    expect(screen.getAllByTestId("drep-epoch-row")[0]).toHaveTextContent("10 (Current)");
  });

  it("reports no participation while the registration epoch is unknown", () => {
    // Only the newest certificate's date, which a profile update moves.
    renderAt("/dashboard?tab=activity");
    expect(screen.getByTestId("drep-activity-participation")).toHaveTextContent("—");
    expect(screen.getByTestId("drep-activity-participation")).toHaveTextContent("Registration date unknown");
    expect(screen.getByTestId("drep-activity-participation")).not.toHaveTextContent("%");
    expect(screen.getByTestId("drep-activity-pattern")).toHaveTextContent("Registration date unknown");
  });
});
