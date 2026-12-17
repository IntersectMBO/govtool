import { describe, expect, it, vi, beforeEach } from "vitest";
import { fireEvent, render, screen, waitFor } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { useEffect } from "react";

import { DRepDirectoryContent } from "./DRepDirectoryContent";

const mocks = vi.hoisted(() => ({
  mounts: 0,
  currentDelegation: { dRepView: null, dRepHash: null } as unknown,
  dRepList: [] as unknown[],
  delegate: vi.fn(),
}));

type MockDRep = { drepId: string };

vi.mock("@organisms", () => ({
  AutomatedVotingOptions: () => null,
  DRepBanner: () => null,
  DRepCard: ({ dRep, onDelegate }: { dRep: MockDRep; onDelegate?: () => void }) =>
    (onDelegate ? (
      <button data-testid={`delegate-${dRep.drepId}`} onClick={onDelegate} type="button">
        delegate
      </button>
    ) : null),
  DelegationReviewDialog: ({
    dRep,
    onConfirm,
  }: {
    dRep?: MockDRep;
    onConfirm: () => void;
  }) => {
    useEffect(() => {
      mocks.mounts += 1;
    }, []);
    return dRep ? (
      <button data-testid="review-confirm" onClick={onConfirm} type="button">
        confirm
      </button>
    ) : null;
  },
}));

vi.mock("@molecules", () => ({
  EmptyStateDrepDirectory: () => null,
  PageTitle: () => null,
  SearchField: () => null,
  SearchNotReady: () => null,
  SortSelect: () => null,
}));

vi.mock("@/components/molecules/PaginationFooter", () => ({
  PaginationFooter: () => null,
}));

vi.mock("@atoms", () => ({
  Button: () => null,
  Typography: ({ children }: { children: React.ReactNode }) => <span>{children}</span>,
}));

vi.mock("@consts", () => ({
  DREP_DIRECTORY_FILTERS: [],
  PATHS: { registerAsdRep: "/my/drep/register", dRepDirectoryDRep: "/dreps/:dRepId" },
}));

vi.mock("@utils", () => ({
  isSameDRep: () => false,
  uniqBy: <T, >(items: T[]) => items,
  parseBoolean: () => false,
  correctDRepDirectoryFormat: () => "0",
  adaOrUnknown: () => "0",
}));

vi.mock("@context", () => ({
  getRememberedListView: () => undefined,
  useCardano: () => ({ dRepID: "", pendingTransaction: {}, stakeKey: "stake_test1" }),
  useDataActionsBar: () => ({
    searchText: "",
    debouncedSearchText: "",
    setSearchText: vi.fn(),
    lastPath: "/dreps",
    isDRepDirectoryViewKept: true,
    chosenFilters: [],
    chosenSorting: "VotingPower",
    setChosenFilters: vi.fn(),
    setChosenSorting: vi.fn(),
  }),
  useFeatureFlag: () => ({
    dRepDirectorySort: {
      isAvailable: true,
      options: [],
      isSelectionStale: () => false,
      fallbackSelection: () => "VotingPower",
    },
  }),
  useModal: () => ({ openModal: vi.fn() }),
  usePagination: () => ({ page: 1, pageSize: 12, setPage: vi.fn(), setPageSize: vi.fn() }),
}));

vi.mock("@hooks", () => ({
  useDelegateTodRep: () => ({ delegate: mocks.delegate, isDelegating: null }),
  useGetAdaHolderVotingPowerQuery: () => ({ votingPower: 1 }),
  useGetAdaHolderCurrentDelegationQuery: () => ({
    currentDelegation: mocks.currentDelegation,
  }),
  useGetDRepDetailsQuery: () => ({ dRep: undefined }),
  useGetDRepListPaginatedQuery: () => ({
    dRepData: mocks.dRepList,
    isFetching: false,
    isPreviousData: false,
    total: 0,
    baselineTotalForStatus: 0,
    isSearchNotReady: false,
  }),
}));

const renderPage = () => (
  <MemoryRouter>
    <DRepDirectoryContent isConnected />
  </MemoryRouter>
);

describe("DRepDirectoryContent", () => {
  beforeEach(() => {
    mocks.mounts = 0;
    mocks.currentDelegation = { dRepView: null, dRepHash: null };
    mocks.dRepList = [];
    mocks.delegate.mockReset();
  });

  it("delegates to the reviewed DRep by hash, saying whether it is a script", async () => {
    const hash = "ab".repeat(28);
    mocks.dRepList = [
      { drepId: hash, view: "drep_script1fixture", isScriptBased: true, doNotList: false },
    ];
    render(renderPage());

    fireEvent.click(screen.getByTestId(`delegate-${hash}`));
    fireEvent.click(screen.getByTestId("review-confirm"));

    await waitFor(() =>
      expect(mocks.delegate).toHaveBeenCalledWith(hash, { isScriptBased: true }));
  });

  it("keeps the delegation dialog mounted while the page shows its loader", () => {
    const { rerender } = render(renderPage());
    expect(mocks.mounts).toBe(1);

    // After signing, the delegation query is re-keyed by the transaction and
    // reads undefined until it loads, which shows the loader.
    mocks.currentDelegation = undefined;
    rerender(renderPage());
    mocks.currentDelegation = { dRepView: null, dRepHash: null };
    rerender(renderPage());

    expect(mocks.mounts).toBe(1);
  });
});
