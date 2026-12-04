import { render, screen } from "@testing-library/react";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { DashboardGovernanceActionsVotedOn } from "./DashboardGovernanceActionsVotedOn";
import { GovernanceActionsToVote } from "./GovernanceActionsToVote";

// What each list's hook reports; the rest of the page is out of scope.
const lists = vi.hoisted(() => ({
  proposals: {} as Record<string, unknown>,
  votes: {} as Record<string, unknown>,
}));

vi.mock("@context", () => ({
  useCardano: () => ({ pendingTransaction: {}, isEnableLoading: false }),
  useDataActionsBar: () => ({
    debouncedSearchText: "",
    chosenSorting: "",
    chosenFilters: [],
  }),
}));

vi.mock("@hooks", () => ({
  useFetchNextPageDetector: () => undefined,
  useGetProposalsInfiniteQuery: () => lists.proposals,
  useGetDRepVotesQuery: () => lists.votes,
  useSaveScrollPosition: () => () => undefined,
  useScreenDimension: () => ({ isMobile: false, screenWidth: 1400 }),
  useTranslation: () => ({ t: (key: string) => key }),
}));

vi.mock("@atoms", () => ({
  Typography: ({ children }: { children?: React.ReactNode }) => (
    <p>{children}</p>
  ),
}));

vi.mock("@molecules", () => ({
  SearchNotReady: () => <p>search not ready</p>,
  LoadFailed: () => <p>load failed</p>,
}));

vi.mock("@organisms", () => ({
  ValidatedGovernanceActionCard: () => <p>card</p>,
  ValidatedGovernanceVotedOnCard: () => <p>card</p>,
}));

vi.mock("@utils", () => ({
  removeDuplicatedProposals: (proposals?: unknown[]) => proposals ?? [],
}));

describe("dashboard lists when their read fails", () => {
  beforeEach(() => {
    lists.proposals = {
      isProposalsFetching: false,
      isProposalsFetchingNextPage: false,
      isProposalsLoading: false,
      isSearchNotReady: false,
      isLoadFailed: true,
      proposals: undefined,
      proposalsfetchNextPage: vi.fn(),
      proposalsHaveNextPage: false,
    };
    lists.votes = {
      data: [],
      areDRepVotesLoading: false,
      isSearchNotReady: false,
      isLoadFailed: true,
    };
  });

  it("says the actions to vote on could not be loaded, not that none matched", () => {
    render(<GovernanceActionsToVote />);
    expect(screen.getByText("load failed")).toBeVisible();
    expect(screen.queryByText("govActions.noResultsForTheSearch")).toBeNull();
  });

  it("says the DRep's votes could not be loaded, not that it never voted", () => {
    render(<DashboardGovernanceActionsVotedOn />);
    expect(screen.getByText("load failed")).toBeVisible();
    expect(screen.queryByText("govActions.youHaventVotedYet")).toBeNull();
  });
});
