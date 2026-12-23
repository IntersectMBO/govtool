import { fireEvent, render, screen, waitFor, within } from "@testing-library/react";
import { MemoryRouter, useLocation } from "react-router";
import { describe, expect, it, vi } from "vitest";

import "@/i18n";

import type { GovernanceActionRecord } from "@/models/governanceActions";
import { getGovernanceActionCIP129Id } from "@/utils/governanceActions";

import { OutcomeDetails } from "./OutcomeDetails";

vi.mock("@/context/wallet", () => ({ useCardano: () => ({ isEnabled: false }) }));
vi.mock("@/context/snackbar", () => ({ useSnackbar: () => ({ addErrorAlert: vi.fn(), addSuccessAlert: vi.fn() }) }));
vi.mock("@/context/modal", () => ({ useModal: () => ({ openModal: vi.fn() }) }));
vi.mock("@/context/featureFlag", () => ({
  useFeatureFlag: () => ({ isProposalDiscussionForumEnabled: true }),
}));
vi.mock("@/components/organisms/DRepDashboard/ShareDRepDialog", () => ({
  ShareDialog: () => null,
}));
vi.mock("@/components/molecules/GovernanceActionAuthors", () => ({
  GovernanceActionAuthors: () => null,
}));

const NONE = {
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

const action = {
  id: "1",
  tx_hash: "ab".repeat(32),
  index: 1,
  type: "TreasuryWithdrawals",
  description: null,
  expiry_date: "2026-09-02T00:00:00Z",
  expiration: 653,
  time: "2026-07-31T10:00:00Z",
  epoch_no: 646,
  url: "",
  data_hash: "",
  proposal_params: null,
  json_metadata: null,
  status: { ...NONE, expired_epoch: 653 },
  status_times: { ...NO_TIMES, expired_time: "2026-09-02T00:00:00Z" },
  vote_aggregates: [
    {
      role: "drep",
      representation: "count",
      yes: "75",
      no: "2",
      abstain: "10",
      notVoted: "0",
      totalEligible: "87",
      threshold: { numerator: 2, denominator: 3 },
    },
  ],
  prev_gov_action_index: null,
  prev_gov_action_tx_hash: null,
} as unknown as GovernanceActionRecord;

const Where = () => {
  const { pathname, search } = useLocation();
  return <output data-testid="where">{`${pathname}${search}`}</output>;
};

const renderAt = (path: string) =>
  render(
    <MemoryRouter initialEntries={[path]}>
      <OutcomeDetails
        action={action}
        isMetadataLoading={false}
        isProposalLoading={false}
        references={[]}
        title="Withdraw 120,000,000 ada"
      />
      <Where />
    </MemoryRouter>,
  );

describe("OutcomeDetails", () => {
  it("keeps the action's path and names the tab in the query", () => {
    renderAt("/actions/history/gov_action1x");
    fireEvent.click(screen.getByTestId("outcome-tab-votes"));
    expect(screen.getByTestId("where")).toHaveTextContent(
      "/actions/history/gov_action1x?tab=votes",
    );
    fireEvent.click(screen.getByTestId("outcome-tab-overview"));
    expect(screen.getByTestId("where")).toHaveTextContent(
      /^\/actions\/history\/gov_action1x$/,
    );
  });

  it("shows each treasury withdrawal's amount beside its address", () => {
    render(
      <MemoryRouter initialEntries={["/actions/history/x"]}>
        <OutcomeDetails
          action={{ ...action, description: [{ receivingAddress: "stake1a", amount: 120000000000000 }] } as unknown as GovernanceActionRecord}
          isMetadataLoading={false}
          isProposalLoading={false}
          references={[]}
        />
      </MemoryRouter>,
    );
    expect(screen.getByTestId("outcome-withdrawal-0-amount")).toHaveTextContent("₳ 120,000,000");
  });

  it("copies either id or the receiving address from the More menu", async () => {
    const writeText = vi.fn().mockResolvedValue(undefined);
    Object.assign(navigator, { clipboard: { writeText } });
    const address = "stake1uyl49lk2c6vfcvjq9zy0r640rf73k0q";
    const description = [{ receivingAddress: address, amount: 5 }];
    render(
      <MemoryRouter initialEntries={["/actions/history/x"]}>
        <OutcomeDetails
          action={{ ...action, description } as unknown as GovernanceActionRecord}
          isMetadataLoading={false}
          isProposalLoading={false}
          references={[]}
        />
      </MemoryRouter>,
    );
    const open = () => fireEvent.click(screen.getByTestId("outcome-more-button"));

    open();
    fireEvent.click(screen.getByRole("menuitem", { name: "Copy governance action ID" }));
    await waitFor(() => expect(writeText).toHaveBeenLastCalledWith(`${"ab".repeat(32)}#1`));

    open();
    fireEvent.click(screen.getByRole("menuitem", { name: "Copy CIP-129 governance action ID" }));
    await waitFor(() =>
      expect(writeText).toHaveBeenLastCalledWith(getGovernanceActionCIP129Id(action)));

    open();
    fireEvent.click(screen.getByRole("menuitem", { name: "Copy receiving address" }));
    await waitFor(() => expect(writeText).toHaveBeenLastCalledWith(address));
  });

  it("links a visitor without a wallet to the action's forum proposal", () => {
    render(
      <MemoryRouter initialEntries={["/actions/history/x?tab=discussions"]}>
        <OutcomeDetails
          action={action}
          isMetadataLoading={false}
          isProposalLoading={false}
          proposal={{ id: 7, attributes: { prop_comments_number: 2 } }}
          references={[]}
        />
      </MemoryRouter>,
    );
    expect(screen.getByTestId("proposal-7-view-details")).toHaveAttribute(
      "href",
      "/proposals/7",
    );
  });

  it("keeps the abstract's single line breaks and renders its maths", () => {
    render(
      <MemoryRouter initialEntries={["/actions/history/x"]}>
        <OutcomeDetails
          abstract={"First line\nSecond line with $$a^2$$, costing $500 to $250"}
          action={action}
          isMetadataLoading={false}
          isProposalLoading={false}
          references={[]}
        />
      </MemoryRouter>,
    );
    const abstract = screen.getByTestId("governance-action-abstract");
    expect(abstract.querySelector("br")).not.toBeNull();
    expect(abstract.querySelector(".katex")).not.toBeNull();
    // A single $ is an amount, not maths.
    expect(abstract).toHaveTextContent("costing $500 to $250");
  });

  it("loads an image in the abstract only when asked", () => {
    render(
      <MemoryRouter initialEntries={["/actions/history/x"]}>
        <OutcomeDetails
          abstract="See ![chart](https://img.example/chart.png)"
          action={action}
          isMetadataLoading={false}
          isProposalLoading={false}
          references={[]}
        />
      </MemoryRouter>,
    );
    const abstract = screen.getByTestId("governance-action-abstract");
    expect(abstract.querySelector("img")).toBeNull();
    fireEvent.click(within(abstract).getByTestId("markdown-image-button"));
    expect(abstract.querySelector("img")).toHaveAttribute("src", "https://img.example/chart.png");
  });

  it("dates the header by the status its pill shows", () => {
    render(
      <MemoryRouter initialEntries={["/actions/history/x"]}>
        <OutcomeDetails
          action={{
            ...action,
            status: { ...NONE, expired_epoch: 656, dropped_epoch: 657 },
            status_times: { ...NO_TIMES, expired_time: "2026-09-17T00:00:00Z", dropped_time: "2026-09-22T00:00:00Z" },
          }}
          isMetadataLoading={false}
          isProposalLoading={false}
          references={[]}
        />
      </MemoryRouter>,
    );
    const header = screen.getByTestId("single-action-header");
    expect(header).toHaveTextContent("Expired on");
    expect(header).not.toHaveTextContent("Dropped on");
  });

  it("says Not supported, not complete, for a role that votes but has no tally (D158)", () => {
    // A treasury withdrawal: the committee votes on it, but only DReps have a tally.
    renderAt("/actions/history/x?tab=votes");
    screen.getAllByTestId("CC-voting-results-indicator").forEach((indicator) =>
      expect(indicator).toHaveTextContent("Not supported"));
    const breakdown = within(screen.getByTestId("outcome-breakdown"));
    expect(breakdown.getAllByText("Voting Complete")).toHaveLength(1);
    expect(breakdown.getByText("Not supported")).toBeInTheDocument();
  });

  it("words a DRep count tally as yes and no, not as the committee's", () => {
    renderAt("/actions/history/x?tab=votes");
    const breakdown = screen.getByTestId("outcome-breakdown");
    expect(breakdown).not.toHaveTextContent("Constitutional:");
    expect(breakdown).toHaveTextContent("Yes Power:");
  });
});
