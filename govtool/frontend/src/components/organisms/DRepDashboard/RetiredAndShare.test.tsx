import { beforeEach, describe, expect, it, vi } from "vitest";
import { act, fireEvent, render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";

import "@/i18n";
import type { VoterInfo } from "@/models";

import { RetiredDRepDashboard } from "./RetiredDRepDashboard";
import { ShareDialog, ShareDRepDialog } from "./ShareDRepDialog";

const mocks = vi.hoisted(() => ({
  addErrorAlert: vi.fn(),
  history: {} as Record<string, unknown>,
  votes: [] as unknown[],
  dRep: {} as Record<string, unknown>,
  growth: { isServed: false } as Record<string, unknown>,
  votesState: { isLoading: false, isError: false },
}));

vi.mock("@/context/appContext", () => ({
  useAppContext: () => ({ epochParams: { epoch_no: 600, drep_deposit: 500000000 } }),
}));
vi.mock("@/context/snackbar", () => ({
  useSnackbar: () => ({ addErrorAlert: mocks.addErrorAlert, addSuccessAlert: vi.fn() }),
}));
vi.mock("@/hooks/queries/useGetDrepDetailsQuery", () => ({
  useGetDRepDetailsQuery: () => ({ dRep: mocks.dRep, isLoading: false }),
}));
vi.mock("@/hooks/queries/useDRepDashboard", () => ({
  useDRepDashboardVotes: () => ({
    votes: mocks.votesState.isLoading || mocks.votesState.isError ? undefined : mocks.votes,
    ...mocks.votesState,
  }),
  useDRepHistory: () => mocks.history,
  useDRepVotingPowerHistory: () => mocks.growth,
}));

const voter = {
  givenName: "Jordan",
  isRegisteredAsDRep: false,
  wasRegisteredAsDRep: true,
  votingPower: null,
  deposit: 0,
  objectives: "Transparency",
  motivations: null,
} as unknown as VoterInfo;

const vote = (n: number, choice: string) => ({
  vote: { vote: choice, epochNo: 500 + n, date: `2026-09-${10 + n}T00:00:00Z` },
  proposal: { txHash: `t${n}`, index: 0, type: "InfoAction", title: `Action ${n}` },
});

const renderRetired = () =>
  render(
    <MemoryRouter>
      <RetiredDRepDashboard actionCards={<div>cards</div>} dRepID={"cd".repeat(28)} voter={voter} />
    </MemoryRouter>,
  );

describe("RetiredDRepDashboard", () => {
  beforeEach(() => {
    mocks.dRep = {
      view: "drep1retired",
      status: "Retired",
      registrationDate: "2025-03-15T00:00:00Z",
      votingPower: 3_200_000_000_000,
      motivations: "From the DRep record",
      identityReferences: [],
      linkReferences: [{ "@type": "Links", label: "Blog", uri: "https://blog.example" }],
    };
    mocks.history = { isServed: false };
    mocks.growth = { isServed: false };
    mocks.votesState = { isLoading: false, isError: false };
    mocks.votes = [vote(1, "yes"), vote(2, "no"), vote(3, "abstain"), vote(4, "yes")];
  });

  it("shows the retired state and the way back", () => {
    renderRetired();
    expect(screen.getByTestId("dashboard-role-pill")).toHaveTextContent("Retired");
    expect(screen.getByTestId("retired-drep-banner")).toBeInTheDocument();
    expect(screen.getByTestId("register-button")).toHaveAttribute("href", "/my/drep/register");
    // Every vote the credential cast, across registrations, so labelled as such.
    expect(screen.getByTestId("retired-total-votes")).toHaveTextContent("Lifetime Votes Cast");
    expect(screen.getByTestId("retired-total-votes")).toHaveTextContent("4 proposals");
    expect(screen.getAllByTestId("retired-archived-vote")).toHaveLength(3);
    expect(screen.getByText("cards")).toBeInTheDocument();
  });

  it("asks for today's deposit to return, and dates no refund it cannot see", () => {
    renderRetired();
    expect(screen.getByTestId("retired-return-card")).toHaveTextContent("500 ADA deposit");
    expect(screen.getByTestId("retired-deposit-note")).toHaveTextContent(
      "Your DRep deposit was returned to your wallet when the retirement was confirmed.",
    );
  });

  it("fills profile fields the voter record leaves empty from the DRep record", () => {
    renderRetired();
    expect(screen.getByText("From the DRep record")).toBeInTheDocument();
  });

  it("never shows today's voting power as the final figure", () => {
    // 3.2M ada today; without a history the figure at retirement is unknown.
    renderRetired();
    expect(screen.getByTestId("retired-final-power")).toHaveTextContent("—");
    expect(screen.getByTestId("retired-peak")).toHaveTextContent("—");
    expect(screen.getByTestId("retired-final-power")).not.toHaveTextContent("3,200,000");
  });

  it("takes the final and peak figures from the history up to the retirement", () => {
    mocks.history = {
      isServed: true,
      data: {
        elements: [{ kind: "retired", status: "retired", at: { epoch: 590, time: "2026-08-20T00:00:00Z" }, txHash: "r", anchor: null }],
      },
    };
    mocks.growth = {
      isServed: true,
      data: [
        { epoch: 580, votingPower: "5000000000", delegators: 4 },
        { epoch: 585, votingPower: "not a number", delegators: 4 },
        { epoch: 590, votingPower: "2000000000", delegators: 3 },
        { epoch: 591, votingPower: "0", delegators: 0 },
      ],
    };
    renderRetired();
    expect(screen.getByTestId("retired-final-power")).toHaveTextContent("₳ 2,000");
    expect(screen.getByTestId("retired-peak")).toHaveTextContent("₳ 5,000");
  });

  it("counts no votes while they load or after the read fails", () => {
    mocks.votesState = { isLoading: false, isError: true };
    renderRetired();
    expect(screen.getByTestId("retired-total-votes")).toHaveTextContent("—");
    expect(screen.queryByText("No votes were cast during this tenure.")).toBeNull();
  });

  it("shows the registration date until the retirement date is known", () => {
    renderRetired();
    expect(screen.getByTestId("retired-tenure")).toHaveTextContent("March 15, 2025");
  });

  it("shows the tenure once the history dates the retirement", () => {
    mocks.history = {
      isServed: true,
      data: {
        elements: [{ kind: "retired", status: "retired", at: { epoch: 590, time: "2026-08-20T00:00:00Z" }, txHash: "r", anchor: null }],
      },
    };
    renderRetired();
    expect(screen.getByTestId("retired-tenure")).toHaveTextContent("17 months");
  });
});

describe("ShareDRepDialog", () => {
  it("shows a shortened DRep id but copies the whole URL, under the test ids it is given", () => {
    const writeText = vi.fn(() => Promise.resolve());
    Object.assign(navigator, { clipboard: { writeText } });
    const id = "drep1example7m4k2v9n6p3qwertyuiopasdfghjklp2q9r6s3t8v5";
    render(
      <ShareDRepDialog
        buttonTestId="share-button"
        copyTestId="copy-link-from-share-button"
        dRepId={id}
        link={`https://gov.tools/dreps/${id}`}
      />,
    );
    fireEvent.click(screen.getByTestId("share-button"));
    expect(screen.getByTestId("share-drep-url")).toHaveValue("drep1example7m4k2v…p2q9r6s3t8v5");
    fireEvent.click(screen.getByTestId("copy-link-from-share-button"));
    expect(writeText).toHaveBeenCalledWith(`https://gov.tools/dreps/${id}`);
  });

  const link = "https://gov.tools/dreps/drep1abc";

  it("copies the profile URL and offers encoded share links", async () => {
    const writeText = vi.fn(() => Promise.resolve());
    Object.assign(navigator, { clipboard: { writeText } });
    render(<ShareDRepDialog link={link} />);
    fireEvent.click(screen.getByTestId("share-drep-button"));
    expect(screen.getByTestId("share-drep-url")).toHaveValue(link);
    fireEvent.click(screen.getByTestId("share-drep-copy"));
    expect(writeText).toHaveBeenCalledWith(link);
    const x = screen.getByTestId("share-drep-x");
    expect(x.getAttribute("href")).toContain(encodeURIComponent(link));
    // Also shared from other people's profiles, so never "My DRep profile".
    expect(x.getAttribute("href")).toContain(encodeURIComponent("A DRep profile on GovTool"));
    expect(x).toHaveAttribute("rel", "noopener noreferrer");
    expect(x).toHaveAttribute("target", "_blank");
    expect(screen.getByTestId("share-drep-email").getAttribute("href")).toMatch(/^mailto:\?/);
  });

  it("reports a copy to onCopied only once the clipboard took it", async () => {
    const onCopied = vi.fn();
    Object.assign(navigator, { clipboard: { writeText: vi.fn(() => Promise.resolve()) } });
    render(<ShareDialog link={link} onCopied={onCopied} />);
    fireEvent.click(screen.getByTestId("share-drep-button"));
    await act(async () => {
      fireEvent.click(screen.getByTestId("share-drep-copy"));
    });
    expect(onCopied).toHaveBeenCalledTimes(1);
  });

  it("reports nothing and keeps Copy when the clipboard refuses", async () => {
    const onCopied = vi.fn();
    const writeText = vi.fn(() => Promise.reject(new Error("denied")));
    Object.assign(navigator, { clipboard: { writeText } });
    render(<ShareDialog link={link} onCopied={onCopied} />);
    fireEvent.click(screen.getByTestId("share-drep-button"));
    await act(async () => {
      fireEvent.click(screen.getByTestId("share-drep-copy"));
    });
    expect(writeText).toHaveBeenCalledWith(link);
    expect(onCopied).not.toHaveBeenCalled();
    expect(screen.getByTestId("share-drep-copy")).not.toHaveTextContent(/copied/i);
    expect(mocks.addErrorAlert).toHaveBeenCalledWith(
      "Could not copy. Your browser blocked the clipboard.",
    );
  });

  it("opens the share sites in a new tab, but not the mail link", () => {
    render(<ShareDialog link={link} />);
    fireEvent.click(screen.getByTestId("share-drep-button"));
    expect(screen.getByTestId("share-drep-x")).toHaveAttribute("target", "_blank");
    expect(screen.getByTestId("share-drep-email")).not.toHaveAttribute("target");
  });
});
