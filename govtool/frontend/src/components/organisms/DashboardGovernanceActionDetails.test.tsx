import { fireEvent, render, screen, waitFor } from "@testing-library/react";
import { AxiosError, AxiosHeaders } from "axios";
import { MemoryRouter, Route, Routes, useNavigate } from "react-router";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { ProposalData, ProposalVote } from "@/models";
import { getGovActionCIP129Id } from "@/utils/getGovActionId";
import { DashboardGovernanceActionDetails } from "./DashboardGovernanceActionDetails";

const useGetProposalQuery = vi.fn();
const useGetGovernanceActionRecordQuery = vi.fn();

vi.mock("@hooks", () => ({
  useGetProposalQuery: (id: string, enabled?: boolean) =>
    useGetProposalQuery(id, enabled),
  useGetVoterInfo: () => ({ voter: undefined }),
  useScreenDimension: () => ({ isMobile: false, screenWidth: 1400 }),
  useTranslation: () => ({ t: (key: string) => key }),
}));

vi.mock("@/hooks/queries/useGetGovernanceActionRecordQuery", () => ({
  useGetGovernanceActionRecordQuery: (id: string) =>
    useGetGovernanceActionRecordQuery(id),
}));

vi.mock("@context", () => ({
  useCardano: () => ({ pendingTransaction: {}, isEnableLoading: false }),
}));

vi.mock("@/hooks/mutations", () => ({
  useValidateMutation: () => ({
    validateMetadata: vi.fn().mockResolvedValue({
      status: undefined,
      valid: true,
      issues: [],
      metadata: { title: "Checked title" },
    }),
  }),
}));

vi.mock("@molecules", () => ({
  Breadcrumbs: () => null,
  LoadFailed: () => <p>load failed</p>,
}));

// The card is out of scope: show what the page hands it.
vi.mock("@organisms", () => ({
  GovernanceActionDetailsCard: ({
    proposal,
    vote,
    isDocumentLoading,
  }: {
    proposal: ProposalData;
    vote?: ProposalVote;
    isDocumentLoading?: boolean;
  }) => (
    <p data-testid="card" data-tx={proposal.txHash}>
      {JSON.stringify({
        title: proposal.title,
        authors: proposal.authors?.map((author) => author.name),
        hasJson: proposal.json != null,
        vote: vote?.vote ?? null,
        isDocumentLoading: !!isDocumentLoading,
      })}
    </p>
  ),
}));

const TX = "ab".repeat(32);

const row = {
  txHash: TX,
  index: 0,
  type: "InfoAction",
  url: "https://example.org/ga.jsonld",
  metadataHash: "cd".repeat(32),
  title: null,
  json: null,
  authors: [],
} as unknown as ProposalData;

const myVote = { vote: "yes" } as unknown as ProposalVote;

const openWith = (proposal: ProposalData) =>
  render(
    <MemoryRouter
      initialEntries={[
        {
          pathname: `/ga/${getGovActionCIP129Id(TX, 0)}`,
          state: { proposal, vote: myVote },
        },
      ]}
    >
      <Routes>
        <Route
          path="/ga/:proposalId"
          element={<DashboardGovernanceActionDetails />}
        />
      </Routes>
    </MemoryRouter>,
  );

const card = () => JSON.parse(screen.getByTestId("card").textContent ?? "{}");

describe("DashboardGovernanceActionDetails", () => {
  beforeEach(() => {
    useGetProposalQuery.mockReset();
    useGetGovernanceActionRecordQuery.mockReset().mockReturnValue({
      governanceAction: undefined,
      isGovernanceActionLoading: false,
      governanceActionError: null,
    });
  });

  it("reads the action again for a row that came without its document", async () => {
    useGetProposalQuery.mockReturnValue({
      data: {
        proposal: {
          ...row,
          title: "Backend title",
          json: { body: {} },
          authors: [{ name: "Alice" }],
        },
        vote: null,
      },
      isLoading: false,
      error: null,
    });

    openWith(row);

    expect(useGetProposalQuery).toHaveBeenCalledWith(`${TX}#0`, true);
    await waitFor(() =>
      expect(card()).toEqual({
        // The text the page checked itself, the document and authors read
        // again, and the row's own vote.
        title: "Checked title",
        authors: ["Alice"],
        hasJson: true,
        vote: "yes",
        isDocumentLoading: false,
      }),
    );
  });

  it("shows the row while its document is read, with the authors pending", () => {
    useGetProposalQuery.mockReturnValue({
      data: undefined,
      isLoading: true,
      error: null,
    });

    openWith(row);

    expect(card()).toMatchObject({ isDocumentLoading: true, vote: "yes" });
  });

  it("says the action could not be loaded rather than that it does not exist", () => {
    // Opened by URL, and the read failed (a 501 or a 503, not a 404).
    useGetProposalQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      error: new Error("Request failed with status code 503"),
    });

    render(
      <MemoryRouter initialEntries={[`/ga/${getGovActionCIP129Id(TX, 0)}`]}>
        <Routes>
          <Route
            path="/ga/:proposalId"
            element={<DashboardGovernanceActionDetails />}
          />
        </Routes>
      </MemoryRouter>,
    );

    expect(screen.getByText("load failed")).toBeVisible();
    expect(screen.queryByText("govActions.withIdNotExist.partOne")).toBeNull();
  });

  describe("of an action that is not live", () => {
    const failure = (status: number, message = "") =>
      new AxiosError("failed", String(status), undefined, undefined, {
        config: { headers: new AxiosHeaders() },
        data: { message },
        headers: {},
        status,
        statusText: "",
      });
    const Back = () => {
      const navigate = useNavigate();
      return (
        <button type="button" onClick={() => navigate(-1)}>
          browser back
        </button>
      );
    };
    const openNotLive = (record: {
      governanceAction?: unknown;
      governanceActionError?: unknown;
    }) => {
      useGetProposalQuery.mockReturnValue({
        data: undefined,
        isLoading: false,
        error: failure(404, `Proposal with id: ${TX}#0 not found`),
      });
      useGetGovernanceActionRecordQuery.mockReturnValue({
        governanceAction: undefined,
        isGovernanceActionLoading: false,
        governanceActionError: null,
        ...record,
      });
      render(
        <MemoryRouter
          initialEntries={["/from", `/ga/${getGovActionCIP129Id(TX, 0)}`]}
          initialIndex={1}
        >
          <Back />
          <Routes>
            <Route path="/from" element={<p>came from here</p>} />
            <Route path="/actions/history/:id" element={<p>outcome</p>} />
            <Route
              path="/ga/:proposalId"
              element={<DashboardGovernanceActionDetails />}
            />
          </Routes>
        </MemoryRouter>,
      );
    };

    it("opens an ended action's outcome in place of its page, so Back leaves it", () => {
      openNotLive({ governanceAction: { tx_hash: TX } });
      expect(screen.getByText("outcome")).toBeVisible();

      fireEvent.click(screen.getByText("browser back"));
      expect(screen.getByText("came from here")).toBeVisible();
    });

    it("stays on the page of an action the backend has not indexed yet", () => {
      openNotLive({ governanceActionError: failure(404) });
      expect(screen.queryByText("outcome")).toBeNull();
      expect(
        screen.getByText("govActions.withIdNotExist.partOne"),
      ).toBeVisible();
    });

    it("says the action could not be loaded when its outcome cannot be read", () => {
      openNotLive({ governanceActionError: failure(503) });
      expect(screen.getByText("load failed")).toBeVisible();
    });
  });

  it("does not read again a row that carries its document", () => {
    useGetProposalQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      error: null,
    });

    openWith({ ...row, json: { body: {} }, authors: [{ name: "Bob" }] });

    expect(useGetProposalQuery).toHaveBeenCalledWith(`${TX}#0`, false);
    expect(card()).toMatchObject({ authors: ["Bob"], hasJson: true });
  });
  it("shows the action in the URL after moving from one action's page to another", async () => {
    const TX_B = "ef".repeat(32);
    const actionOf = (tx: string) => ({
      ...row,
      txHash: tx,
      url: "",
      title: tx === TX ? "Action A" : "Action B",
      json: { body: {} },
    });
    useGetProposalQuery.mockImplementation((id: string) => ({
      data: { proposal: actionOf((id ?? "").split("#")[0]), vote: null },
      isLoading: false,
      error: null,
    }));
    const GoToB = () => {
      const navigate = useNavigate();
      return (
        <button
          type="button"
          onClick={() => navigate(`/ga/${getGovActionCIP129Id(TX_B, 0)}`)}
        >
          go to B
        </button>
      );
    };

    render(
      <MemoryRouter initialEntries={[`/ga/${getGovActionCIP129Id(TX, 0)}`]}>
        <GoToB />
        <Routes>
          <Route
            path="/ga/:proposalId"
            element={<DashboardGovernanceActionDetails />}
          />
        </Routes>
      </MemoryRouter>,
    );
    await waitFor(() => expect(screen.getByTestId("card").dataset.tx).toBe(TX));

    fireEvent.click(screen.getByText("go to B"));

    await waitFor(() =>
      expect(screen.getByTestId("card").dataset.tx).toBe(TX_B),
    );
  });
});
