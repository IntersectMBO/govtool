import { fireEvent, render, screen } from "@testing-library/react";
import { AxiosError, AxiosHeaders } from "axios";
import { MemoryRouter, Route, Routes, useNavigate } from "react-router";
import { beforeEach, describe, expect, it, vi } from "vitest";

// Before the page: the theme and the nav items import each other, and this
// order loads the theme first.
import "@consts";
import { getGovActionCIP129Id } from "@/utils/getGovActionId";
import { GovernanceActionDetails } from "./GovernanceActionDetails";

const TX = "ab".repeat(32);
const ID = getGovActionCIP129Id(TX, 0);

const mocks = vi.hoisted(() => ({
  error: null as unknown,
  record: vi.fn(),
}));

vi.mock("@hooks", () => ({
  useGetProposalQuery: () => ({
    data: undefined,
    isLoading: false,
    error: mocks.error,
  }),
  useScreenDimension: () => ({ isMobile: false, screenWidth: 1400 }),
  useTranslation: () => ({ t: (key: string) => key }),
}));
vi.mock("@/hooks/queries/useGetGovernanceActionRecordQuery", () => ({
  useGetGovernanceActionRecordQuery: mocks.record,
}));
vi.mock("@context", () => ({ useCardano: () => ({}), useModal: () => ({}) }));
vi.mock("@/hooks/mutations", () => ({
  useValidateMutation: () => ({ validateMetadata: vi.fn() }),
}));
vi.mock("@molecules", () => ({
  Breadcrumbs: () => null,
  LoadFailed: () => <p>load failed</p>,
}));
vi.mock("@organisms", () => ({
  Footer: () => null,
  GovernanceActionDetailsCard: () => null,
  TopNav: () => null,
}));

const Back = () => {
  const navigate = useNavigate();
  return (
    <button type="button" onClick={() => navigate(-1)}>
      browser back
    </button>
  );
};

const failure = (status: number, message = "") =>
  new AxiosError("failed", String(status), undefined, undefined, {
    config: { headers: new AxiosHeaders() },
    data: { message },
    headers: {},
    status,
    statusText: "",
  });

const record = (read: {
  governanceAction?: unknown;
  isGovernanceActionLoading?: boolean;
  governanceActionError?: unknown;
}) =>
  mocks.record.mockReturnValue({
    governanceAction: undefined,
    isGovernanceActionLoading: false,
    governanceActionError: null,
    ...read,
  });

const open = () =>
  render(
    <MemoryRouter initialEntries={["/from", `/actions/${ID}`]} initialIndex={1}>
      <Back />
      <Routes>
        <Route path="/from" element={<p>came from here</p>} />
        <Route path="/actions/history/:id" element={<p>outcome</p>} />
        <Route path="/actions/:proposalId" element={<GovernanceActionDetails />} />
      </Routes>
    </MemoryRouter>,
  );

// An action the backend does not have live: ended, or not indexed yet.
describe("GovernanceActionDetails of an action that is not live", () => {
  beforeEach(() => {
    mocks.record.mockReset();
    mocks.error = failure(404, `Proposal with id: ${TX}#0 not found`);
  });

  it("opens an ended action's outcome in place of its page, so Back leaves it", () => {
    record({ governanceAction: { tx_hash: TX } });
    open();
    expect(mocks.record).toHaveBeenCalledWith(ID);
    expect(screen.getByText("outcome")).toBeVisible();

    fireEvent.click(screen.getByText("browser back"));
    expect(screen.getByText("came from here")).toBeVisible();
  });

  it("stays on the page of an action the backend has not indexed yet", () => {
    record({ governanceActionError: failure(404) });
    open();
    expect(screen.queryByText("outcome")).toBeNull();
    expect(screen.getByText("govActions.withIdNotExist.partOne")).toBeVisible();
  });

  it("does not say the action is missing while its outcome is looked up", () => {
    record({ isGovernanceActionLoading: true });
    open();
    expect(screen.getByRole("progressbar")).toBeVisible();
    expect(screen.queryByText("govActions.withIdNotExist.partOne")).toBeNull();
  });

  it("says the action could not be loaded when its outcome cannot be read", () => {
    record({ governanceActionError: failure(503) });
    open();
    expect(screen.getByText("load failed")).toBeVisible();
    expect(screen.queryByText("outcome")).toBeNull();
  });
});

it("looks up no outcome while the action is live or its read failed", () => {
  mocks.error = failure(503);
  record({});
  open();
  expect(mocks.record).toHaveBeenCalledWith("");
  expect(screen.getByText("load failed")).toBeVisible();
});
