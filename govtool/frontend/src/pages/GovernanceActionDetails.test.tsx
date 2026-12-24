import { fireEvent, render, screen } from "@testing-library/react";
import { AxiosError, AxiosHeaders } from "axios";
import { MemoryRouter, Route, Routes, useNavigate } from "react-router";
import { describe, expect, it, vi } from "vitest";

// Before the page: the theme and the nav items import each other, and this
// order loads the theme first.
import "@consts";
import { getGovActionCIP129Id } from "@/utils/getGovActionId";
import { GovernanceActionDetails } from "./GovernanceActionDetails";

const TX = "ab".repeat(32);
const ID = getGovActionCIP129Id(TX, 0);

const mocks = vi.hoisted(() => ({ error: null as unknown }));

vi.mock("@hooks", () => ({
  useGetProposalQuery: () => ({
    data: undefined,
    isLoading: false,
    error: mocks.error,
  }),
  useScreenDimension: () => ({ isMobile: false, screenWidth: 1400 }),
  useTranslation: () => ({ t: (key: string) => key }),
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

describe("GovernanceActionDetails", () => {
  it("opens an ended action's outcome in place of its page, so Back leaves it", () => {
    mocks.error = new AxiosError("failed", "404", undefined, undefined, {
      config: { headers: new AxiosHeaders() },
      data: { message: `Proposal with id: ${TX}#0 not found` },
      headers: {},
      status: 404,
      statusText: "",
    });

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
    expect(screen.getByText("outcome")).toBeVisible();

    fireEvent.click(screen.getByText("browser back"));
    expect(screen.getByText("came from here")).toBeVisible();
  });
});
