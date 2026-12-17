import { beforeEach, describe, expect, it } from "vitest";
import { act, fireEvent, render, screen } from "@testing-library/react";
import { MemoryRouter, useNavigate } from "react-router";

import { DataActionsBarProvider, useDataActionsBar } from "./dataActionsBar";

const Probe = () => {
  const {
    chosenFilters,
    chosenSorting,
    searchText,
    setChosenFilters,
    setChosenSorting,
    setSearchText,
  } = useDataActionsBar();
  const navigate = useNavigate();
  const button = (label: string, onClick: () => void) => (
    <button onClick={onClick} type="button">
      {label}
    </button>
  );
  return (
    <>
      <span data-testid="sort">{chosenSorting}</span>
      <span data-testid="filters">{chosenFilters.join(",")}</span>
      <span data-testid="search">{searchText}</span>
      {button("sort soonest", () => setChosenSorting("SoonestToExpire"))}
      {button("sort newest", () => setChosenSorting("NewestCreated"))}
      {button("clear sort", () => setChosenSorting(""))}
      {button("filter info", () => setChosenFilters(["InfoAction"]))}
      {button("search", () => setSearchText("treasury"))}
      {button("live voting", () => navigate("/actions"))}
      {button("info list", () => navigate("/actions?type=InfoAction"))}
      {button("dreps", () => navigate("/dreps"))}
      {button("drep page", () => navigate("/dreps/drep1example"))}
      {button("dashboard", () => navigate("/dashboard"))}
    </>
  );
};

const renderAt = (path: string) =>
  render(
    <MemoryRouter initialEntries={[path]}>
      <DataActionsBarProvider>
        <Probe />
      </DataActionsBarProvider>
    </MemoryRouter>,
  );

const click = (label: string) =>
  act(() => {
    fireEvent.click(screen.getByText(label));
  });
const sort = () => screen.getByTestId("sort").textContent;
const filters = () => screen.getByTestId("filters").textContent;

describe("DataActionsBarProvider", () => {
  beforeEach(() => {
    window.localStorage.clear();
  });

  it("restores a list's sort and filters after a reload", () => {
    const { unmount } = renderAt("/actions");
    click("sort soonest");
    click("filter info");
    unmount();

    renderAt("/actions");
    expect(sort()).toBe("SoonestToExpire");
    expect(filters()).toBe("InfoAction");
  });

  it("restores a list's sort when the user comes back from another area", () => {
    renderAt("/actions");
    click("sort soonest");
    click("dashboard");
    expect(sort()).toBe("");

    click("live voting");
    expect(sort()).toBe("SoonestToExpire");
  });

  it("keeps a sort per list", () => {
    renderAt("/actions");
    click("sort soonest");
    click("dashboard");
    click("info list");
    expect(sort()).toBe("");
    click("sort newest");

    click("dashboard");
    click("live voting");
    expect(sort()).toBe("SoonestToExpire");
    click("dashboard");
    click("info list");
    expect(sort()).toBe("NewestCreated");
  });

  it("restores the DRep directory's sort when the user enters it", () => {
    renderAt("/dreps");
    click("sort newest");
    click("live voting");
    click("sort soonest");

    click("dreps");
    expect(sort()).toBe("NewestCreated");
  });

  it("restores the DRep directory's sort when the user enters it from a DRep page opened directly", () => {
    // A shared link, a bookmark or a reload: the directory was never on screen.
    window.localStorage.setItem(
      "list_view:/dreps",
      JSON.stringify({ sort: "NewestCreated", filters: ["Active"] }),
    );
    renderAt("/dreps/drep1example");

    click("dreps");
    expect(sort()).toBe("NewestCreated");
    expect(filters()).toBe("Active");
    expect(JSON.parse(window.localStorage.getItem("list_view:/dreps") ?? "{}")).toEqual({
      sort: "NewestCreated",
      filters: ["Active"],
    });
  });

  it("keeps the DRep directory's search when the user comes back from a DRep page", () => {
    renderAt("/dreps");
    click("sort newest");
    click("search");
    click("drep page");

    click("dreps");
    expect(sort()).toBe("NewestCreated");
    expect(screen.getByTestId("search").textContent).toBe("treasury");
  });

  it("forgets a cleared sort", () => {
    const { unmount } = renderAt("/actions");
    click("sort soonest");
    click("clear sort");
    unmount();

    renderAt("/actions");
    expect(sort()).toBe("");
  });

  it("does not keep the search text", () => {
    renderAt("/actions");
    click("search");
    click("dashboard");
    click("live voting");
    expect(screen.getByTestId("search").textContent).toBe("");
  });
});
