import { fireEvent, render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { useTranslation } from "react-i18next";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@/i18n";

import { CreateGovernanceAction } from "./CreateGovernanceAction";

const mocks = vi.hoisted(() => ({
  navigate: vi.fn(),
  openModal: vi.fn(),
  closeModal: vi.fn(),
}));

vi.mock("react-router", async (importOriginal) => ({
  ...(await importOriginal<typeof import("react-router")>()),
  useNavigate: () => mocks.navigate,
}));
vi.mock("@context", () => ({
  useModal: () => ({ openModal: mocks.openModal, closeModal: mocks.closeModal }),
}));
vi.mock("@hooks", () => ({ useTranslation, defaulCreateGovernanceActionValues: {} }));
vi.mock("@utils", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@utils")>()),
  checkIsWalletConnected: () => true,
}));
// The frame's guard: TopNav's links pass the path the user chose.
vi.mock("@molecules", () => ({
  CenteredBoxPageWrapper: ({
    children,
    onClickBackToDashboard,
  }: {
    children: React.ReactNode;
    onClickBackToDashboard: (to?: string) => void;
  }) => (
    <div>
      <button onClick={() => onClickBackToDashboard("/dreps")} type="button">nav link</button>
      <button onClick={() => onClickBackToDashboard()} type="button">back link</button>
      {children}
    </div>
  ),
}));
vi.mock("@organisms", () => ({
  WhatGovernanceActionIsAbout: ({ onClickCancel }: { onClickCancel: () => void }) => (
    <button onClick={onClickCancel} type="button">cancel</button>
  ),
  ChooseGovernanceActionType: () => null,
  CreateGovernanceActionForm: () => null,
  ReviewCreatedGovernanceAction: () => null,
  StorageInformation: () => null,
  StoreDataInfo: () => null,
}));

const confirmLeaving = () => mocks.openModal.mock.lastCall?.[0].state.onSubmit();

describe("CreateGovernanceAction", () => {
  beforeEach(() => {
    mocks.navigate.mockReset();
    mocks.openModal.mockReset();
  });

  const renderPage = () =>
    render(<MemoryRouter><CreateGovernanceAction /></MemoryRouter>);

  it("goes where the chosen nav link points once leaving is confirmed", () => {
    renderPage();
    fireEvent.click(screen.getByText("nav link"));
    expect(mocks.navigate).not.toHaveBeenCalled();
    confirmLeaving();
    expect(mocks.navigate).toHaveBeenCalledWith("/dreps");
  });

  it("goes to the dashboard from the back link and from Cancel", () => {
    renderPage();
    fireEvent.click(screen.getByText("back link"));
    confirmLeaving();
    fireEvent.click(screen.getByText("cancel"));
    confirmLeaving();
    expect(mocks.navigate.mock.calls).toEqual([["/dashboard"], ["/dashboard"]]);
  });
});
