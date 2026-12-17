import { act, fireEvent, render, screen } from "@testing-library/react";
import { MemoryRouter, Route, Routes } from "react-router";
import { useFormContext } from "react-hook-form";
import { useTranslation } from "react-i18next";
import { beforeEach, describe, expect, it, vi } from "vitest";

// Loads consts before the theme, to break their import cycle.
import "@consts";
import "@/i18n";

import { EditDRepMetadata } from "./EditDRepMetadata";

const mocks = vi.hoisted(() => ({
  openModal: vi.fn(),
  closeModal: vi.fn(),
}));

vi.mock("@context", () => ({
  useModal: () => ({ openModal: mocks.openModal, closeModal: mocks.closeModal }),
}));
vi.mock("@hooks", () => ({
  useTranslation,
  defaultEditDRepInfoValues: { givenName: "" },
  useGetVoterInfo: () => ({ voter: { isRegisteredAsDRep: true } }),
}));
vi.mock("@utils", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@utils")>()),
  checkIsWalletConnected: () => true,
}));
vi.mock("@molecules", () => ({
  CenteredBoxPageWrapper: ({
    children,
    hideBackLink,
    onClickBackToDashboard,
  }: {
    children: React.ReactNode;
    hideBackLink?: boolean;
    onClickBackToDashboard?: (to?: string) => void;
  }) => (
    <div>
      {!hideBackLink && <span>back link</span>}
      <button onClick={() => onClickBackToDashboard?.("/dreps")} type="button">
        nav to DReps
      </button>
      {children}
    </div>
  ),
}));
vi.mock("@organisms", () => ({
  EditDRepForm: ({ onClickCancel }: { onClickCancel: () => void }) => {
    const { register } = useFormContext();
    return (
      <>
        <input aria-label="name" {...register("givenName")} />
        <button onClick={onClickCancel} type="button">cancel</button>
      </>
    );
  },
  EditDRepStoreDataInfo: () => null,
  EditDRepStorageInformation: () => null,
}));

const renderFromProfile = () =>
  render(
    <MemoryRouter initialEntries={["/dreps/drep1abc", "/my/drep/edit"]} initialIndex={1}>
      <Routes>
        <Route element={<p>profile page</p>} path="/dreps/:dRepId" />
        <Route element={<p>directory page</p>} path="/dreps" />
        <Route element={<p>dashboard page</p>} path="/dashboard" />
        <Route element={<EditDRepMetadata />} path="/my/drep/edit" />
      </Routes>
    </MemoryRouter>,
  );

describe("EditDRepMetadata", () => {
  beforeEach(() => {
    mocks.openModal.mockReset();
    mocks.closeModal.mockReset();
  });

  it("drops the back to dashboard link", () => {
    renderFromProfile();
    expect(screen.queryByText("back link")).toBeNull();
  });

  it("goes back to where the user came from when nothing changed", () => {
    renderFromProfile();
    fireEvent.click(screen.getByText("cancel"));
    expect(mocks.openModal).not.toHaveBeenCalled();
    expect(screen.getByText("profile page")).toBeInTheDocument();
  });

  it("goes to the dashboard when the page was opened directly", () => {
    render(
      <MemoryRouter initialEntries={["/my/drep/edit"]}>
        <Routes>
          <Route element={<p>dashboard page</p>} path="/dashboard" />
          <Route element={<EditDRepMetadata />} path="/my/drep/edit" />
        </Routes>
      </MemoryRouter>,
    );
    fireEvent.click(screen.getByText("cancel"));
    expect(screen.getByText("dashboard page")).toBeInTheDocument();
  });

  it("asks before discarding changes, and stays until the user says yes", () => {
    renderFromProfile();
    fireEvent.change(screen.getByLabelText("name"), { target: { value: "Alice" } });
    fireEvent.click(screen.getByText("cancel"));

    expect(mocks.openModal).toHaveBeenCalledTimes(1);
    const { state } = mocks.openModal.mock.calls[0][0];
    expect(state).toMatchObject({
      buttonText: "Yes, cancel",
      cancelText: "No, continue editing",
      dataTestId: "cancel-edit-drep-info-modal",
    });
    expect(state.title).not.toMatch(/registration/i);
    expect(screen.getByLabelText("name")).toBeInTheDocument();

    act(() => state.onSubmit());
    expect(screen.getByText("profile page")).toBeInTheDocument();
  });

  it("follows a nav link straight away when nothing changed", () => {
    renderFromProfile();
    fireEvent.click(screen.getByText("nav to DReps"));
    expect(mocks.openModal).not.toHaveBeenCalled();
    expect(screen.getByText("directory page")).toBeInTheDocument();
  });

  it("follows a nav link after the user agrees to discard changes", () => {
    renderFromProfile();
    fireEvent.change(screen.getByLabelText("name"), { target: { value: "Alice" } });
    fireEvent.click(screen.getByText("nav to DReps"));

    act(() => mocks.openModal.mock.calls[0][0].state.onSubmit());
    expect(screen.getByText("directory page")).toBeInTheDocument();
  });
});
