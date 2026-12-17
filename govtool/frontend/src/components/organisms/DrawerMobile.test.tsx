import { fireEvent, render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { describe, expect, it, vi } from "vitest";

import "@/i18n";

import { DrawerMobile } from "./DrawerMobile";

const mocks = vi.hoisted(() => ({ navigate: vi.fn() }));

vi.mock("react-router", async (importOriginal) => ({
  ...(await importOriginal<typeof import("react-router")>()),
  useNavigate: () => mocks.navigate,
}));
// The wallet card reads through React Query; it has its own tests.
vi.mock("./ConnectedWalletCard", () => ({
  ConnectedWalletCard: ({ onViewProfile }: { onViewProfile: () => void }) => (
    <button data-testid="view-profile-button" onClick={onViewProfile} type="button">
      View profile
    </button>
  ),
}));

const renderDrawer = (onNavigateAway?: (to?: string) => void) =>
  render(
    <MemoryRouter initialEntries={["/my/drep/register"]}>
      <DrawerMobile
        isConnectButton
        isConnected
        isDrawerOpen
        navEntries={[]}
        onConnect={vi.fn()}
        onNavigateAway={onNavigateAway}
        setIsDrawerOpen={vi.fn()}
      />
    </MemoryRouter>,
  );

describe("DrawerMobile", () => {
  it("asks before View profile leaves a wallet flow", () => {
    const onNavigateAway = vi.fn();
    renderDrawer(onNavigateAway);
    fireEvent.click(screen.getByTestId("view-profile-button"));
    expect(onNavigateAway).toHaveBeenCalledWith("/dashboard");
    expect(mocks.navigate).not.toHaveBeenCalled();
  });

  it("goes to the dashboard on a phone, which shows no profile menu", () => {
    renderDrawer();
    fireEvent.click(screen.getByTestId("view-profile-button"));
    expect(mocks.navigate).toHaveBeenCalledWith("/dashboard");
  });
});
