import { ReactNode } from "react";
import { render, screen } from "@testing-library/react";
import { QueryClient, QueryClientProvider } from "@tanstack/react-query";
import { useTranslation } from "react-i18next";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@consts";
import "@/i18n";

import { DelegationReviewDialog } from "./DelegationReviewDialog";

const state = vi.hoisted(() => ({ status: undefined as string | undefined }));

vi.mock("@context", () => ({
  useAppContext: () => ({ networkName: "Preview", epochParams: {}, cExplorerBaseUrl: "" }),
  useCardano: () => ({ stakeKey: "stake_test1", pendingTransaction: {}, isStakeKeyRegistered: () => true }),
  useSnackbar: () => ({ addSuccessAlert: vi.fn() }),
}));
vi.mock("@hooks", () => ({
  useTranslation,
  useGetAdaHolderCurrentDelegationQuery: () => ({ currentDelegation: undefined }),
  useGetAdaHolderVotingPowerQuery: () => ({ votingPower: 5_000_000 }),
  useGetVoterInfo: () => ({ voter: undefined }),
}));
vi.mock("@/hooks/queries/useDRepMetadataStatus", () => ({
  useDRepMetadataStatus: () => ({ status: state.status, isValidating: false }),
}));

const dRep = {
  drepId: "b102197ee2affaebd50fcb8ca69fb4fa9eba931f4cc219f18db6d7e6",
  view: "drep1kyppjlhz4lawh4g0ewx2d8a5l20t4yclfnppnuvdkmt7vccg836",
  givenName: "Mallory",
  isScriptBased: false,
  url: "https://example.org/drep.jsonld",
  metadataHash: "ab".repeat(32),
};

const wrapper = ({ children }: { children: ReactNode }) => (
  <QueryClientProvider client={new QueryClient()}>{children}</QueryClientProvider>
);

const renderDialog = () =>
  render(
    <DelegationReviewDialog
      dRep={dRep}
      onClose={vi.fn()}
      onConfirm={vi.fn()}
      onViewDRep={vi.fn()}
    />,
    { wrapper },
  );

describe("DelegationReviewDialog DRep name", () => {
  beforeEach(() => {
    state.status = undefined;
  });

  it("names the DRep from its checked document", () => {
    renderDialog();
    expect(screen.getAllByText(/Mallory/).length).toBeGreaterThan(0);
  });

  it("names a DRep whose document failed its check by its id, before the wallet signs", () => {
    state.status = "INVALID_HASH";
    renderDialog();
    expect(screen.queryByText(/Mallory/)).toBeNull();
  });
});
