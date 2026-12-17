import { render, screen, waitFor } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { useTranslation } from "react-i18next";
import { beforeEach, describe, expect, it, vi } from "vitest";

// Loads consts before the theme, as DRepCard.test.ts does, to break their cycle.
import "@consts";
import "@/i18n";

import { DRepStatus, type DRepData } from "@/models";

import { DRepDetailsCard } from "./DRepDetailsCard";

const mocks = vi.hoisted(() => ({
  votingPower: undefined as number | undefined,
  isVotingPowerUnavailable: false,
  validationStatus: undefined as string | undefined,
}));

vi.mock("@hooks", () => ({
  useTranslation,
  useDelegateTodRep: () => ({ delegate: vi.fn(), isDelegating: false }),
  useGetAdaHolderVotingPowerQuery: () => ({
    votingPower: mocks.votingPower,
    isVotingPowerUnavailable: mocks.isVotingPowerUnavailable,
  }),
  useGetDRepVotesByIdQuery: () => ({
    dRepVotes: [],
    areDRepVotesLoading: false,
    isDRepVotesError: false,
  }),
}));

vi.mock("@context", () => ({
  useCardano: () => ({ pendingTransaction: {}, stakeKey: "stake_test1" }),
  useModal: () => ({ openModal: vi.fn() }),
  useSnackbar: () => ({ addErrorAlert: vi.fn(), addSuccessAlert: vi.fn() }),
}));

vi.mock("@/hooks/mutations", () => ({
  useValidateMutation: () => ({
    validateMetadata: async () => ({ status: mocks.validationStatus }),
  }),
}));

// The votes table, the delegation review and the share dialog read through
// React Query or the wallet; they have their own tests.
vi.mock("./DRepActivityTable", () => ({ DRepActivityTable: () => null }));
vi.mock("./DelegationReviewDialog", () => ({
  DelegationReviewDialog: () => null,
}));
vi.mock("./DRepDashboard/ShareDRepDialog", () => ({
  ShareDRepDialog: () => null,
}));

const dRep = {
  drepId: "b102197ee2affaebd50fcb8ca69fb4fa9eba931f4cc219f18db6d7e6",
  view: "drep1kyppjlhz4lawh4g0ewx2d8a5l20t4yclfnppnuvdkmt7vccg836",
  isScriptBased: false,
  status: DRepStatus.Active,
  type: "DRep",
  votingPower: 8100000000000,
  givenName: "Alice",
  image: null,
} as unknown as DRepData;

const renderCard = (props: { isMe?: boolean; isMyDrep?: boolean }) =>
  render(
    <MemoryRouter>
      <DRepDetailsCard dRepData={dRep} isConnected {...props} />
    </MemoryRouter>,
  );

describe("DRepDetailsCard document check", () => {
  it("takes no initials from a document that failed its check", async () => {
    mocks.validationStatus = "INVALID_HASH";
    render(
      <MemoryRouter>
        <DRepDetailsCard
          dRepData={{ ...dRep, givenName: "Alice Brown", url: "https://example.org/drep.jsonld" }}
          isConnected
        />
      </MemoryRouter>,
    );
    await waitFor(() => expect(screen.getByText("DR")).toBeInTheDocument());
    expect(screen.queryByText("AB")).toBeNull();
    mocks.validationStatus = undefined;
  });

  it("names the DRep in the delegation banner only from a document that passed its check", async () => {
    mocks.validationStatus = "INVALID_HASH";
    mocks.votingPower = 1_000_000;
    mocks.isVotingPowerUnavailable = false;
    render(
      <MemoryRouter>
        <DRepDetailsCard
          dRepData={{ ...dRep, givenName: "Alice Brown", url: "https://example.org/drep.jsonld" }}
          isConnected
          isMyDrep
        />
      </MemoryRouter>,
    );
    await waitFor(() => expect(screen.getByText("DR")).toBeInTheDocument());
    expect(screen.getByTestId("my-delegation-amount")).not.toHaveTextContent("Alice Brown");
    mocks.validationStatus = undefined;
  });
});

describe("DRepDetailsCard delegation banner", () => {
  beforeEach(() => {
    mocks.votingPower = 1_234_567_000_000;
    mocks.isVotingPowerUnavailable = false;
  });

  it("says the delegated amount is unknown when it could not be read", () => {
    mocks.votingPower = undefined;
    mocks.isVotingPowerUnavailable = true;
    renderCard({ isMyDrep: true });

    expect(screen.getByTestId("my-delegation-amount")).toHaveTextContent(
      "You have delegated ₳ — to Alice.",
    );
  });

  it("shows how much the user delegated to this DRep", () => {
    renderCard({ isMyDrep: true });

    expect(screen.getByTestId("my-delegation-amount")).toHaveTextContent(
      "You have delegated ₳ 1,234,567 to Alice.",
    );
  });

  it("shows nothing for a DRep the user has not delegated to", () => {
    renderCard({});

    expect(screen.queryByTestId("delegated-banner")).toBeNull();
    expect(screen.queryByTestId("my-delegation-amount")).toBeNull();
  });

  it("leaves the amount out on the user's own DRep page", () => {
    renderCard({ isMe: true, isMyDrep: true });

    expect(screen.getByTestId("delegated-banner")).toBeInTheDocument();
    expect(screen.queryByTestId("my-delegation-amount")).toBeNull();
  });

  it("waits for the voting power before showing the amount", () => {
    mocks.votingPower = undefined;
    renderCard({ isMyDrep: true });

    expect(screen.getByTestId("delegated-banner")).toHaveTextContent(
      "Your voting power is currently delegated to Alice.",
    );
    expect(screen.queryByTestId("my-delegation-amount")).toBeNull();
  });

  it("labels the vote count as covering every registration, beside the latest one's date", () => {
    renderCard({});

    expect(screen.getByTestId("drep-votes-cast")).toHaveTextContent("Lifetime votes cast");
  });
});
