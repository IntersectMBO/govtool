import type { ReactNode } from "react";
import { render, screen } from "@testing-library/react";
import { beforeEach, describe, expect, it, vi } from "vitest";

import { AutomatedVotingOptions } from "./AutomatedVotingOptions";

const stake = vi.hoisted(() => ({
  current: undefined as Record<string, number | null> | undefined,
}));

vi.mock("@hooks", async () => ({
  useTranslation: (await import("react-i18next")).useTranslation,
  useGetNetworkTotalStake: () => ({
    networkTotalStake: stake.current,
    fetchNetworkTotalStake: () => Promise.resolve(),
  }),
}));

vi.mock("@atoms", () => ({
  Typography: ({ children }: { children: ReactNode }) => (
    <span>{children}</span>
  ),
}));

vi.mock("@consts", () => ({ ICONS: {} }));

vi.mock("@context", () => ({}));

// Only the figure each card is given matters here.
vi.mock("@molecules", () => ({
  AutomatedVotingCard: ({
    dataTestId,
    votingPower,
  }: {
    dataTestId: string;
    votingPower: string;
  }) => <div data-testid={dataTestId}>{votingPower}</div>,
}));

vi.mock("@/utils", async () => ({
  correctDRepDirectoryFormat: (await import("@/utils/adaFormat"))
    .correctDRepDirectoryFormat,
  openInNewTab: () => {},
}));

const renderOptions = () =>
  render(<AutomatedVotingOptions delegate={() => {}} votingPower="0" />);

describe("AutomatedVotingOptions", () => {
  beforeEach(() => {
    stake.current = undefined;
  });

  it("shows the stake behind each automated option", () => {
    stake.current = {
      totalStakeControlledByDReps: 5_000_000_000_000_000,
      totalStakeControlledBySPOs: null,
      alwaysAbstainVotingPower: 208_166_965_888_423,
      alwaysNoConfidenceVotingPower: 3_749_202_868_628,
    };
    renderOptions();
    expect(screen.getByTestId("abstain-delegation-card")).toHaveTextContent(
      "208,166,966",
    );
    expect(
      screen.getByTestId("no-confidence-delegation-card"),
    ).toHaveTextContent("3,749,203");
  });

  it("shows no figure, never 0, when the backend does not have it", () => {
    stake.current = {
      totalStakeControlledByDReps: null,
      totalStakeControlledBySPOs: null,
      alwaysAbstainVotingPower: null,
      alwaysNoConfidenceVotingPower: null,
    };
    renderOptions();
    expect(screen.getByTestId("abstain-delegation-card")).toBeEmptyDOMElement();
    expect(
      screen.getByTestId("no-confidence-delegation-card"),
    ).toBeEmptyDOMElement();
  });
});
