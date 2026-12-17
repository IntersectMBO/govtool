import { render, screen } from "@testing-library/react";
import { beforeEach, describe, expect, it, vi } from "vitest";

import "@/i18n";

const { context, live } = vi.hoisted(() => ({
  context: { epochParams: { epoch_no: 674 } as { epoch_no: number } | undefined },
  live: {
    current: {
      liveProposals: [] as { type: string; expiryEpochNo?: number }[],
      liveProposalsTotal: 0,
      areLiveProposalsLoading: false,
      isLiveProposalsError: false,
      liveProposalsUpdatedAt: 0,
    },
  },
}));

vi.mock("@context", async (importOriginal) => ({
  ...(await importOriginal<object>()),
  useAppContext: () => context,
}));
vi.mock("@/hooks/queries/useGetLiveProposalsQuery", () => ({
  useGetLiveProposalsQuery: () => live.current,
}));
vi.mock("@/hooks/queries/useGetDecidedActionsQuery", () => ({
  useGetDecidedActionsQuery: () => ({
    decidedActions: [],
    areDecidedActionsLoading: false,
    isDecidedActionsError: false,
  }),
}));
vi.mock("@/hooks/queries/useGetGovernanceActionMetadata", () => ({
  useGetGovernanceActionMetadata: () => ({ metadata: undefined }),
}));

// eslint-disable-next-line import/first
import { GovernanceSnapshot } from "./GovernanceSnapshot";

const closing = () => screen.getByTestId("snapshot-closing-this-epoch");

describe("GovernanceSnapshot", () => {
  beforeEach(() => {
    context.epochParams = { epoch_no: 674 };
    live.current = {
      ...live.current,
      liveProposals: [675, 675, 676, 674].map((expiryEpochNo) => ({
        type: "InfoAction",
        expiryEpochNo,
      })),
      liveProposalsTotal: 4,
      isLiveProposalsError: false,
    };
  });

  it("counts the actions whose voting closes at the end of this epoch", () => {
    render(<GovernanceSnapshot />);
    expect(closing()).toHaveTextContent("Ends this epoch2");
  });

  it("shows a dash while the current epoch is unknown", () => {
    context.epochParams = undefined;
    render(<GovernanceSnapshot />);
    expect(closing()).toHaveTextContent("Ends this epoch—");
  });
});
