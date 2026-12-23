import { render, screen } from "@testing-library/react";
import { MemoryRouter } from "react-router";
import { describe, expect, it, vi } from "vitest";

import { ProposalData } from "@/models";
import { GovernanceActionDetailsCardData } from "./GovernanceActionDetailsCardData";

vi.mock("@/context", async (importOriginal) => ({
  ...(await importOriginal<typeof import("@/context")>()),
  useAppContext: () => ({ epochParams: {} }),
}));

const proposal = {
  txHash: "ab".repeat(32),
  index: 0,
  type: "InfoAction",
  url: "https://example.org/ga.jsonld",
  metadataHash: "cd".repeat(32),
  title: "A title",
  createdDate: "2026-10-01T00:00:00Z",
  createdEpochNo: 500,
  expiryDate: "2026-11-01T00:00:00Z",
  expiryEpochNo: 506,
  protocolParams: null,
  details: null,
} as unknown as ProposalData;

const authorsLine = (overrides: Partial<ProposalData>) => {
  render(
    <MemoryRouter>
      <GovernanceActionDetailsCardData
        proposal={{ ...proposal, ...overrides }}
        section="side"
      />
    </MemoryRouter>,
  );
  return screen.getByTestId("authors");
};

describe("GovernanceActionDetailsCardData authors", () => {
  it("says the authors are unknown when the document did not load", () => {
    expect(authorsLine({ json: undefined, authors: [] })).toHaveTextContent(
      "Unknown: the document could not be loaded",
    );
  });

  it("says there are none only when the loaded document lists none", () => {
    expect(
      authorsLine({ json: { body: {} }, authors: [] }),
    ).toHaveTextContent("No data available");
  });

  it("lists authors it has, whether or not the document came with them", () => {
    expect(
      authorsLine({
        json: undefined,
        authors: [
          {
            name: "Bob",
            publicKey: "c".repeat(64),
            signature: "d".repeat(128),
            witnessAlgorithm: "ed25519",
          },
        ],
      }),
    ).toHaveTextContent("Bob");
  });

  it("lists the authors of a loaded document", () => {
    expect(
      authorsLine({
        json: { body: {} },
        authors: [
          {
            name: "Alice",
            publicKey: "c".repeat(64),
            signature: "d".repeat(128),
            witnessAlgorithm: "ed25519",
          },
        ],
      }),
    ).toHaveTextContent("Alice");
  });
});

describe("GovernanceActionDetailsCardData hard fork", () => {
  it("names the previous action even when its index is 0", () => {
    const previous = "ef".repeat(32);
    render(
      <MemoryRouter>
        <GovernanceActionDetailsCardData
          proposal={{
            ...proposal,
            type: "HardForkInitiation",
            details: { major: 11, minor: 0 },
            prevGovActionIndex: 0,
            prevGovActionTxHash: previous,
          } as unknown as ProposalData}
          section="main"
        />
      </MemoryRouter>,
    );
    expect(screen.getByText(`${previous}#0`)).toBeInTheDocument();
  });
});

describe("GovernanceActionDetailsCardData countdown", () => {
  const inTenDays = new Date(Date.now() + 10 * 24 * 60 * 60 * 1000).toISOString();
  const header = (isVotingOpen: boolean) => {
    render(
      <MemoryRouter>
        <GovernanceActionDetailsCardData
          isVotingOpen={isVotingOpen}
          proposal={{ ...proposal, expiryDate: inTenDays }}
          section="header"
        />
      </MemoryRouter>,
    );
    return screen.getByTestId("governance-action-details-header");
  };

  it("counts down to the end of voting while it is open", () => {
    expect(header(true)).toHaveTextContent(/votingEndsIn|Voting ends in/i);
  });

  it("counts nothing down on a decided or closed action", () => {
    expect(header(false)).not.toHaveTextContent(/votingEndsIn|Voting ends in/i);
  });
});
