import { MetadataValidationStatus, ProposalData } from "@models";
import { GovernanceActionDetailsCard } from "@organisms";
import {
  expect,
  screen,
  userEvent,
  waitFor,
  within,
  fn,
} from "storybook/test";
import type { Meta, StoryObj } from "@storybook/react-vite";

import {
  encodeCIP129Identifier,
  formatDisplayDate,
  getFullGovActionId,
  getProposalTypeNoEmptySpaces,
} from "@/utils";
import { GovernanceActionType } from "@/types/governanceAction";

const meta = {
  title: "Example/GovernanceActionDetailsCard",
  component: GovernanceActionDetailsCard,
  parameters: {
    layout: "centered",
  },
  tags: ["autodocs"],
} satisfies Meta<typeof GovernanceActionDetailsCard>;

export default meta;

type Story = StoryObj<typeof meta>;

const commonArgs = {
  isDataMissing: null,
  proposal: {
    id: "1",
    index: 1,
    txHash: "exampleTxHash",
    // Undecided, so the card reads no record from a backend the stories lack.
    status: { ratified_epoch: null, enacted_epoch: null, dropped_epoch: null, expired_epoch: null },
    createdDate: new Date().toISOString(),
    createdEpochNo: 1000000,
    expiryEpochNo: 1000001,
    expiryDate: new Date().toISOString(),
    type: GovernanceActionType.InfoAction,
    url: "https://exampleMetadataUrl.com",
    title: "Example title",
    dRepYesVotes: 1000000,
    dRepNoVotes: 302,
    dRepAbstainVotes: 350,
    poolYesVotes: 1,
    poolNoVotes: 0,
    poolAbstainVotes: 2,
    ccYesVotes: 1,
    ccNoVotes: 0,
    ccAbstainVotes: 2,
    protocolParams: null,
    prevGovActionIndex: null,
    prevGovActionTxHash: null,
    metadataHash: "exampleMetadataHash",
    references: [
      {
        "@type": "Links",
        uri: "https://exampleurl.com",
        label: "Example label",
      },
    ],
    authors: [
      {
        name: "Alice Cardana",
        witnessAlgorithm: "Ed25519",
        publicKey: "ed25519_pk1qwertyuiopasdfghjklzxcvbnm1234567890abcdef",
        signature: "ed25519_sig1abcdef1234567890qwertyuiopasdfghjklzxcvbnm",
      },
      {
        name: "Bob Stakepool",
        witnessAlgorithm: "Ed25519",
        publicKey: "ed25519_pk1asdfghjklqwertyuiopzxcvbnm0987654321abcdf",
        signature: "ed25519_sig1zxcvbnm0987654321asdfghjklqwertyuiop",
      },
    ],
  } satisfies ProposalData,
};

const govActionId = getFullGovActionId(
  commonArgs.proposal.txHash,
  commonArgs.proposal.index,
);

const cip129GovActionId = encodeCIP129Identifier({
  txID: commonArgs.proposal.txHash,
  index: commonArgs.proposal.index.toString(16).padStart(2, "0"),
  bech32Prefix: "gov_action",
});

// The story's dates are today.
const todayDate = formatDisplayDate(new Date());

async function assertTooltip(tooltip: HTMLElement, expectedText: RegExp) {
  await userEvent.hover(tooltip);
  await waitFor(async () => {
    await expect(screen.getByRole("tooltip")).toBeInTheDocument();
    await expect(screen.getByRole("tooltip")).toHaveTextContent(expectedText);
    await userEvent.unhover(tooltip);
  });
}

async function assertGovActionDetails(
  canvas: ReturnType<typeof within>,
  args: React.ComponentProps<typeof GovernanceActionDetailsCard>,
) {
  await expect(canvas.getAllByText(todayDate)).toHaveLength(2);
  await expect(
    canvas.getByTestId(
      `${getProposalTypeNoEmptySpaces(args.proposal.type)}-type`,
    ),
  ).toHaveTextContent("Info Action");
  await expect(canvas.getByTestId(`${govActionId}-id`)).toHaveTextContent(
    govActionId,
  );
  await expect(canvas.getByTestId(`${cip129GovActionId}-id`)).toHaveTextContent(
    cip129GovActionId,
  );

  await expect(canvas.getByTestId("anchor-url")).toHaveTextContent(
    args.proposal.url,
  );
  await expect(canvas.getByTestId("anchor-hash")).toHaveTextContent(
    args.proposal.metadataHash,
  );
}

export const GovernanceActionDetailsCardComponent: Story = {
  args: {
    ...commonArgs,
    isDataMissing: undefined,
    proposal: {
      ...commonArgs.proposal,
      abstract: "Example about section",
      rationale: "Example rationale section",
      motivation: "Example motivation section",
    },
  },

  play: async ({ canvasElement, args }) => {
    const canvas = within(canvasElement);

    await expect(canvas.getByText(args.proposal.title!)).toBeInTheDocument();

    if (args.proposal.references?.[0]) {
      await expect(
        canvas.getByText(args.proposal.references[0].label),
      ).toBeInTheDocument();
      await expect(
        canvas.getByText(args.proposal.references[0].uri),
      ).toBeInTheDocument();
    }

    await assertGovActionDetails(canvas, args);
    // The dates box closes the action information card, after the authors.
    const [tooltip1, tooltip2] = canvas
      .getAllByTestId("InfoOutlinedIcon")
      .slice(-2);

    await assertTooltip(tooltip1, /Submission Date/i);
    await assertTooltip(tooltip2, /Expiry Date/i);

    await expect(canvas.getByTestId("votes-submitted")).toBeInTheDocument();
    await expect(
      canvas.getByTestId("submitted-votes-dReps-yes"),
    ).toBeInTheDocument();
    await expect(
      canvas.getByTestId("submitted-votes-dReps-abstain"),
    ).toBeInTheDocument();
    // No backend here, so no totals load: every group shows its amounts with
    // no percentages and no "not voted" row. The note that says why comes
    // only once the retried requests fail; VotesSubmitted.test.tsx covers it.
    await expect(
      canvas.queryAllByTestId(/^submitted-votes-.+-percentage$/),
    ).toHaveLength(0);
    await expect(canvas.queryAllByText(/not voted/i)).toHaveLength(0);
  },
};

export const GovernanceActionDetailsDrep: Story = {
  args: {
    ...commonArgs,
    isDashboard: true,
    isVoter: true,
    isDataMissing: undefined,
    proposal: {
      ...commonArgs.proposal,
      abstract: "Example about section",
      rationale: "Example rationale section",
      motivation: "Example motivation section",
    },
  },
  play: async ({ canvasElement, args }) => {
    const canvas = within(canvasElement);

    await expect(canvas.getByText(args.proposal.title!)).toBeInTheDocument();

    await assertGovActionDetails(canvas, args);
    // The dates box closes the action information card, after the authors.
    const [tooltip1, tooltip2] = canvas
      .getAllByTestId("InfoOutlinedIcon")
      .slice(-2);

    await assertTooltip(tooltip1, /Submission Date/i);
    await assertTooltip(tooltip2, /Expiry Date/i);
  },
};

export const GovernanceActionDetailsDataMissing: Story = {
  args: {
    ...commonArgs,
    isDataMissing: MetadataValidationStatus.URL_NOT_FOUND,
  },
  play: async ({ canvasElement, args }) => {
    window.open = fn();
    const canvas = within(canvasElement);

    await expect(canvas.getByText("Data Missing")).toBeVisible();
    await expect(
      canvas.getByText(
        /The data that was originally used when this Governance Action was created has not been found./i,
      ),
    ).toBeVisible();
    await userEvent.click(canvas.getByText(/why am i seeing this error/i));
    await expect(window.open).toHaveBeenCalledTimes(1);

    await assertGovActionDetails(canvas, args);
    // The dates box closes the action information card, after the authors.
    const [tooltip1, tooltip2] = canvas
      .getAllByTestId("InfoOutlinedIcon")
      .slice(-2);

    await assertTooltip(tooltip1, /Submission Date/i);
    await assertTooltip(tooltip2, /Expiry Date/i);
  },
};

export const GovernanceActionDetailsIncorrectFormat: Story = {
  args: {
    ...commonArgs,
    isDataMissing: MetadataValidationStatus.INVALID_JSONLD,
  },
  play: async ({ canvasElement, args }) => {
    window.open = fn();
    const canvas = within(canvasElement);

    await expect(canvas.getByText("Data Formatted Incorrectly")).toBeVisible();
    await expect(
      canvas.getByText(
        /The data that was originally used when this Governance Action was created has been formatted incorrectly./i,
      ),
    ).toBeVisible();
    await userEvent.click(canvas.getByText(/why am i seeing this error/i));
    await expect(window.open).toHaveBeenCalledTimes(1);

    await assertGovActionDetails(canvas, args);
    // The dates box closes the action information card, after the authors.
    const [tooltip1, tooltip2] = canvas
      .getAllByTestId("InfoOutlinedIcon")
      .slice(-2);

    await assertTooltip(tooltip1, /Submission Date/i);
    await assertTooltip(tooltip2, /Expiry Date/i);
  },
};

export const GovernanceActionDetailsNotVerifiable: Story = {
  args: {
    ...commonArgs,
    isDataMissing: MetadataValidationStatus.INVALID_HASH,
  },
  play: async ({ canvasElement, args }) => {
    window.open = fn();
    const canvas = within(canvasElement);

    await expect(canvas.getByText("Data Not Verifiable")).toBeVisible();
    await expect(
      canvas.getByText(
        /The data that was originally used when this Governance Action was created has changed./i,
      ),
    ).toBeVisible();
    await userEvent.click(canvas.getByText(/why am i seeing this error/i));
    await expect(window.open).toHaveBeenCalledTimes(1);

    await assertGovActionDetails(canvas, args);
    // The dates box closes the action information card, after the authors.
    const [tooltip1, tooltip2] = canvas
      .getAllByTestId("InfoOutlinedIcon")
      .slice(-2);

    await assertTooltip(tooltip1, /Submission Date/i);
    await assertTooltip(tooltip2, /Expiry Date/i);
  },
};
