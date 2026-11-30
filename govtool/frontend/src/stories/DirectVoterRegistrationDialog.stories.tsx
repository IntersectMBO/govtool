import type { Meta, StoryObj } from "@storybook/react-vite";
import { expect, fn, screen, waitFor } from "storybook/test";

import { DirectVoterRegistrationDialogView } from "@/components/organisms/DirectVoterRegistrationDialog";

const meta = {
  title: "Example/DirectVoterRegistrationDialog",
  component: DirectVoterRegistrationDialogView,
  parameters: { layout: "centered" },
  tags: ["autodocs"],
  args: {
    progress: "waiting",
    txLink: "https://preview.cexplorer.io/tx/abc",
    onBackToDashboard: fn(),
    onViewGovernanceActions: fn(),
    onTryAgain: fn(),
    onClose: fn(),
  },
} satisfies Meta<typeof DirectVoterRegistrationDialogView>;

export default meta;
type Story = StoryObj<typeof meta>;

// The dialog fades in, so each check waits for it.
export const Waiting: Story = {
  play: async () => {
    await waitFor(() =>
      expect(screen.getByTestId("registration-transaction-submitted-modal")).toBeVisible());
  },
};

export const Registered: Story = {
  args: { progress: "confirmed" },
  play: async () => {
    await waitFor(() =>
      expect(
        screen.getByRole("heading", { name: "You’re registered as a Direct Voter" }),
      ).toBeVisible());
  },
};

export const NotConfirmed: Story = {
  args: { progress: "notConfirmed" },
  play: async () => {
    await waitFor(() =>
      expect(screen.getByText("The transaction wasn’t confirmed.")).toBeVisible());
  },
};
