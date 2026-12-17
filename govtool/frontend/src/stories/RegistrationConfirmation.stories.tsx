import type { Meta, StoryObj } from "@storybook/react-vite";
import { expect, fn, within } from "storybook/test";

import { RegistrationConfirmationView } from "@/components/organisms/RegisterAsDRepSteps/RegistrationConfirmation";

const meta = {
  title: "Example/RegistrationConfirmation",
  component: RegistrationConfirmationView,
  parameters: { layout: "padded" },
  tags: ["autodocs"],
  args: {
    progress: "waiting",
    dRepId: "drep1yg0r9x4m7v2n8q5k3p6s0t1c4e7h9j2l5w8zqzjv9",
    name: "Alexandra Chen",
    confirmedAt: new Date("2026-09-30T14:46:00Z"),
    txLink: "https://preview.cexplorer.io/tx/abc",
    onBackToDashboard: fn(),
    onViewProfile: fn(),
    onTryAgain: fn(),
  },
} satisfies Meta<typeof RegistrationConfirmationView>;

export default meta;
type Story = StoryObj<typeof meta>;

export const Waiting: Story = {
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await expect(canvas.getByTestId("governance-action-submitted-modal")).toBeVisible();
    await expect(canvas.getByRole("link", { name: "this link" })).toBeVisible();
  },
};

export const TakingLonger: Story = {
  args: { progress: "takingLonger" },
  play: async ({ canvasElement }) => {
    await expect(within(canvasElement).getByTestId("registration-taking-longer")).toBeVisible();
  },
};

export const Confirmed: Story = {
  args: { progress: "confirmed" },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await expect(canvas.getByRole("heading", { name: "You’re now a DRep" })).toBeVisible();
    await expect(canvas.getByText("30 Sep 2026 · 14:46 UTC")).toBeVisible();
  },
};

export const NotConfirmed: Story = {
  args: { progress: "notConfirmed" },
  play: async ({ canvasElement }) => {
    await expect(
      within(canvasElement).getByText("The transaction wasn’t confirmed."),
    ).toBeVisible();
  },
};
