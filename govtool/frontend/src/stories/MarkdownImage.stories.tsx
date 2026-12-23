import type { Meta, StoryObj } from "@storybook/react-vite";
import { expect, userEvent, within } from "storybook/test";

import { MarkdownImage } from "@atoms";

// Same origin, so the story loads nothing from another host.
const sameOrigin = (path: string) => `${window.location.origin}${path}`;

const meta = {
  title: "Example/MarkdownImage",
  component: MarkdownImage,
  parameters: {
    layout: "centered",
  },
  tags: ["autodocs"],
} satisfies Meta<typeof MarkdownImage>;

export default meta;
type Story = StoryObj<typeof meta>;

export const LoadsWhenAsked: Story = {
  render: (args) => <MarkdownImage {...args} src={sameOrigin("/images/CardanoLogo.svg")} />,
  args: { alt: "Cardano logo" },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    const button = canvas.getByTestId("markdown-image-button");
    await expect(button).toHaveTextContent(window.location.host);
    await expect(canvasElement.querySelector("img")).toBeNull();

    await userEvent.click(button);
    await expect(canvas.getByRole("img", { name: "Cardano logo" })).toBeInTheDocument();
  },
};

export const WithoutAddress: Story = {
  args: { alt: "Diagram stored on IPFS", src: "" },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await expect(canvas.getByText("Diagram stored on IPFS")).toBeInTheDocument();
    await expect(canvas.queryByTestId("markdown-image-button")).toBeNull();
  },
};
