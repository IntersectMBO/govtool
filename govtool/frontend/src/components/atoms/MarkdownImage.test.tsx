import { fireEvent, render, screen } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import "@/i18n";

import { MarkdownImage } from "./MarkdownImage";

describe("MarkdownImage", () => {
  it("loads nothing until asked, and names the host it would load from", () => {
    const { container } = render(<MarkdownImage alt="Budget chart" src="https://img.example/chart.png" />);
    expect(container.querySelector("img")).toBeNull();
    const button = screen.getByTestId("markdown-image-button");
    expect(button).toHaveTextContent("Budget chart");
    expect(button).toHaveTextContent("img.example");

    fireEvent.click(button);
    const image = container.querySelector("img");
    expect(image).toHaveAttribute("src", "https://img.example/chart.png");
    expect(image).toHaveAttribute("alt", "Budget chart");
  });

  it("shows only the description of an image it cannot load", () => {
    const { container } = render(<MarkdownImage alt="Old diagram" src="" />);
    expect(container.querySelector("img")).toBeNull();
    expect(screen.queryByTestId("markdown-image-button")).toBeNull();
    expect(screen.getByText("Old diagram")).toBeInTheDocument();
  });
});
