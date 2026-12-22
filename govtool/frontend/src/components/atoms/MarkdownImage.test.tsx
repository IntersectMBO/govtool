import fs from "node:fs";
import path from "node:path";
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

  it("remembers which address was pressed, not which place on the page", () => {
    const first = render(<MarkdownImage alt="First" src="https://img.example/first.png" />);
    fireEvent.click(screen.getByTestId("markdown-image-button"));

    // The same place now holds another author's image.
    first.rerender(<MarkdownImage alt="Second" src="https://other.example/second.png" />);
    expect(first.container.querySelector("img")).toBeNull();
    expect(screen.getByTestId("markdown-image-button")).toHaveTextContent("other.example");

    // A new mount of the pressed address stays loaded.
    first.unmount();
    const { container } = render(<MarkdownImage alt="First" src="https://img.example/first.png" />);
    expect(container.querySelector("img")).toHaveAttribute("src", "https://img.example/first.png");
  });

  it("does not follow a link around its button", () => {
    const { container } = render(
      <a href="https://site.example">
        <MarkdownImage alt="Logo" src="https://img.example/in-link.png" />
        Read it
      </a>,
    );
    // False when the click's default, following the link, was prevented.
    expect(fireEvent.click(screen.getByTestId("markdown-image-button"))).toBe(false);
    expect(container.querySelector("a img")).not.toBeNull();
  });
});

describe("markdown renderers", () => {
  const listSources = (dir: string): string[] =>
    fs.readdirSync(dir, { withFileTypes: true }).flatMap((entry) => {
      const full = path.join(dir, entry.name);
      if (entry.isDirectory()) return listSources(full);
      return /\.[jt]sx?$/.test(entry.name) && !/\.(test|stories)\./.test(entry.name) ? [full] : [];
    });

  // react-markdown's own <img> loads from the author's host as the page opens.
  it("all render images through MarkdownImage", () => {
    const root = path.resolve(process.cwd(), "src");
    const without = listSources(root)
      .filter((file) => {
        const source = fs.readFileSync(file, "utf8");
        return /from ["']react-markdown["']/.test(source) && !source.includes("<MarkdownImage");
      })
      .map((file) => path.relative(root, file));
    expect(without).toEqual([]);
  });
});
