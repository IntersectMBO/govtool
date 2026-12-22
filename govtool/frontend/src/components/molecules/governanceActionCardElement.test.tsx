import { fireEvent, render, screen } from "@testing-library/react";

import "@/i18n";

import { GovernanceActionCardElement } from "./GovernanceActionCardElement"; // Adjust the import path as per your file structure

describe("GovernanceActionCardElement", () => {
  it("renders markdown content correctly", () => {
    const label = "Example Label";
    const markdownText = "**Bold**";

    render(
      <GovernanceActionCardElement
        label={label}
        text={markdownText}
        isMarkdown
      />,
    );

    expect(screen.getByText(label)).toBeInTheDocument();
    expect(screen.getByText("Bold")).toBeInTheDocument();

    const strongElement = screen.getByText("Bold").closest("strong");
    expect(strongElement).toBeInTheDocument();
  });

  it("leaves single dollar signs as text", () => {
    const { container } = render(
      <GovernanceActionCardElement
        label="Example Label"
        text="Budget of $500,000 now and $250,000 later"
        isMarkdown
      />,
    );

    expect(container.querySelector("math")).toBeNull();
    expect(
      screen.getByText("Budget of $500,000 now and $250,000 later"),
    ).toBeInTheDocument();
  });

  it("keeps a linked image's load button out of its link, and links the image once loaded", () => {
    const { container } = render(
      <GovernanceActionCardElement
        label="Abstract"
        text="[![chart](https://img.example/chart.png)](https://site.example/report)"
        isMarkdown
      />,
    );

    expect(container.querySelector("a button")).toBeNull();
    fireEvent.click(screen.getByTestId("markdown-image-button"));
    expect(container.querySelector("a img")).toHaveAttribute("src", "https://img.example/chart.png");
    expect(container.querySelector("a")).toHaveAttribute("href", "https://site.example/report");
  });

  it("loads an image in the text only when asked", () => {
    const { container } = render(
      <GovernanceActionCardElement
        label="Abstract"
        text="See ![chart](https://img.example/plain.png)"
        isMarkdown
      />,
    );

    expect(container.querySelector("img")).toBeNull();
    fireEvent.click(screen.getByTestId("markdown-image-button"));
    expect(container.querySelector("img")).toHaveAttribute(
      "src",
      "https://img.example/plain.png",
    );
  });

  it("keeps an image loaded when the page renders again", () => {
    const element = (
      <GovernanceActionCardElement
        label="Abstract"
        text="See ![chart](https://img.example/kept.png)"
        isMarkdown
      />
    );
    const { container, rerender } = render(element);
    fireEvent.click(screen.getByTestId("markdown-image-button"));
    rerender(<div>{element}</div>);
    rerender(element);
    expect(container.querySelector("img")).toHaveAttribute("src", "https://img.example/kept.png");
  });

  it("keeps the link of an image it cannot load", () => {
    const { container } = render(
      <GovernanceActionCardElement
        label="Abstract"
        text={[
          "[![Read the report](ipfs://bafyreport)](https://site.example/report)",
          "[![](ipfs://bafyunnamed)](https://site.example/unnamed)",
        ].join("\n\n")}
        isMarkdown
      />,
    );
    const [named, unnamed] = container.querySelectorAll("a");
    expect(named).toHaveTextContent("Read the report");
    expect(named).toHaveAttribute("href", "https://site.example/report");
    expect(unnamed).toHaveTextContent("https://site.example/unnamed");
  });

  it("keeps an image's link that is not a web address", () => {
    const { container } = render(
      <GovernanceActionCardElement
        label="Abstract"
        text="[![Write to us](https://img.example/mail.png)](mailto:team@site.example)"
        isMarkdown
      />,
    );
    fireEvent.click(screen.getByTestId("markdown-image-button"));
    expect(container.querySelector("img")?.closest("a")).toHaveAttribute("href", "mailto:team@site.example");
  });
});
