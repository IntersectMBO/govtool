import { ReactNode } from "react";
import { describe, expect, it } from "vitest";
import { render, screen } from "@testing-library/react";
import { ThemeProvider } from "@emotion/react";

// GovTool's theme and consts barrel import each other; loading the barrel
// first gives the same evaluation order as the app.
import "@consts";
import { theme } from "@/theme";

import { SearchField } from "@/components/molecules/SearchField";

import { Input } from "./Input";
import { TextArea } from "./TextArea";

const renderInTheme = (node: ReactNode) =>
  render(<ThemeProvider theme={theme}>{node}</ThemeProvider>);

describe("Input", () => {
  it("is an 8px-radius field with a light gray border", () => {
    renderInTheme(<Input dataTestId="field" />);
    const root = screen.getByTestId("field").parentElement as HTMLElement;
    expect(root).toHaveStyle({
      borderRadius: "8px",
      borderColor: "#E5E9F0",
      height: "38px",
    });
  });

  it("turns light red with an error", () => {
    renderInTheme(<Input dataTestId="field" errorMessage="Required" />);
    const root = screen.getByTestId("field").parentElement as HTMLElement;
    expect(root).toHaveStyle({
      backgroundColor: "#FEF3F2",
      borderColor: "#F04438",
    });
  });
});

describe("TextArea", () => {
  it("uses the same border and an 8px radius", () => {
    renderInTheme(<TextArea data-testid="area" />);
    expect(screen.getByTestId("area")).toHaveStyle({
      borderRadius: "8px",
      border: "1px solid #E5E9F0",
    });
  });
});

/**
 * The font size emotion's rules give `element` at a viewport `width`. jsdom
 * applies no min-width media query, so the rules are read from the CSSOM.
 */
const fontSizeAt = (element: Element, width: number) => {
  const selectors = Array.from(element.classList).map((name) => `.${name}`);
  const own = (rule: CSSRule) =>
    "selectorText" in rule &&
    selectors.includes((rule as CSSStyleRule).selectorText.trim());
  let size = "";
  const apply = (rules: CSSRuleList) => {
    Array.from(rules).forEach((rule) => {
      if ("media" in rule && "cssRules" in rule) {
        const min = /min-width:\s*([\d.]+)px/.exec(
          (rule as CSSMediaRule).media.mediaText,
        );
        if (!min || Number(min[1]) <= width) {
          apply((rule as CSSMediaRule).cssRules);
        }
      } else if (own(rule)) {
        // jsdom's sheet rules have no camelCase accessors.
        size =
          (rule as CSSStyleRule).style.getPropertyValue("font-size") || size;
      }
    });
  };
  Array.from(document.styleSheets).forEach((sheet) => apply(sheet.cssRules));
  return size;
};

// iOS zooms the page into a focused field whose text is under 16px (#1990).
describe("text fields on a phone", () => {
  const PHONE = 430;
  const DESKTOP = 1024;

  it("keeps the Input at 16px and 14px from md up", () => {
    renderInTheme(<Input dataTestId="field" />);
    const root = screen.getByTestId("field").parentElement as HTMLElement;
    expect(fontSizeAt(root, PHONE)).toBe("16px");
    expect(fontSizeAt(root, DESKTOP)).toBe("14px");
  });

  it("keeps the TextArea at 16px and 14px from md up", () => {
    renderInTheme(<TextArea data-testid="area" />);
    const area = screen.getByTestId("area");
    expect(fontSizeAt(area, PHONE)).toBe("16px");
    expect(fontSizeAt(area, DESKTOP)).toBe("14px");
  });

  it("keeps the long-text TextArea at 16px and 12px from md up", () => {
    renderInTheme(<TextArea data-testid="area" isModifiedLayout />);
    const area = screen.getByTestId("area");
    expect(fontSizeAt(area, PHONE)).toBe("16px");
    expect(fontSizeAt(area, DESKTOP)).toBe("12px");
  });

  it("keeps the list search box at 16px and 14px from md up", () => {
    renderInTheme(
      <SearchField onChange={() => {}} placeholder="Search" value="" />,
    );
    const root = screen.getByTestId("search-input").parentElement as HTMLElement;
    expect(fontSizeAt(root, PHONE)).toBe("16px");
    expect(fontSizeAt(root, DESKTOP)).toBe("14px");
  });
});
