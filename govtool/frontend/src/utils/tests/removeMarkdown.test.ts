import { removeMarkdown } from "../removeMarkdown";

describe("removeMarkdown", () => {
  it("should remove bold markdown", () => {
    const markdown = "**Hello** World";
    const expected = "Hello World";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });

  it("should remove italic markdown", () => {
    const markdown = "*Hello* World";
    const expected = "Hello World";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });

  it("should remove strikethrough markdown", () => {
    const markdown = "~~Hello~~ World";
    const expected = "Hello World";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });

  it("should remove image markdown", () => {
    const markdown = "![Alt Text](image.jpg)";
    const expected = "";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });

  it("should remove link markdown", () => {
    const markdown = "[Link Text](https://example.com)";
    const expected = "Link Text";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });

  it("keeps the text of HTML tags and links with nested parentheses", () => {
    const abstract = "<b>Budget</b>, see the [wiki](https://example.com/a_(b))";
    expect(removeMarkdown(abstract)).toEqual("Budget, see the wiki");
  });

  it("keeps angle brackets inside quoted attributes out of the preview", () => {
    expect(removeMarkdown('<b title="a > b">Budget</b>')).toEqual("Budget");
  });

  it("preserves comparisons and their spacing", () => {
    const comparison = "< 50k ada  and > 100k ada";
    expect(removeMarkdown(comparison)).toEqual(comparison);
  });

  it("preserves literal parentheses around links", () => {
    const text = "Budget (see [wiki](https://example.com/a_(b_(c)))) (draft)";
    expect(removeMarkdown(text)).toEqual("Budget (see wiki) (draft)");
  });

  it("keeps brackets inside a link label", () => {
    expect(removeMarkdown("[Budget [draft]](https://example.org)")).toEqual(
      "Budget [draft]",
    );
  });

  it.each(["https://example.org/a(b", "https://example.org/a)b"])(
    "treats parentheses in <%s> as literal",
    (url) => {
      expect(removeMarkdown(`[wiki](<${url}>)`)).toEqual("wiki");
    },
  );

  it("ignores parentheses inside a quoted link title", () => {
    expect(removeMarkdown('[wiki](https://example.org "Part (one")')).toEqual(
      "wiki",
    );
  });

  it("keeps literal tags inside inline code", () => {
    expect(removeMarkdown("Use `<b>` for bold")).toEqual("Use <b> for bold");
  });

  it("preserves code in a link label and unrelated brackets", () => {
    const text = "[draft] [Use `<b>`](https://example.org)";
    expect(removeMarkdown(text)).toEqual("[draft] Use <b>");
  });

  it("should remove inline code markdown", () => {
    const markdown = "`code`";
    const expected = "code";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });

  it("should remove blockquote markdown", () => {
    const markdown = "> Blockquote";
    const expected = "Blockquote";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });

  it("should remove heading markdown", () => {
    const markdown = "# Heading";
    const expected = "Heading";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });

  it("should remove multiple newlines", () => {
    const markdown = "Hello\n\n\nWorld";
    const expected = "Hello\nWorld";
    const result = removeMarkdown(markdown);
    expect(result).toEqual(expected);
  });
});
