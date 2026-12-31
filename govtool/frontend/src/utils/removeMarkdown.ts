// A destination can contain parentheses of its own, e.g. wiki_(draft).
const removeLinks = (text: string) => {
  const link = /(!?)\[((?:[^[\]\n]|\[[^\]\n]*\])*)\]\(/g;
  let result = "";
  let start = 0;
  let match = link.exec(text);

  while (match) {
    let depth = 1;
    let end = link.lastIndex;
    while (/\s/.test(text[end])) end++;

    // Parentheses are literal inside angle-bracketed URLs and quoted titles.
    let delimiter = text[end] === "<" ? ">" : "";
    while (end < text.length && depth > 0) {
      const char = text[end++];
      if (char === "\\") {
        end++;
      } else if (delimiter) {
        if (char === delimiter) delimiter = "";
      } else if ((char === '"' || char === "'") && /\s/.test(text[end - 2])) {
        delimiter = char;
      } else if (char === "(") {
        depth++;
      } else if (char === ")") {
        depth--;
      }
    }
    if (depth > 0) break;

    result += text.slice(start, match.index);
    if (!match[1]) result += match[2];
    start = end;
    link.lastIndex = end;
    match = link.exec(text);
  }

  return result + text.slice(start);
};

export const removeMarkdown = (markdown?: string | number) => {
  if (!markdown) return "";

  // Protect code even inside labels. Escape literal markers in the same pass.
  const literals: string[] = [];
  const text = String(markdown).replace(
    /(`{1,2})([^`]+)\1|\uE000/g,
    (span, delimiter, code) => {
      literals.push(delimiter ? code : span);
      return `\uE000${literals.length - 1}\uE000`;
    },
  );

  return removeLinks(text)
    .replace(
      /<\/?[a-z][a-z0-9-]*(?:\s(?:[^<>"']|"[^"]*"|'[^']*')*)?\/?>/gi,
      "",
    )
    .replace(/(\*\*|__)(.*?)\1/g, "$2")
    .replace(/(\*|_)(.*?)\1/g, "$2")
    .replace(/~~(.*?)~~/g, "$1")
    .replace(/^\s{0,3}>\s?/g, "")
    .replace(/^\s{1,3}([-*+]|\d+\.)\s+/g, "")
    .replace(
      /^(\n)?\s{0,}#{1,6}\s*( (.+))? +#+$|^(\n)?\s{0,}#{1,6}\s*( (.+))?$/gm,
      "$1$3$4$6",
    )
    .replace(/\n{2,}/g, "\n")
    .replace(/([\\`*{}[\]()#+\-.!_>])/g, "$1")
    .replace(/\uE000(\d+)\uE000/g, (_, index) => literals[Number(index)]);
};
