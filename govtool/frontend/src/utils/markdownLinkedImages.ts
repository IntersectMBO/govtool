type HastNode = {
  type: string;
  tagName?: string;
  value?: string;
  properties?: Record<string, unknown>;
  children?: HastNode[];
};

const isBlank = (node: HastNode) => node.type === "text" && !node.value?.trim();

const unwrap = (node: HastNode): HastNode => {
  if (!node.children) return node;
  return {
    ...node,
    children: node.children.map((child) => {
      if (child.type === "element" && child.tagName === "a") {
        const content = (child.children ?? []).filter((item) => !isBlank(item));
        const [only] = content;
        if (content.length === 1 && only.type === "element" && only.tagName === "img") {
          return {
            ...only,
            properties: { ...only.properties, dataLinkHref: child.properties?.href },
          };
        }
      }
      return unwrap(child);
    }),
  };
};

/**
 * A rehype plugin for a link whose only content is an image
 * (`[![alt](image)](url)`): the image replaces the link and carries its
 * address as data-link-href. MarkdownImage then keeps its load button out of
 * the link (a button inside an <a> is invalid, and a click on it follows the
 * link) and links the image once it has loaded. Run it after any sanitizer,
 * which would drop the data attribute.
 */
export const rehypeLinkedImages = () => (tree: HastNode) => unwrap(tree);
