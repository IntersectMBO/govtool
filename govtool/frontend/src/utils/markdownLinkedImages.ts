import { safeUrl } from "./safeUrl";

type HastNode = {
  type: string;
  tagName?: string;
  value?: string;
  properties?: Record<string, unknown>;
  children?: HastNode[];
};

const isBlank = (node: HastNode) => node.type === "text" && !node.value?.trim();

const urlOf = (value: unknown) => (typeof value === "string" ? value : undefined);

/** The image a link holds, when it holds nothing else. */
const onlyImage = (link: HastNode) => {
  const content = (link.children ?? []).filter((item) => !isBlank(item));
  const [only] = content;
  return content.length === 1 && only.tagName === "img" ? only : undefined;
};

const unwrapLink = (link: HastNode): HastNode => {
  const image = onlyImage(link);
  const href = urlOf(link.properties?.href);
  if (!image || !href) return unwrap(link);
  if (!safeUrl(urlOf(image.properties?.src))) {
    // Nothing to load: the link keeps the description, or shows its address.
    return image.properties?.alt ? link : { ...link, children: [{ type: "text", value: href }] };
  }
  // MarkdownImage links to web addresses only, so any other link stays.
  return safeUrl(href)
    ? { ...image, properties: { ...image.properties, dataLinkHref: href } }
    : link;
};

const unwrap = (node: HastNode): HastNode => ({
  ...node,
  ...(node.children && {
    children: node.children.map((child) => (child.tagName === "a" ? unwrapLink(child) : unwrap(child))),
  }),
});

/**
 * A rehype plugin for a link whose only content is an image
 * (`[![alt](image)](url)`): the image replaces the link and carries its
 * address as data-link-href. MarkdownImage then keeps its load button out of
 * the link (a button inside an <a> is invalid, and a click on it follows the
 * link) and links the image once it has loaded. A link around an image that
 * cannot load stays a link. Run it after any sanitizer, which would drop the
 * data attribute.
 */
export const rehypeLinkedImages = () => (tree: HastNode) => unwrap(tree);
