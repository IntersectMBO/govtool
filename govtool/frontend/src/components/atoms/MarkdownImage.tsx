import { MouseEvent, useReducer } from "react";
import { useTranslation } from "react-i18next";
import { Box, ButtonBase } from "@mui/material";
import { Image as ImageIcon } from "lucide-react";

import { ds, RADIUS } from "@/consts/designTokens";
import { safeUrl } from "@/utils/safeUrl";

type Props = {
  src?: string;
  alt?: string;
  /** The link around the image (utils/markdownLinkedImages.ts), followed once it has loaded. */
  href?: string;
  onLinkClick?: (href: string, event: MouseEvent<HTMLAnchorElement>) => void;
};

// The addresses the user pressed, until the page reloads. They outlive the
// component: a markdown renderer can mount it anew on every render, or reuse
// its place for another author's image.
const pressedUrls = new Set<string>();

/**
 * An image in an action's markdown, which its author can host anywhere. It
 * loads only when the user asks, so opening the page sends nothing to the
 * author's host. An image without a loadable address shows its description.
 */
export const MarkdownImage = ({ src, alt, href, onLinkClick }: Props) => {
  const { t } = useTranslation();
  const [, rerender] = useReducer((count: number) => count + 1, 0);
  const imageUrl = safeUrl(src);
  const link = safeUrl(href);

  if (!imageUrl) return alt ? <span>{alt}</span> : null;
  if (pressedUrls.has(imageUrl)) {
    const image = (
      <Box
        alt={alt ?? ""}
        component="img"
        src={src}
        sx={{ display: "block", height: "auto", maxWidth: "100%" }}
      />
    );
    return link ? (
      <a href={link} onClick={onLinkClick ? (event) => onLinkClick(link, event) : undefined}>
        {image}
      </a>
    ) : image;
  }
  const { host } = new URL(imageUrl);
  return (
    <ButtonBase
      data-testid="markdown-image-button"
      onClick={(event) => {
        // Inside a link that also holds text, the press must not follow it.
        event.preventDefault();
        pressedUrls.add(imageUrl);
        rerender();
      }}
      sx={{
        alignItems: "center",
        border: `1px dashed ${ds.gray["300"]}`,
        borderRadius: `${RADIUS.sm}px`,
        color: ds.gray["700"],
        display: "inline-flex",
        fontSize: 14,
        gap: 0.75,
        lineHeight: "20px",
        px: 1,
        py: 0.5,
        textAlign: "left",
        "&:hover": { borderColor: ds.gray["400"], color: ds.gray["900"] },
        "&:focus-visible": { outline: `2px solid ${ds.primary["600"]}`, outlineOffset: 2 },
      }}
      type="button"
    >
      <ImageIcon aria-hidden size={16} />
      {alt
        ? t("markdownImage.loadNamed", { alt, host })
        : t("markdownImage.load", { host })}
    </ButtonBase>
  );
};
