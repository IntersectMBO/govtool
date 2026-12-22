import { MouseEvent, useState } from "react";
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

/**
 * An image in an action's markdown, which its author can host anywhere. It
 * loads only when the user asks, so opening the page sends nothing to the
 * author's host. An image without a loadable address shows its description.
 */
export const MarkdownImage = ({ src, alt, href, onLinkClick }: Props) => {
  const { t } = useTranslation();
  const [isShown, setIsShown] = useState(false);
  const imageUrl = safeUrl(src);
  const host = imageUrl ? new URL(imageUrl).host : undefined;
  const link = safeUrl(href);

  if (!host) return alt ? <span>{alt}</span> : null;
  if (isShown) {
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
  return (
    <ButtonBase
      data-testid="markdown-image-button"
      onClick={() => setIsShown(true)}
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
