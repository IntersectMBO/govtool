import { useState } from "react";
import { useTranslation } from "react-i18next";
import { Box, ButtonBase } from "@mui/material";
import { Image as ImageIcon } from "lucide-react";

import { ds, RADIUS } from "@/consts/designTokens";

const hostOf = (src?: string) => {
  try {
    const url = new URL(src ?? "");
    return url.protocol === "https:" || url.protocol === "http:" ? url.host : undefined;
  } catch {
    return undefined;
  }
};

type Props = { src?: string; alt?: string };

/**
 * An image in an action's markdown, which its author can host anywhere. It
 * loads only when the user asks, so opening the page sends nothing to the
 * author's host. An image without a loadable address shows its description.
 */
export const MarkdownImage = ({ src, alt }: Props) => {
  const { t } = useTranslation();
  const [isShown, setIsShown] = useState(false);
  const host = hostOf(src);

  if (!host) return alt ? <span>{alt}</span> : null;
  if (isShown) {
    return (
      <Box
        alt={alt ?? ""}
        component="img"
        src={src}
        sx={{ display: "block", height: "auto", maxWidth: "100%" }}
      />
    );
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
