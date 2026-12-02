import { Typography } from "@mui/material";

import { useTranslation } from "@hooks";

/** In place of an empty state when the read itself failed. */
export const LoadFailed = () => {
  const { t } = useTranslation();

  return (
    <Typography
      data-testid="load-failed"
      fontWeight={300}
      role="status"
      sx={{ py: 4 }}
    >
      {t("loadFailed")}
    </Typography>
  );
};
