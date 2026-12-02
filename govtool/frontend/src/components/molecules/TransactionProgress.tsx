import { Box, CircularProgress } from "@mui/material";
import { Check } from "lucide-react";
import { useTranslation } from "react-i18next";

import { ds, RADIUS } from "@/consts/designTokens";

/**
 * A submitted transaction's progress: signed and submitted are done, and the
 * last line spins until Cardano confirms it.
 */
export const TransactionProgress = ({ isConfirmed }: { isConfirmed: boolean }) => {
  const { t } = useTranslation();
  const steps = [
    { label: t("delegationReview.progress.signed"), done: true },
    { label: t("delegationReview.progress.submitted"), done: true },
    { label: t("delegationReview.progress.confirming"), done: isConfirmed },
  ];
  return (
    <Box sx={{ backgroundColor: ds.gray["25"], border: `1px solid ${ds.gray["200"]}`, borderRadius: `${RADIUS.md}px`, display: "flex", flexDirection: "column", gap: 1.25, p: 2, textAlign: "left" }}>
      <Box sx={{ color: ds.gray["600"], fontSize: 11, fontWeight: 600, letterSpacing: "0.3px", textTransform: "uppercase" }}>
        {t("delegationReview.progress.title")}
      </Box>
      {steps.map((item) => (
        <Box key={item.label} sx={{ alignItems: "center", color: item.done ? ds.success["700"] : ds.gray["700"], display: "flex", fontSize: 14, gap: 1 }}>
          {item.done ? <Check aria-hidden size={16} /> : <CircularProgress size={14} sx={{ color: ds.gray["500"] }} thickness={5} />}
          {item.label}
        </Box>
      ))}
    </Box>
  );
};
