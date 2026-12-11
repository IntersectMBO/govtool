import { useEffect } from "react";
import { Box } from "@mui/material";

import { Background, PageContainer, ScrollToManage } from "@atoms";
import { useDataActionsBar, useFeatureFlag } from "@context";
import {
  Footer,
  GovernanceActionsHeader,
  GovernanceActionsListLayout,
  GovernanceActionsToVote,
  TopNav,
} from "@organisms";

export const GovernanceActions = () => {
  const { ...dataActionsBarProps } = useDataActionsBar();
  const { chosenSorting, setChosenSorting } = dataActionsBarProps;
  const { governanceActionsSort } = useFeatureFlag();

  // `MostYesVotes` is the key Koios refuses. A selection carried in from an
  // earlier page must not survive into a provider that cannot honour it.
  useEffect(() => {
    if (!chosenSorting) return;
    if (governanceActionsSort.isSelectionStale(chosenSorting)) {
      // Decided on the latest value: the list context may restore this
      // list's remembered sort in the same commit, which must survive.
      setChosenSorting((current) =>
        (current && governanceActionsSort.isSelectionStale(current)
          ? governanceActionsSort.fallbackSelection(current) ?? ""
          : current));
    }
  }, [chosenSorting, setChosenSorting, governanceActionsSort]);

  return (
    <Background>
      <ScrollToManage />
      <Box
        sx={{
          display: "flex",
          flexDirection: "column",
          justifyContent: "flex-start",
          minHeight: "100vh",
        }}
      >
        <TopNav />
        <PageContainer component="main" sx={{ flex: 1 }}>
          <Box sx={{ display: "flex", flexDirection: "column" }}>
            <GovernanceActionsHeader />
            <GovernanceActionsListLayout>
              <GovernanceActionsToVote onDashboard={false} />
            </GovernanceActionsListLayout>
          </Box>
        </PageContainer>
        <Footer />
      </Box>
    </Background>
  );
};
