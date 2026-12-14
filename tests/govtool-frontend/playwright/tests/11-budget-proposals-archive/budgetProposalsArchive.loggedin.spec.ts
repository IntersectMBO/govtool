import { test } from "@fixtures/walletExtension";
import { setAllureEpic } from "@helpers/allure";
import BudgetDiscussionPage from "@pages/budgetDiscussionPage";
import { expect } from "@playwright/test";

// Useful links render only on the connected dashboard.
test.use({ walletName: "user01", walletFundsAda: 0 });

test.beforeEach(async () => {
  await setAllureEpic("11. Budget Proposals Archive");
});

test("11A_2. Should open the archive from Useful links", async ({ page }) => {
  await page.goto("/dashboard");
  await page.getByTestId("useful-link-budgetProposalsArchive").click();

  await expect(page).toHaveURL(/\/budget$/);
  await expect(new BudgetDiscussionPage(page).archiveBanner).toBeVisible();
});
