import environments from "@constants/environments";
import { faker } from "@faker-js/faker";
import { test } from "@fixtures/walletExtension";
import { setAllureEpic } from "@helpers/allure";
import {
  isBootStrapingPhase,
  lovelaceToAda,
  skipIfMainnet,
} from "@helpers/cardano";
import { createNewPageWithWallet } from "@helpers/page";
import GovernanceActionsPage from "@pages/governanceActionsPage";
import LoginPage from "@pages/loginPage";
import { Page, expect } from "@playwright/test";
import { invalid as mockInvalid, valid as mockValid } from "@mock/index";
import { GovernanceActionType, IProposal } from "@types";
import GovernanceActionDetailsPage from "@pages/governanceActionDetailsPage";
import { correctVoteAdaFormat } from "@helpers/adaFormat";
import {
  areCCVoteTotalsDisplayed,
  areDRepVoteTotalsDisplayed,
  areSPOVoteTotalsDisplayed,
} from "@helpers/featureFlag";
import { sharedDRep } from "lib/wallet/sharedDReps";
import { registeredDRepWallet } from "lib/wallet/transactions";

test.beforeEach(async () => {
  await setAllureEpic("4. Proposal visibility");
  await skipIfMainnet();
});

test.describe("Logged in DRep", () => {
  test.use({ walletName: "dRep01" });

  test.beforeAll(async () => {
    test.setTimeout(2 * environments.txTimeOut);
    await sharedDRep("dRep01");
  });

  test("4E. Should display DRep's voting power on the dashboard", async ({
    page,
  }) => {
    const dRepInfoPromise = page.waitForResponse("**/drep/info/**");
    await page.goto("/dashboard");

    const res = await dRepInfoPromise;
    const { votingPower } = await res.json();
    const ada =
      votingPower === null
        ? "—"
        : Math.round(lovelaceToAda(votingPower)).toLocaleString("en-US");

    // null: a DRep with no figure in the newest snapshot yet (D179).
    await expect(page.getByTestId("drep-representation-voting-power")).toHaveText(
      `₳ ${ada}`,
      { timeout: 60_000 }
    );
  });

  test.describe("Vote context metadata anchor validation", () => {
    let govActionDetailsPage: GovernanceActionDetailsPage;
    test.beforeEach(async ({ page }) => {
      const govActionsPage = new GovernanceActionsPage(page);
      await govActionsPage.goto();

      // assert to wait until the loading button is hidden
      await expect(page.getByTestId("to-vote-tab")).toBeVisible({
        timeout: 60_000,
      });

      govActionDetailsPage = (await isBootStrapingPhase())
        ? await govActionsPage.viewFirstProposalByGovernanceAction(
            GovernanceActionType.InfoAction
          )
        : await govActionsPage.viewFirstProposal();
      
      await govActionDetailsPage.yesVoteRadio.click();
      await govActionDetailsPage.voteBtn.click()

      
      await govActionDetailsPage.contextInput.fill(faker.lorem.sentence(200));
      await govActionDetailsPage.confirmModalBtn.click();
      await govActionDetailsPage.downloadAndStoreYourselfOptionBtn.click();
      await page.getByRole("checkbox").click();
      await govActionDetailsPage.confirmModalBtn.click();
    });

    test("4N. Should accept valid metadata anchor on vote context", async ({
      page,
    }) => {
      for (let i = 0; i < 100; i++) {
        await govActionDetailsPage.metadataUrlInput.fill(mockValid.url());
        await expect(page.getByTestId("invalid-url-error")).toBeHidden();
      }
    });

    test("4O. Should reject invalid metadata anchor on vote context", async ({
      page,
    }) => {
      for (let i = 0; i < 100; i++) {
        const invalidUrl = mockInvalid.url(false);
        await govActionDetailsPage.metadataUrlInput.fill(invalidUrl);
        if (invalidUrl.length <= 128) {
          await expect(page.getByTestId("invalid-url-error")).toBeVisible();
        } else {
          await expect(
            page.getByTestId("url-must-be-less-than-128-bytes-error")
          ).toBeVisible();
        }
      }
    });
  });
});

test.describe("Check vote count", () => {
  test.use({ walletName: "dRep01" });

  test.beforeAll(async () => {
    test.setTimeout(2 * environments.txTimeOut);
    await sharedDRep("dRep01");
  });

  test("4G. Should display correct vote counts on governance details page for DRep", async ({
    page,
    browser,
    wallet,
  }) => {
    const voteWhiteListOption = (await isBootStrapingPhase())
      ? { InfoAction: "InfoAction" }
      : GovernanceActionType;
    const responsePromise = page.waitForResponse("**/proposal/list?**");

    const governanceActionsPage = new GovernanceActionsPage(page);
    await governanceActionsPage.goto();

    const response = await responsePromise;
    const allowedTypes = Object.values(voteWhiteListOption);
    const proposals: IProposal[] = (await response.json()).elements.filter(
      (proposal: IProposal) => allowedTypes.includes(proposal.type)
    );

    const uniqueProposalTypes = Array.from(
      new Map(proposals.map((proposal) => [proposal.type, proposal])).values()
    );

    expect(proposals.length, "No proposals found!").toBeGreaterThan(0);

    await Promise.all(
      uniqueProposalTypes.map(async (proposalToCheck) => {
        const dRepPage = await createNewPageWithWallet(browser, {
          wallet: wallet!,
        });

        const totalStakeResponsePromise = dRepPage.waitForResponse((response) =>
          response.url().includes(`network/total-stake`)
        );
        // The totals the page renders: stake moves every epoch, which on a
        // devnet is a minute, so the list read earlier can be a boundary behind.
        // The page keeps the first answer's totals; the read it repeats once
        // the wallet's DRep id is known only adds the DRep's vote.
        const shownProposalPromise = dRepPage.waitForResponse((response) =>
          response.url().includes("/proposal/get/")
        );
        const govActionDetailsPage = new GovernanceActionDetailsPage(dRepPage);
        await govActionDetailsPage.goto(
          `${proposalToCheck.txHash}#${proposalToCheck.index}`
        );
        const shown: IProposal = (await (await shownProposalPromise).json())
          .proposal;

        await govActionDetailsPage.showVotesBtn.click();

        const dRepTotalAbstainVote =
          await govActionDetailsPage.getDRepTotalAbstainVoted(
            shown,
            totalStakeResponsePromise
          );

        // check dRep votes
        if (await areDRepVoteTotalsDisplayed(shown)) {
          await expect(govActionDetailsPage.dRepYesVotes).toHaveText(
            `₳ ${correctVoteAdaFormat(shown.dRepYesVotes)}`
          );
          await expect(govActionDetailsPage.dRepAbstainVotes).toHaveText(
            `₳ ${correctVoteAdaFormat(dRepTotalAbstainVote)}`
          );
          await expect(govActionDetailsPage.dRepNoVotes).toHaveText(
            `₳ ${correctVoteAdaFormat(shown.dRepNoVotes)}`
          );
        }

        // check sPos votes
        if (await areSPOVoteTotalsDisplayed(shown)) {
          await expect(govActionDetailsPage.sPosYesVotes).toHaveText(
            `₳ ${correctVoteAdaFormat(shown.poolYesVotes)}`
          );
          await expect(govActionDetailsPage.sPosAbstainVotes).toHaveText(
            `₳ ${correctVoteAdaFormat(shown.poolAbstainVotes)}`
          );
          await expect(govActionDetailsPage.sPosNoVotes).toHaveText(
            `₳ ${correctVoteAdaFormat(shown.poolNoVotes)}`
          );
        }

        // check ccCommittee votes
        if (areCCVoteTotalsDisplayed(shown)) {
          await expect(govActionDetailsPage.ccCommitteeYesVotes).toHaveText(
            `${shown.ccYesVotes}`
          );
          await expect(govActionDetailsPage.ccCommitteeAbstainVotes).toHaveText(
            `${shown.ccAbstainVotes}`
          );
          await expect(govActionDetailsPage.ccCommitteeNoVotes).toHaveText(
            `${shown.ccNoVotes}`
          );
        }
      })
    );
  });
});

test("4F. Should Disable DRep functionality upon wallet disconnection on governance actions page", async ({
  browser,
}, testInfo) => {
  test.setTimeout(testInfo.timeout + 2 * environments.txTimeOut);

  const wallet = await registeredDRepWallet("4F:dRep");

  const dRepPage = await createNewPageWithWallet(browser, { wallet });

  const governanceActionsPage = new GovernanceActionsPage(dRepPage);
  await governanceActionsPage.goto();

  await new LoginPage(dRepPage).logout();

  await expect(dRepPage).toHaveURL("/actions");

  const govActionDetailsPage = await governanceActionsPage.viewFirstProposal();
  await expect(govActionDetailsPage.voteBtn).not.toBeVisible();
});
