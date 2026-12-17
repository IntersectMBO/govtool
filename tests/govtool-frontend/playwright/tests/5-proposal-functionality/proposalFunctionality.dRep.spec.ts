import environments from "@constants/environments";
import { faker } from "@faker-js/faker";
import { test } from "@fixtures/walletExtension";
import { setAllureEpic } from "@helpers/allure";
import {
  isBootStrapingPhase,
  skipIfMainnet,
} from "@helpers/cardano";
import { parseGovActionCIP129Id } from "@helpers/encodeDecode";
import { createNewPageWithWallet } from "@helpers/page";
import { waitForTxConfirmation } from "@helpers/transaction";
import GovernanceActionDetailsPage from "@pages/governanceActionDetailsPage";
import GovernanceActionsPage from "@pages/governanceActionsPage";
import { Page, expect } from "@playwright/test";
import { GovernanceActionType } from "@types";
import { sharedDRep } from "lib/wallet/sharedDReps";
import { adaBalance } from "lib/wallet/testWallets";
import { registeredDRepWallet } from "lib/wallet/transactions";

test.beforeEach(async () => {
  await setAllureEpic("5. Proposal functionality");
  await skipIfMainnet();
});

test.describe("Proposal checks", () => {
  test.use({ walletName: "dRep01" });

  test.beforeAll(async () => {
    test.setTimeout(2 * environments.txTimeOut);
    await sharedDRep("dRep01");
  });

  let govActionDetailsPage: GovernanceActionDetailsPage;
  let currentPage: Page;

  test.beforeEach(async ({ page }) => {
    const govActionsPage = new GovernanceActionsPage(page);
    await govActionsPage.goto();

    // assert to wait until the loading button is hidden
    await expect(page.getByTestId("to-vote-tab")).toBeVisible({
      timeout: 60_000,
    });

    currentPage = page;
    govActionDetailsPage = (await isBootStrapingPhase())
      ? await govActionsPage.viewFirstProposalByGovernanceAction(
          GovernanceActionType.InfoAction
        )
      : await govActionsPage.viewFirstProposal();
  });

  test("5A. Should show relevant details about governance action as DRep", async () => {
    // The page is /actions/gov_action1…, the action's CIP-129 id.
    const cip129GovActionId = new URL(currentPage.url()).pathname
      .split("/")
      .pop();
    const { txHash, index } = parseGovActionCIP129Id(cip129GovActionId);
    const governanceActionIdWithIndex = `${txHash}#${index}`;

    await expect(govActionDetailsPage.governanceActionType).toBeVisible();
    await expect(govActionDetailsPage.submittedDate).toBeVisible();
    await expect(govActionDetailsPage.expiryDate).toBeVisible();
    await expect(
      currentPage.getByTestId(`${governanceActionIdWithIndex}-id`)
    ).toBeVisible();
    await expect(
      currentPage.getByTestId(`${cip129GovActionId}-id`)
    ).toBeVisible();

    await expect(govActionDetailsPage.votesSubmitted).toBeVisible();

    await expect(govActionDetailsPage.voteBtn).toBeVisible();
    await expect(govActionDetailsPage.yesVoteRadio).toBeVisible();
    await expect(govActionDetailsPage.noVoteRadio).toBeVisible();
    await expect(govActionDetailsPage.abstainRadio).toBeVisible();
  });

  test("5C. Should show required field in proposal voting on registered as DRep", async () => {
    await expect(govActionDetailsPage.voteBtn).toBeVisible();
    await expect(govActionDetailsPage.yesVoteRadio).toBeVisible();
    await expect(govActionDetailsPage.noVoteRadio).toBeVisible();
    await expect(govActionDetailsPage.abstainRadio).toBeVisible();

    await govActionDetailsPage.yesVoteRadio.click();
    await govActionDetailsPage.voteBtn.click();

    await expect(govActionDetailsPage.contextInput).toBeVisible();
    await govActionDetailsPage.cancelModalBtn.click();

    await expect(govActionDetailsPage.voteBtn).toBeEnabled();
  });

  test.describe("Validate provide context about vote", () => {
    const characters =
      "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789";
    test("5D_1. Should accept valid data in provide context", async () => {

      await govActionDetailsPage.yesVoteRadio.click()
      await govActionDetailsPage.voteBtn.click()

      await expect(govActionDetailsPage.contextInput).toBeVisible();

      for (let i = 0; i < 100; i++) {
        const randomContext = faker.string.fromCharacters(characters, {
          min: 1,
          max: 9999,
        });
        await govActionDetailsPage.contextInput.fill(randomContext);
        expect(await govActionDetailsPage.contextInput.textContent()).toEqual(
          randomContext
        );

        await expect(govActionDetailsPage.confirmModalBtn).toBeVisible();
      }
    });

    test("5D_2. Should reject invalid data in provide context", async () => {
      await govActionDetailsPage.yesVoteRadio.click()
      await govActionDetailsPage.voteBtn.click()

      await expect(govActionDetailsPage.contextInput).toBeVisible();

      for (let i = 0; i < 100; i++) {
        const randomContext = faker.string.fromCharacters(characters, 10001);
        await govActionDetailsPage.contextInput.fill(randomContext);
        expect(
          await govActionDetailsPage.contextInput.textContent()
        ).not.toEqual(randomContext);
      }
    });
  });
});

test.describe("Perform voting", () => {
  let govActionDetailsPage: GovernanceActionDetailsPage;
  let dRepPage: Page;
  let govActionsPage: GovernanceActionsPage;

  test.beforeEach(async ({ browser }, testInfo) => {
    test.setTimeout(testInfo.timeout + 2 * environments.txTimeOut);

    const wallet = await registeredDRepWallet(
      `${testInfo.title.split(".")[0]}:dRep`
    );

    dRepPage = await createNewPageWithWallet(browser, { wallet });

    govActionsPage = new GovernanceActionsPage(dRepPage);
    govActionsPage.goto();

    // assert to wait until the loading button is hidden
    await expect(dRepPage.getByTestId("to-vote-tab")).toBeVisible({
      timeout: 60_000,
    });

    govActionDetailsPage = (await isBootStrapingPhase())
      ? await govActionsPage.viewFirstProposalByGovernanceAction(
          GovernanceActionType.InfoAction
        )
      : await govActionsPage.viewFirstProposal();
  });

  test("5E. Should re-vote with change vote on an already voted governance action", async ({}, testInfo) => {
    test.setTimeout(testInfo.timeout + 2 * environments.txTimeOut);

    // The wallet is the same on every run, so the voted list can hold its
    // earlier votes too: follow this action's card only.
    await govActionDetailsPage.currentPage.waitForURL(
      /\/actions\/gov_action1[0-9a-z]+/
    );
    const { txHash, index } = parseGovActionCIP129Id(
      new URL(govActionDetailsPage.currentPage.url()).pathname.split("/").pop()
    );
    const changeVoteLink = govActionDetailsPage.currentPage.getByTestId(
      `govaction-${txHash}#${index}-change-your-vote`
    );
    const myVote = govActionDetailsPage.currentPage
      .locator('[data-testid^="govaction-"][data-testid$="-card"]')
      .filter({ has: changeVoteLink })
      .getByTestId("my-vote");

    await govActionDetailsPage.vote();

    const governanceActionsPage = new GovernanceActionsPage(
      govActionDetailsPage.currentPage
    );

    await governanceActionsPage.currentPage.reload();

    await governanceActionsPage.votedTab.click();

    await govActionDetailsPage.currentPage.evaluate(() =>
      window.scrollTo(0, 500)
    );

    await expect(myVote.getByTestId("my-vote-yes")).toBeVisible({
      timeout: 60_000,
    });

    await changeVoteLink.click();
    govActionDetailsPage = new GovernanceActionDetailsPage(
      govActionDetailsPage.currentPage
    );
    await govActionDetailsPage.reVote();

    await govActionDetailsPage.currentPage.reload();

    await governanceActionsPage.votedTab.click();

    const isNoVoteVisible = await myVote.getByTestId("my-vote-no").isVisible();

    // The pill reads "You voted No"; the transaction link follows it.
    const textContent = await myVote.textContent();

    await govActionDetailsPage.currentPage.evaluate(() =>
      window.scrollTo(0, 500)
    );
    await expect(myVote.getByTestId("my-vote-no"), {
      message:
        !isNoVoteVisible &&
        `"No" vote not visible, current vote status: ${textContent?.match(/You voted (Yes|No|Abstain)/)?.[1]}`,
    }).toBeVisible({ timeout: 60_000 });
  });

  test("5F. Should show notification of casted vote after vote", async ({}, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);
    await govActionDetailsPage.vote();
    await expect(govActionDetailsPage.voteSuccessModal).toBeVisible({
      timeout: 60_000,
    });
  });

  test("5L. Should update context on an already voted governance action without changing the vote", async ({}, testInfo) => {
    test.setTimeout(testInfo.timeout + 2 * environments.txTimeOut);

    await govActionDetailsPage.vote();

    const governanceActionsPage = new GovernanceActionsPage(
      govActionDetailsPage.currentPage
    );

    await governanceActionsPage.currentPage.reload();

    await governanceActionsPage.votedTab.click();

    await govActionDetailsPage.currentPage.evaluate(() =>
      window.scrollTo(0, 500)
    );

    // The voted tab reads the DRep's votes every 20 s; give it one more read
    // in case the first came before the vote's block.
    await expect(
      govActionDetailsPage.currentPage.getByTestId("my-vote").getByText("Yes")
    ).toBeVisible({ timeout: 30_000 });

    govActionDetailsPage = await governanceActionsPage.viewFirstVotedProposal();

    const fakerContext = faker.lorem.sentence(200)
    await govActionDetailsPage.vote(fakerContext, true);

    await govActionDetailsPage.currentPage.reload();

    await governanceActionsPage.votedTab.click();

    govActionDetailsPage = await governanceActionsPage.viewFirstVotedProposal();
    
        
    await govActionDetailsPage.currentPage.getByTestId("yes-radio").isVisible();
    
    const voteRationaleContext = await govActionDetailsPage.currentPage.getByTestId("vote-rationale-context").textContent();

    expect(voteRationaleContext).toEqual(fakerContext);
  });

  test("5I. Should view the vote details,when viewing governance action already voted by the DRep", async ({}, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);

    await govActionDetailsPage.vote();

    const governanceActionsPage = new GovernanceActionsPage(
      govActionDetailsPage.currentPage
    );

    await governanceActionsPage.getFirstProposal();

    await governanceActionsPage.votedTab.click();
    // The voted tab reads the DRep's votes every 20 s; give it one more read
    // in case the first came before the vote's block.
    await expect(
      govActionDetailsPage.currentPage.getByTestId("my-vote").getByText("Yes")
    ).toBeVisible({ timeout: 30_000 });
  });

   const verifyVoteWithMetadata = async (testInfo: any, useGovToolIPFS: boolean = false) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);
    const fakerContext = faker.lorem.sentence(200);
    
    if (useGovToolIPFS) {
      await govActionDetailsPage.vote(fakerContext, false, true);
    } else {
      await govActionDetailsPage.vote(fakerContext);
    }
    
    await dRepPage.reload();
    await dRepPage.waitForTimeout(5_000);
    await govActionsPage.votedTab.click();
    
    const votedGovActionDetailsPage = await govActionsPage.viewFirstVotedProposal();
    await votedGovActionDetailsPage.currentPage.getByTestId("show-more-button").click();
    await votedGovActionDetailsPage.currentPage.waitForTimeout(2000);
    
    const voteRationaleContext = await votedGovActionDetailsPage.currentPage.getByTestId("vote-rationale-context");
    await expect(voteRationaleContext).toContainText(fakerContext);
  };

  test("5M_1. Should vote with Context (Download and store yourself)", async ({}, testInfo) => {
    await verifyVoteWithMetadata(testInfo, false);
  });

  test("5M_2. Should vote with Context (GovTool pins data to IPFS)", async ({}, testInfo) => {
    await verifyVoteWithMetadata(testInfo, true );
  });
});

test.describe("Check voting power", () => {
  test("5K. Should return deposit on DRep retirement", async ({
    browser,
  }, testInfo) => {
    test.setTimeout(testInfo.timeout + 3 * environments.txTimeOut);

    const wallet = await registeredDRepWallet("5K:dRep");

    const dRepPage = await createNewPageWithWallet(browser, { wallet });

    await dRepPage.goto("/");
    await dRepPage.getByTestId("retire-button").click();
    await dRepPage.getByTestId("retirement-ack-voting").check();
    await dRepPage.getByTestId("retirement-ack-deposit").check();
    await waitForTxConfirmation(dRepPage, async () => {
      await dRepPage.getByTestId("continue-retirement-button").click();
      await expect(
        dRepPage.getByTestId("retirement-transaction-submitted-modal")
      ).toBeVisible({ timeout: 60_000 });
      await dRepPage.getByTestId("confirm-modal-button").click();
    });

    const balance = await adaBalance(wallet);
    expect(balance, "Retirement deposit not returned").toBeGreaterThan(500);
  });
});
