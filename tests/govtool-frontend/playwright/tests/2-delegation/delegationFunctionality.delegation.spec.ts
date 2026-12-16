import environments from "@constants/environments";
import { test } from "@fixtures/walletExtension";
import {
  correctDelegatedVoteAdaFormat,
  correctDRepDirectoryFormat,
} from "@helpers/adaFormat";
import { setAllureEpic } from "@helpers/allure";
import { skipIfMainnet } from "@helpers/cardano";
import { createNewPageWithWallet } from "@helpers/page";
import { waitForTxConfirmation } from "@helpers/transaction";
import DRepDirectoryPage from "@pages/dRepDirectoryPage";
import { Page, expect } from "@playwright/test";
import { sharedDRep } from "lib/wallet/sharedDReps";
import { isStakeAddressRegistered } from "lib/wallet/services";
import {
  adaBalance,
  singleUseWalletName,
  TestWallet,
} from "lib/wallet/testWallets";
import {
  registeredDRepWallet,
  stakeRegisteredWallet,
} from "lib/wallet/transactions";

test.beforeEach(async () => {
  await setAllureEpic("2. Delegation");
  await skipIfMainnet();
});

async function dRepIdOf(name: "dRep01" | "dRep02") {
  return (await sharedDRep(name)).wallet.dRepId;
}

// The ADA holders below start undelegated with a registered stake key, as the
// old static wallets did at the start of a run. Each test process gets new
// accounts (singleUseWallet), since the tests change the delegation.

test.describe("Delegate to others", () => {
  test.use({ walletName: "adaHolder01", singleUseWallet: true });

  test.describe.configure({ mode: "serial" });

  test("2A. Should show delegated DRep Id (on Dashboard, and DRep Directory) after delegation", async ({
    page,
  }, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);

    const dRepId = await dRepIdOf("dRep01");

    const dRepDirectoryPage = new DRepDirectoryPage(page);
    await dRepDirectoryPage.goto();

    await dRepDirectoryPage.delegateToDRep(dRepId);

    // Verify dRepId in dRep directory
    await expect(page.getByTestId(`${dRepId}-delegate-button`)).not.toBeVisible(
      { timeout: 60_000 }
    );

    await expect(page.getByTestId(`${dRepId}-delegated-card`)).toBeVisible();
    // The card's test id names the DRep; its menu is that DRep's.
    await expect(
      page
        .getByTestId(`${dRepId}-delegated-card`)
        .getByTestId(`${dRepId}-menu-button`)
    ).toHaveCount(1, {
      timeout: 60_000,
    });

    // Verify dRepId in dashboard
    await page.goto("/dashboard");
    await expect(page.getByText(dRepId)).toBeVisible();
  });

  test("2H. Should prompt to change delegation after delegation", async ({
    page,
  }) => {
    await page.goto("/");

    await expect(
      page.getByTestId("delegate-to-another-drep-button")
    ).toBeVisible();
  });
});

test.describe("Change delegation", () => {
  test.use({ walletName: "adaHolder02", singleUseWallet: true });

  test("2F. Should change delegated DRep", async ({ page }, testInfo) => {
    test.setTimeout(testInfo.timeout + 2 * environments.txTimeOut);

    const dRepIdFirst = await dRepIdOf("dRep01");
    const dRepIdSecond = await dRepIdOf("dRep02");

    const dRepDirectoryPage = new DRepDirectoryPage(page);
    await dRepDirectoryPage.goto();
    await dRepDirectoryPage.delegateToDRep(dRepIdFirst);

    // verify delegation
    await expect(page.getByTestId(`${dRepIdFirst}-delegated-card`)).toBeVisible(
      { timeout: 60_000 }
    );

    await expect(
      page
        .getByTestId(`${dRepIdFirst}-delegated-card`)
        .getByTestId(`${dRepIdFirst}-menu-button`)
    ).toHaveCount(1, { timeout: 60_000 });

    // verify delegation
    await dRepDirectoryPage.delegateToDRep(dRepIdSecond);
    await expect(
      page.getByTestId(`${dRepIdSecond}-delegated-card`)
    ).toBeVisible({ timeout: 60_000 });
    await expect(
      page
        .getByTestId(`${dRepIdSecond}-delegated-card`)
        .getByTestId(`${dRepIdSecond}-menu-button`)
    ).toHaveCount(1, { timeout: 60_000 });
  });
});

test.describe("Register DRep state", () => {
  let dRepPage: Page;
  let wallet: TestWallet;

  test.beforeEach(async ({ browser }, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);

    wallet = await stakeRegisteredWallet(
      singleUseWalletName(`${testInfo.title.split(".")[0]}:directVoter`),
      600
    );

    dRepPage = await createNewPageWithWallet(browser, { wallet });

    await dRepPage.goto("/");
    await dRepPage.waitForTimeout(2_000); // Waits to ensure the wallet-connection modal not interfere with interactions
  });

  test("2E. Should register as Direct voter", async ({}, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);

    await dRepPage.getByTestId("register-as-sole-voter-button").click();
    await waitForTxConfirmation(dRepPage, async () => {
      await dRepPage.getByTestId("continue-button").click();
      await expect(
        dRepPage.getByTestId("registration-transaction-submitted-modal")
      ).toBeVisible({ timeout: 60_000 });
      await dRepPage.getByTestId("confirm-modal-button").click();
    });

    // Checks in dashboard
    await expect(dRepPage.getByText("You are a Direct Voter")).toBeVisible({
      timeout: 60_000,
    });
    await expect(
      dRepPage.getByTestId("register-as-sole-voter-button")
    ).not.toBeVisible();
    await expect(
      dRepPage.getByTestId("retire-as-sole-voter-button")
    ).toBeVisible();
  });

  test("2S. Should retire as a Direct Voter on delegating to another DRep", async ({}, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);

    await dRepPage.getByTestId("register-as-sole-voter-button").click();
    await waitForTxConfirmation(dRepPage, async () => {
      await dRepPage.getByTestId("continue-button").click();
      await expect(
        dRepPage.getByTestId("registration-transaction-submitted-modal")
      ).toBeVisible({ timeout: 60_000 });
      await dRepPage.getByTestId("confirm-modal-button").click();
    });
    await expect(dRepPage.getByText("You are a Direct Voter")).toBeVisible({
      timeout: 60_000,
    });

    const dRepDirectoryPage = new DRepDirectoryPage(dRepPage);
    await dRepDirectoryPage.goto();

    await dRepDirectoryPage.delegateToDRep(await dRepIdOf("dRep01"));
    await dRepPage.goto("/dashboard");

    await expect(
      dRepPage.getByText("You Have Retired as a Direct")
    ).toBeVisible({ timeout: 60_000 });
  });
});

test("2G. Should delegate to myself", async ({ browser }, testInfo) => {
  test.setTimeout(testInfo.timeout + 3 * environments.txTimeOut);

  // Single use: the test leaves the DRep delegated to itself.
  const wallet = await registeredDRepWallet(singleUseWalletName("2G:dRep"));
  const dRepId = wallet.dRepId;

  const dRepPage = await createNewPageWithWallet(browser, { wallet });

  const dRepDirectoryPage = new DRepDirectoryPage(dRepPage);
  await dRepDirectoryPage.goto();

  await dRepDirectoryPage.delegateToDRep(dRepId);

  // A DRep delegated to itself keeps its own list card (no separate
  // delegated card, which shows another DRep), and the card's delegate
  // button goes once the delegation is the current one.
  const ownCard = dRepDirectoryPage.currentPage.getByTestId(
    `${dRepId}-drep-card`
  );
  await expect(ownCard).toBeVisible({ timeout: 60_000 });
  await expect(ownCard.getByTestId(`${dRepId}-delegate-button`)).toHaveCount(
    0,
    { timeout: 60_000 }
  );
});

test.describe("Multiple delegations", () => {
  test.use({ walletName: "adaHolder05", singleUseWallet: true });

  test("2R. Should not let a second delegation start while the previous one is pending", async ({
    page,
  }) => {
    const dRepDirectoryPage = new DRepDirectoryPage(page);
    await dRepDirectoryPage.goto();

    const dRepIdFirst = await dRepIdOf("dRep01");
    const dRepIdSecond = await dRepIdOf("dRep02");

    await dRepDirectoryPage.searchInput.fill(dRepIdFirst);

    await page.getByTestId(`${dRepIdFirst}-delegate-button`).click();
    await page.getByTestId("continue-to-wallet-button").click();

    await expect(page.getByTestId("alert-warning")).toHaveText(/in progress/i, {
      timeout: 60_000,
    });
    // The review dialog stays open over the directory until hidden.
    await page.getByTestId("delegation-review-hide").click();

    // The directory disables Delegate while a delegation is pending, rather
    // than let the user sign a second one and then say it must wait.
    await dRepDirectoryPage.searchInput.fill(dRepIdSecond);
    await expect(
      page.getByTestId(`${dRepIdSecond}-delegate-button`)
    ).toBeDisabled({ timeout: 60_000 });
  });
});

test.describe("No confidence delegation", () => {
  test.use({ walletName: "adaHolder04", singleUseWallet: true });

  test("2V. Should show delegated voting power to No confidence", async ({
    page,
    wallet,
  }, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);

    const dRepDirectoryPage = new DRepDirectoryPage(page);
    await dRepDirectoryPage.goto();

    await dRepDirectoryPage.automaticDelegationOptionsDropdown.click();
    await waitForTxConfirmation(page, () =>
      page
        .getByTestId("signal-no-confidence-on-every-vote-delegate-button")
        .click()
    );

    const balance = await adaBalance(wallet!);
    await expect(
      page.getByText(
        `You have delegated ₳${correctDRepDirectoryFormat(balance)}`
      )
    ).toBeVisible({
      timeout: 60_000,
    });
  });
});

test.describe("Delegated ADA visibility", () => {
  test.use({
    walletName: "adaHolder06",
    singleUseWallet: true,
    // A second stake key reported as registered, so the app has two to choose
    // from. The page preselects the wallet's own key, which the delegation
    // uses. The extra key is registered on chain too, so the wallet reports
    // only what is true; it is never changed, so one per run is enough.
    pageWallet: [
      async ({}, use) => {
        const other = await stakeRegisteredWallet("2W:extraStake", 5);
        await use({
          extraRegisteredPubStakeKeys: [other.stake.public],
          extraRewardAddresses: [other.rewardAddress],
        });
      },
      { scope: "test", timeout: 3 * environments.txTimeOut },
    ],
  });

  test("2W. Should show my delegated ADA to the DRep", async ({
    page,
    wallet,
  }, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);

    const dRepDirectoryPage = new DRepDirectoryPage(page);
    await dRepDirectoryPage.goto();

    await dRepDirectoryPage.delegateToDRep(await dRepIdOf("dRep01"));

    const adaHolderVotingPower = await adaBalance(wallet!);
    await expect(
      page.getByText(
        `You have delegated ₳ ${correctDRepDirectoryFormat(adaHolderVotingPower)}`
      )
    ).toBeVisible({ timeout: 60_000 });

    await page.goto("/");
    await expect(
      page.getByText(
        `Your Voting Power of ₳${correctDelegatedVoteAdaFormat(adaHolderVotingPower)} is Delegated to`
      )
    ).toBeVisible({ timeout: 60_000 });
  });
});

test.describe("Unregistered stake key", () => {
  // A new user: the wallet holds ADA but its stake key was never registered.
  test.use({
    walletName: "2Y:newHolder",
    singleUseWallet: true,
    stakeRegistered: false,
  });

  test("2Y. Should register the stake key with the first delegation", async ({
    page,
    wallet,
  }, testInfo) => {
    test.setTimeout(testInfo.timeout + environments.txTimeOut);

    expect(
      await isStakeAddressRegistered(wallet!.stakeAddress),
      "the stake key must start unregistered"
    ).toBe(false);
    const dRepId = await dRepIdOf("dRep01");

    const dRepDirectoryPage = new DRepDirectoryPage(page);
    await dRepDirectoryPage.goto();
    // delegateToDRep waits for the transaction to confirm.
    await dRepDirectoryPage.delegateToDRep(dRepId);

    await expect(page.getByTestId(`${dRepId}-delegated-card`)).toBeVisible({
      timeout: 60_000,
    });
    // The ledger accepts a vote delegation only from a registered stake key,
    // so the app put the registration in the same transaction.
    await expect
      .poll(() => isStakeAddressRegistered(wallet!.stakeAddress), {
        timeout: 60_000,
      })
      .toBe(true);
  });
});
