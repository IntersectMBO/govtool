import { correctVoteAdaFormat } from "@helpers/adaFormat";
import { setAllureEpic } from "@helpers/allure";
import {
  areCCVoteTotalsDisplayed,
  areDRepVoteTotalsDisplayed,
  areSPOVoteTotalsDisplayed,
} from "@helpers/featureFlag";
import GovernanceActionDetailsPage from "@pages/governanceActionDetailsPage";
import GovernanceActionsPage from "@pages/governanceActionsPage";
import { expect } from "@playwright/test";
import { test } from "@fixtures/walletExtension";
import { GovernanceActionType, IProposal, PaginatedLiveProposal } from "@types";
import { injectLogger } from "@helpers/page";
import removeAllSpaces from "@helpers/removeAllSpaces";
import { functionWaitedAssert } from "@helpers/waitedLoop";
import extractExpiryDateFromText from "@helpers/extractExpiryDateFromText";
import { InvalidMetadata } from "@constants/index";
import { ensureInvalidMetadataFixtures } from "@helpers/invalidMetadataFixtures";
import { isMobile } from "@helpers/mobile";

test.beforeEach(async () => {
  await setAllureEpic("4. Proposal visibility");
});

const infoTypeProposal: PaginatedLiveProposal = require("../../lib/_mock/infoTypeProposal.json");

const filterOptionNames = [
  "Protocol Parameter Change",
  "New Committee",
  "Hard Fork",
  "No Confidence",
  "Info Action",
  "Treasury Withdrawal",
  "Update to the Constitution",
];

enum SortOption {
  SoonToExpire = "SoonestToExpire",
  NewestFirst = "NewestCreated",
  HighestYesVotes = "MostYesVotes",
}

test("4A_2. Should access Governance Actions page without connecting wallet", async ({
  page,
}) => {
  await page.goto("/");
  await page.getByTestId("move-to-governance-actions-button").click();

  await expect(page).toHaveURL(/\/actions(\?|$)/);
  await expect(page.getByTestId("governance-actions-link")).toHaveAttribute(
    "aria-current",
    "page"
  );
});

test("4B_2. Should restrict voting for users who are not registered as DReps (without wallet connected)", async ({
  page,
}) => {
  const govActionsPage = new GovernanceActionsPage(page);
  await govActionsPage.goto();

  const govActionDetailsPage = await govActionsPage.viewFirstProposal();
  await expect(govActionDetailsPage.voteBtn).not.toBeVisible();
});

test("4C_1. Should filter Governance Action Type on governance actions page", async ({
  page,
}) => {
  test.slow();

  const govActionsPage = new GovernanceActionsPage(page);
  await govActionsPage.goto();

  await govActionsPage.openFilters();

  // Single filter
  for (const option of filterOptionNames) {
    await govActionsPage.filterProposalByNames([option]);
    await govActionsPage.validateFilters([option]);
    await govActionsPage.unFilterProposalByNames([option]);
  }

  // Multiple filters
  const multipleFilterOptionNames = [...filterOptionNames];
  while (multipleFilterOptionNames.length > 1) {
    await govActionsPage.filterProposalByNames(multipleFilterOptionNames);
    await govActionsPage.validateFilters(multipleFilterOptionNames);
    await govActionsPage.unFilterProposalByNames(multipleFilterOptionNames);
    multipleFilterOptionNames.pop();
  }
});

test("4C_2. Should sort Governance Action Type on governance actions page", async ({
  page,
}) => {
  test.slow();

  const govActionsPage = new GovernanceActionsPage(page);
  await govActionsPage.goto();

  await govActionsPage.sortBtn.click();

  await govActionsPage.sortAndValidate(
    SortOption.SoonToExpire,
    (p1, p2) => p1.expiryDate <= p2.expiryDate
  );

  await govActionsPage.sortAndValidate(
    SortOption.NewestFirst,
    (p1, p2) => p1.createdDate >= p2.createdDate
  );

  await govActionsPage.sortAndValidate(
    SortOption.HighestYesVotes,
    (p1, p2) => p1.dRepYesVotes >= p2.dRepYesVotes
  );
});

test("4C_3. Should filter and sort Governance Action Type on governance actions page", async ({
  page,
}) => {
  test.slow();

  const govActionsPage = new GovernanceActionsPage(page);
  await govActionsPage.goto();

  await govActionsPage.openFilters();

  const choice = Math.floor(Math.random() * filterOptionNames.length);
  await govActionsPage.filterProposalByNames([filterOptionNames[choice]]);

  await govActionsPage.sortBtn.click();
  await govActionsPage.sortAndValidate(
    SortOption.SoonToExpire,
    (p1, p2) => p1.expiryDate <= p2.expiryDate,
    [removeAllSpaces(filterOptionNames[choice])]
  );
  await govActionsPage.validateFilters([filterOptionNames[choice]]);
});

test("4L. Should search governance actions", async ({ page }) => {
  let governanceActionId: string | undefined;
  await page.route("**/proposal/list?**", async (route) => {
    const response = await route.fetch();
    const data = await response.json();
    const elementsWithIds = data["elements"].map(
      (element) => element["txHash"] + "#" + element["index"]
    );
    if (elementsWithIds.length !== 0 && governanceActionId === undefined) {
      governanceActionId = elementsWithIds[0];
    }
    await route.fulfill({
      status: 200,
      contentType: "application/json",
      body: JSON.stringify(data),
    });
  });
  const responsePromise = page.waitForResponse("**/proposal/list?**");

  const governanceActionPage = new GovernanceActionsPage(page);
  await governanceActionPage.goto();

  await responsePromise;

  await governanceActionPage.searchInput.fill(governanceActionId);

  await functionWaitedAssert(
    async () => {
      const proposalCards = await governanceActionPage.getAllProposals();

      for (const proposalCard of proposalCards) {
        await expect(
          proposalCard.getByTestId(
            `govaction-${governanceActionId}-view-detail`
          )
        ).toBeVisible();
      }
    },
    { message: `${governanceActionId} not found` }
  );
});

test("4M. Should show view-all categorized governance actions", async ({
  page,
}) => {
  const requestedTypes: string[][] = [];
  await page.route("**/proposal/list?**", async (route) => {
    requestedTypes.push(
      new URL(route.request().url()).searchParams.getAll("type[]")
    );
    await route.fulfill({
      body: JSON.stringify(infoTypeProposal),
    });
  });

  // The categorized view is reached by URL (e.g. the details page "Back" link
  // when opened from a category); the list page no longer links to it.
  await page.goto(`/actions?type=${GovernanceActionType.InfoAction}`);

  await expect(page.getByTestId("back-to-list-link")).toBeVisible();
  // Category heading renders above the cards, which repeat the type label
  await expect(
    page.getByText("Info Action", { exact: true }).first()
  ).toBeVisible();

  const governanceActionPage = new GovernanceActionsPage(page);
  const proposalCards = await governanceActionPage.getAllProposals();

  expect(proposalCards).toHaveLength(infoTypeProposal.elements.length);
  for (const proposalCard of proposalCards) {
    await expect(proposalCard.getByTestId("InfoAction-type")).toBeVisible();
  }
  expect(requestedTypes.length).toBeGreaterThan(0);
  for (const types of requestedTypes) {
    expect(types).toEqual([GovernanceActionType.InfoAction]);
  }
});

test("4H. Should verify none of the displayed governance actions have expired", async ({
  page,
}) => {
  const govActionsPage = new GovernanceActionsPage(page);
  await govActionsPage.goto();

  await functionWaitedAssert(
    async () => {
      const proposalCards = await govActionsPage.getAllProposals();
      for (const proposalCard of proposalCards) {
        await expect(proposalCard).toBeVisible();
        // The card shows the expiry date only as its info icon's label.
        const expiryDateTxt = await proposalCard
          .getByTestId("expiry-date")
          .getAttribute("aria-label");
        const expiryDate = extractExpiryDateFromText(expiryDateTxt ?? "");
        const today = new Date();
        expect(today <= expiryDate).toBeTruthy();
      }
    },
    { name: "verify none expired governance actions" }
  );
});

test("4K. Should display correct vote counts on governance details page for disconnect state", async ({
  page,
  browser,
}) => {
  const responsePromise = page.waitForResponse("**/proposal/list?**");

  const governanceActionsPage = new GovernanceActionsPage(page);
  await governanceActionsPage.goto();
  const response = await responsePromise;
  const proposals: IProposal[] = (await response.json()).elements;

  expect(proposals.length, "No proposals found!").toBeGreaterThan(0);

  const uniqueProposalTypes = Array.from(
    new Map(proposals.map((proposal) => [proposal.type, proposal])).values()
  );

  await Promise.all(
    uniqueProposalTypes.map(async (proposalToCheck) => {
      const newPage = await browser.newPage();
      injectLogger(newPage);
      const totalStakeResponsePromise = newPage.waitForResponse((response) =>
        response.url().includes(`network/total-stake`)
      );
      // The totals the page renders: stake moves every epoch, which on a
      // devnet is a minute, so the list read earlier can be a boundary behind.
      const shownProposalPromise = newPage.waitForResponse((response) =>
        response.url().includes("/proposal/get/")
      );
      const govActionDetailsPage = new GovernanceActionDetailsPage(newPage);
      await govActionDetailsPage.goto(
        `${proposalToCheck.txHash}#${proposalToCheck.index}`
      );
      const shown: IProposal = (await (await shownProposalPromise).json())
        .proposal;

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

test.describe("Invalid Live voting Metadata", () => {
  test.beforeAll(async () => {
    await ensureInvalidMetadataFixtures();
  });

  InvalidMetadata.forEach(({ type, reason, url, hash }, index) => {
    test(`4P_${index + 1}: Should display ${type} message in live voting when ${reason}`, async ({
      page,
    }) => {
      const proposal: IProposal = {
        ...infoTypeProposal.elements[0],
        url,
        metadataHash: hash,
      };
      const liveProposalResponse: PaginatedLiveProposal = {
        ...infoTypeProposal,
        elements: [proposal],
      };

      await page.route("**/proposal/list?**", async (route) =>
        route.fulfill({
          body: JSON.stringify(liveProposalResponse),
        })
      );

      const governanceActionPage = new GovernanceActionsPage(page);
      await governanceActionPage.goto();
      await governanceActionPage.viewFirstProposal();

      const governanceActionTitle = await page
        .getByTestId("governance-action-details-card-header")
        .textContent();

      await expect(
        page.getByTestId("governance-action-details-card-header"),
        governanceActionTitle.toLowerCase() !== type.toLowerCase() &&
          `The URL "${url}" and hash "${hash}" do not match the expected properties for type "${type}".`
      ).toHaveText(type, { timeout: 60_000, ignoreCase: true });
      await expect(page.getByTestId("metadata-error-learn-more")).toBeVisible();
      await expect(page.getByTestId("external-modal-button")).toBeVisible();
    });
  });
});
