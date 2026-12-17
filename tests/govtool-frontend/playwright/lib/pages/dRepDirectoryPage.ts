import { convertDRep } from "@helpers/dRep";
import { functionWaitedAssert, waitedLoop } from "@helpers/waitedLoop";
import { Locator, Page, expect } from "@playwright/test";
import { IDRep } from "@types";
import environments from "lib/constants/environments";
import { withTxConfirmation } from "lib/transaction.decorator";

export default class DRepDirectoryPage {
  readonly otherOptionsBtn = this.page.getByText("Other options");
  readonly dRepInput = this.page.getByRole("textbox");
  readonly searchInput = this.page.getByTestId("search-input");
  readonly filterBtn = this.page.getByTestId("filters-button");
  readonly sortBtn = this.page.getByTestId("sort-button");
  readonly statusFilterBtn = this.page.getByTestId("status-filter-button");
  readonly continueToWalletBtn = this.page.getByTestId("continue-to-wallet-button");
  readonly showMoreBtn = this.page.getByTestId("show-more-button");
  readonly abstainInfoButton = this.page.getByTestId(
    "abstain-from-every-vote-info-button"
  );

  readonly signalNoConfidenceInfoButton = this.page.getByTestId(
    "signal-no-confidence-on-every-vote-info-button"
  );

  readonly automaticDelegationOptionsDropdown = this.page.getByTestId(
    "automated-voting-options-accordion"
  );

  readonly signalNoConfidenceCard = this.page.getByTestId(
    "no-confidence-delegation-card"
  );
  readonly abstainDelegationCard = this.page.getByTestId(
    "abstain-delegation-card"
  );

  readonly delegationErrorModal = this.page.getByTestId(
    "delegate-transaction-error-modal"
  );

  readonly delegateBtns = this.page.locator(
    '[data-testid$="-delegate-button"]'
  );

  readonly NoDRepText = this.page.getByText("No DReps found");

  constructor(private readonly page: Page) {}

  get currentPage(): Page {
    return this.page;
  }

  async goto() {
    await this.page.goto(
      `${environments.frontendUrl}/dreps`
    );
  }

  /** Delegates, waits for the transaction to confirm, then closes the review dialog. */
  async delegateToDRep(dRepId: string) {
    await this.submitDelegation(dRepId);
    // The dialog stays open over the page: Close once confirmed, Hide before.
    await this.page
      .getByTestId("delegation-review-done")
      .or(this.page.getByTestId("delegation-review-hide"))
      .click();
  }

  @withTxConfirmation
  private async submitDelegation(dRepId: string) {
    await this.searchInput.fill(dRepId);
    const delegateBtn = this.page.getByTestId(`${dRepId}-delegate-button`);
    await expect(delegateBtn).toBeVisible();
    await this.page.getByTestId(`${dRepId}-delegate-button`).click();
    // Delegate opens a review dialog; the wallet is asked from there.
    await this.continueToWalletBtn.click();
  }

  async resetDRepForm() {
    if (await this.delegationErrorModal.isVisible()) {
      await this.page.getByTestId("confirm-modal-button").click();
    }
    await this.dRepInput.clear();
  }
  // Status is a single choice in a "Status:" menu; "" is All.
  // Choosing the status already selected changes nothing and leaves the
  // menu open over the page, so close it instead.
  async filterByStatus(status: string) {
    await this.statusFilterBtn.click();
    const radio = this.page.getByTestId(`${status}-radio`);
    if (await radio.isChecked()) {
      await this.page.keyboard.press("Escape");
      return;
    }
    await radio.check();
  }

  async validateFilters(filters: string[]) {
    await functionWaitedAssert(async () => {
      const dRepList = await this.getAllListedDReps();

      for (const dRep of dRepList) {
        if (await dRep.isVisible()) {
          const hasFilter = await this._validateTypeFiltersInDRep(
            dRep,
            filters
          );
          const actualFilter = await dRep
            .locator('[data-testid$="-pill"]')
            .textContent();
          if (!hasFilter) {
            const errorMessage = `${actualFilter} pill does not match with any of the ${filters}`;
            throw new Error(errorMessage);
          }
          expect(hasFilter).toBe(true);
        }
      }
    });
  }

  async _validateTypeFiltersInDRep(
    dRepCard: Locator,
    filters: string[]
  ): Promise<boolean> {
    const dRepType = await dRepCard
      .locator('[data-testid$="-pill"]')
      .textContent();

    return filters.includes(dRepType);
  }

  async sortDRep(option: string) {}

  async getDRepsResponseFromApi(option: string): Promise<IDRep[]> {
    const responsePromise = this.page.waitForResponse((response) =>
      response.url().includes(`&sort=${option}`)
    );

    // The sort menu closes after each choice, so reopen it when needed.
    const radio = this.page.getByTestId(`${option}-radio`);
    if (!(await radio.isVisible())) {
      await this.sortBtn.click();
    }
    await radio.click();
    const response = await responsePromise;

    return (await response.json()).elements;
  }

  async sortAndValidate(
    option: string,
    validationFn: (p1: IDRep, p2: IDRep) => boolean
  ) {
    const dRepList = await this.getDRepsResponseFromApi(option);

    // API validation
    for (let i = 0; i <= dRepList.length - 2; i++) {
      const isValid = validationFn(dRepList[i], dRepList[i + 1]);
      expect(isValid).toBe(true);
    }

    await functionWaitedAssert(
      async () => {
        // Frontend validation: the cards are in the API's order. Both id
        // forms come from the same hash, so the CIP-105 id settles it.
        const cip105DRepListFE = await this.getAllListedCIP105DRepIds();
        const cip105DRepListApi = dRepList.map(
          (dRep) => convertDRep(dRep.drepId, dRep.isScriptBased).cip105
        );
        const shown = Math.min(cip105DRepListFE.length, cip105DRepListApi.length);
        expect(shown, `no DRep cards on sort ${option}`).toBeGreaterThan(0);
        expect(
          cip105DRepListFE.slice(0, shown),
          `DRep cards out of the API's order on sort ${option}`
        ).toEqual(cip105DRepListApi.slice(0, shown));
      },
      { name: `frontend sort validation of ${option}` }
    );
  }
  getDRepCard(dRepId: string) {
    return this.page.getByTestId(`${dRepId}-drep-card`);
  }

  /**
   * The listed DReps' CIP-105 ids, in order. A card's test id carries it
   * (`<id>-drep-card`); the ids themselves are only in the card's menu.
   */
  async getAllListedCIP105DRepIds(): Promise<string[]> {
    const dRepCards = await this.getAllListedDReps();

    return Promise.all(
      dRepCards.map(async (dRep) =>
        ((await dRep.getAttribute("data-testid")) ?? "").replace(
          /-drep-card$/,
          ""
        )
      )
    );
  }

  /** Opens a card's menu, which holds Delegate, the profile links and the copy-id items. */
  async openDRepMenu(dRepId: string) {
    await this.page.getByTestId(`${dRepId}-menu-button`).click();
  }

  async getAllListedDReps() {
    await expect(this.searchInput).toBeVisible({ timeout: 60_000 });

    await waitedLoop(async () => {
      return (
        (await this.page.locator('[data-testid$="-drep-card"]').count()) > 0
      );
    });

    return this.page.locator('[data-testid$="-drep-card"]').all();
  }

  async verifyDRepInList(dRepId: string) {
    await this.goto();

    await this.searchInput.fill(dRepId);
    const isEmptyContainerVisible = await this.page
      .getByText("No DReps found")
      .isVisible();

    await expect(this.page.getByText("No DReps found"), {
      message:
        !isEmptyContainerVisible &&
        `DRep with id ${dRepId} is found in the list`,
    }).toBeVisible({
      timeout: 60_000,
    });
  }
}
