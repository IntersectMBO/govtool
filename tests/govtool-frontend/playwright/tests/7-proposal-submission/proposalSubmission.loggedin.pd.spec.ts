import { faker } from "@faker-js/faker";
import { test } from "@fixtures/proposal";
import { setAllureEpic } from "@helpers/allure";
import { getDraftProposalWalletName } from "@helpers/auth";
import {
  skipIfNotInfoAndBootstrapping,
  isBootStrapingPhase,
  skipIfMainnet,
} from "@helpers/cardano";
import { adaAmountText } from "@helpers/adaFormat";
import { getProposalType } from "@helpers/index";
import { createNewPageWithWallet } from "@helpers/page";
import ProposalDiscussionDetailsPage from "@pages/proposalDiscussionDetailsPage";
import ProposalSubmissionPage from "@pages/proposalSubmissionPage";
import { expect } from "@playwright/test";
import { ProposalCreateRequest, ProposalType } from "@types";
import { randomStakeAddress, testWallet } from "lib/wallet/testWallets";

test.beforeEach(async () => {
  await setAllureEpic("7. Proposal submission");
});

test.describe("Proposal created logged state", () => {
  test.use({ walletName: "proposal01", walletFundsAda: 0 });
  test("7B. Should access proposal creation page", async ({ page }) => {
    await page.goto("/");
    await page.getByTestId("governance-actions-link").click();
    await page.getByTestId("proposal-discussion-link").click();

    // The Proposed tab is the forum's page; no heading reads "Proposals" now.
    await expect(page).toHaveURL(/\/proposals/);
    await expect(page.getByTestId("proposal-discussion-link")).toHaveAttribute(
      "aria-current",
      "page"
    );
  });

  test.describe("Accept valid data", () => {
    getProposalType().map((type: ProposalType, index) => {
      test(`7E_${index + 1}. Should accept valid data in ${type.toLowerCase()} proposal form`, async ({
        page,
      }) => {
        await skipIfNotInfoAndBootstrapping(type);

        test.slow(); // Brute-force testing with 50 random data

        const proposalSubmissionPage = new ProposalSubmissionPage(page);

        await proposalSubmissionPage.goto();

        await proposalSubmissionPage.governanceActionType.click();
        await page.getByTestId(`${type.toLocaleLowerCase()}-button`).click();
        await proposalSubmissionPage.addLinkBtn.click();

        if (type === ProposalType.updatesToTheConstitution) {
          await proposalSubmissionPage.guardrailsScriptCheckbox.click();
        }

        for (let i = 0; i < 50; i++) {
          const rewardAddressBech32 = await randomStakeAddress();
          const formFields: ProposalCreateRequest =
            await proposalSubmissionPage.generateValidProposalFormFields({
              proposalType: type,
              receivingAddress: rewardAddressBech32,
              forValidation: true,
            });
          await proposalSubmissionPage.validateForm(formFields);
        }

        if (type === ProposalType.treasury) {
          for (let i = 0; i < 9; i++) {
            await expect(
              proposalSubmissionPage.addWithdrawalAddressBtn
            ).toBeVisible();
            await proposalSubmissionPage.addWithdrawalAddressBtn.click();
          }
        }

        await expect(
          proposalSubmissionPage.addWithdrawalAddressBtn
        ).toBeHidden();

        for (let i = 0; i < 6; i++) {
          await expect(proposalSubmissionPage.addLinkBtn).toBeVisible();
          await proposalSubmissionPage.addLinkBtn.click();
        }

        // Reference links have no limit (#4087): one past the old cap of 7
        // still adds an input.
        const linkUrlInputs = page.locator(
          '[data-testid^="link-"][data-testid$="-url-input"]'
        );
        const linkCount = await linkUrlInputs.count();
        await expect(proposalSubmissionPage.addLinkBtn).toBeVisible();
        await proposalSubmissionPage.addLinkBtn.click();
        await expect(linkUrlInputs).toHaveCount(linkCount + 1);
        await expect(
          page.getByTestId(`link-${linkCount}-url-input`)
        ).toBeVisible();
        await expect(proposalSubmissionPage.addLinkBtn).toBeVisible();
      });
    });
  });

  test.describe("Reject invalid  data", () => {
    getProposalType().map((type: ProposalType, index) => {
      test(`7F_${index + 1}. Should reject invalid data in ${type.toLowerCase()} Proposal form`, async ({
        page,
      }) => {
        await skipIfNotInfoAndBootstrapping(type);

        test.slow(); // Brute-force testing with 50 random data

        const proposalSubmissionPage = new ProposalSubmissionPage(page);
        await proposalSubmissionPage.goto();

        await proposalSubmissionPage.governanceActionType.click();
        await page.getByTestId(`${type.toLocaleLowerCase()}-button`).click();
        await proposalSubmissionPage.addLinkBtn.click();

        if (type === ProposalType.updatesToTheConstitution) {
          await proposalSubmissionPage.guardrailsScriptCheckbox.click();
        }

        for (let i = 0; i < 50; i++) {
          const formFields: ProposalCreateRequest =
            proposalSubmissionPage.generateInValidProposalFormFields(type);
          await proposalSubmissionPage.inValidateForm(formFields);
        }
      });
    });
  });

  test.describe("Create a proposal with proper data", () => {
    getProposalType().map((type: ProposalType, index) => {
      test(`7G_${index + 1}. Should create a proposal with proper ${type.toLowerCase()} data`, async ({
        page,
        wallet,
      }) => {
        await skipIfMainnet();
        await skipIfNotInfoAndBootstrapping(type);

        const proposalSubmissionPage = new ProposalSubmissionPage(page);
        await proposalSubmissionPage.goto();

        await proposalSubmissionPage.addLinkBtn.click();

        const stakeAddressBech32 = wallet!.stakeAddress;
        const proposal: ProposalCreateRequest =
          await proposalSubmissionPage.generateValidProposalFormFields({
            proposalType: type,
            receivingAddress: stakeAddressBech32,
          });

        await proposalSubmissionPage.fillupForm(proposal);
        await proposalSubmissionPage.continueBtn.click();
        await proposalSubmissionPage.submitBtn.click();

        await expect(page.getByTestId("submit-as-GA-button")).toBeVisible();
        const proposalDetailsPage = new ProposalDiscussionDetailsPage(page);

        await expect(proposalSubmissionPage.titleContent).toHaveText(
          proposal.prop_name
        );
        await expect(
          proposalSubmissionPage.governanceActionTypeContent
        ).toHaveText(type);
        await expect(proposalSubmissionPage.abstractContent).toHaveText(
          proposal.prop_abstract
        );
        await expect(proposalSubmissionPage.motivationContent).toHaveText(
          proposal.prop_motivation
        );
        await expect(proposalSubmissionPage.rationaleContent).toHaveText(
          proposal.prop_rationale
        );
        await expect(proposalSubmissionPage.linkTextContent).toHaveText(
          proposal.proposal_links[0].prop_link_text
        );

        if (type === ProposalType.updatesToTheConstitution) {
          await expect(
            proposalSubmissionPage.constitutionUrlContent
          ).toHaveText(proposal.prop_constitution_url);
          await expect(
            proposalSubmissionPage.guardrailsScriptUrlContent
          ).toHaveText(proposal.prop_guardrails_script_url);
          await expect(
            proposalSubmissionPage.guardrailsScriptHashContent
          ).toHaveText(proposal.prop_guardrails_script_hash);
        }

        if (type == ProposalType.hardFork) {
          await expect(proposalSubmissionPage.majorVersionContent).toHaveText(
            proposal.prop_major_version
          );
          await expect(proposalSubmissionPage.minorVersionContent).toHaveText(
            proposal.prop_min_version
          );
        }
        // cleanup
        await proposalDetailsPage.deleteProposal();
      });
    });
  });

  test.describe("Review fillup form", () => {
    getProposalType().map((type: ProposalType, index) => {
      test(`7I_${index + 1}. Should valid review submission in ${type.toLowerCase()} Proposal form`, async ({
        page,
        wallet,
      }) => {
        await skipIfNotInfoAndBootstrapping(type);

        const proposalSubmissionPage = new ProposalSubmissionPage(page);
        await proposalSubmissionPage.goto();

        await proposalSubmissionPage.addLinkBtn.click();

        const rewardAddressBech32 = wallet!.stakeAddress;
        const proposal: ProposalCreateRequest =
          await proposalSubmissionPage.generateValidProposalFormFields({
            proposalType: type,
            receivingAddress: rewardAddressBech32,
          });

        await proposalSubmissionPage.fillupForm(proposal);
        await proposalSubmissionPage.continueBtn.click();

        await expect(
          proposalSubmissionPage.governanceActionTypeContent
        ).toHaveText(type);
        await expect(proposalSubmissionPage.titleContent).toHaveText(
          proposal.prop_name
        );
        await expect(proposalSubmissionPage.abstractContent).toHaveText(
          proposal.prop_abstract
        );
        await expect(proposalSubmissionPage.motivationContent).toHaveText(
          proposal.prop_motivation
        );
        await expect(proposalSubmissionPage.rationaleContent).toHaveText(
          proposal.prop_rationale
        );
        await expect(proposalSubmissionPage.linkTextContent).toHaveText(
          proposal.proposal_links[0].prop_link_text
        );
        if (type === ProposalType.treasury) {
          await expect(
            proposalSubmissionPage.receivingAddressContent
          ).toHaveText(proposal.prop_receiving_address);
          await expect(proposalSubmissionPage.amountContent).toHaveText(
            adaAmountText(proposal.prop_amount)
          );
        }

        if (type === ProposalType.updatesToTheConstitution) {
          await expect(
            proposalSubmissionPage.constitutionUrlContent
          ).toHaveText(proposal.prop_constitution_url);
          await expect(
            proposalSubmissionPage.guardrailsScriptUrlContent
          ).toHaveText(proposal.prop_guardrails_script_url);
          await expect(
            proposalSubmissionPage.guardrailsScriptHashContent
          ).toHaveText(proposal.prop_guardrails_script_hash);
        }

        if (type === ProposalType.hardFork) {
          await expect(proposalSubmissionPage.minorVersionContent).toHaveText(
            proposal.prop_min_version
          );
          await expect(proposalSubmissionPage.majorVersionContent).toHaveText(
            proposal.prop_major_version
          );
        }
      });
    });
  });

  test.describe("Verify Proposal form", () => {
    getProposalType().map((type: ProposalType, index) => {
      test(`7D_${index + 1}. Verify ${type.toLocaleLowerCase()} proposal form`, async ({
        page,
      }) => {
        await skipIfNotInfoAndBootstrapping(type);

        const proposalSubmissionPage = new ProposalSubmissionPage(page);
        await proposalSubmissionPage.goto();

        await proposalSubmissionPage.governanceActionType.click();
        await page.getByRole("option", { name: type }).click();

        await expect(proposalSubmissionPage.titleInput).toBeVisible();
        await expect(proposalSubmissionPage.abstractInput).toBeVisible();
        await expect(proposalSubmissionPage.motivationInput).toBeVisible();
        await expect(proposalSubmissionPage.rationaleInput).toBeVisible();
        await expect(proposalSubmissionPage.addLinkBtn).toBeVisible();
        if (type === ProposalType.treasury) {
          await expect(
            proposalSubmissionPage.receivingAddressInput
          ).toBeVisible();

          await expect(proposalSubmissionPage.amountInput).toBeVisible();
        }

        if (type === ProposalType.updatesToTheConstitution) {
          await expect(
            proposalSubmissionPage.constitutionUrlInput
          ).toBeVisible();

          await expect(
            proposalSubmissionPage.guardrailsScriptCheckbox
          ).toBeVisible();

          await proposalSubmissionPage.guardrailsScriptCheckbox.click();

          await expect(
            proposalSubmissionPage.guardrailsScriptUrlInput
          ).toBeVisible();
          await expect(
            proposalSubmissionPage.guardrailsScriptHashInput
          ).toBeVisible();
        }

        if (type === ProposalType.hardFork) {
          await expect(
            proposalSubmissionPage.previousGAHashInput
          ).toBeVisible();
          await expect(proposalSubmissionPage.previousGAIdInput).toBeVisible();
          await expect(proposalSubmissionPage.majorInput).toBeVisible();
          await expect(proposalSubmissionPage.minorInput).toBeVisible();
        }
      });
    });
  });

  test("7O. Should display insufficient balance modal when submitting proposal with insufficient funds", async ({
    page,
    wallet,
  }) => {
    await skipIfMainnet();
    const proposalCreationPage = new ProposalSubmissionPage(page);
    await proposalCreationPage.goto();

    const receiverAddress = wallet!.stakeAddress;

    await proposalCreationPage.createProposal(receiverAddress);

    const proposalDiscussionDetailsPage = new ProposalDiscussionDetailsPage(
      page
    );

    try {
      await proposalDiscussionDetailsPage.submitAsGABtn.click();
      await expect(
        proposalCreationPage.currentPage.getByTestId(
          "insufficient-wallet-balance-title"
        )
      ).toHaveText(/Insufficient wallet balance/);

      await proposalCreationPage.currentPage
        .getByTestId("insufficient-wallet-balance-dialog-button")
        .click();
    } finally {
      await proposalDiscussionDetailsPage.deleteProposal();
    }
  });
});

test.describe("Proposal Draft", () => {
  test("7C. Should list unfinished Draft ", async ({ browser }) => {
    await skipIfMainnet();
    const page = await createNewPageWithWallet(browser, {
      wallet: await testWallet("proposal03"),
    });
    const proposalSubmissionPage = new ProposalSubmissionPage(page);
    const proposalType =
      getProposalType()[Math.floor(Math.random() * getProposalType().length)];
    await proposalSubmissionPage.createDraft(proposalType);
    const getAllDrafts = await proposalSubmissionPage.getAllDrafts();

    expect(getAllDrafts.length).toBeGreaterThan(0);
  });

  test("7L. Should save proposal as a draft", async ({ browser }) => {
    await skipIfMainnet();
    const page = await createNewPageWithWallet(browser, {
      wallet: await testWallet("proposal04"),
    });

    const proposalType =
      getProposalType()[Math.floor(Math.random() * getProposalType().length)];

    const proposalSubmissionPage = new ProposalSubmissionPage(page);
    const createProposalType = (await isBootStrapingPhase())
      ? ProposalType.info
      : proposalType;
    const { proposalFormValue } =
      await proposalSubmissionPage.createDraft(createProposalType);
    const draftCard = proposalSubmissionPage.getFirstDraft();
    const draftCardAllInnerText = await (await draftCard).allInnerTexts();

    expect(draftCardAllInnerText.includes(proposalFormValue.prop_name));
    expect(draftCardAllInnerText.includes(proposalFormValue.prop_abstract));

    (await draftCard)
      .locator('[data-testid^="draft-"][data-testid$="-start-editing"]')
      .click();

    await expect(proposalSubmissionPage.governanceActionType).toHaveText(
      createProposalType,
      { timeout: 60_000 }
    );
    await expect(proposalSubmissionPage.titleInput).toHaveValue(
      proposalFormValue.prop_name
    );
    await expect(proposalSubmissionPage.abstractInput).toHaveValue(
      proposalFormValue.prop_abstract
    );
    await expect(proposalSubmissionPage.motivationInput).toHaveValue(
      proposalFormValue.prop_motivation
    );
    await expect(proposalSubmissionPage.rationaleInput).toHaveValue(
      proposalFormValue.prop_rationale
    );

    if (createProposalType === ProposalType.treasury) {
      await expect(proposalSubmissionPage.receivingAddressInput).toHaveValue(
        proposalFormValue.prop_receiving_address
      );
      await expect(proposalSubmissionPage.amountInput).toHaveValue(
        proposalFormValue.prop_amount
      );
    }

    if (createProposalType === ProposalType.updatesToTheConstitution) {
      await expect(proposalSubmissionPage.constitutionUrlInput).toHaveValue(
        proposalFormValue.prop_constitution_url
      );
      await expect(proposalSubmissionPage.guardrailsScriptUrlInput).toHaveValue(
        proposalFormValue.prop_guardrails_script_url
      );
      await expect(
        proposalSubmissionPage.guardrailsScriptHashInput
      ).toHaveValue(proposalFormValue.prop_guardrails_script_hash);
    }

    if (createProposalType === ProposalType.hardFork) {
      await expect(proposalSubmissionPage.majorInput).toHaveValue(
        proposalFormValue.prop_major_version
      );
      await expect(proposalSubmissionPage.minorInput).toHaveValue(
        proposalFormValue.prop_min_version
      );
    }

    await expect(proposalSubmissionPage.linkUrlInput).toHaveValue(
      proposalFormValue.proposal_links[0].prop_link
    );
    await expect(proposalSubmissionPage.linkTextInput).toHaveValue(
      proposalFormValue.proposal_links[0].prop_link_text
    );
  });

  getProposalType().map((proposalType, index) => {
    test(`7M_${index + 1}. Should edit a ${proposalType.toLowerCase()} proposal draft`, async ({
      browser,
    }) => {
      await skipIfMainnet();
      test.slow();
      const page = await createNewPageWithWallet(browser, {
        wallet: await testWallet(getDraftProposalWalletName(proposalType)),
      });

      const proposalSubmissionPage = new ProposalSubmissionPage(page);
      const { proposalFormValue } = await proposalSubmissionPage.createDraft(
        proposalType as ProposalType
      );
      const newTitle = faker.lorem.sentence(6);
      const newTreasuryAddress = await randomStakeAddress();
      const newConstitutionUrl = faker.internet.url();

      await proposalSubmissionPage.viewFirstDraft();
      await proposalSubmissionPage.titleInput.fill(newTitle);
      if (proposalType === ProposalType.treasury) {
        await proposalSubmissionPage.receivingAddressInput.fill(
          newTreasuryAddress
        );
      }
      if (proposalType === ProposalType.updatesToTheConstitution) {
        await proposalSubmissionPage.constitutionUrlInput.fill(
          newConstitutionUrl
        );
      }
      await proposalSubmissionPage.continueBtn.click();

      await expect(
        proposalSubmissionPage.governanceActionTypeContent
      ).toHaveText(proposalType);
      await expect(proposalSubmissionPage.titleContent).toHaveText(newTitle);
      await expect(proposalSubmissionPage.abstractContent).toHaveText(
        proposalFormValue.prop_abstract
      );
      await expect(proposalSubmissionPage.motivationContent).toHaveText(
        proposalFormValue.prop_motivation
      );
      await expect(proposalSubmissionPage.rationaleContent).toHaveText(
        proposalFormValue.prop_rationale
      );
      await expect(proposalSubmissionPage.linkTextContent).toHaveText(
        proposalFormValue.proposal_links[0].prop_link_text
      );

      if (proposalType === ProposalType.treasury) {
        await expect(proposalSubmissionPage.receivingAddressContent).toHaveText(
          newTreasuryAddress
        );
        await expect(proposalSubmissionPage.amountContent).toHaveText(
          adaAmountText(proposalFormValue.prop_amount)
        );
      }

      if (proposalType === ProposalType.updatesToTheConstitution) {
        await expect(proposalSubmissionPage.constitutionUrlContent).toHaveText(
          newConstitutionUrl
        );
        await expect(
          proposalSubmissionPage.guardrailsScriptUrlContent
        ).toHaveText(proposalFormValue.prop_guardrails_script_url);
        await expect(
          proposalSubmissionPage.guardrailsScriptHashContent
        ).toHaveText(proposalFormValue.prop_guardrails_script_hash);
      }

      if (proposalType === ProposalType.hardFork) {
        await expect(proposalSubmissionPage.majorVersionContent).toHaveText(
          proposalFormValue.prop_major_version
        );
        await expect(proposalSubmissionPage.minorVersionContent).toHaveText(
          proposalFormValue.prop_min_version
        );
      }
    });
  });

  test("7N. Should submit a draft proposal", async ({ browser }) => {
    await skipIfMainnet();
    const page = await createNewPageWithWallet(browser, {
      wallet: await testWallet("proposal06"),
    });

    test.slow();

    const proposalType =
      getProposalType()[Math.floor(Math.random() * getProposalType().length)];

    const proposalSubmissionPage = new ProposalSubmissionPage(page);
    const { proposalFormValue } =
      await proposalSubmissionPage.createDraft(proposalType);

    await proposalSubmissionPage.viewFirstDraft();
    await proposalSubmissionPage.continueBtn.click();
    await proposalSubmissionPage.submitBtn.click();

    await expect(page.getByTestId("submit-as-GA-button")).toBeVisible();
    const proposalDiscussionDetailsPage = new ProposalDiscussionDetailsPage(
      page
    );
    await expect(proposalSubmissionPage.titleContent).toHaveText(
      proposalFormValue.prop_name
    );
    await expect(proposalSubmissionPage.governanceActionTypeContent).toHaveText(
      proposalType
    );
    await expect(proposalSubmissionPage.abstractContent).toHaveText(
      proposalFormValue.prop_abstract
    );
    await expect(proposalSubmissionPage.motivationContent).toHaveText(
      proposalFormValue.prop_motivation
    );
    await expect(proposalSubmissionPage.rationaleContent).toHaveText(
      proposalFormValue.prop_rationale
    );
    await expect(proposalSubmissionPage.linkTextContent).toHaveText(
      proposalFormValue.proposal_links[0].prop_link_text
    );

    if (proposalType === ProposalType.updatesToTheConstitution) {
      await expect(proposalSubmissionPage.constitutionUrlContent).toHaveText(
        proposalFormValue.prop_constitution_url
      );
      await expect(
        proposalSubmissionPage.guardrailsScriptUrlContent
      ).toHaveText(proposalFormValue.prop_guardrails_script_url);
      await expect(
        proposalSubmissionPage.guardrailsScriptHashContent
      ).toHaveText(proposalFormValue.prop_guardrails_script_hash);
    }

    //cleanup
    await proposalDiscussionDetailsPage.deleteProposal();
  });
});
