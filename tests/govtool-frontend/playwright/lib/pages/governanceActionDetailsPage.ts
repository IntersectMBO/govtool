import environments from "@constants/environments";
import { downloadMetadata } from "@helpers/metadata";
import { Download, expect, Page, Response } from "@playwright/test";
import { randomUUID } from "crypto";
import metadataBucketService from "@services/metadataBucketService";
import { IProposal } from "@types";
import { withTxConfirmation } from "lib/transaction.decorator";
import { toGovActionUrlId } from "@helpers/encodeDecode";

export default class GovernanceActionDetailsPage {
  readonly voteBtn = this.page.getByTestId("vote-button");
  readonly backBtn = this.page.getByTestId("back-to-list-link");
  readonly changeVoteBtn = this.page.getByTestId("change-vote");
  readonly yesVoteRadio = this.page.getByTestId("yes-radio");
  readonly noVoteRadio = this.page.getByTestId("no-radio");
  readonly abstainRadio = this.page.getByTestId("abstain-radio");
  readonly governanceActionType = this.page
    .getByTestId("governance-action-details-header")
    .locator('[data-testid$="-type"]');
  // The tallies sit in the details card; there is no "Show votes" dialog.
  readonly votesSubmitted = this.page.getByTestId("votes-submitted");
  readonly submittedDate = this.page.getByTestId("submission-date");
  readonly expiryDate = this.page.getByTestId("expiry-date");
  readonly externalModalBtn = this.page.getByTestId("external-modal-button");
  readonly governanceActionId = this.page.getByText("Governance Action ID:");

  readonly metadataDownloadBtn = this.page.getByTestId(
    "metadata-download-button"
  );
  readonly viewOtherDetailsLink = this.page.getByTestId(
    "view-other-details-button"
  );
  readonly continueModalBtn = this.page.getByTestId("continue-modal-button");
  readonly confirmModalBtn = this.page.getByTestId("confirm-modal-button");

  readonly downloadAndStoreYourselfOptionBtn = this.page.getByTestId("download-and-store-yourself-option-button")
  readonly govtoolPinsDatatoIpfsBtn = this.page.getByTestId("govtool-pins-data-to-ipfs-option-button")

  readonly voteSuccessModal = this.page.getByTestId("alert-success");
  readonly externalLinkModal = this.page.getByTestId("external-link-modal");

  readonly contextInput = this.page.getByTestId("provide-context-input");
  readonly metadataUrlInput = this.page.getByTestId("metadata-url-input");
  readonly cancelModalBtn = this.page.getByTestId("cancel-modal-button");

  readonly dRepYesVotes = this.page.getByTestId("submitted-votes-dReps-yes");
  readonly dRepNoVotes = this.page.getByTestId("submitted-votes-dReps-no");
  readonly dRepNotVoted = this.page.getByTestId(
    "submitted-votes-dReps-notVoted"
  );
  readonly dRepAbstainVotes = this.page.getByTestId(
    "submitted-votes-dReps-abstain"
  );

  readonly sPosYesVotes = this.page.getByTestId("submitted-votes-sPos-yes");
  readonly sPosNoVotes = this.page.getByTestId("submitted-votes-sPos-no");
  readonly sPosAbstainVotes = this.page.getByTestId(
    "submitted-votes-sPos-abstain"
  );

  readonly ccCommitteeYesVotes = this.page.getByTestId(
    "submitted-votes-ccCommittee-yes"
  );
  readonly ccCommitteeNoVotes = this.page.getByTestId(
    "submitted-votes-ccCommittee-no"
  );
  readonly ccCommitteeAbstainVotes = this.page.getByTestId(
    "submitted-votes-ccCommittee-abstain"
  );

  constructor(private readonly page: Page) {}

  get currentPage(): Page {
    return this.page;
  }

  /** Takes "txHash#index" or a gov_action1… id. */
  async goto(proposalId: string) {
    await this.page.goto(
      `${environments.frontendUrl}/actions/${toGovActionUrlId(proposalId)}`
    );
  }

  @withTxConfirmation
  async vote(context?: string, isAlreadyVoted: boolean = false , useIPFSforStorage : boolean = false ){
    if (!isAlreadyVoted) {
      await this.yesVoteRadio.click();
    }

    await this.voteBtn.click()

    if (context) {
      await this.contextInput.fill(context);

      this.confirmModalBtn.click()

      if (useIPFSforStorage) {
        await this.govtoolPinsDatatoIpfsBtn.click()
      } else {

        await this.downloadAndStoreYourselfOptionBtn.click()
        await this.page.getByRole("checkbox").click();
        await this.confirmModalBtn.click();
  
        this.metadataDownloadBtn.click();
        const voteMetadata = await this.downloadVoteMetadata();
        // Tests run in parallel and the downloaded file always has the same
        // name, so give each upload its own to keep the hash matching.
        const url = await metadataBucketService.uploadMetadata(
          `${randomUUID()}-${voteMetadata.name}`,
          voteMetadata.data
        );  
        await this.metadataUrlInput.fill(url);
      }
      await this.confirmModalBtn.click();
      await this.page.getByTestId("go-to-vote-modal-button").click();

    }
    else {
      await this.confirmModalBtn.click()
    }
  }

  async getDRepNotVoted(
    proposal: IProposal,
    metricsResponsePromise: Promise<Response>
  ): Promise<number | undefined> {
    const metricsResponses = await Promise.resolve(metricsResponsePromise);
    const totalStakeControlledByDReps = await metricsResponses
      .json()
      .then((data) => data.totalStakeControlledByDReps);

    if (
      totalStakeControlledByDReps &&
      typeof totalStakeControlledByDReps === "number"
    ) {
      const dRepNotVoted =
        totalStakeControlledByDReps -
        proposal.dRepYesVotes -
        proposal.dRepAbstainVotes -
        proposal.dRepNoVotes;

      return dRepNotVoted;
    }
  }

  async getDRepTotalAbstainVoted(
    proposal: IProposal,
    totalStakeResponsePromise: Promise<Response>
  ): Promise<number | undefined> {
    const totalStakeResponses = await Promise.resolve(
      totalStakeResponsePromise
    );
    const alwaysAbstainVotingPower = await totalStakeResponses
      .json()
      .then((data) => data.alwaysAbstainVotingPower);

    if (
      alwaysAbstainVotingPower &&
      typeof alwaysAbstainVotingPower === "number"
    ) {
      const totalAbstainVoted =
        alwaysAbstainVotingPower + proposal.dRepAbstainVotes;

      return totalAbstainVoted;
    } else {
      return proposal.dRepAbstainVotes;
    }
  }

  async downloadVoteMetadata() {
    const download: Download = await this.page.waitForEvent("download");
    return downloadMetadata(download);
  }

  @withTxConfirmation
  async reVote() {
    await this.noVoteRadio.click();
    await this.changeVoteBtn.click();
    await this.confirmModalBtn.click();
  }
}
