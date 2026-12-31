import { getSingleProposal, updateProposalContent } from './api';
import { restoreSessionFromCookie } from './helpers';

// Submitting a proposal's governance action twice locks a second deposit. The
// forum's `prop_submitted` prevents that, but only once the forum was told, so
// until then this browser keeps the submission itself. By proposal, not by
// content: an edit gives the proposal another content.
const KEY = 'forum_submission_';
// The user waits behind a dialog that can not be closed.
const REQUEST = { timeout: 10000 };

const WAITING =
    'This governance action is still being submitted. Approve or decline it in your wallet. If you have not approved it and your wallet shows no request, reload the page.';
const SUBMITTED =
    'This governance action is already submitted. Reload the page to see it.';
const EDITED =
    'This proposal was edited since you opened it. Reload the page, then submit it again.';
const UNCHECKED =
    'GovTool could not ask the forum about this proposal, so nothing was submitted. Try again in a moment.';
const DELETED =
    'This proposal is no longer on the forum, so nothing was submitted.';
export const unrecordedMessage = (txHash) =>
    `The forum could not mark this proposal as submitted. Do not submit it again: its transaction is ${txHash}. GovTool marks it once you sign in to the forum and open the proposal in this browser.`;

// The proposals whose governance action is being submitted from this tab. That
// goes on when the user leaves the page.
const underWay = new Set();
// What a full or blocked storage did not take, until the page is reloaded.
const unstored = new Map();

const read = (proposalId) => {
    try {
        const stored = localStorage.getItem(KEY + proposalId);
        if (stored) return JSON.parse(stored);
    } catch (error) {
        console.error(error);
    }
    return unstored.get(proposalId);
};
const keep = (proposalId, submission) => {
    try {
        localStorage.setItem(KEY + proposalId, JSON.stringify(submission));
    } catch (error) {
        console.error(error);
        unstored.set(proposalId, submission);
    }
};
const forget = (proposalId) => {
    unstored.delete(proposalId);
    try {
        localStorage.removeItem(KEY + proposalId);
    } catch (error) {
        console.error(error);
    }
};

const getContent = async (proposal) =>
    (await getSingleProposal(proposal.id, REQUEST)).attributes.content;

// Why the proposal can not be submitted now, if so. Another tab or device can
// have submitted or edited it since the page was opened.
const getRefusal = async (proposal) => {
    if (read(proposal.id)) return SUBMITTED;
    try {
        const content = await getContent(proposal);
        if (content.attributes.prop_submitted) return SUBMITTED;
        return content.id === proposal.attributes.content.id ? null : EDITED;
    } catch (error) {
        console.error(error);
        // Its answer for a proposal it does not have.
        return error?.response?.status === 400 ? DELETED : UNCHECKED;
    }
};

// Resolves to why the proposal can not be submitted now, or to null; then
// endSubmission has to follow.
export const beginSubmission = async (proposal) => {
    if (underWay.has(proposal.id)) return WAITING;
    underWay.add(proposal.id);
    const refusal = await getRefusal(proposal);
    if (refusal) underWay.delete(proposal.id);
    return refusal;
};
export const endSubmission = (proposal) => underWay.delete(proposal.id);

// Tells the forum about a submission this browser still keeps. Resolves to
// whether the forum has it.
export const sendSubmission = async (proposal, wallet) => {
    const submission = read(proposal.id);
    if (!submission) return true;
    let contentId = proposal.attributes.content.id;
    let isRenewed = false;
    let tries = 2;
    while (tries > 0) {
        try {
            await updateProposalContent(contentId, submission, REQUEST);
            forget(proposal.id);
            return true;
        } catch (error) {
            console.error(error);
            const status = error?.response?.status;
            if (status === 401 || status === 403) {
                // A sign-in lasts an hour, which storing the file can outlast.
                if (isRenewed) return false;
                isRenewed = true;
                await restoreSessionFromCookie(wallet);
                continue;
            }
            tries -= 1;
            if (status === 400) {
                // The forum answers the same for a content that is submitted
                // already, as when only an earlier answer was lost, and for
                // one that an edit replaced.
                const latest = await getContent(proposal).catch(() => null);
                if (latest?.attributes?.prop_submitted) {
                    forget(proposal.id);
                    return true;
                }
                contentId = latest?.id ?? contentId;
            }
        }
    }
    return false;
};

// Records on the forum that `txHash` submitted the proposal's governance
// action. Resolves to whether it did; if not, the proposal's page tries again.
export const recordSubmission = (proposal, txHash, wallet) => {
    keep(proposal.id, {
        prop_submitted: true,
        prop_submission_date: new Date(),
        prop_submission_tx_hash: txHash,
    });
    return sendSubmission(proposal, wallet);
};

// The proposal as submitted when this browser knows that it is, whatever the
// forum says.
export const withSubmission = (proposal) => {
    const submission = read(proposal?.id);
    if (!submission) return proposal;
    const { content } = proposal.attributes;
    if (content.attributes.prop_submitted) {
        forget(proposal.id);
        return proposal;
    }
    return {
        ...proposal,
        attributes: {
            ...proposal.attributes,
            content: {
                ...content,
                attributes: { ...content.attributes, ...submission },
            },
        },
    };
};
