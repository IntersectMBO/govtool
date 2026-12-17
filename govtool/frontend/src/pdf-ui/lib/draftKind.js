import { getSingleProposal } from './api';

// A drafts-list row's id is its proposal's. "Save Draft" while editing a
// published proposal adds a draft revision under that proposal's id, so the
// id alone cannot tell it from a proposal that exists only as a draft, and
// deleting a revision's id deletes the published proposal with its comments,
// likes and polls. The public read can tell them apart: it returns content
// for a published proposal and refuses a draft-only one (400). Any other
// failure is thrown, so the caller deletes nothing it could not identify.
export const getDraftKind = async (proposalId) => {
    try {
        const proposal = await getSingleProposal(proposalId);
        return proposal?.attributes?.content ? 'revision' : 'draftOnly';
    } catch (error) {
        if (error?.response?.status === 400) return 'draftOnly';
        throw error;
    }
};
