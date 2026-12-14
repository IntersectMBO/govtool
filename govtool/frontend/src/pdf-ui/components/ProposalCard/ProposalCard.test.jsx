import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';

vi.mock('../../context/context', () => ({
    useAppContext: () => ({
        user: { user: { id: 5 } },
        setLoading: () => {},
    }),
}));

vi.mock('../../lib/api', () => ({
    deleteProposal: vi.fn(),
    getSingleProposal: vi.fn(),
}));

vi.mock('../EditProposalDialog', () => ({ default: () => null }));

vi.mock('@/context/snackbar', () => ({
    useSnackbar: () => ({ addSuccessAlert: () => {} }),
}));

import { deleteProposal, getSingleProposal } from '../../lib/api';
import ProposalCard from './index';

const draft = {
    id: 9,
    attributes: {
        user_id: 5,
        prop_likes: 0,
        prop_dislikes: 0,
        prop_comments_number: 0,
        createdAt: '2026-09-11T00:00:00.000Z',
        content: {
            attributes: {
                prop_name: 'Fund a developer grant round',
                prop_abstract: 'A short abstract.',
                is_draft: true,
                gov_action_type: {
                    attributes: { gov_action_type_name: 'Info Action' },
                },
            },
        },
    },
};

// The forum's public read refuses a proposal that exists only as a draft.
const draftOnly = () =>
    getSingleProposal.mockRejectedValue({ response: { status: 400 } });

const renderDraft = (setShouldRefresh = vi.fn()) => {
    render(
        <MemoryRouter>
            <ProposalCard
                proposal={draft}
                startEdittinButtonClick={vi.fn()}
                setShouldRefresh={setShouldRefresh}
            />
        </MemoryRouter>
    );
    return setShouldRefresh;
};

const clickDelete = () =>
    fireEvent.click(screen.getByTestId('draft-9-delete-button'));

describe('ProposalCard draft deletion', () => {
    beforeEach(() => {
        deleteProposal.mockReset();
        getSingleProposal.mockReset();
    });

    it('deletes a draft-only proposal once the user confirms, then refreshes', async () => {
        draftOnly();
        deleteProposal.mockResolvedValue({ data: { id: 9 } });
        const setShouldRefresh = renderDraft();

        clickDelete();
        expect(
            await screen.findByText('Do you want to delete this draft?')
        ).toBeInTheDocument();
        expect(deleteProposal).not.toHaveBeenCalled();

        fireEvent.click(screen.getByTestId('delete-proposal-yes-button'));
        await waitFor(() => expect(setShouldRefresh).toHaveBeenCalledWith(true));
        expect(deleteProposal).toHaveBeenCalledWith(9);
    });

    it('never deletes a draft revision, which would remove its published proposal', async () => {
        getSingleProposal.mockResolvedValue({
            id: 9,
            attributes: { content: { attributes: { prop_name: 'Live' } } },
        });
        renderDraft();

        clickDelete();
        expect(
            await screen.findByText("This draft can't be deleted on its own")
        ).toBeInTheDocument();
        expect(screen.queryByTestId('delete-proposal-modal')).toBeNull();
        expect(deleteProposal).not.toHaveBeenCalled();
    });

    it('deletes nothing when the check itself fails', async () => {
        getSingleProposal.mockRejectedValue(new Error('Network Error'));
        renderDraft();

        clickDelete();
        expect(
            await screen.findByText("The draft wasn't deleted")
        ).toBeInTheDocument();
        expect(screen.queryByTestId('delete-proposal-modal')).toBeNull();
        expect(deleteProposal).not.toHaveBeenCalled();
    });

    it('says so when the delete fails, and keeps the list as it is', async () => {
        draftOnly();
        deleteProposal.mockResolvedValue(undefined);
        const setShouldRefresh = renderDraft();

        clickDelete();
        fireEvent.click(
            await screen.findByTestId('delete-proposal-yes-button')
        );
        expect(
            await screen.findByText("The draft wasn't deleted")
        ).toBeInTheDocument();
        expect(setShouldRefresh).not.toHaveBeenCalled();
    });
});

describe('ProposalCard share', () => {
    const published = {
        ...draft,
        attributes: {
            ...draft.attributes,
            content: {
                attributes: {
                    ...draft.attributes.content.attributes,
                    is_draft: false,
                },
            },
        },
    };
    const openShare = () => {
        render(
            <MemoryRouter>
                <ProposalCard
                    proposal={published}
                    startEdittinButtonClick={vi.fn()}
                    setShouldRefresh={vi.fn()}
                />
            </MemoryRouter>
        );
        fireEvent.click(screen.getByTestId('proposal-9-share-button'));
        fireEvent.click(screen.getByTestId('copy-link'));
    };

    it('says the link was copied once the clipboard took it', async () => {
        const writeText = vi.fn().mockResolvedValue(undefined);
        Object.assign(navigator, { clipboard: { writeText } });
        openShare();
        await waitFor(() =>
            expect(screen.getByTestId('copy-link-text')).toHaveTextContent(
                'Link copied'
            )
        );
    });

    it('confirms nothing when the browser refuses the copy', async () => {
        const writeText = vi.fn().mockRejectedValue(new Error('denied'));
        Object.assign(navigator, { clipboard: { writeText } });
        openShare();
        await waitFor(() => expect(writeText).toHaveBeenCalled());
        await Promise.resolve();
        expect(screen.getByTestId('copy-link-text')).toHaveTextContent(
            'Click to copy link'
        );
    });
});
