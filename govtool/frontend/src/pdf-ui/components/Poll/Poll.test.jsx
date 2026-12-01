import { render, screen, waitFor, within } from '@testing-library/react';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';

const ctx = vi.hoisted(() => ({ user: null }));

vi.mock('../../context/context', () => ({
    useAppContext: () => ({
        user: ctx.user,
        setLoading: () => {},
        setOpenUsernameModal: () => {},
    }),
}));

vi.mock('../../lib/api', () => ({
    closePoll: vi.fn(),
    createPollVote: vi.fn(),
    getUserPollVote: vi.fn(async () => null),
    updatePollVote: vi.fn(),
}));

import Poll from './index';

const QUESTION = 'Poll: is this proposal ready to be submitted on chain?';

const poll = {
    id: 3,
    attributes: {
        is_poll_active: true,
        poll_yes: '3',
        poll_no: '1',
        poll_start_dt: '2026-09-11T00:00:00.000Z',
    },
};

// A signed-in reader who is not the author and has not voted sees both cards.
const renderPoll = (props = {}) =>
    render(
        <Poll
            poll={poll}
            proposalUserId={42}
            proposalSubmitted={false}
            {...props}
        />
    );

describe('Poll', () => {
    beforeEach(() => {
        ctx.user = { user: { id: 5, govtool_username: 'reader' } };
    });

    it('asks a question that names the poll, and says a vote can change', () => {
        renderPoll();
        const card = screen.getByTestId('poll-vote-card');
        expect(within(card).getByText(QUESTION)).toBeInTheDocument();
        expect(within(card).getByTestId('poll-helper-text')).toHaveTextContent(
            'You can change your vote until the author closes the poll.'
        );
    });

    it('names the poll on the results card too', () => {
        renderPoll();
        const card = screen.getByTestId('poll-result-card');
        expect(within(card).getByText(QUESTION)).toBeInTheDocument();
    });

    it("leaves the author's username off both cards", async () => {
        // The page passed the author as proposalAuthorUsername before.
        renderPoll({ proposalAuthorUsername: 'kristin' });
        await waitFor(() =>
            expect(screen.getByTestId('poll-vote-card')).toBeInTheDocument()
        );
        expect(screen.queryByText(/kristin/)).toBeNull();
    });
});
