import { ThemeProvider } from '@mui/material/styles';
import { render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { MemoryRouter, Route, Routes } from 'react-router';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';
import ProposalSubmissionDialog from './index';

const submitTx = vi.hoisted(() => vi.fn());
// One context value: the last step makes its file again when the wallet changes.
const ctx = vi.hoisted(() => ({
    validateMetadata: async () => ({ valid: true }),
    walletAPI: {
        buildNewInfoGovernanceAction: async () => ({}),
        buildSignSubmitConwayCertTx: submitTx,
        createGovernanceActionJsonLD: async () => ({}),
        createHash: async () => 'ab'.repeat(32),
    },
}));

vi.mock('../../context/context', () => ({ useAppContext: () => ctx }));
vi.mock('../../lib/api', async (importOriginal) => ({
    ...(await importOriginal()),
    updateProposalContent: async () => ({}),
}));

const INFO = 1;
const proposal = {
    id: 12,
    attributes: {
        content: { id: 99, attributes: { gov_action_type_id: INFO } },
    },
};

// To the last step, with Submit pressed.
const submit = async () => {
    const user = userEvent.setup();
    render(
        <ThemeProvider theme={theme}>
            <MemoryRouter initialEntries={['/proposals/12']}>
                <Routes>
                    <Route
                        path='/proposals/:id'
                        element={
                            <ProposalSubmissionDialog
                                proposal={proposal}
                                openEditDialog
                                handleCloseSubmissionDialog={() => {}}
                            />
                        }
                    />
                    <Route path='/proposals' element='The proposals' />
                </Routes>
            </MemoryRouter>
        </ThemeProvider>
    );
    await user.click(screen.getByRole('checkbox'));
    await user.click(screen.getByTestId('continue-button'));
    await user.type(
        screen.getByTestId('url-input'),
        'https://example.com/a.jsonld'
    );
    await user.click(screen.getByTestId('submit-button'));
    return user;
};

describe('submitting a forum proposal on chain', () => {
    beforeEach(() => {
        submitTx.mockReset();
        vi.spyOn(console, 'log').mockImplementation(() => {});
        vi.spyOn(console, 'error').mockImplementation(() => {});
    });

    it.each([
        [
            'its button',
            (user) =>
                user.click(
                    screen.getByTestId('ga-submitted-modal-dashboard-button')
                ),
        ],
        [
            'the close button',
            (user) =>
                user.click(
                    screen.getByTestId('ga-submitted-modal-close-button')
                ),
        ],
        ['Escape', (user) => user.keyboard('{Escape}')],
        [
            'a click outside it',
            (user) =>
                user.click(
                    screen
                        .getByTestId('ga-submitted-modal')
                        .querySelector('.MuiBackdrop-root')
                ),
        ],
    ])(
        'leaves the form when the success dialog is closed by %s',
        async (_, close) => {
            submitTx.mockResolvedValue('tx');
            const user = await submit();
            await screen.findByTestId('ga-submitted-modal');
            await close(user);

            expect(
                await screen.findByText('The proposals')
            ).toBeInTheDocument();
            expect(submitTx).toHaveBeenCalledTimes(1);
        }
    );

    it.each([
        ['Enter', '{Enter}'],
        ['Space', ' '],
    ])(
        'does not submit again on %s, which pressed the button behind the dialog',
        async (_, key) => {
            submitTx.mockResolvedValue('tx');
            const user = await submit();
            await screen.findByTestId('ga-submitted-modal');
            await user.keyboard(key);

            expect(screen.getByTestId('submit-button')).toBeDisabled();
            expect(submitTx).toHaveBeenCalledTimes(1);
        }
    );

    it('asks the wallet once while it waits, and again only after it declined', async () => {
        let decline;
        submitTx.mockImplementationOnce(
            () =>
                new Promise((_, reject) => {
                    decline = reject;
                })
        );
        const user = await submit();
        await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
        await user.keyboard('{Enter}');
        expect(screen.getByTestId('submit-button')).toBeDisabled();

        decline(new Error('user declined'));
        await waitFor(() =>
            expect(screen.getByTestId('submit-button')).toBeEnabled()
        );
        expect(submitTx).toHaveBeenCalledTimes(1);
    });
});
