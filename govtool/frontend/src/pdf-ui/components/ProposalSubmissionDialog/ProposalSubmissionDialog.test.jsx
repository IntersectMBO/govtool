import { ThemeProvider } from '@mui/material/styles';
import { render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { MemoryRouter, Route, Routes } from 'react-router';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';
import { sendSubmission, withSubmission } from '../../lib/submission';
import ProposalSubmissionDialog from './index';

const submitTx = vi.hoisted(() => vi.fn());
const api = vi.hoisted(() => ({
    getRefreshToken: vi.fn(),
    getSingleProposal: vi.fn(),
    updateProposalContent: vi.fn(),
}));
// One context value: the last step makes its file again when the wallet changes.
const ctx = vi.hoisted(() => ({
    addErrorAlert: vi.fn(),
    validateMetadata: async () => ({ valid: true }),
    walletAPI: {
        buildNewInfoGovernanceAction: async () => ({}),
        buildSignSubmitConwayCertTx: submitTx,
        createGovernanceActionJsonLD: async () => ({}),
        createHash: async () => 'ab'.repeat(32),
        stakeKey: 'e0ab',
    },
}));

vi.mock('../../context/context', () => ({ useAppContext: () => ctx }));
vi.mock('../../lib/api', async (importOriginal) => ({
    ...(await importOriginal()),
    ...api,
}));

const INFO = 1;
const proposal = {
    id: 12,
    attributes: {
        content: { id: 99, attributes: { gov_action_type_id: INFO } },
    },
};

const latest = (attributes, contentId = 99) => ({
    id: 12,
    attributes: {
        content: {
            id: contentId,
            attributes: { gov_action_type_id: INFO, ...attributes },
        },
    },
});
const answer = (status) =>
    Object.assign(new Error(`Request failed: ${status}`), {
        response: { status },
    });
const TX = 'cd'.repeat(32);
const SAVED = 'forum_submission_12';

// To the last step, with Submit pressed.
const submit = async (submitted = proposal) => {
    const user = userEvent.setup();
    const view = render(
        <ThemeProvider theme={theme}>
            <MemoryRouter initialEntries={['/proposals/12']}>
                <Routes>
                    <Route
                        path='/proposals/:id'
                        element={
                            <ProposalSubmissionDialog
                                proposal={submitted}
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
    return Object.assign(user, { leave: view.unmount });
};

describe('submitting a forum proposal on chain', () => {
    beforeEach(() => {
        submitTx.mockReset();
        localStorage.clear();
        ctx.addErrorAlert.mockReset();
        api.getSingleProposal.mockReset().mockResolvedValue(proposal);
        api.updateProposalContent.mockReset().mockResolvedValue({});
        api.getRefreshToken.mockReset().mockRejectedValue(new Error());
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

    describe('when the forum does not record it', () => {
        const unsaved = () => JSON.parse(localStorage.getItem(SAVED));
        const warning = /do not submit it again/i;

        beforeEach(() => {
            submitTx.mockResolvedValue(TX);
        });

        it('keeps the transaction and says not to submit again', async () => {
            api.updateProposalContent.mockRejectedValue(answer(500));
            await submit();

            const dialog = await screen.findByTestId('ga-submitted-modal');
            expect(dialog).toHaveTextContent(warning);
            expect(dialog).toHaveTextContent(TX);
            expect(unsaved().prop_submission_tx_hash).toBe(TX);
            expect(screen.getByTestId('submit-button')).toBeDisabled();
        });

        it('keeps the transaction before it asks, in case the page is closed', async () => {
            api.updateProposalContent.mockImplementation(async () => {
                expect(unsaved().prop_submission_tx_hash).toBe(TX);
            });
            await submit();
            await screen.findByTestId('ga-submitted-modal');

            expect(api.updateProposalContent).toHaveBeenCalledTimes(1);
            expect(unsaved()).toBeNull();
        });

        it.each([
            ['a second try records it', answer(503), 2],
            ['it was recorded, though the answer was lost', answer(400), 1],
        ])('says nothing when %s', async (_, error, tries) => {
            api.updateProposalContent.mockImplementationOnce(async () => {
                if (tries === 1) {
                    api.getSingleProposal.mockResolvedValue(
                        latest({ prop_submitted: true })
                    );
                }
                throw error;
            });
            await submit();

            expect(
                await screen.findByTestId('ga-submitted-modal')
            ).not.toHaveTextContent(warning);
            expect(api.updateProposalContent).toHaveBeenCalledTimes(tries);
            expect(unsaved()).toBeNull();
        });

        it('records it for the edit that replaced it while the wallet waited', async () => {
            api.updateProposalContent.mockImplementationOnce(async () => {
                api.getSingleProposal.mockResolvedValue(latest({}, 100));
                throw answer(400);
            });
            await submit();

            expect(
                await screen.findByTestId('ga-submitted-modal')
            ).not.toHaveTextContent(warning);
            expect(
                api.updateProposalContent.mock.calls.map(([id]) => id)
            ).toEqual([99, 100]);
        });

        it('records it for an edit when the sign-in ended too', async () => {
            api.updateProposalContent
                .mockRejectedValueOnce(answer(401))
                .mockImplementationOnce(async () => {
                    api.getSingleProposal.mockResolvedValue(latest({}, 100));
                    throw answer(400);
                });
            await submit();

            expect(
                await screen.findByTestId('ga-submitted-modal')
            ).not.toHaveTextContent(warning);
            expect(
                api.updateProposalContent.mock.calls.map(([id]) => id)
            ).toEqual([99, 99, 100]);
        });

        it('stops once a renewed sign-in is refused as well', async () => {
            api.updateProposalContent.mockRejectedValue(answer(401));
            await submit();

            expect(
                await screen.findByTestId('ga-submitted-modal')
            ).toHaveTextContent(warning);
            expect(api.updateProposalContent).toHaveBeenCalledTimes(2);
        });

        // The user waits behind a dialog that can not be closed.
        it('does not wait forever for the forum', async () => {
            await submit();
            await screen.findByTestId('ga-submitted-modal');

            const limit = { timeout: 10000 };
            expect(api.getSingleProposal.mock.lastCall[1]).toEqual(limit);
            expect(api.updateProposalContent.mock.lastCall[2]).toEqual(limit);
        });

        it('tells the forum, and remembers it, without a storage', async () => {
            const setItem = vi
                .spyOn(Storage.prototype, 'setItem')
                .mockImplementation(() => {
                    throw new Error('QuotaExceededError');
                });
            api.updateProposalContent.mockRejectedValue(answer(500));
            const { leave } = await submit();
            expect(
                await screen.findByTestId('ga-submitted-modal')
            ).toHaveTextContent(warning);
            expect(withSubmission(proposal)).not.toBe(proposal);
            leave();

            api.updateProposalContent.mockReset().mockResolvedValue({});
            await sendSubmission(proposal);
            expect(api.updateProposalContent).toHaveBeenCalledTimes(1);
            expect(withSubmission(proposal)).toBe(proposal);
            setItem.mockRestore();
        });

        it('tells a user who left before signing', async () => {
            let sign;
            submitTx.mockImplementation(
                () => new Promise((resolve) => (sign = resolve))
            );
            api.updateProposalContent.mockRejectedValue(answer(500));
            const { leave } = await submit();
            await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
            leave();
            sign(TX);

            await waitFor(() =>
                expect(ctx.addErrorAlert.mock.lastCall?.[0]).toMatch(warning)
            );
        });

        it('renews a sign-in that ended while the file was stored', async () => {
            const claims = btoa(JSON.stringify({ stakeKey: 'e0ab' }));
            api.getRefreshToken.mockResolvedValue({ jwt: `x.${claims}.x` });
            api.updateProposalContent.mockRejectedValueOnce(answer(401));
            await submit();

            expect(
                await screen.findByTestId('ga-submitted-modal')
            ).not.toHaveTextContent(warning);
            expect(sessionStorage.getItem('pdfUserJwt')).toContain(claims);
        });
    });

    describe('does not ask the wallet', () => {
        const refused = () =>
            waitFor(() => expect(ctx.addErrorAlert).toHaveBeenCalled());

        it('while it still waits, for a user who left and came back', async () => {
            let decline;
            submitTx.mockImplementationOnce(
                () => new Promise((_, reject) => (decline = reject))
            );
            const { leave } = await submit();
            await waitFor(() => expect(submitTx).toHaveBeenCalledTimes(1));
            leave();
            // An edit meanwhile makes it no other action's.
            const edited = latest({}, 100);
            api.getSingleProposal.mockResolvedValue(edited);
            const second = await submit(edited);
            await refused();

            expect(ctx.addErrorAlert.mock.lastCall[0]).toMatch(/your wallet/i);
            expect(submitTx).toHaveBeenCalledTimes(1);

            // Once it was declined, the proposal can be submitted.
            decline(new Error('user declined'));
            submitTx.mockResolvedValue(TX);
            await waitFor(async () => {
                await second.click(screen.getByTestId('submit-button'));
                expect(submitTx).toHaveBeenCalledTimes(2);
            });
        });

        it.each([
            ['the forum could not mark as submitted', proposal],
            ['edited since the forum could not mark it', latest({}, 100)],
        ])('for a proposal %s', async (_, current) => {
            localStorage.setItem(
                SAVED,
                JSON.stringify({ prop_submission_tx_hash: TX })
            );
            api.getSingleProposal.mockResolvedValue(current);
            await submit(current);
            await refused();

            expect(ctx.addErrorAlert.mock.lastCall[0]).toMatch(/already/);
            expect(submitTx).not.toHaveBeenCalled();
            expect(screen.getByTestId('submit-button')).toBeEnabled();
        });

        it.each([
            ['submitted', latest({ prop_submitted: true }), /already/],
            ['edited', latest({}, 100), /edited/],
        ])('for a proposal %s since the page was opened', async (_, current, message) => {
            api.getSingleProposal.mockResolvedValue(current);
            await submit();
            await refused();

            expect(ctx.addErrorAlert.mock.lastCall[0]).toMatch(message);
            expect(submitTx).not.toHaveBeenCalled();
        });

        it('for a proposal deleted since the page was opened', async () => {
            api.getSingleProposal.mockRejectedValue(answer(400));
            await submit();
            await refused();

            expect(ctx.addErrorAlert.mock.lastCall[0]).toMatch(/no longer on/);
            expect(submitTx).not.toHaveBeenCalled();
        });
    });

    it('submits nothing while the forum cannot be asked about the proposal', async () => {
        api.getSingleProposal.mockRejectedValueOnce(answer(500));
        submitTx.mockResolvedValue(TX);
        const user = await submit();
        await waitFor(() => expect(ctx.addErrorAlert).toHaveBeenCalled());
        expect(ctx.addErrorAlert.mock.lastCall[0]).toMatch(/nothing was submitted/);
        expect(submitTx).not.toHaveBeenCalled();

        await user.click(screen.getByTestId('submit-button'));
        await screen.findByTestId('ga-submitted-modal');
        expect(submitTx).toHaveBeenCalledTimes(1);
    });
});
