import { createTheme, ThemeProvider } from '@mui/material/styles';
import { act, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter, useLocation } from 'react-router';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';

// A row of the drafts list, as Step1 receives it: the content wrapped in its
// proposal. For a draft revision the id is the published proposal's.
const fixtures = vi.hoisted(() => ({
    draftRow: {
        id: 12,
        attributes: {
            user_id: 5,
            content: {
                id: 99,
                attributes: {
                    proposal_id: '12',
                    is_draft: true,
                    prop_rev_active: true,
                    gov_action_type_id: '1',
                    prop_name: 'Revised name',
                    prop_abstract: 'Abstract',
                    prop_motivation: 'Motivation',
                    prop_rationale: 'Rationale',
                    proposal_links: [],
                },
            },
        },
    },
}));

// One context value: the dialog re-runs an effect whenever user changes.
const ctx = vi.hoisted(() => ({
    user: { user: { id: 5, govtool_username: 'kristin' } },
    setLoading: () => {},
    walletAPI: {},
}));

vi.mock('../../context/context', () => ({ useAppContext: () => ctx }));

vi.mock('../../lib/api', () => ({
    createProposal: vi.fn(),
    createProposalContent: vi.fn(),
    deleteProposal: vi.fn(),
    getProposals: vi.fn(),
    getSingleProposal: vi.fn(),
}));

// Step1 is the real one; its drafts list only offers the draft above.
vi.mock('../index', () => ({
    ProposalsList: ({ startEdittinButtonClick }) => (
        <button
            data-testid='open-draft'
            onClick={() => startEdittinButtonClick(fixtures.draftRow)}
        />
    ),
}));

// The form steps have their own validation; here they only save or submit.
vi.mock('../CreationGoveranceAction', async () => {
    const { default: Step1 } = await vi.importActual(
        '../CreationGoveranceAction/Step1'
    );
    const quiet = (promise) => promise?.catch?.(() => {});
    return {
        Step1,
        Step2: ({
            handleSaveDraft,
            setStep,
            isContinueDisabled,
            setWithdrawalsErrors,
        }) => (
            <>
                <button
                    data-testid='stub-invalid-address'
                    onClick={() =>
                        setWithdrawalsErrors({
                            1: { prop_receiving_address: 'Invalid' },
                        })
                    }
                />
                <button data-testid='stub-back' onClick={() => setStep(1)} />
                <div data-testid='stub-continue-disabled'>
                    {String(isContinueDisabled)}
                </div>
                <button
                    data-testid='stub-save-draft'
                    onClick={() => quiet(handleSaveDraft(true))}
                />
                <button
                    data-testid='stub-continue'
                    onClick={() => setStep(3)}
                />
            </>
        ),
        Step3: ({ handleSaveDraft }) => (
            <button
                data-testid='stub-submit'
                onClick={() => quiet(handleSaveDraft(false))}
            />
        ),
        DraftSuccessfulModal: ({ open }) =>
            open ? <div data-testid='draft-successful-modal' /> : null,
    };
});

import {
    createProposal,
    createProposalContent,
    deleteProposal,
    getProposals,
    getSingleProposal,
} from '../../lib/api';
import CreateGovernanceActionDialog from './index';

// The dialog reads its breakpoints from the theme.
const theme = createTheme();

const Location = () => (
    <div data-testid='location'>{useLocation().pathname}</div>
);

const renderDialog = () =>
    render(
        <ThemeProvider theme={theme}>
            <MemoryRouter initialEntries={['/proposals']}>
                <CreateGovernanceActionDialog open onClose={vi.fn()} />
                <Location />
            </MemoryRouter>
        </ThemeProvider>
    );

const openDraft = async () => {
    fireEvent.click(await screen.findByTestId('open-draft'));
    await screen.findByTestId('stub-save-draft');
};

const submit = async () => {
    fireEvent.click(screen.getByTestId('stub-continue'));
    await act(async () => {
        fireEvent.click(await screen.findByTestId('stub-submit'));
    });
};

const saveDraft = async () => {
    await act(async () => {
        fireEvent.click(screen.getByTestId('stub-save-draft'));
    });
};

// The public read answers a published proposal with its content, and
// refuses one that exists only as a draft.
const asRevision = () =>
    getSingleProposal.mockResolvedValue({
        id: 12,
        attributes: { content: { id: 80, attributes: { prop_name: 'Live' } } },
    });
const asDraftOnly = () =>
    getSingleProposal.mockRejectedValue({ response: { status: 400 } });

describe('CreateGovernanceActionDialog with a draft from the list', () => {
    beforeEach(() => {
        vi.clearAllMocks();
        getProposals.mockResolvedValue({ proposals: [], total: 0 });
        createProposal.mockResolvedValue({
            data: { attributes: { proposal_id: 13, proposal_content_id: 200 } },
        });
        createProposalContent.mockResolvedValue({
            data: { id: 101, attributes: { proposal_id: '12' } },
        });
        deleteProposal.mockResolvedValue({ data: { id: 12 } });
    });

    it('publishes a revision as new content of its proposal and deletes nothing', async () => {
        asRevision();
        renderDialog();
        await openDraft();
        await submit();

        await waitFor(() =>
            expect(createProposalContent).toHaveBeenCalledWith(
                expect.objectContaining({
                    proposal_id: 12,
                    is_draft: false,
                    prop_name: 'Revised name',
                })
            )
        );
        expect(createProposal).not.toHaveBeenCalled();
        expect(deleteProposal).not.toHaveBeenCalled();
        expect(screen.getByTestId('location')).toHaveTextContent(
            '/proposals/12'
        );
    });

    it('saves a revision again as a draft of its proposal and deletes nothing', async () => {
        asRevision();
        renderDialog();
        await openDraft();
        await saveDraft();

        await waitFor(() =>
            expect(createProposalContent).toHaveBeenCalledWith(
                expect.objectContaining({ proposal_id: 12, is_draft: true })
            )
        );
        expect(createProposal).not.toHaveBeenCalled();
        expect(deleteProposal).not.toHaveBeenCalled();
        expect(
            screen.getByTestId('draft-successful-modal')
        ).toBeInTheDocument();
    });

    it('publishes a draft-only proposal as a new one and deletes the draft', async () => {
        asDraftOnly();
        renderDialog();
        await openDraft();
        await submit();

        await waitFor(() => expect(deleteProposal).toHaveBeenCalledWith(12));
        expect(createProposal).toHaveBeenCalledWith(
            expect.objectContaining({
                is_draft: false,
                prop_name: 'Revised name',
            })
        );
        expect(createProposalContent).not.toHaveBeenCalled();
        expect(screen.getByTestId('location')).toHaveTextContent(
            '/proposals/13'
        );
    });

    it('saves a draft-only proposal as a new draft and deletes the old one', async () => {
        asDraftOnly();
        renderDialog();
        await openDraft();
        await saveDraft();

        await waitFor(() => expect(deleteProposal).toHaveBeenCalledWith(12));
        expect(createProposal).toHaveBeenCalledWith(
            expect.objectContaining({ is_draft: true })
        );
        expect(createProposalContent).not.toHaveBeenCalled();
        expect(
            screen.getByTestId('draft-successful-modal')
        ).toBeInTheDocument();
    });

    it('creates and deletes nothing when the draft cannot be identified', async () => {
        getSingleProposal.mockRejectedValue(new Error('Network Error'));
        renderDialog();
        await openDraft();
        await submit();

        await waitFor(() => expect(getSingleProposal).toHaveBeenCalledWith(12));
        expect(createProposal).not.toHaveBeenCalled();
        expect(createProposalContent).not.toHaveBeenCalled();
        expect(deleteProposal).not.toHaveBeenCalled();
    });

    it('creates a new proposal without any lookup when no draft was opened', async () => {
        renderDialog();
        fireEvent.click(await screen.findByTestId('continue-button'));
        await screen.findByTestId('stub-save-draft');
        await submit();

        await waitFor(() =>
            expect(createProposal).toHaveBeenCalledWith(
                expect.objectContaining({ is_draft: false })
            )
        );
        expect(getSingleProposal).not.toHaveBeenCalled();
        expect(deleteProposal).not.toHaveBeenCalled();
        expect(screen.getByTestId('location')).toHaveTextContent(
            '/proposals/13'
        );
    });
});

describe('CreateGovernanceActionDialog with a treasury draft', () => {
    const A = 'stake1uyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygppv7wd';
    const B = 'stake1uy3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygsflrjnr';
    const infoContent = fixtures.draftRow.attributes.content.attributes;

    const openTreasuryDraft = async (...addresses) => {
        fixtures.draftRow.attributes.content.attributes = {
            ...infoContent,
            gov_action_type_id: '2',
            proposal_withdrawals: addresses.map((prop_receiving_address) => ({
                prop_receiving_address,
                prop_amount: 7,
            })),
        };
        renderDialog();
        await openDraft();
        return screen.getByTestId('stub-continue-disabled');
    };

    beforeEach(() => {
        getProposals.mockResolvedValue({ proposals: [], total: 0 });
    });
    afterEach(() => {
        fixtures.draftRow.attributes.content.attributes = infoContent;
    });

    it('does not continue while two withdrawals share an address', async () => {
        expect(await openTreasuryDraft(A, B, A)).toHaveTextContent('true');
    });

    it('continues when every withdrawal has its own address', async () => {
        expect(await openTreasuryDraft(A, B)).toHaveTextContent('false');
    });

    it("does not hold one draft's address errors against the next", async () => {
        const continueDisabled = await openTreasuryDraft(A, B);
        fireEvent.click(screen.getByTestId('stub-invalid-address'));
        expect(continueDisabled).toHaveTextContent('true');

        fireEvent.click(screen.getByTestId('stub-back'));
        await openDraft();

        expect(screen.getByTestId('stub-continue-disabled')).toHaveTextContent(
            'false'
        );
    });
});
