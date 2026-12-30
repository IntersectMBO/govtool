import { ThemeProvider } from '@mui/material/styles';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';

const ctx = vi.hoisted(() => ({ setLoading: () => {} }));
const draftRow = vi.hoisted(() => ({ current: null }));
const createProposalContent = vi.hoisted(() => vi.fn());

// Of the components barrel these dialogs use only the drafts list, which here
// only opens the draft under test.
vi.mock('../index', () => ({
    ProposalsList: ({ startEdittinButtonClick }) => (
        <button
            data-testid='open-draft'
            onClick={() => startEdittinButtonClick(draftRow.current)}
        />
    ),
}));
vi.mock('../../context/context', () => ({ useAppContext: () => ctx }));
vi.mock('../../lib/draftKind', () => ({
    getDraftKind: async () => 'revision',
}));
vi.mock('../../lib/api', async (importOriginal) => ({
    ...(await importOriginal()),
    createProposalContent,
    getGovernanceActionTypes: vi.fn().mockResolvedValue({
        data: [
            {
                id: 3,
                attributes: {
                    gov_action_type_name: 'Updates to the Constitution',
                },
            },
        ],
    }),
}));

import CreateGovernanceActionDialog from '../CreateGovernanceActionDialog';
import EditProposalDialog from '../EditProposalDialog';

const SCRIPT_HASH = 'ef'.repeat(28);

// The text areas read computed styles to set their height. That is slow in
// jsdom, about 30 ms a read, and no test here looks at a height.
beforeEach(() => {
    vi.spyOn(window, 'getComputedStyle').mockReturnValue(
        document.createElement('div').style
    );
});

const proposalOf = (constitution) => ({
    id: 12,
    attributes: {
        content: {
            id: 80,
            attributes: {
                gov_action_type_id: 3,
                gov_action_type: {
                    id: 3,
                    attributes: {
                        gov_action_type_name: 'Updates to the Constitution',
                    },
                },
                prop_name: 'Name',
                prop_abstract: 'Abstract',
                prop_motivation: 'Motivation',
                prop_rationale: 'Rationale',
                proposal_links: [],
                // The backend sends no row as null.
                proposal_constitution_content: {
                    data: constitution && { id: 5, attributes: constitution },
                },
            },
        },
    },
});
const show = (dialog) =>
    render(
        <ThemeProvider theme={theme}>
            <MemoryRouter>{dialog}</MemoryRouter>
        </ThemeProvider>
    );
const edit = (constitution) =>
    show(
        <EditProposalDialog
            proposal={proposalOf(constitution)}
            openEditDialog
            handleCloseEditDialog={() => {}}
            setMounted={() => {}}
        />
    );

const typeIn = (testId, value) =>
    fireEvent.change(screen.getByTestId(testId), { target: { value } });
const expectSavable = (savable) =>
    waitFor(() => {
        ['save-draft-button', 'publish-with-new-edits-button'].forEach((id) => {
            expect(screen.getByTestId(id).disabled).toBe(!savable);
        });
    });

describe('editing an Updates to the Constitution proposal', () => {
    beforeEach(() => {
        vi.spyOn(console, 'log').mockImplementation(() => {});
        createProposalContent.mockReset().mockResolvedValue({ data: {} });
    });

    it('saves the URL of one that had no constitution yet', async () => {
        edit(null);
        await screen.findByTestId('prop_constitution_url');
        typeIn('prop_constitution_url', 'https://example.com/raw.txt');
        await expectSavable(true);

        fireEvent.click(screen.getByTestId('save-draft-button'));
        await waitFor(() => expect(createProposalContent).toHaveBeenCalled());
        expect(
            createProposalContent.mock.calls[0][0].proposal_constitution_content
        ).toEqual({ prop_constitution_url: 'https://example.com/raw.txt' });
    });

    // The page submits the same proposal object it hands to this dialog.
    it('leaves the proposal alone until it is saved', async () => {
        const constitution = {
            prop_constitution_url: 'https://example.com/raw.txt',
            prop_have_guardrails_script: true,
            prop_guardrails_script_url: 'https://example.com/script',
            prop_guardrails_script_hash: SCRIPT_HASH,
        };
        const proposal = structuredClone(constitution);
        edit(proposal);
        await screen.findByTestId('prop-guardrails-script-hash-input');
        typeIn('prop_constitution_url', 'https://example.com/unsaved.txt');
        fireEvent.click(screen.getByTestId('chb-prop-have-guardrails-script'));
        await waitFor(() =>
            expect(
                screen.queryByTestId('prop-guardrails-script-hash-input')
            ).toBeNull()
        );
        expect(proposal).toEqual(constitution);
    });

    it('can be saved when it names no guardrails script', async () => {
        edit({
            prop_constitution_url: 'https://example.com/page.html',
            prop_have_guardrails_script: false,
            prop_guardrails_script_url: null,
            prop_guardrails_script_hash: null,
        });
        await screen.findByTestId('prop_constitution_url');
        typeIn('prop_constitution_url', 'https://example.com/raw.txt');
        await expectSavable(true);

        typeIn('prop_constitution_url', 'raw.txt');
        await expectSavable(false);
    });

    it('needs a real hash for the script it names', async () => {
        edit({
            prop_constitution_url: 'https://example.com/raw.txt',
            prop_have_guardrails_script: true,
            prop_guardrails_script_url: 'https://example.com/script',
            prop_guardrails_script_hash: 'zz',
        });
        expect(
            await screen.findByTestId('prop-guardrails-script-hash-input-error')
        ).toHaveTextContent('The hash has to be 56 hexadecimal characters');
        await expectSavable(false);

        typeIn('prop-guardrails-script-hash-input', SCRIPT_HASH);
        await expectSavable(true);
        expect(
            screen.queryByTestId('prop-guardrails-script-hash-input-error')
        ).not.toBeInTheDocument();
    });
});

describe('creating an Updates to the Constitution proposal', () => {
    beforeEach(() => {
        vi.spyOn(console, 'log').mockImplementation(() => {});
        createProposalContent.mockReset().mockResolvedValue({ data: {} });
    });
    const expectContinue = (enabled) =>
        waitFor(() =>
            expect(screen.getByTestId('continue-button').disabled).toBe(
                !enabled
            )
        );

    it('goes on to the review only with a real script hash', async () => {
        draftRow.current = proposalOf({
            prop_constitution_url: 'https://example.com/raw.txt',
            prop_have_guardrails_script: true,
            prop_guardrails_script_url: 'https://example.com/script',
            prop_guardrails_script_hash: 'zz',
        });
        show(<CreateGovernanceActionDialog open onClose={() => {}} />);
        fireEvent.click(await screen.findByTestId('open-draft'));
        await screen.findByTestId('prop-guardrails-script-hash-input');
        await expectContinue(false);

        typeIn('prop-guardrails-script-hash-input', SCRIPT_HASH);
        await expectContinue(true);

        fireEvent.click(screen.getByTestId('chb-prop-have-guardrails-script'));
        await expectContinue(true);

        typeIn('prop_constitution_url', 'raw.txt');
        await expectContinue(false);
    });

    it('takes the URL of a draft saved without one', async () => {
        draftRow.current = proposalOf(null);
        show(<CreateGovernanceActionDialog open onClose={() => {}} />);
        fireEvent.click(await screen.findByTestId('open-draft'));
        await screen.findByTestId('prop_constitution_url');
        typeIn('prop_constitution_url', 'https://example.com/raw.txt');
        await expectContinue(true);

        // The review reads the same content the save sends.
        fireEvent.click(screen.getByTestId('continue-button'));
        expect(
            await screen.findByTestId('new-constitution-url-content')
        ).toHaveTextContent('https://example.com/raw.txt');
        fireEvent.click(screen.getByTestId('save-draft-button'));
        await waitFor(() => expect(createProposalContent).toHaveBeenCalled());
        expect(
            createProposalContent.mock.lastCall[0].proposal_constitution_content
        ).toEqual({ prop_constitution_url: 'https://example.com/raw.txt' });
    });
});
