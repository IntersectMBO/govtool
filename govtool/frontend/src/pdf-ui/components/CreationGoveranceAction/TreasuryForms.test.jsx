import { ThemeProvider } from '@mui/material/styles';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';

const ctx = vi.hoisted(() => ({ setLoading: () => {} }));
const draftRow = vi.hoisted(() => ({ current: null }));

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
vi.mock('../../lib/api', async (importOriginal) => ({
    ...(await importOriginal()),
    getGovernanceActionTypes: vi.fn().mockResolvedValue({
        data: [
            { id: 1, attributes: { gov_action_type_name: 'Info Action' } },
            { id: 2, attributes: { gov_action_type_name: 'Treasury requests' } },
        ],
    }),
}));

import CreateGovernanceActionDialog from '../CreateGovernanceActionDialog';
import EditProposalDialog from '../EditProposalDialog';

// The text areas read computed styles to set their height. That is slow in
// jsdom, about 30 ms a read, and no test here looks at a height.
beforeEach(() => {
    vi.spyOn(window, 'getComputedStyle').mockReturnValue(
        document.createElement('div').style
    );
});

const A = 'stake1uyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygppv7wd';
const B = 'stake1uy3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygsflrjnr';

/** A treasury proposal as the backend sends it, from [address, amount] rows. */
const proposalOf = (...withdrawals) => ({
    id: 12,
    attributes: {
        content: {
            id: 80,
            attributes: {
                gov_action_type_id: '2',
                gov_action_type: {
                    id: 2,
                    attributes: { gov_action_type_name: 'Treasury requests' },
                },
                prop_name: 'Name',
                prop_abstract: 'Abstract',
                prop_motivation: 'Motivation',
                prop_rationale: 'Rationale',
                proposal_links: [],
                proposal_withdrawals: withdrawals.map(
                    ([prop_receiving_address, prop_amount], id) => ({
                        id,
                        prop_receiving_address,
                        prop_amount,
                    })
                ),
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

const openDraft = async (...withdrawals) => {
    draftRow.current = proposalOf(...withdrawals);
    fireEvent.click(await screen.findByTestId('open-draft'));
    await screen.findByTestId('continue-button');
};
const FORMS = [
    [
        'create',
        'continue-button',
        async (...withdrawals) => {
            show(<CreateGovernanceActionDialog open onClose={() => {}} />);
            await openDraft(...withdrawals);
        },
    ],
    [
        'edit',
        'publish-with-new-edits-button',
        async (...withdrawals) => {
            show(
                <EditProposalDialog
                    proposal={proposalOf(...withdrawals)}
                    openEditDialog
                    handleCloseEditDialog={() => {}}
                    setMounted={() => {}}
                />
            );
            await screen.findByTestId('publish-with-new-edits-button');
        },
    ],
];

const input = (field, row) =>
    screen.getByTestId(`${field}-${row}-text-input`);
const errorOf = (field, row) =>
    screen.queryByTestId(`${field}-${row}-text-error`);
const type = (field, row, value) =>
    fireEvent.change(input(field, row), { target: { value } });
const removeRow = (row) =>
    fireEvent.click(
        screen.getAllByTestId('withdrawal-wrapper-remove-address-button')[
            row - 1
        ]
    );

describe.each(FORMS)('the %s form of a treasury proposal', (_, button, open) => {
    const expectReady = (ready) =>
        waitFor(() =>
            expect(screen.getByTestId(button).disabled).toBe(!ready)
        );

    it('goes on with different addresses and valid amounts', async () => {
        await open([A, 2500.5], [B, 7]);
        await expectReady(true);
        expect(errorOf('receiving-address', 0)).toBeNull();
        expect(errorOf('receiving-address', 1)).toBeNull();
        expect(errorOf('amount', 0)).toBeNull();
    });

    it.each([
        ['as it is', A],
        ['in upper case', A.toUpperCase()],
        ['with a space after it', `${A} `],
    ])('refuses a saved address repeated %s', async (__, repeated) => {
        await open([A, 2500.5], [repeated, 7]);
        await waitFor(() =>
            expect(errorOf('receiving-address', 1)).toHaveTextContent(
                'This is the same address as #1. Enter a different address, or add this amount to #1.'
            )
        );
        await expectReady(false);

        removeRow(1);
        await expectReady(true);
    });

    it('shows what is wrong with a saved address', async () => {
        await open([A, 7], ['not an address', 7]);
        await waitFor(() =>
            expect(errorOf('receiving-address', 1)).toHaveTextContent(
                'must be reward address'
            )
        );
        expect(errorOf('receiving-address', 0)).toBeNull();
        await expectReady(false);

        type('receiving-address', 1, B);
        await waitFor(() =>
            expect(errorOf('receiving-address', 1)).toBeNull()
        );
        await expectReady(true);
    });

    it.each(['0', '2,5', '1.1234567'])('refuses the amount %s', async (amount) => {
        await open([A, 7]);
        await expectReady(true);
        type('amount', 0, amount);
        await waitFor(() =>
            expect(errorOf('amount', 0)).toHaveTextContent(
                'Enter an amount in ada'
            )
        );
        expect(input('amount', 0)).toHaveValue(amount);
        await expectReady(false);
    });

    it.each([0, 1.1234567])('shows what is wrong with a saved %s', async (amount) => {
        await open([A, amount]);
        await waitFor(() =>
            expect(errorOf('amount', 0)).toHaveTextContent(
                'Enter an amount in ada'
            )
        );
        expect(input('amount', 0)).toHaveValue(String(amount));
        await expectReady(false);
    });

    it('waits for an amount and at least one withdrawal', async () => {
        await open([A, null]);
        await expectReady(false);
        expect(errorOf('amount', 0)).toBeNull();
        type('amount', 0, '7');
        await expectReady(true);
    });

    it("moves a row's error with it when an earlier row is removed", async () => {
        await open([A, 7], [B, 7], ['x', '0']);
        await waitFor(() =>
            expect(errorOf('receiving-address', 2)).not.toBeNull()
        );
        removeRow(1);
        expect(input('receiving-address', 1)).toHaveValue('x');
        await waitFor(() =>
            expect(errorOf('receiving-address', 1)).toHaveTextContent(
                'must be reward address'
            )
        );
        expect(errorOf('amount', 1)).not.toBeNull();
        expect(errorOf('receiving-address', 2)).toBeNull();
    });
});

describe('errors that no longer have a row', () => {
    const expectContinue = (enabled) =>
        waitFor(() =>
            expect(screen.getByTestId('continue-button').disabled).toBe(
                !enabled
            )
        );

    it('do not follow into another draft', async () => {
        await FORMS[0][2]([A, 7], [B, 7]);
        type('receiving-address', 1, 'x');
        await expectContinue(false);

        fireEvent.click(screen.getByTestId('back-button'));
        await openDraft([A, 7], [B, 7]);
        await expectContinue(true);
        expect(errorOf('receiving-address', 1)).toBeNull();
    });

    it('do not outlive a change of type', async () => {
        await FORMS[0][2]([A, 7], ['x', 7]);
        await expectContinue(false);

        const choose = async (option) => {
            fireEvent.mouseDown(screen.getByTestId('governance-action-type'));
            fireEvent.click(await screen.findByTestId(option));
        };
        await choose('info action-button');
        await expectContinue(true);
        await choose('treasury requests-button');
        await expectContinue(false);
        type('receiving-address', 0, A);
        type('amount', 0, '7');
        await expectContinue(true);
    });
});

it('does not save a draft with an amount the backend would drop', async () => {
    await FORMS[0][2]([A, 7]);
    const save = screen.getByTestId('save-draft-button');
    await waitFor(() => expect(save).toBeEnabled());

    type('amount', 0, '2,5');
    await waitFor(() => expect(save).toBeDisabled());

    // An unfinished address is kept as typed, so it can be saved.
    type('amount', 0, '2.5');
    type('receiving-address', 0, 'stake1');
    await waitFor(() => expect(save).toBeEnabled());
});

it('an edited proposal needs a withdrawal once it is a treasury one', async () => {
    await FORMS[1][2]();
    await waitFor(() =>
        expect(
            screen.getByTestId('publish-with-new-edits-button')
        ).toBeDisabled()
    );
    expect(screen.getByTestId('save-draft-button')).toBeDisabled();
    type('receiving-address', 0, A);
    type('amount', 0, '7');
    await waitFor(() =>
        expect(
            screen.getByTestId('publish-with-new-edits-button')
        ).toBeEnabled()
    );
});
