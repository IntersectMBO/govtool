import { ThemeProvider } from '@mui/material';
import { fireEvent, render, screen } from '@testing-library/react';
import { MemoryRouter } from 'react-router';
import { describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';

const ctx = vi.hoisted(() => ({ setLoading: () => {} }));

// The components barrel loads the carousel, which needs matchMedia.
vi.mock('react-slick', () => ({ default: () => null }));
vi.mock('../../context/context', () => ({ useAppContext: () => ctx }));
vi.mock('../../lib/api', () => ({
    createProposalContent: vi.fn(),
    deleteProposal: vi.fn(),
    getGovernanceActionTypes: vi.fn().mockResolvedValue({
        data: [
            {
                id: 2,
                attributes: { gov_action_type_name: 'Treasury requests' },
            },
        ],
    }),
}));

import EditProposalDialog from './index';

const ADDRESS = 'stake1uyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygppv7wd';

// A published proposal whose two withdrawals name one address.
const proposal = {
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
                proposal_withdrawals: [
                    { prop_receiving_address: ADDRESS, prop_amount: 2500.5 },
                    { prop_receiving_address: ADDRESS, prop_amount: 7 },
                ],
            },
        },
    },
};

describe('EditProposalDialog', () => {
    it('saves nothing while two withdrawals share an address', async () => {
        render(
            <ThemeProvider theme={theme}>
                <MemoryRouter>
                    <EditProposalDialog
                        proposal={proposal}
                        openEditDialog
                        handleCloseEditDialog={() => {}}
                        setMounted={() => {}}
                    />
                </MemoryRouter>
            </ThemeProvider>
        );

        expect(
            await screen.findByTestId('receiving-address-1-text-error')
        ).toHaveTextContent('This is the same address as #1');
        expect(screen.getByTestId('save-draft-button')).toBeDisabled();
        expect(
            screen.getByTestId('publish-with-new-edits-button')
        ).toBeDisabled();

        fireEvent.click(
            screen.getByTestId('withdrawal-wrapper-remove-address-button')
        );

        expect(screen.getByTestId('save-draft-button')).toBeEnabled();
        expect(
            screen.getByTestId('publish-with-new-edits-button')
        ).toBeEnabled();
    });
});
