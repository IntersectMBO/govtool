import { ThemeProvider } from '@mui/material';
import { fireEvent, render, screen } from '@testing-library/react';
import { useState } from 'react';
import { describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';

const ctx = vi.hoisted(() => ({ setLoading: () => {} }));

// The components barrel loads the carousel, which needs matchMedia.
vi.mock('react-slick', () => ({ default: () => null }));
vi.mock('../../context/context', () => ({ useAppContext: () => ctx }));
vi.mock('../../lib/api', () => ({
    getGovernanceActionTypes: vi.fn().mockResolvedValue({ data: [] }),
}));

import Step2 from './Step2';

const types = [
    { value: 1, label: 'Info Action' },
    { value: 2, label: 'Treasury requests' },
];

const Form = () => {
    const [data, setData] = useState({
        gov_action_type_id: 2,
        proposal_links: [],
        proposal_withdrawals: [{}, { prop_receiving_address: 'x' }],
    });
    const [errors, setErrors] = useState({
        1: { prop_receiving_address: 'Not an address' },
    });
    return (
        <ThemeProvider theme={theme}>
            <Step2
                proposalData={data}
                setProposalData={setData}
                governanceActionTypes={types}
                setGovernanceActionTypes={() => {}}
                withdrawalsErrors={errors}
                setWithdrawalsErrors={setErrors}
                linksErrors={{}}
            />
            <div data-testid='errors'>{JSON.stringify(errors)}</div>
        </ThemeProvider>
    );
};

describe('Step2', () => {
    it("drops the withdrawals' errors with the rows when the type changes", async () => {
        render(<Form />);
        expect(screen.getByTestId('errors')).toHaveTextContent('Not an address');

        fireEvent.mouseDown(screen.getByTestId('governance-action-type'));
        fireEvent.click(await screen.findByTestId('info action-button'));

        expect(screen.getByTestId('errors').textContent).toBe('{}');
    });
});
