import { ThemeProvider } from '@mui/material';
import { act, fireEvent, render, screen } from '@testing-library/react';
import { useState } from 'react';
import { describe, expect, it } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';
import WithdrawalsManager from './WithdrawalsManager';

const A = 'stake1uyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygppv7wd';
const B = 'stake1uy3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygsflrjnr';
const REPEATED =
    'This is the same address as #1. Enter a different address, or add this amount to #1.';

const Form = ({ addresses }) => {
    const [data, setData] = useState({
        proposal_withdrawals: addresses.map((prop_receiving_address) => ({
            prop_receiving_address,
            prop_amount: 7,
        })),
    });
    const [errors, setErrors] = useState({});
    return (
        <ThemeProvider theme={theme}>
            <WithdrawalsManager
                proposalData={data}
                setProposalData={setData}
                withdrawalsErrors={errors}
                setWithdrawalsErrors={setErrors}
            />
        </ThemeProvider>
    );
};

const addressError = (index) =>
    screen.queryByTestId(`receiving-address-${index}-text-error`);

const type = async (testId, value) => {
    await act(async () => {
        fireEvent.change(screen.getByTestId(testId), { target: { value } });
    });
};

describe('WithdrawalsManager', () => {
    it('marks the later of two rows with one address, as loaded from a draft', () => {
        render(<Form addresses={[A, B, A]} />);

        expect(addressError(0)).toBeNull();
        expect(addressError(1)).toBeNull();
        expect(addressError(2)).toHaveTextContent(REPEATED);
    });

    it('marks an address typed again until it changes', async () => {
        render(<Form addresses={[A, null]} />);
        expect(addressError(1)).toBeNull();

        await type('receiving-address-1-text-input', A.toUpperCase());
        expect(addressError(1)).toHaveTextContent(REPEATED);

        await type('receiving-address-1-text-input', B);
        expect(addressError(1)).toBeNull();
    });

    it("moves the later rows' errors up when a row is removed", async () => {
        render(<Form addresses={[A, A, B]} />);
        await type('receiving-address-2-text-input', 'not an address');
        expect(addressError(2)).toHaveTextContent('must be reward address');

        fireEvent.click(
            screen.getAllByTestId(
                'withdrawal-wrapper-remove-address-button'
            )[0]
        );

        expect(screen.getByTestId('receiving-address-1-text-input')).toHaveValue(
            'not an address'
        );
        expect(addressError(1)).toHaveTextContent('must be reward address');
        expect(addressError(2)).toBeNull();
    });
});
