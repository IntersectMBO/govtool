import { describe, expect, it } from 'vitest';

import { getWithdrawalErrors, isWithdrawalsIncomplete } from '../withdrawals';

const A = 'stake1uyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygppv7wd';
const B = 'stake1uy3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygsflrjnr';
const PAYMENT_ADDRESS = 'addr1vyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zyg3zygrfv0v5';

const rows = (...addresses) =>
    addresses.map((prop_receiving_address) => ({
        prop_receiving_address,
        prop_amount: 7,
    }));
const addressErrors = (...addresses) =>
    getWithdrawalErrors(rows(...addresses)).map(
        (errors) => errors.prop_receiving_address
    );
const amountError = (prop_amount) =>
    getWithdrawalErrors([{ prop_receiving_address: A, prop_amount }])[0]
        .prop_amount;

describe('getWithdrawalErrors', () => {
    it('names the first row that has the same address', () => {
        const repeated =
            'This is the same address as #1. Enter a different address, or add this amount to #1.';
        expect(addressErrors(A, B, A, A)).toEqual([
            undefined,
            undefined,
            repeated,
            repeated,
        ]);
    });

    it.each([
        ['upper case', A.toUpperCase()],
        ['a space after it', `${A} `],
        ['a space before it', ` ${A}`],
        ['a line break after it', `${A}\n`],
    ])('knows the same address with %s, in either row', (_, written) => {
        expect(addressErrors(written)).toEqual([undefined]);
        expect(addressErrors(A, written)[1]).toContain('same address as #1');
        expect(addressErrors(written, A)[1]).toContain('same address as #1');
    });

    it.each([
        ['text', 'x'],
        ['a payment address', PAYMENT_ADDRESS],
        ['a space inside an address', `${A.slice(0, 9)} ${A.slice(9)}`],
    ])('refuses %s as an address', (_, address) => {
        expect(addressErrors(address)[0]).toContain('must be reward address');
        // Two rows with the same text are not a repeated address.
        expect(addressErrors(address, address)[1]).toContain(
            'must be reward address'
        );
    });

    it.each(['0', 0, '2,5', '1.1234567', 1.1234567, '-1', 'abc', 45000000001])(
        'refuses the amount %s',
        (amount) => {
            expect(amountError(amount)).toContain('Enter an amount in ada');
        }
    );

    it.each(['1', 1, '2500.5', 2500.5, '0.000001', ' 3 ', 45000000000])(
        'takes the amount %s',
        (amount) => {
            expect(amountError(amount)).toBeUndefined();
        }
    );

    it('says nothing about fields still blank', () => {
        expect(
            getWithdrawalErrors([
                {},
                { prop_receiving_address: null, prop_amount: null },
                { prop_receiving_address: '', prop_amount: '' },
                { prop_receiving_address: ' ', prop_amount: ' ' },
                null,
            ])
        ).toEqual([{}, {}, {}, {}, {}]);
    });
});

describe('isWithdrawalsIncomplete', () => {
    it.each([
        ['there are none', []],
        ['the proposal has no list', undefined],
        ['the list is null', null],
        ['an address is blank', [{ prop_receiving_address: ' ', prop_amount: 7 }]],
        ['an amount is blank', [{ prop_receiving_address: A, prop_amount: null }]],
        ['a row is null', [null]],
        ['an address is not one', rows(A, 'x')],
        ['an address is repeated', rows(A, B, `${A} `)],
        ['an amount is zero', [{ prop_receiving_address: A, prop_amount: 0 }]],
    ])('holds the form back when %s', (_, withdrawals) => {
        expect(isWithdrawalsIncomplete(withdrawals)).toBe(true);
    });

    it('lets different accounts with an amount through', () => {
        expect(isWithdrawalsIncomplete(rows(A, ` ${B}`))).toBe(false);
    });
});
