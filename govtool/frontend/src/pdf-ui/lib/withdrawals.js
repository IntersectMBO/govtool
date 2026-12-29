import {
    Address,
    RewardAddress,
} from '@emurgo/cardano-serialization-lib-asmjs';
import { adaAmountValidation } from '@/utils/adaAmount';
import { isBlankValue } from './utils';

// The account a reward address names, or null when it is not one. Two texts
// can name one account: bech32 may be written in upper case, and the forum
// backend checks an address without the spaces around it.
const getRewardAccount = (address) => {
    try {
        const stake = RewardAddress.from_address(
            Address.from_bech32(address.trim())
        );
        return stake?.to_address().to_hex() ?? null;
    } catch (e) {
        return null;
    }
};

/**
 * What is wrong with each withdrawal of a treasury proposal. Read from the
 * rows rather than kept as they are typed, so a loaded draft is checked too
 * and no error outlives its row. A blank field gets no message.
 *
 * An action pays each account once, so a repeated address is refused.
 *
 * @returns {{ prop_receiving_address?: string, prop_amount?: string }[]}
 */
export const getWithdrawalErrors = (withdrawals) => {
    const firstRows = new Map();
    return (withdrawals ?? []).map((withdrawal, index) => {
        const { prop_receiving_address: address, prop_amount: amount } =
            withdrawal ?? {};
        const errors = {};
        if (!isBlankValue(address)) {
            const account = getRewardAccount(address);
            const first = firstRows.get(account);
            if (!account) {
                errors.prop_receiving_address =
                    'It must be reward address in bech32 format';
            } else if (first) {
                errors.prop_receiving_address = `This is the same address as #${first}. Enter a different address, or add this amount to #${first}.`;
            } else {
                firstRows.set(account, index + 1);
            }
        }
        if (!isBlankValue(amount)) {
            const result = adaAmountValidation(amount);
            if (result !== true) errors.prop_amount = result;
        }
        return errors;
    });
};

/** Whether a treasury proposal's withdrawals can not be published yet. */
export const isWithdrawalsIncomplete = (withdrawals) =>
    !withdrawals?.length ||
    withdrawals.some(
        (withdrawal) =>
            isBlankValue(withdrawal?.prop_receiving_address) ||
            isBlankValue(withdrawal?.prop_amount)
    ) ||
    getWithdrawalErrors(withdrawals).some(
        (errors) => Object.keys(errors).length > 0
    );
