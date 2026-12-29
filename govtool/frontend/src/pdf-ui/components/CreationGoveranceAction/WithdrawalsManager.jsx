import { useTheme } from '@emotion/react';
import {
    IconPlus,
} from '@intersect.mbo/intersectmbo.org-icons-set';
import DeleteOutlineIcon from '@mui/icons-material/DeleteOutline';
import { Box, IconButton } from '@mui/material';
import { Button } from '@atoms';
import { PdfInput } from '../PdfFields';
import { getWithdrawalErrors } from '../../lib/withdrawals';

const WithdrawalsManager = ({
    maxWithdrawals = 10,
    proposalData,
    setProposalData,
}) => {
    const theme = useTheme();
    // A proposal just made a treasury one has none: show a row to fill in.
    const withdrawals = proposalData?.proposal_withdrawals?.length
        ? proposalData.proposal_withdrawals
        : [{ prop_receiving_address: null, prop_amount: null }];
    const errors = getWithdrawalErrors(withdrawals);
    const setWithdrawals = (proposal_withdrawals) =>
        setProposalData({ ...proposalData, proposal_withdrawals });

    // To DO add validation for registered stake address
    const handleWithdrawalChange = (index, field, value) =>
        setWithdrawals(
            withdrawals.map((withdrawal, i) =>
                i === index ? { ...withdrawal, [field]: value } : withdrawal
            )
        );

    const handleAddWithdrawal = () =>
        setWithdrawals([
            ...withdrawals,
            { prop_receiving_address: null, prop_amount: null },
        ]);

    const handleRemoveWithdrawal = (index) =>
        setWithdrawals(withdrawals.filter((_, i) => i !== index));

    // Laid out like GovTool's link fields: stacked inputs, the delete icon
    // inside the address field of every extra withdrawal, and a text add
    // button below.
    return (
        <Box sx={{ display: 'flex', flexDirection: 'column', gap: 3 }}>
            {withdrawals.map((withdrawal, index) => (
                <Box
                    key={index}
                    sx={{
                        display: 'flex',
                        flexDirection: 'column',
                        gap: 3,
                        textAlign: 'left',
                    }}
                >
                    <PdfInput
                        label={`Receiving stake address #${index + 1}`}
                        placeholder='e.g. stake1...'
                        value={withdrawal?.prop_receiving_address ?? ''}
                        onChange={(e) => {
                            handleWithdrawalChange(
                                index,
                                'prop_receiving_address',
                                e.target.value
                            );
                        }}
                        required
                        dataTestId={`receiving-address-${index}-text-input`}
                        errorMessage={errors[index].prop_receiving_address}
                        errorDataTestId={`receiving-address-${index}-text-error`}
                        endAdornment={
                            index === 0 ? null : (
                                <IconButton
                                    onClick={() =>
                                        handleRemoveWithdrawal(index)
                                    }
                                    data-testid='withdrawal-wrapper-remove-address-button'
                                    size='small'
                                    sx={{ p: 0.5, mr: -0.5 }}
                                >
                                    <DeleteOutlineIcon
                                        color='primary'
                                        sx={{ height: 24, width: 24 }}
                                    />
                                </IconButton>
                            )
                        }
                    />
                    <PdfInput
                        label={`Amount (in ada) #${index + 1}`}
                        type='tel'
                        placeholder='e.g. 2000 ada'
                        value={withdrawal?.prop_amount ?? ''}
                        onChange={(e) =>
                            handleWithdrawalChange(
                                index,
                                'prop_amount',
                                e.target.value
                            )
                        }
                        required
                        dataTestId={`amount-${index}-text-input`}
                        errorMessage={errors[index].prop_amount}
                        errorDataTestId={`amount-${index}-text-error`}
                    />
                </Box>
            ))}
            {withdrawals.length < maxWithdrawals && (
                <Box sx={{ display: 'flex', justifyContent: 'center' }}>
                    <Button
                        variant='text'
                        size='extraLarge'
                        startIcon={
                            <IconPlus fill={theme.palette.primary.main} />
                        }
                        onClick={handleAddWithdrawal}
                        data-testid='add-withdrawal-link-button'
                    >
                        Add withdrawal address
                    </Button>
                </Box>
            )}
        </Box>
    );
};

export default WithdrawalsManager;
