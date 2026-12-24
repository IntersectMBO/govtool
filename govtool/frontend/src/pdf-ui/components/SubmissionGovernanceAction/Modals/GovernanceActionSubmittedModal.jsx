import React from 'react';
import { useNavigate } from 'react-router';
import { PdfStatusModal } from '../../PdfModal';

const GovernanceActionSubmittedModal = ({ open }) => {
    const navigate = useNavigate();
    // However it is closed: the form behind it could submit the action again.
    const leave = () => navigate('/proposals');
    return (
        <PdfStatusModal
            open={open}
            onClose={leave}
            // Without the focus, keys go to the form and Escape does nothing.
            disableAutoFocus={false}
            dataTestId='ga-submitted-modal'
            closeButtonDataTestId='ga-submitted-modal-close-button'
            status='success'
            title='Governance Action submitted!'
            titleId='ga-submitted-modal-title'
            titleDataTestId='ga-submitted-modal-title'
            titleComponent='h5'
            message='Your Governance Action may take a little time to submit to the chain.'
            messageId='ga-submitted-modal-description-1'
            messageDataTestId='ga-submitted-modal-description-1'
            primaryButton={{
                label: 'Go to Dashboard',
                variant: 'outlined',
                sx: { borderRadius: '20px' },
                onClick: leave,
                dataTestId: 'ga-submitted-modal-dashboard-button',
            }}
        />
    );
};

export default GovernanceActionSubmittedModal;
