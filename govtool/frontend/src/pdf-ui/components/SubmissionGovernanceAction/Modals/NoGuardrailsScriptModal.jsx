import React from 'react';
import { PdfStatusModal } from '../../PdfModal';

// Asks before a constitution goes on chain without a guardrails script.
const NoGuardrailsScriptModal = ({ open, onClose, onEdit, onSubmit }) => (
    <PdfStatusModal
        open={open}
        onClose={onClose}
        // Submit, behind it, would keep the focus and take Enter.
        disableAutoFocus={false}
        dataTestId='no-script-modal'
        closeButtonDataTestId='no-script-modal-close-button'
        aria-labelledby='no-script-modal-title'
        aria-describedby='no-script-modal-description'
        status='warning'
        title='This Constitution Has No Guardrails Script'
        titleId='no-script-modal-title'
        titleComponent='h5'
        message='Your proposal names no guardrails script. The constitution this network started with may name one, but GovTool cannot read it. If it does and yours is enacted, that script will no longer check treasury withdrawals and parameter changes. To keep it, add it to your proposal.'
        messageId='no-script-modal-description'
        primaryButton={{
            label: 'Edit Proposal',
            onClick: onEdit,
            dataTestId: 'no-script-modal-edit-button',
        }}
        secondaryButton={{
            label: 'Submit Without a Script',
            onClick: onSubmit,
            dataTestId: 'no-script-modal-submit-button',
        }}
    />
);

export default NoGuardrailsScriptModal;
