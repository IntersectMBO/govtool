import React from 'react';
import { PdfStatusModal } from '../PdfModal';
// Drafts pass their own wording; a proposal keeps the defaults.
const DeleteProposalModal = ({
    open,
    onClose,
    handleDeleteProposal,
    title = 'Do you want to delete your proposal?',
    message = 'Clicking "Delete Proposal" will permanently remove your proposal from the system. This action cannot be undone.',
    confirmLabel = 'Delete Proposal',
}) => {
    return (
        <PdfStatusModal
            open={open}
            onClose={onClose}
            dataTestId='delete-proposal-modal'
            title={title}
            titleId='modal-modal-title'
            titleComponent='h2'
            message={message}
            messageId='modal-modal-description'
            primaryButton={{
                label: confirmLabel,
                dataTestId: 'delete-proposal-yes-button',
                onClick: handleDeleteProposal,
            }}
            secondaryButton={{
                label: 'Cancel',
                onClick: onClose,
                dataTestId: 'delete-proposal-no-button',
            }}
        />
    );
};

export default DeleteProposalModal;
