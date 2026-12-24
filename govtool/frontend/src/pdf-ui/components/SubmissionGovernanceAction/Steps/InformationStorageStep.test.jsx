import { ThemeProvider } from '@mui/material/styles';
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';
import '@/consts';
import { theme } from '@/theme';
import InformationStorageStep from './InformationStorageStep';

const ctx = vi.hoisted(() => ({
    addErrorAlert: vi.fn(),
    getEnactedProposalDetails: vi.fn(),
    validateMetadata: vi.fn(async () => ({ valid: true })),
    walletAPI: {
        buildNoConfidenceGovernanceAction: vi.fn(),
        buildSignSubmitConwayCertTx: vi.fn(),
        createGovernanceActionJsonLD: vi.fn(async () => ({})),
        createHash: vi.fn(async () => 'ab'.repeat(32)),
    },
}));

vi.mock('react-slick', () => ({ default: () => null }));
vi.mock('../../../context/context', () => ({ useAppContext: () => ctx }));
vi.mock('../../../lib/api', async (importOriginal) => ({
    ...(await importOriginal()),
    updateProposalContent: vi.fn(),
}));

const NO_CONFIDENCE = 4;
const submit = () => {
    render(
        <ThemeProvider theme={theme}>
            <MemoryRouter>
                <InformationStorageStep
                    proposal={{
                        id: 12,
                        attributes: {
                            content: {
                                id: 99,
                                attributes: {
                                    gov_action_type_id: NO_CONFIDENCE,
                                    proposal_links: [],
                                },
                            },
                        },
                    }}
                    handleCloseSubmissionDialog={() => {}}
                />
            </MemoryRouter>
        </ThemeProvider>
    );
    fireEvent.change(screen.getByTestId('url-input'), {
        target: { value: 'https://example.com/a.jsonld' },
    });
    fireEvent.click(screen.getByTestId('submit-button'));
};

describe('submitting a forum proposal on chain', () => {
    beforeEach(() => {
        vi.clearAllMocks();
        vi.spyOn(console, 'error').mockImplementation(() => {});
    });

    it('says so when the last enacted action could not be read, and builds nothing', async () => {
        ctx.getEnactedProposalDetails.mockRejectedValue(new Error('500'));
        submit();

        await waitFor(() =>
            expect(ctx.addErrorAlert).toHaveBeenCalledWith(
                expect.stringMatching(/could not read the last enacted action/)
            )
        );
        expect(
            ctx.walletAPI.buildNoConfidenceGovernanceAction
        ).not.toHaveBeenCalled();
    });

    it('names that action when it was read', async () => {
        ctx.getEnactedProposalDetails.mockResolvedValue({
            hash: 'cd'.repeat(32),
            index: 0,
        });
        submit();

        await waitFor(() =>
            expect(
                ctx.walletAPI.buildNoConfidenceGovernanceAction
            ).toHaveBeenCalledWith(
                expect.objectContaining({
                    prevGovernanceActionHash: 'cd'.repeat(32),
                    prevGovernanceActionIndex: '0',
                })
            )
        );
        expect(ctx.addErrorAlert).not.toHaveBeenCalled();
    });
});
