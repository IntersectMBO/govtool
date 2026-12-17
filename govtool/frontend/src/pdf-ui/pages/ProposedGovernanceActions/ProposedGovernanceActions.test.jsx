import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import '@/i18n';

vi.mock('../../context/context', () => ({
    useAppContext: () => ({ user: null, setOpenUsernameModal: () => {} }),
}));

vi.mock('../../lib/proposeState', () => ({
    useReportProposeState: () => {},
}));

vi.mock('../../lib/api', () => ({
    getGovernanceActionTypes: vi.fn(),
    getProposals: vi.fn(),
}));

vi.mock('../../lib/proposalList', () => ({
    countProposalsByType: vi.fn(),
}));

vi.mock('../../components', () => ({
    CreateGovernanceActionDialog: () => null,
}));

// The rows have their own tests; here they only report a change, as they
// do after a row is edited or deleted.
vi.mock('../../components/ProposalRows', () => ({
    default: ({ onChange }) => (
        <button data-testid='rows-change' onClick={() => onChange?.()} />
    ),
}));

vi.mock('@/hooks/useScreenDimension', () => ({
    useScreenDimension: () => ({ isMobile: false }),
}));

import { getGovernanceActionTypes } from '../../lib/api';
import { countProposalsByType } from '../../lib/proposalList';
import ProposedGovernanceActions from './index';

const allRow = () => screen.getByTestId('AllGovernanceActions-checkbox');

describe('ProposedGovernanceActions', () => {
    beforeEach(() => {
        vi.clearAllMocks();
        getGovernanceActionTypes.mockResolvedValue({
            data: [{ id: 1, attributes: { gov_action_type_name: 'Info Action' } }],
        });
    });

    it('counts the types again when a row changes', async () => {
        countProposalsByType
            .mockResolvedValueOnce({ all: 3, byType: { 1: 3 } })
            .mockResolvedValueOnce({ all: 2, byType: { 1: 2 } });
        render(
            <MemoryRouter>
                <ProposedGovernanceActions />
            </MemoryRouter>
        );
        await waitFor(() => expect(allRow()).toHaveTextContent('3'));

        fireEvent.click(screen.getByTestId('rows-change'));

        await waitFor(() => expect(allRow()).toHaveTextContent('2'));
        expect(countProposalsByType).toHaveBeenCalledTimes(2);
    });
});
