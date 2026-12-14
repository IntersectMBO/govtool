import { beforeEach, describe, expect, it, vi } from 'vitest';

vi.mock('../api', () => ({ getSingleProposal: vi.fn() }));

import { getSingleProposal } from '../api';
import { getDraftKind } from '../draftKind';

describe('getDraftKind', () => {
    beforeEach(() => {
        getSingleProposal.mockReset();
    });

    it('calls a draft of a published proposal a revision', async () => {
        getSingleProposal.mockResolvedValue({
            id: 9,
            attributes: { content: { attributes: { prop_name: 'Live' } } },
        });
        await expect(getDraftKind(9)).resolves.toBe('revision');
        expect(getSingleProposal).toHaveBeenCalledWith(9);
    });

    it('calls a proposal the public read refuses draft-only', async () => {
        getSingleProposal.mockRejectedValue({ response: { status: 400 } });
        await expect(getDraftKind(9)).resolves.toBe('draftOnly');
    });

    it('throws when the proposal cannot be read, so nothing is deleted', async () => {
        const error = new Error('Network Error');
        getSingleProposal.mockRejectedValue(error);
        await expect(getDraftKind(9)).rejects.toBe(error);
    });
});
