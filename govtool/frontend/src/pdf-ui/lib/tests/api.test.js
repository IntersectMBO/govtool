import { expect, it, vi } from 'vitest';

import axiosInstance, { axiosWithCookies } from '../axiosInstance';
import {
    getRefreshToken,
    getSingleProposal,
    updateProposalContent,
} from '../api';

// Its caller must know, or a submitted proposal is offered for submission again.
it('reports that a submission was not recorded', async () => {
    const error = new Error('Request failed: 500');
    vi.spyOn(axiosInstance, 'put').mockRejectedValue(error);

    await expect(
        updateProposalContent(99, { prop_submitted: true })
    ).rejects.toBe(error);
});

it('gives up on a forum that does not answer when asked to', async () => {
    const config = { timeout: 5 };
    const put = vi.spyOn(axiosInstance, 'put').mockResolvedValue({});
    const get = vi.spyOn(axiosInstance, 'get').mockResolvedValue({});
    await updateProposalContent(99, {}, config);
    await getSingleProposal(12, config);

    expect(put.mock.lastCall[2]).toBe(config);
    expect(get.mock.lastCall[1]).toBe(config);
});

it('does not wait forever for a renewed sign-in', async () => {
    const post = vi.spyOn(axiosWithCookies, 'post').mockResolvedValue({});
    await getRefreshToken();

    expect(post.mock.lastCall[2].timeout).toBeGreaterThan(0);
});
