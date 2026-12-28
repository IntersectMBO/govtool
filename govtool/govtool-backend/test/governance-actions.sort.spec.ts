import type { GovAction } from '@govtool/data-providers/chain-data';
import { compareGovernanceActions } from '../src/governance-actions/governance-actions.mapping';
import { actionId } from './ids';

function action(seed: string, time: string): GovAction {
  const txHash = seed.repeat(64);
  return {
    id: actionId(txHash, 0),
    txHash,
    index: 0,
    type: 'InfoAction',
    body: { type: 'InfoAction' },
    lifecycle: {
      status: 'expired',
      submitted: { epoch: 500, time },
      submittedTx: { txHash, index: 0 },
      expires: { epoch: 506 },
      ratifiedAt: null,
      enactedAt: null,
      droppedAt: null,
      expiredAt: { epoch: 507 },
    },
    anchor: null,
    deposit: null,
    depositReturnAddress: null,
    previousAction: null,
    voteAggregates: [],
  };
}

describe('compareGovernanceActions', () => {
  const earlier = action('a', '2026-01-05T09:00:00Z');
  const later = action('b', '2026-01-05T11:00:00Z');

  it('orders submissions within one epoch in the requested direction', () => {
    const oldest = compareGovernanceActions('oldestFirst');
    const newest = compareGovernanceActions('newestFirst');

    expect([later, earlier].sort(oldest)).toEqual([earlier, later]);
    expect([earlier, later].sort(newest)).toEqual([later, earlier]);
  });

  it('keeps the newest submission first when vote totals tie', () => {
    const byVotes = compareGovernanceActions('highestYesVotes');
    expect([earlier, later].sort(byVotes)).toEqual([later, earlier]);
  });
});
