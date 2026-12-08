/**
 * GET /account/:stakeKey/delegation-history: AccountService.getDelegationHistory
 * over a typed provider stub, and the controller's parsing over supertest.
 */
import type { INestApplication } from '@nestjs/common';
import { Test } from '@nestjs/testing';
import request from 'supertest';
import type { App } from 'supertest/types';
import type {
  ChainDataApiV1,
  DelegationHistoryEvent,
  Envelope,
  PagedEnvelope,
} from '@govtool/data-providers/chain-data';

import { AccountController } from '../src/account/account.controller';
import { AccountService } from '../src/account/account.service';
import { CacheService } from '../src/cache/cache.service';
import { legacyStakeAddress } from '../src/common/legacy-ids';
import { ConfigService } from '../src/config/config.service';
import { drepId } from './ids';

const META = { provider: 'stub', network: 'preview' } as const;
/** A testnet stake key in the hex form the ada-holder routes take. */
const STAKE_KEY = `e0${'a'.repeat(56)}`;

function env<T>(data: T): Envelope<T> {
  return { data, meta: { ...META } };
}

function cacheFor(seconds: number): CacheService {
  const config = {
    get: () => ({
      cacheDurationSeconds: seconds,
      drepListCacheDurationSeconds: seconds,
      cacheMaxEntries: 1_000,
    }),
  } as unknown as ConfigService;
  return new CacheService(config);
}

/** A cache that never caches, so each test sees the stub it set up. */
function passthroughCache(): CacheService {
  return cacheFor(0);
}

/** Typed per namespace, so a stub cannot return an invalid page. */
type StubApi = {
  accounts?: Partial<ChainDataApiV1['accounts']>;
};

function chain(overrides: StubApi): ChainDataApiV1 {
  return overrides as ChainDataApiV1;
}

function toDRep(
  seed: string,
  epoch: number,
  txHash: string,
  slot?: number,
): DelegationHistoryEvent {
  return {
    kind: 'governance',
    target: { kind: 'drep', drep: { role: 'drep', id: drepId(seed) } },
    at: { epoch, slot, time: `2026-0${epoch % 9}-01T00:00:00Z` },
    txRef: { txHash },
  };
}

/**
 * A provider that honours the page it is asked for and reports a total,
 * unless told to leave it out.
 */
function history(
  events: DelegationHistoryEvent[],
  options: { total?: boolean } = {},
) {
  return jest.fn(
    (
      _stakeAddress: string,
      q: { page: number; size: number; kind?: 'governance' | 'pool' },
    ): Promise<PagedEnvelope<DelegationHistoryEvent>> => {
      const start = (q.page - 1) * q.size;
      return Promise.resolve(
        env({
          elements: events.slice(start, start + q.size),
          ...(options.total === false ? {} : { total: events.length }),
        }),
      );
    },
  );
}

/** `count` certificates, each in its own transaction. */
function certificates(count: number): DelegationHistoryEvent[] {
  return Array.from({ length: count }, (_, i) =>
    toDRep('a', 500 + Math.floor(i / 10), i.toString(16).padStart(64, '0')),
  );
}

function service(
  events: DelegationHistoryEvent[],
  options: { total?: boolean } = {},
) {
  const listDelegationHistory = history(events, options);
  return {
    listDelegationHistory,
    accounts: new AccountService(
      chain({ accounts: { listDelegationHistory } }),
      passthroughCache(),
    ),
  };
}

describe('AccountService.getDelegationHistory', () => {
  it('answers the delegation certificates newest first', async () => {
    const { accounts, listDelegationHistory } = service([
      toDRep('a', 500, 'aa'.repeat(32)),
      {
        kind: 'governance',
        target: { kind: 'predefined', target: 'alwaysAbstain' },
        at: { epoch: 520, time: '2026-04-22T08:00:00Z' },
        txRef: { txHash: 'cc'.repeat(32) },
      },
      toDRep('b', 510, 'bb'.repeat(32)),
      {
        kind: 'governance',
        target: { kind: 'predefined', target: 'alwaysNoConfidence' },
        at: { epoch: 505 },
        txRef: { txHash: 'dd'.repeat(32) },
      },
    ]);

    await expect(
      accounts.getDelegationHistory(STAKE_KEY, 1, 10),
    ).resolves.toEqual({
      elements: [
        {
          target: { type: 'abstain', dRepId: null },
          at: { epoch: 520, time: '2026-04-22T08:00:00Z' },
          txHash: 'cc'.repeat(32),
        },
        {
          target: { type: 'drep', dRepId: drepId('b') },
          at: { epoch: 510, time: '2026-06-01T00:00:00Z' },
          txHash: 'bb'.repeat(32),
        },
        {
          // A provider that does not date an event leaves the time null.
          target: { type: 'noConfidence', dRepId: null },
          at: { epoch: 505, time: null },
          txHash: 'dd'.repeat(32),
        },
        {
          target: { type: 'drep', dRepId: drepId('a') },
          at: { epoch: 500, time: '2026-05-01T00:00:00Z' },
          txHash: 'aa'.repeat(32),
        },
      ],
      page: 1,
      pageSize: 10,
      total: 4,
    });
    // Only governance delegations, for the address the hex key names.
    expect(listDelegationHistory).toHaveBeenCalledWith(
      expect.stringMatching(/^stake_test1/),
      expect.objectContaining({ kind: 'governance' }),
    );
  });

  it('orders one epoch by slot', async () => {
    const { accounts } = service([
      toDRep('a', 510, 'aa'.repeat(32), 100),
      toDRep('b', 510, 'bb'.repeat(32), 200),
    ]);
    const { elements } = await accounts.getDelegationHistory(STAKE_KEY, 1, 10);
    expect(elements.map((row) => row.txHash)).toEqual([
      'bb'.repeat(32),
      'aa'.repeat(32),
    ]);
  });

  it('leaves out pool delegations a provider returns anyway', async () => {
    const { accounts } = service([
      toDRep('a', 510, 'aa'.repeat(32)),
      {
        kind: 'pool',
        poolId: 'pool1example',
        at: { epoch: 511 },
        txRef: { txHash: 'ee'.repeat(32) },
      },
    ]);
    const result = await accounts.getDelegationHistory(STAKE_KEY, 1, 10);
    expect(result.total).toBe(1);
    expect(result.elements[0].txHash).toBe('aa'.repeat(32));
  });

  it('pages the whole history and reports its total', async () => {
    const { accounts } = service([
      toDRep('a', 503, 'aa'.repeat(32)),
      toDRep('b', 502, 'bb'.repeat(32)),
      toDRep('c', 501, 'cc'.repeat(32)),
    ]);
    const result = await accounts.getDelegationHistory(STAKE_KEY, 2, 2);
    expect(result).toMatchObject({ page: 2, pageSize: 2, total: 3 });
    expect(result.elements.map((row) => row.txHash)).toEqual(['cc'.repeat(32)]);
  });

  it('answers an account that never delegated with no rows', async () => {
    const { accounts } = service([]);
    await expect(
      accounts.getDelegationHistory(STAKE_KEY, 1, 10),
    ).resolves.toEqual({ elements: [], page: 1, pageSize: 10, total: 0 });
  });

  it('refuses with 501 when the provider has no delegation history', async () => {
    const accounts = new AccountService(
      chain({ accounts: {} }),
      passthroughCache(),
    );
    await expect(
      accounts.getDelegationHistory(STAKE_KEY, 1, 10),
    ).rejects.toMatchObject({ status: 501 });
  });

  it.each([['not-a-stake-key'], [`e0${'a'.repeat(55)}`], ['stake_test1abc']])(
    'refuses the malformed key %s with 400 before asking the provider',
    async (stakeKey) => {
      const { accounts, listDelegationHistory } = service([]);
      await expect(
        accounts.getDelegationHistory(stakeKey, 1, 10),
      ).rejects.toMatchObject({ status: 400 });
      expect(listDelegationHistory).not.toHaveBeenCalled();
    },
  );

  it('reads one account once, however its key is spelled', async () => {
    const listDelegationHistory = history([toDRep('a', 510, 'aa'.repeat(32))]);
    const accounts = new AccountService(
      chain({ accounts: { listDelegationHistory } }),
      cacheFor(60),
    );
    const bech32 = legacyStakeAddress(STAKE_KEY);
    for (const spelling of [
      STAKE_KEY,
      STAKE_KEY.toUpperCase(),
      bech32,
      bech32.toUpperCase(),
    ]) {
      const { total } = await accounts.getDelegationHistory(spelling, 1, 10);
      expect(total).toBe(1);
    }
    expect(listDelegationHistory).toHaveBeenCalledTimes(1);
  });

  describe('a history longer than one request reads', () => {
    const LIMIT = 1_000;

    it('serves 1,000 certificates', async () => {
      const { accounts } = service(certificates(LIMIT));
      await expect(
        accounts.getDelegationHistory(STAKE_KEY, 1, 10),
      ).resolves.toMatchObject({ total: LIMIT });
    });

    it('refuses 1,001 with 422 after one provider page', async () => {
      // The provider's total says so on the first page; nothing more is read.
      const { accounts, listDelegationHistory } = service(
        certificates(LIMIT + 1),
      );
      await expect(
        accounts.getDelegationHistory(STAKE_KEY, 1, 10),
      ).rejects.toMatchObject({
        status: 422,
        response: expect.objectContaining({
          errorType: 'LimitExceededError',
        }) as unknown,
      });
      expect(listDelegationHistory).toHaveBeenCalledTimes(1);
    });

    it('counts the rows read where the provider omits the total', async () => {
      const { accounts, listDelegationHistory } = service(
        certificates(LIMIT + 1),
        { total: false },
      );
      await expect(
        accounts.getDelegationHistory(STAKE_KEY, 1, 10),
      ).rejects.toMatchObject({ status: 422 });
      expect(listDelegationHistory).toHaveBeenCalledTimes(3);
    });

    it('remembers the refusal as it would an answer', async () => {
      const listDelegationHistory = history(certificates(LIMIT + 1));
      const accounts = new AccountService(
        chain({ accounts: { listDelegationHistory } }),
        cacheFor(60),
      );
      for (const page of [1, 2]) {
        await expect(
          accounts.getDelegationHistory(STAKE_KEY, page, 10),
        ).rejects.toMatchObject({ status: 422 });
      }
      expect(listDelegationHistory).toHaveBeenCalledTimes(1);
    });
  });

  it('refuses a malformed key with 400 where the provider has no history', async () => {
    // As on the other account routes: the key is checked first, so a bad one
    // is the caller's error under every provider, not a 501.
    const accounts = new AccountService(
      chain({ accounts: {} }),
      passthroughCache(),
    );
    await expect(
      accounts.getDelegationHistory('not-a-stake-key', 1, 10),
    ).rejects.toMatchObject({ status: 400 });
  });
});

describe('GET /account/:stakeKey/delegation-history', () => {
  let app: INestApplication<App>;
  const accounts: Partial<AccountService> = {
    getDelegationHistory: jest.fn(() =>
      Promise.resolve({ elements: [], page: 1, pageSize: 10, total: 0 }),
    ),
    getAccountInfo: jest.fn(() =>
      Promise.resolve({
        id: null,
        view: 'stake_test1abc',
        isRegistered: true,
        isScriptBased: false,
      }),
    ),
  };

  beforeAll(async () => {
    const module = await Test.createTestingModule({
      controllers: [AccountController],
      providers: [{ provide: AccountService, useValue: accounts }],
    }).compile();
    app = module.createNestApplication();
    await app.init();
  });

  afterAll(async () => app.close());

  beforeEach(() => jest.clearAllMocks());

  it('defaults to the first page of 10', async () => {
    await request(app.getHttpServer())
      .get(`/account/${STAKE_KEY}/delegation-history`)
      .expect(200)
      .expect({ elements: [], page: 1, pageSize: 10, total: 0 });
    expect(accounts.getDelegationHistory).toHaveBeenCalledWith(
      STAKE_KEY,
      1,
      10,
    );
  });

  it('passes the page the dashboard asks for', async () => {
    await request(app.getHttpServer())
      .get(`/account/${STAKE_KEY}/delegation-history?page=1&pageSize=100`)
      .expect(200);
    expect(accounts.getDelegationHistory).toHaveBeenCalledWith(
      STAKE_KEY,
      1,
      100,
    );
  });

  it('says the pages start at 1, unlike the 0-based legacy lists', async () => {
    // /drep/list and /proposal/list count from 0 in the same envelope, so a
    // caller paging this route like them must hear it, not get page 1 twice.
    await request(app.getHttpServer())
      .get(`/account/${STAKE_KEY}/delegation-history?page=0`)
      .expect(400)
      .expect({
        errorType: 'ValidationError',
        message: 'page must be at least 1',
      });
    expect(accounts.getDelegationHistory).not.toHaveBeenCalled();
  });

  it.each([['pageSize=101'], ['page=abc'], ['pageSize=-1'], ['pageSize=0']])(
    'rejects %s',
    async (query) => {
      await request(app.getHttpServer())
        .get(`/account/${STAKE_KEY}/delegation-history?${query}`)
        .expect(400);
      expect(accounts.getDelegationHistory).not.toHaveBeenCalled();
    },
  );

  it('still serves the account itself', async () => {
    await request(app.getHttpServer()).get(`/account/${STAKE_KEY}`).expect(200);
    expect(accounts.getAccountInfo).toHaveBeenCalledWith(STAKE_KEY);
  });
});
