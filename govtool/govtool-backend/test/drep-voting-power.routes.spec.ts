/**
 * GET /drep/get-voting-power/:drepId over supertest: the body is the bare
 * figure, and JSON `null` when there is none. Nest sends an empty body for a
 * handler's null, which a client would read as "" rather than null.
 */
import type { INestApplication } from '@nestjs/common';
import { Test } from '@nestjs/testing';
import request from 'supertest';
import type { App } from 'supertest/types';

import { DRepController } from '../src/drep/drep.controller';
import { DRepService } from '../src/drep/drep.service';

describe('GET /drep/get-voting-power/:drepId', () => {
  let app: INestApplication<App>;
  let votingPower: number | bigint | null = null;
  const dreps: Partial<DRepService> = {
    getVotingPower: jest.fn(() => Promise.resolve(votingPower)),
  };

  beforeAll(async () => {
    const module = await Test.createTestingModule({
      controllers: [DRepController],
      providers: [{ provide: DRepService, useValue: dreps }],
    }).compile();
    app = module.createNestApplication();
    await app.init();
  });

  afterAll(async () => app.close());

  it('answers JSON null for a DRep with no figure', async () => {
    votingPower = null;
    const response = await request(app.getHttpServer())
      .get('/drep/get-voting-power/drep1abc')
      .expect(200)
      .expect('Content-Type', /json/);
    expect(response.text).toBe('null');
  });

  it('answers the bare figure, a large one unquoted', async () => {
    votingPower = 9007199254740993n;
    const response = await request(app.getHttpServer())
      .get('/drep/get-voting-power/drep1abc')
      .expect(200);
    expect(response.text).toBe('9007199254740993');
  });
});
