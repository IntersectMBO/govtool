import { Controller, Get, Param, Query, Res } from '@nestjs/common';
import type { Response } from 'express';

import { jsonIntegers } from 'src/common/integer-json.interceptor';
import { MAX_PAGE_SIZE, parsePageValue } from 'src/common/pagination';
import { queryEnum, queryEnums } from 'src/common/query-enum';

import { DRepService } from './drep.service';
import {
  DRepInfoResponse,
  DRepVotingPowerListResponse,
  DRepListResponse,
  VoteResponse,
} from './drep.type';
import { drepListSorts, drepStatuses } from './drep.type';
import type { DRepListSort } from './drep.type';
import {
  governanceActionSortModes,
  governanceActionTypes,
} from 'src/proposal/proposal.type';
import type { GovernanceActionSortMode } from 'src/proposal/proposal.type';

@Controller('drep')
export class DRepController {
  constructor(private readonly drepService: DRepService) {}

  /**
   * The body is the bare figure or JSON null. Nest sends an empty body for a
   * handler's null, so this writes the response itself, through the same
   * integer encoding as IntegerJsonInterceptor.
   */
  @Get('get-voting-power/:drepId')
  async getVotingPower(
    @Param('drepId') drepId: string,
    @Res() response: Response,
  ): Promise<void> {
    const votingPower = await this.drepService.getVotingPower(drepId);
    response.status(200).json(jsonIntegers(votingPower));
  }

  @Get('voting-power-list')
  getVotingPowerList(
    @Query('identifiers') identifiers?: string | string[],
    // The bracketed form an axios client sends, which the legacy API took too.
    @Query('identifiers[]') identifiersArray?: string | string[],
  ): Promise<DRepVotingPowerListResponse[]> {
    return this.drepService.getVotingPowerList([
      ...this.normalizeQueryArray(identifiers),
      ...this.normalizeQueryArray(identifiersArray),
    ]);
  }

  @Get('info/:drepId')
  getInfo(@Param('drepId') drepId: string): Promise<DRepInfoResponse> {
    return this.drepService.getInfo(drepId);
  }

  @Get('getVotes/:drepId')
  getVotes(
    @Param('drepId') drepId: string,
    @Query('type') type?: string | string[],
    @Query('type[]') typeArray?: string | string[],
    @Query('sort') sort?: GovernanceActionSortMode,
    @Query('search') search?: string,
  ): Promise<VoteResponse[]> {
    return this.drepService.getVotes(
      drepId,
      queryEnums(type, typeArray, governanceActionTypes, 'type'),
      queryEnum(sort, governanceActionSortModes, 'sort'),
      search,
    );
  }

  @Get('list')
  getList(
    @Query('search') search?: string,
    @Query('status') status?: string | string[],
    @Query('status[]') statusArray?: string | string[],
    @Query('sort') sort?: DRepListSort,
    @Query('page') page?: string,
    @Query('pageSize') pageSize?: string,
    @Query('seed') seed?: string,
    @Query('listed') listed?: string,
  ): Promise<DRepListResponse> {
    return this.drepService.list({
      search,
      status: queryEnums(status, statusArray, drepStatuses, 'status'),
      sort: queryEnum(sort, drepListSorts, 'sort'),
      page: parsePageValue(page, 0, 'page'),
      pageSize: parsePageValue(pageSize, 10, 'pageSize', MAX_PAGE_SIZE),
      seed,
      listed: listed === 'true',
    });
  }
  private normalizeQueryArray(value?: string | string[]): string[] {
    if (value === undefined) {
      return [];
    }

    return Array.isArray(value) ? value : [value];
  }
}
