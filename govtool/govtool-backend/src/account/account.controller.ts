import {
  BadRequestException,
  Controller,
  Get,
  Param,
  Query,
} from '@nestjs/common';

import { MAX_PAGE_SIZE, parsePageValue } from 'src/common/pagination';
import { AccountService } from './account.service';
import { AccountInfoResponse, DelegationHistoryResponse } from './account.type';

/**
 * Pages here start at 1, as in the contract. The legacy lists (/drep/list,
 * /proposal/list) answer the same envelope but count from 0, so 0 is refused
 * rather than read as the first page.
 */
function atLeastOne(value: number, name: string): number {
  if (value < 1) {
    throw new BadRequestException({
      errorType: 'ValidationError',
      message: `${name} must be at least 1`,
    });
  }
  return value;
}

@Controller('account')
export class AccountController {
  constructor(private readonly accountService: AccountService) {}

  @Get(':stakeKey/delegation-history')
  getDelegationHistory(
    @Param('stakeKey') stakeKey: string,
    @Query('page') page?: string,
    @Query('pageSize') pageSize?: string,
  ): Promise<DelegationHistoryResponse> {
    return this.accountService.getDelegationHistory(
      stakeKey,
      atLeastOne(parsePageValue(page, 1, 'page'), 'page'),
      atLeastOne(
        parsePageValue(pageSize, 10, 'pageSize', MAX_PAGE_SIZE),
        'pageSize',
      ),
    );
  }

  @Get(':stakeKey')
  getAccountInfo(
    @Param('stakeKey') stakeKey: string,
  ): Promise<AccountInfoResponse> {
    return this.accountService.getAccountInfo(stakeKey);
  }
}
