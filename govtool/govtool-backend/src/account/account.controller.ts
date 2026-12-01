import { Controller, Get, Param, Query } from '@nestjs/common';

import { MAX_PAGE_SIZE, parsePageValue } from 'src/common/pagination';
import { AccountService } from './account.service';
import { AccountInfoResponse, DelegationHistoryResponse } from './account.type';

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
      Math.max(1, parsePageValue(page, 1, 'page')),
      Math.max(1, parsePageValue(pageSize, 10, 'pageSize', MAX_PAGE_SIZE)),
    );
  }

  @Get(':stakeKey')
  getAccountInfo(
    @Param('stakeKey') stakeKey: string,
  ): Promise<AccountInfoResponse> {
    return this.accountService.getAccountInfo(stakeKey);
  }
}
