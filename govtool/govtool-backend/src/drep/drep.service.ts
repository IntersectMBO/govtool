import {
  BadRequestException,
  Inject,
  Injectable,
  Optional,
  ServiceUnavailableException,
} from '@nestjs/common';
import {
  ChainDataError,
  type ChainDataApiV1,
  type DRep,
  type DRepSort,
  type DRepVoteRow,
  type RegistrationEvent,
} from '@govtool/data-providers/chain-data';

import { CacheService } from 'src/cache/cache.service';
import { asHttp, withMethod } from 'src/common/errors';
import {
  decodeCip129DRepId,
  drepIdToCip105,
  drepIdToHex,
  firstFound,
  legacyDRepCandidates,
  tryLegacyDRepCandidates,
} from 'src/common/legacy-ids';
import {
  compareIntegers,
  dbInteger,
  type ApiInteger,
} from 'src/common/integer';
import { toLegacyNullableInteger } from 'src/common/legacy';
import {
  BACKGROUND_METADATA,
  CHAIN_DATA,
  METADATA,
} from 'src/providers/providers.module';
import type { MetadataServiceV1 } from '@govtool/data-providers/metadata';
import {
  documentBody,
  drepDoNotList,
  drepFields,
  resolveBody,
} from 'src/metadata/enrich';
import { DocumentStore } from 'src/metadata/document-store';
import { readAll } from 'src/common/snapshot';
import { ProposalService } from 'src/proposal/proposal.service';
import type { SeoDRep } from 'src/seo/seo.types';
import {
  GovernanceActionSortMode,
  GovernanceActionType,
  ProposalResponse,
} from 'src/proposal/proposal.type';
import {
  DRepInfoResponse,
  DRepListItem,
  DRepListParams,
  DRepListResponse,
  DRepListSort,
  DRepStatus,
  DRepType,
  DRepVotingPowerListResponse,
  VoteParams,
  VoteResponse,
} from './drep.type';

/** Contract casing → the legacy API's casing. */
const LEGACY_STATUS = {
  active: 'Active',
  inactive: 'Inactive',
  retired: 'Retired',
} as const satisfies Record<string, DRepStatus>;

/**
 * `SoleVoter` was a direct voter — a registration kind the ledger does not
 * have and the contract dropped. `anonymous` is the observable fact that
 * replaced it: a DRep registered with no anchor. The two are not the same set,
 * but they carry the same directory policy — hidden unless the id is typed in
 * full — so the legacy name keeps meaning what the UI does with it.
 */
const LEGACY_KIND = {
  drep: 'DRep',
  anonymous: 'SoleVoter',
} as const satisfies Record<string, DRepType>;

/** The predefined delegation targets, under db-sync's `drep_hash.view`. */
const PREDEFINED_VIEW = {
  drep_always_abstain: 'alwaysAbstainVotingPower',
  drep_always_no_confidence: 'alwaysNoConfidenceVotingPower',
} as const;

/**
 * The legacy endpoint had no cap; each identifier here costs up to two
 * provider reads, so an unbounded list is an amplification vector. The one
 * caller (pdf-ui's poll-voter dialog) asks for at most 1,000.
 */
const MAX_VOTING_POWER_IDENTIFIERS = 1_000;

function isPredefinedView(
  identifier: string,
): identifier is keyof typeof PREDEFINED_VIEW {
  return identifier in PREDEFINED_VIEW;
}

/**
 * The DRep's newest registration or update certificate. `latestUpdate` is
 * only ever one sent after the latest registration, so it wins when present.
 */
function newestCertificate(drep: DRep): RegistrationEvent {
  return drep.registration.latestUpdate ?? drep.registration.latest;
}

function isNotFound(error: unknown): boolean {
  return (
    typeof error === 'object' &&
    error !== null &&
    (error as { code?: unknown }).code === 'NOT_FOUND'
  );
}

/** Deterministic DRep orderings a snapshot can page through, in preference order. */
const SNAPSHOT_DREP_SORTS: readonly DRepSort[] = [
  'registrationDate',
  'votingPower',
  'activity',
];

@Injectable()
export class DRepService {
  private readonly drepListSnapshotNamespace = 'drepListSnapshot';
  /**
   * Searches by DRep id: the directory search, a DRep's page and a wallet's
   * own DRep on the dashboard. A registration changes the answer, so these
   * are dropped on each new block, unlike the shared snapshot.
   */
  private readonly drepIdSearchNamespace = 'drepIdSearch';
  /** Every DRep's document, fetched ahead; see `DocumentStore`. */
  private readonly documents: DocumentStore;

  constructor(
    @Inject(CHAIN_DATA) private readonly chain: ChainDataApiV1,
    private readonly proposalService: ProposalService,
    private readonly cacheService: CacheService,
    @Inject(METADATA) private readonly metadata: MetadataServiceV1 | null,
    @Optional()
    @Inject(BACKGROUND_METADATA)
    backgroundMetadata?: MetadataServiceV1 | null,
  ) {
    this.documents = new DocumentStore(backgroundMetadata ?? metadata);
  }

  /**
   * A DRep's CIP-119 fields from its anchored document: the stored one, or
   * fetched for the single-DRep routes when the store does not hold it.
   */
  private async profileOf(url: string | null, hash: string | null) {
    return drepFields(
      documentBody(this.documents.document({ url, hash })) ??
        (await resolveBody(this.metadata, { url, hash })),
    );
  }

  /**
   * One DRep for the SEO pages, from the cached directory snapshot and the
   * stored document only: a page load never waits on a document fetch.
   */
  async storedSeoDRep(id: string): Promise<SeoDRep | null> {
    const candidates = tryLegacyDRepCandidates(id);
    if (candidates === undefined) return null;
    const dreps = await this.getCachedDReps('');
    const drep = dreps.find((d) => candidates.includes(d.id));
    return drep === undefined ? null : this.toSeoDRep(drep);
  }

  /** Every DRep in the directory snapshot, for the sitemap. */
  async storedSeoDReps(): Promise<SeoDRep[]> {
    const dreps = await this.getCachedDReps('');
    return dreps.map((drep) => this.toSeoDRep(drep));
  }

  private toSeoDRep(drep: DRep): SeoDRep {
    const item = this.withStoredProfile(this.toLegacyListItem(drep));
    return {
      view: item.view,
      givenName: item.givenName,
      objectives: item.objectives,
      status: item.status,
      votingPower:
        item.votingPower === null ? null : BigInt(String(item.votingPower)),
      doNotList: item.doNotList,
      metadataError: item.metadataError,
      hasMetadata: item.url !== null,
      latestRegistrationDate: item.latestRegistrationDate,
    };
  }

  /**
   * A directory row with what its stored document gives. A DRep whose
   * document failed carries the reason in `metadataError`, as the Haskell
   * backend's rows carried db-sync's fetch error. One with no answer yet goes
   * out without its profile, and its card checks the document itself.
   */
  private withStoredProfile(item: DRepListItem): DRepListItem {
    const stored = this.documents.get({
      url: item.url,
      hash: item.metadataHash,
    });
    if (stored?.status === 'resolved') {
      const body = documentBody(stored.document);
      const profile = drepFields(body);
      return profile
        ? { ...item, ...profile, doNotList: drepDoNotList(body) }
        : item;
    }
    if (stored?.status === 'failed') {
      return {
        ...item,
        metadataError: `${stored.failure.code}: ${stored.failure.message}`,
      };
    }
    return item;
  }

  /**
   * A row found by its DRep id: the stored profile, or the document fetched
   * now while the store has no answer yet, as the single-DRep routes do. A
   * DRep is looked up by id as soon as it registers (its dashboard card, its
   * page), before the warmer reaches its document; read from the store alone
   * it has no name or payment address, and its `doNotList` choice is lost.
   */
  private async withProfile(item: DRepListItem): Promise<DRepListItem> {
    const stored = this.documents.get({
      url: item.url,
      hash: item.metadataHash,
    });
    if (stored !== undefined && stored.status !== 'pending') {
      return this.withStoredProfile(item);
    }
    const body = await resolveBody(this.metadata, {
      url: item.url,
      hash: item.metadataHash,
    });
    const profile = drepFields(body);
    return profile
      ? { ...item, ...profile, doNotList: drepDoNotList(body) }
      : item;
  }

  /**
   * The DRep's figure in the newest snapshot, or null when there is none: a
   * DRep registered since the snapshot (db-sync), one whose amount the
   * provider did not report (Koios), or an id that names no DRep (a
   * `NOT_FOUND`). Null, never 0 (D179); the legacy endpoint answered 0.
   */
  async getVotingPower(drepId: string): Promise<ApiInteger | null> {
    return this.cacheService.getOrSet('drepVotingPower', drepId, () =>
      asHttp(async () => {
        const drep = await this.findDRep(legacyDRepCandidates(drepId));
        return drep?.votingPower === null || drep?.votingPower === undefined
          ? null
          : dbInteger(drep.votingPower.amount);
      }),
    );
  }

  /**
   * The batch read, one credential at a time.
   *
   * There is no batch method on the contract — voting power travels on the
   * DRep — and the two predefined targets are not DReps at all, so their
   * totals come from the network's stake distribution, which is where the
   * contract puts them.
   */
  async getVotingPowerList(
    identifiers: string[],
  ): Promise<DRepVotingPowerListResponse[]> {
    if (identifiers.length > MAX_VOTING_POWER_IDENTIFIERS) {
      throw new BadRequestException({
        errorType: 'ValidationError',
        message: `At most ${MAX_VOTING_POWER_IDENTIFIERS} identifiers per request`,
      });
    }

    return this.cacheService.getOrSet('drepVotingPowerList', identifiers, () =>
      asHttp(async () => {
        const predefined = identifiers.filter(isPredefinedView);
        const distribution =
          predefined.length === 0
            ? undefined
            : (await this.chain.network.getStakeDistribution()).data;

        const entries = await Promise.all(
          identifiers.map(
            async (identifier): Promise<DRepVotingPowerListResponse[]> => {
              if (isPredefinedView(identifier)) {
                return [
                  {
                    view: identifier,
                    // NULL for the predefined options, which have no credential —
                    // exactly as the legacy endpoint reported them.
                    hashRaw: null,
                    // Null, never 0, when the provider has no figure (D179).
                    votingPower: toLegacyNullableInteger(
                      distribution?.[PREDEFINED_VIEW[identifier]],
                    ),
                    givenName: null,
                  },
                ];
              }

              // The legacy statement matched each identifier with SQL and
              // simply returned no row for one that matched nothing — a
              // malformed id included. pdf-ui passes whatever DRep ids its
              // comments carry, so one bad id must not fail the whole list: it
              // is dropped here, without ever reaching the provider.
              const candidates = tryLegacyDRepCandidates(identifier);
              const drep =
                candidates === undefined
                  ? null
                  : await this.findDRep(candidates);
              if (drep === null) {
                return [];
              }
              return [
                {
                  // Legacy forms: pdf-ui matches `hashRaw` against the raw hex
                  // DRep id its comments store, and links `view` into the
                  // directory, whose search takes CIP-105.
                  view: drepIdToCip105(drep.id),
                  hashRaw: drepIdToHex(drep.id),
                  // Null, never 0, for a DRep with no snapshot figure (D179).
                  votingPower:
                    drep.votingPower == null
                      ? null
                      : dbInteger(drep.votingPower.amount),
                  // The DRep's CIP-119 name, through the metadata service.
                  givenName:
                    (
                      await this.profileOf(
                        drep.anchor?.url ?? null,
                        drep.anchor?.dataHash ?? null,
                      )
                    )?.givenName ?? null,
                },
              ];
            },
          ),
        );

        return entries.flat();
      }),
    );
  }

  /**
   * The legacy endpoint answers with an all-empty record for a credential
   * that was never registered. The provider reports `NOT_FOUND` for that, so
   * it is caught and turned back into the empty record here.
   */
  async getInfo(drepId: string): Promise<DRepInfoResponse> {
    return this.cacheService.getOrSet('drepInfo', drepId, () =>
      asHttp(async () => {
        const drep = await this.findDRep(legacyDRepCandidates(drepId));

        if (drep === null) {
          return this.emptyDRepInfo();
        }

        const profile = await this.profileOf(
          drep.anchor?.url ?? null,
          drep.anchor?.dataHash ?? null,
        );

        // The legacy split, as the Haskell backend drew it: a registration
        // with an anchor is a DRep, one without is a direct ("sole") voter.
        // The "is" flags read the current anchor; the "was" flags read the
        // latest registration certificate, the only one the contract keeps.
        const registered = drep.status !== 'retired';
        const hasAnchor = drep.anchor !== null;
        const latest = drep.registration.latest;
        const registeredWithAnchor =
          latest.anchor === undefined ? hasAnchor : latest.anchor !== null;
        // While registered, the transaction named is the certificate that set
        // the current anchor, or cleared it: the newest registration or
        // update, as the Haskell backend reported it. The registration itself
        // is a directory row's `registrationTxHash` (D182).
        const current = registered ? newestCertificate(drep) : latest;
        const asDRep = registered ? hasAnchor : registeredWithAnchor;

        return {
          isScriptBased: drep.isScriptBased ?? false,
          isRegisteredAsDRep: registered && hasAnchor,
          wasRegisteredAsDRep: registeredWithAnchor,
          isRegisteredAsSoleVoter: registered && !hasAnchor,
          wasRegisteredAsSoleVoter: !registeredWithAnchor,
          deposit: toLegacyNullableInteger(drep.registration.latest.deposit),
          url: drep.anchor?.url ?? null,
          dataHash: drep.anchor?.dataHash ?? null,
          votingPower:
            drep.votingPower === null
              ? null
              : dbInteger(drep.votingPower.amount),
          dRepRegisterTxHash: asDRep ? current.txRef.txHash : null,
          // Retirement is dated on the contract but not attributed to a
          // transaction.
          dRepRetireTxHash: null,
          soleVoterRegisterTxHash: asDRep ? null : current.txRef.txHash,
          soleVoterRetireTxHash: null,
          // The CIP-119 body, resolved through the metadata service; null
          // when it is not configured or the document does not resolve.
          paymentAddress: profile?.paymentAddress ?? null,
          givenName: profile?.givenName ?? null,
          objectives: profile?.objectives ?? null,
          motivations: profile?.motivations ?? null,
          qualifications: profile?.qualifications ?? null,
          imageUrl: profile?.imageUrl ?? null,
          imageHash: profile?.imageHash ?? null,
        };
      }),
    );
  }

  /**
   * Status filter, the SoleVoter search rule, sorting and paging all run over
   * the cached snapshot, exactly as before — the provider is asked only for
   * the snapshot itself, so one warm cache still serves every filtered view.
   */
  async list(params: DRepListParams): Promise<DRepListResponse> {
    const page = Number(params.page ?? 0);
    const pageSize = Number(params.pageSize ?? 10);
    const search = params.search ?? '';
    const sort = params.sort ?? 'Random';
    const seed = params.seed ?? '';

    // A term that is not a DRep id is a name, as in the Haskell backend's
    // `given_name ILIKE`. No provider indexes names, so it is matched over the
    // whole directory against the stored documents.
    const isName =
      search !== '' && tryLegacyDRepCandidates(search) === undefined;
    const snapshot = await this.getCachedDReps(isName ? '' : search);
    // The Activity sort ranks by `activity.voted`: every action the DRep has
    // voted on, under any of its registrations, so it has no start date. The
    // dashboard's participation counts from the latest registration (D182).
    const activityVotes = new Map(
      snapshot.flatMap((drep) =>
        drep.activity === undefined
          ? []
          : [[drepIdToHex(drep.id), drep.activity.voted] as const],
      ),
    );
    let dreps = snapshot.map((drep) => this.toLegacyListItem(drep));
    if (isName) {
      dreps = this.filterByName(dreps, search);
    }

    if (params.status.length > 0) {
      dreps = dreps.filter((drep) => params.status.includes(drep.status));
    }

    dreps = this.filterDRepsBySearchRule(dreps, search);
    // Whether rows carry counts is one answer for the whole directory (D181),
    // not for the rows this search read: a search by id that finds no DRep
    // sorts to an empty page, as every other sort does.
    const hasDelegatorCounts =
      sort === 'Delegators' && (await this.hasDelegatorCounts());
    dreps = await asHttp(() =>
      this.sortDReps(dreps, sort, seed, activityVotes, hasDelegatorCounts),
    );

    // Every document is fetched ahead into the store, so rows are read from
    // it and the request never waits on a fetch. A search by id names one
    // DRep, which may be too new for the store; it fetches what is missing.
    const isIdSearch = search !== '' && !isName;
    const withProfiles = (items: DRepListItem[]) =>
      isIdSearch
        ? Promise.all(items.map((item) => this.withProfile(item)))
        : Promise.resolve(items.map((item) => this.withStoredProfile(item)));

    // The directory leaves hidden DReps out before counting and paging, so
    // its pages stay full and its total counts only what it shows.
    if (params.listed) {
      dreps = (await withProfiles(dreps)).filter((drep) => !drep.doNotList);
    }

    const total = dreps.length;
    const offset = page * pageSize;
    const rows = dreps.slice(offset, offset + pageSize);
    const elements = params.listed ? rows : await withProfiles(rows);

    return { page, pageSize, total, elements };
  }

  async getVotes(
    drepId: string,
    selectedTypes: GovernanceActionType[] = [],
    sort?: GovernanceActionSortMode,
    search?: string,
  ): Promise<VoteResponse[]> {
    return this.cacheService.getOrSet(
      'drepVotes',
      { drepId, selectedTypes, sort, search },
      () =>
        asHttp(async () => {
          const ordered = await this.votePairs(
            drepId,
            selectedTypes,
            sort,
            search,
          );
          // The details page opens a row as it is, without reading the
          // proposal again, so each carries its document and authors, read
          // from the documents the warmer fetched for every action.
          return ordered.map((pair) => ({
            ...pair,
            proposal: this.proposalService.withStoredDocument(pair.proposal),
          }));
        }),
    );
  }

  /**
   * The DRep's votes without each action's document: enough for the routes
   * that only ask which actions it voted on, and how.
   */
  async getVoteRows(drepId: string): Promise<VoteResponse[]> {
    return this.cacheService.getOrSet('drepVoteRows', { drepId }, () =>
      asHttp(() => this.votePairs(drepId)),
    );
  }

  private async votePairs(
    drepId: string,
    selectedTypes: GovernanceActionType[] = [],
    sort?: GovernanceActionSortMode,
    search?: string,
  ): Promise<VoteResponse[]> {
    const candidates = legacyDRepCandidates(drepId);

    const dreps = withMethod(
      this.chain.governance.dreps,
      'listVotes',
      'governance.dreps.listVotes',
    );

    // A bare hash names two possible credentials; which one is
    // registered is settled by reading the DRep, since a vote listing
    // for an unknown DRep is not an error on every provider.
    const id =
      candidates.length === 1
        ? candidates[0]
        : ((await this.findDRep(candidates))?.id ?? null);

    // The legacy statement answered an unknown DRep with no rows.
    if (id === null) {
      return [];
    }

    // The listing carries voted AND not-voted rows, and it is paged like
    // every other collection, so the whole of it is read rather than
    // whichever prefix the first page happened to hold.
    let rows: DRepVoteRow[];
    try {
      rows = await readAll(
        (page) => dreps.listVotes(id, { ...page, voted: true }),
        { label: 'drep vote listing' },
      );
    } catch (error) {
      if (isNotFound(error)) {
        return [];
      }
      throw error;
    }

    // A row names the action it is about; the legacy response carries
    // the whole proposal, which the snapshot already holds.
    const byId = new Map(
      (await this.proposalService.getProposals('')).map((proposal) => [
        proposal.id,
        proposal,
      ]),
    );

    // The legacy vote row named its DRep by the raw hex hash.
    const legacyDRepId = drepIdToHex(id);
    const pairs = rows.flatMap((row) =>
      this.toLegacyVotePair(legacyDRepId, row, byId),
    );

    // Filter and sort on the proposal side, as the legacy service did.
    const byGovActionId = new Map(
      pairs.map((pair) => [
        `${pair.proposal.txHash}#${pair.proposal.index}`,
        pair,
      ]),
    );

    let proposals = pairs.map((pair) => pair.proposal);
    proposals = this.proposalService.filterByType(proposals, selectedTypes);
    proposals = this.proposalService.filterBySearch(proposals, search);
    proposals = this.proposalService.sortProposals(proposals, sort);

    return proposals.flatMap((proposal) => {
      const pair = byGovActionId.get(`${proposal.txHash}#${proposal.index}`);
      return pair === undefined ? [] : [{ ...pair, proposal }];
    });
  }

  /**
   * Fetches every DRep's document into the store, so the directory, its
   * name search and its cards are read without a fetch.
   */
  async warmDocuments(): Promise<void> {
    if (this.metadata === null) return;
    const dreps = await this.getCachedDReps('');
    await this.documents.fill(
      dreps.map(({ anchor }) => ({
        url: anchor?.url ?? null,
        hash: anchor?.dataHash ?? null,
      })),
    );
  }

  /**
   * DReps whose name contains `search`, ignoring case, from the stored
   * documents. Until every document has had an answer the search would
   * leave out the ones not asked for yet, so it refuses rather than answer
   * with part of the directory.
   */
  private filterByName(dreps: DRepListItem[], search: string): DRepListItem[] {
    if (!this.documents.ready) {
      throw new ServiceUnavailableException({
        errorType: 'ServiceUnavailableError',
        message:
          'DRep documents are still being fetched, so a name search cannot cover them yet. Try again shortly.',
      });
    }
    const needle = search.toLowerCase();
    return dreps.filter(({ url, metadataHash }) => {
      const name = drepFields(
        documentBody(this.documents.document({ url, hash: metadataHash })),
      )?.givenName;
      return !!name && name.toLowerCase().includes(needle);
    });
  }

  async warmDefaultListSnapshot(): Promise<void> {
    await this.cacheService.refresh(
      this.drepListSnapshotNamespace,
      '',
      () => this.fetchDRepListSnapshot(''),
      this.cacheService.drepListTtlSeconds(),
    );
  }

  /**
   * The DRep, or `null` where the provider has none of the candidate ids.
   * Candidates come from `legacyDRepCandidates`: one id, or for a bare hash
   * the key-hash id and then the script-hash id.
   */
  private async findDRep(candidates: string[]): Promise<DRep | null> {
    try {
      const { data } = await firstFound(candidates, (id) =>
        this.chain.governance.dreps.get(id),
      );
      return data;
    } catch (error) {
      if (isNotFound(error)) {
        return null;
      }
      throw error;
    }
  }

  /** The whole directory for an empty search, else the DReps matching a DRep id. */
  private getCachedDReps(search: string): Promise<DRep[]> {
    return this.cacheService.getOrSetStaleWhileRevalidate(
      search === ''
        ? this.drepListSnapshotNamespace
        : this.drepIdSearchNamespace,
      search,
      () => this.fetchDRepListSnapshot(search),
      this.cacheService.drepListTtlSeconds(),
    );
  }

  /**
   * The whole directory, paged out of the provider when it caps a page.
   * Everything downstream — the status filter, the SoleVoter rule, the sort
   * and the paging — assumes this snapshot is complete; see `readAll`.
   *
   * `sort` is explicit because the contract's default ordering is RANDOM, and
   * a randomly ordered read is not paged: the provider rejects a second page
   * rather than reshuffling, so asking for the default would cap the snapshot
   * at one page.
   */
  private async fetchDRepListSnapshot(search: string): Promise<DRep[]> {
    return asHttp(async () => {
      const sort = await this.snapshotSort();
      const read = (term: string) =>
        readAll(
          (page) =>
            this.chain.governance.dreps.list({
              ...page,
              sort,
              ...(term === '' ? {} : { search: term }),
            }),
          { label: 'drep list snapshot' },
        );

      // The frontend searches by a legacy id: its search box, the directory
      // detail page and the delegation card all pass the term through
      // dRepSearchPhraseProcessor, which turns any `drep…` id into the raw
      // hex hash. A provider's `exactId` search matches CIP-129 only, so a
      // term that decodes as a DRep id is searched in that form — both forms,
      // for a bare hash — and anything else goes through as free text.
      const candidates =
        search === '' ? undefined : tryLegacyDRepCandidates(search);
      const dreps =
        candidates === undefined
          ? await read(search)
          : (await Promise.all(candidates.map(read))).flat();

      // Only rows with a CIP-129 id. The fixture lists the two predefined
      // targets as DReps under the ids `drep_always_abstain` and
      // `drep_always_no_confidence`; they are not DReps in the contract, had
      // no directory row in the legacy API, and have no hex hash or CIP-105
      // form to report, so they are dropped rather than failing the page.
      const unique = new Map(
        dreps
          .filter((drep) => decodeCip129DRepId(drep.id) !== undefined)
          .map((drep) => [drep.id, drep]),
      );
      return [...unique.values()];
    });
  }

  /**
   * The ordering the snapshot is read in. Any deterministic sort will do, since
   * the snapshot is re-sorted in memory, but it must be one the provider
   * declares: an undeclared one is refused, and Blockfrost, for one, declares
   * no `registrationDate` because it costs requests per DRep.
   */
  private async snapshotSort(): Promise<DRepSort> {
    const { data } = await this.chain.system.getCapabilities();
    const sort = SNAPSHOT_DREP_SORTS.find((s) => data.sorts.dreps.includes(s));
    if (sort === undefined) {
      throw new ChainDataError(
        'CAPABILITY_UNSUPPORTED',
        'The provider declares no deterministic DRep ordering, so the directory cannot be read in full',
      );
    }
    return sort;
  }

  private toLegacyListItem(drep: DRep): DRepListItem {
    return {
      isScriptBased: drep.isScriptBased ?? false,
      // The legacy forms, which the frontend depends on: `drepId` is the raw
      // hex hash (compared with the wallet's hex DRep id, and prefixed with a
      // CIP-129 header byte by DRepDetailsCard), `view` the CIP-105 bech32
      // (re-prefixed for script DReps by fixViewForScriptBasedDRep, which
      // would mangle a CIP-129 id).
      drepId: drepIdToHex(drep.id),
      view: drepIdToCip105(drep.id),
      url: drep.anchor?.url ?? null,
      metadataHash: drep.anchor?.dataHash ?? null,
      deposit: dbInteger(drep.registration.latest.deposit ?? 0),
      votingPower:
        drep.votingPower === null ? null : dbInteger(drep.votingPower.amount),
      // A ledger fact now, read off the DRep's expiry epoch rather than
      // reconstructed from its registration.
      status: LEGACY_STATUS[drep.status],
      type: LEGACY_KIND[drep.kind],
      // The newest registration or update certificate, as the Haskell
      // backend dated it, so the registration-date sort orders a DRep by its
      // last change.
      latestTxHash: newestCertificate(drep).txRef.txHash,
      latestRegistrationDate: newestCertificate(drep).at.time ?? '',
      // The latest registration itself, which an update does not move and a
      // registration after retiring does. The dashboard counts participation
      // from it; `activity` counts from the first registration (D182).
      registrationTxHash: drep.registration.latest.txRef.txHash,
      registrationDate: drep.registration.latest.at.time ?? null,
      registrationEpoch: drep.registration.latest.at.epoch,
      // Optional on the provider: absent means it cannot count, not zero.
      delegatorCount: drep.delegatorCount ?? null,
      // Whether an anchor resolved is the metadata service's answer, and this
      // backend has none wired; the same goes for every field below.
      metadataError: null,
      doNotList: false,
      paymentAddress: null,
      givenName: null,
      objectives: null,
      motivations: null,
      qualifications: null,
      imageUrl: null,
      imageHash: null,
      // `list-dreps.sql` COALESCEs both reference arrays to `[]`, so the
      // legacy field is an array even for a DRep with no metadata anchor.
      // Never `null`.
      identityReferences: [],
      linkReferences: [],
    };
  }

  private toLegacyVotePair(
    drepId: string,
    row: DRepVoteRow,
    proposals: Map<string, ProposalResponse>,
  ): { vote: VoteParams; proposal: ProposalResponse }[] {
    if (!row.voted) {
      return [];
    }

    const proposal = proposals.get(row.action.id);

    if (proposal === undefined) {
      return [];
    }

    return [
      {
        vote: {
          proposalId: proposal.id,
          drepId,
          vote: row.choice,
          url: row.anchor?.url ?? null,
          metadataHash: row.anchor?.dataHash ?? null,
          // `at` is optional on the contract: a provider may identify a vote
          // by its transaction without dating it.
          epochNo: row.at?.epoch ?? 0,
          date: row.at?.time ?? '',
          txHash: row.txRef.txHash,
        },
        proposal,
      },
    ];
  }

  private emptyDRepInfo(): DRepInfoResponse {
    return {
      isScriptBased: false,
      isRegisteredAsDRep: false,
      wasRegisteredAsDRep: false,
      isRegisteredAsSoleVoter: false,
      wasRegisteredAsSoleVoter: false,
      deposit: null,
      url: null,
      dataHash: null,
      votingPower: null,
      dRepRegisterTxHash: null,
      dRepRetireTxHash: null,
      soleVoterRegisterTxHash: null,
      soleVoterRetireTxHash: null,
      paymentAddress: null,
      givenName: null,
      objectives: null,
      motivations: null,
      qualifications: null,
      imageUrl: null,
      imageHash: null,
    };
  }

  /**
   * GovTool's directory policy, unchanged: with no search term direct voters
   * are hidden, and with one they appear only on an exact id match. It is a
   * presentation rule rather than a data rule, so it stays in the backend —
   * and it is the same rule the contract states for anonymous DReps.
   */
  private filterDRepsBySearchRule(
    dreps: DRepListItem[],
    search: string,
  ): DRepListItem[] {
    const searchLower = search.toLowerCase();

    if (searchLower === '') {
      return dreps.filter((drep) => drep.type !== 'SoleVoter');
    }

    // An exact id in any accepted form: compared as the raw hash the list
    // item carries, so CIP-129, CIP-105 and hex all reveal the same DRep.
    const searchedHashes = new Set(
      (tryLegacyDRepCandidates(search) ?? []).map(drepIdToHex),
    );

    return dreps.filter((drep) => {
      if (drep.type !== 'SoleVoter') {
        return true;
      }
      return (
        searchedHashes.has(drep.drepId) ||
        drep.view.toLowerCase() === searchLower ||
        drep.drepId.toLowerCase() === searchLower
      );
    });
  }

  /**
   * Whether the provider counts each DRep's delegators: it fills the
   * contract's optional `delegatorCount` on directory rows or never does
   * (D177), so the cached directory snapshot answers it.
   */
  async hasDelegatorCounts(): Promise<boolean> {
    const snapshot = await this.getCachedDReps('');
    return snapshot.some((drep) => drep.delegatorCount !== undefined);
  }

  private async sortDReps(
    dreps: DRepListItem[],
    sort?: DRepListSort,
    seed?: string,
    activityVotes: ReadonlyMap<string, number> = new Map(),
    hasDelegatorCounts = false,
  ): Promise<DRepListItem[]> {
    const copied = [...dreps];

    switch (sort) {
      case 'VotingPower':
        // Compared, not subtracted: a DRep's voting power can exceed the safe
        // range, where subtraction rounds two distinct totals to the same
        // number and the order becomes arbitrary.
        return copied.sort((a, b) =>
          compareIntegers(b.votingPower ?? -1, a.votingPower ?? -1),
        );

      case 'Activity': {
        const { data } = await this.chain.system.getCapabilities();
        if (!data.sorts.dreps.includes('activity')) {
          throw new ChainDataError(
            'CAPABILITY_UNSUPPORTED',
            'The configured chain-data provider does not support directory activity sorting',
          );
        }
        const ranked = copied.map((item) => {
          const count = activityVotes.get(item.drepId);
          if (count === undefined) {
            throw new ChainDataError(
              'CAPABILITY_UNSUPPORTED',
              'The configured chain-data provider does not supply directory activity for every DRep',
            );
          }
          return { item, count };
        });
        return ranked.sort((a, b) => b.count - a.count).map(({ item }) => item);
      }

      case 'RegistrationDate':
        return copied.sort(
          (a, b) =>
            Date.parse(b.latestRegistrationDate) -
            Date.parse(a.latestRegistrationDate),
        );

      case 'Status':
        return copied.sort(
          (a, b) => this.statusOrder(a.status) - this.statusOrder(b.status),
        );

      case 'Delegators':
        if (!hasDelegatorCounts) {
          throw new ChainDataError(
            'CAPABILITY_UNSUPPORTED',
            'The configured chain-data provider does not count DRep delegators',
          );
        }
        // Most delegators first; a DRep without a count goes last. Counts tie
        // often, so voting power orders a tie.
        return copied.sort(
          (a, b) =>
            (b.delegatorCount ?? -1) - (a.delegatorCount ?? -1) ||
            compareIntegers(b.votingPower ?? -1, a.votingPower ?? -1),
        );

      case 'Random':
        return copied.sort(
          (a, b) =>
            this.seededHash(`${seed ?? ''}:${a.drepId}`) -
            this.seededHash(`${seed ?? ''}:${b.drepId}`),
        );

      default:
        return copied;
    }
  }

  private statusOrder(status: DRepStatus): number {
    return { Active: 0, Inactive: 1, Retired: 2 }[status];
  }

  private seededHash(value: string): number {
    let hash = 0;
    for (let index = 0; index < value.length; index += 1) {
      hash = (hash * 31 + value.charCodeAt(index)) | 0;
    }
    return hash;
  }
}
