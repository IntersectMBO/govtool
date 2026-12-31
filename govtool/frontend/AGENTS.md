# GovTool frontend

Import from react-router (v8), not react-router-dom, and call useQuery with the
object syntax (TanStack Query 5); the older forms do not compile.

## Checks

From this folder, after npm ci:

```bash
npm run tsc
npm run lint          # any warning fails
npx vitest run        # add a test file's path to run only that file
```

npm test is bare vitest: it exits in a non-interactive shell but watches in a
terminal, so use npx vitest run. Each run writes junit-report.xml, which is
ignored (CI regenerates it for Sonar). A module that
package.json lists but Vite or tsc cannot resolve means node_modules is stale:
npm ci.

prettier is not a dependency, so npm run format fails or runs whatever prettier
is on PATH. Do not format src with it: pdf-ui and many other files are not
prettier-clean, and the diff would bury the change.

CI also runs two Playwright checks on every push that touches this folder or the
Playwright suite (code_check_frontend.yml): npm run test:cip179 and npm run
test:governance-action-aggregates, from tests/govtool-frontend/playwright after
npm ci here and npm ci --ignore-scripts plus npx playwright install --with-deps
chromium there. Each starts its own Vite dev server from this folder and mocks
the backend. test_storybook.yml builds Storybook and runs the play functions in
src/stories; give a new reusable component a story there.

## Imports and barrels

tsconfig maps @atoms, @molecules, @organisms, @hooks, @consts, @context, @models,
@services, @utils, @pages and @mock to that folder's index.ts, and Vite maps them to the
folder. So a new file must be exported from its barrel before it can be imported
by alias, and a deep alias such as @hooks/mutations builds under Vite but fails
tsc; use @/hooks/mutations. Paths without an alias (types, config, cip179,
pdf-ui, theme, i18n) are imported through @/.

Tests mock whole barrels with vi.mock factories (src/context/wallet.test.tsx,
GovernanceActionVoting.test.tsx). A module that starts importing a new symbol
from a mocked barrel makes those tests throw No "x" export is defined on the
mock, until the factory provides it.

Only path for each concern: env through env in src/config/env.ts; copy through
src/i18n/locales/en.json, the only locale, with no check for missing keys (outside
components, I18n.t as consts/governanceAction/fields.ts does); feature gating
through useFeatureFlag; chain writes through useCardano.

## Reading from the backend

Copy getGovernanceActionRecord (src/services/requests/governanceActions.ts) and
useGetGovernanceActionRecordQuery:

1. Response type in src/models, exported from its index.ts.
2. Request in src/services/requests, exported from requests/index.ts.
3. Key in src/consts/queryKeys.ts.
4. Hook in src/hooks/queries, exported from its index.ts.

Pick the Axios instance on purpose: API carries the 500 redirect
(govtool/AGENTS.md, Frontend and backend), and GovernanceActionsAPI uses the
same base URL without it. To keep one API call on the page, pass
validateStatus: () => true and check the status yourself, as
getSystemFeatures.ts does. The live list (/proposal/list) and the DRep list
(/drep/list) read through GovernanceActionsAPI: Home, /activity and the
directory show their failure as LoadFailed or "—" instead of leaving the page.
A governance action card takes its tallies and status from its list row,
never one record read per card: voteAggregates on /proposal/list rows,
vote_aggregates on /governance-actions rows and status on /drep/getVotes rows.
No backend sends those list-row fields yet (only a /governance-actions detail
has vote_aggregates and status), so until the backend change lands a card's
tallies read "—", an Outcomes card shows none, and a decided action on the
Voted on tab reads live until its expiry epoch starts, then closed. Voting
closes at the start of expiryEpochNo, which is the expiryDate, so the last
voting epoch is the one before it (governanceActionFormat.ts lastVotingEpoch). An
action's details page reads its record once for the status
(GovernanceActionDetailsCard), so it offers no vote form on a decided action.

main.tsx turns off refetchOnMount and refetchOnWindowFocus, so a remount never
refreshes data: every value a query depends on belongs in its queryKey.

After a transaction, context/pendingTransaction/utils.tsx invalidates by key
prefix [key, transactionHash]. A query that must refresh after a transaction
keeps the pending transaction hash second in its key and its own arguments after
it; see useGetVoterInfo in hooks/queries/useGetVoterInfoQuery.ts, which keeps
the same wallet's voter while the new key loads so a page following its
transaction does not drop back to a spinner. A DRep profile update has no
result to wait for: on confirmation refetchData invalidates the voter info and
every DRep list, whatever page is open.

At boot appContext.tsx reads /system/features; nothing reads
/system/capabilities. Feature gates fail open: a misspelt id, a failed request
or a loading state all show the feature.

The API instance sends only a 500 to the error page, so a 501, 503 or timeout
reaches the page. A list or page whose read failed with nothing loaded shows
LoadFailed (hasLoadFailed in utils/loadFailed.ts) rather than its empty state,
and a figure the backend could not read shows as "—" (adaOrUnknown in
utils/adaFormat.ts), never as the 0 the ada formatters return for a missing
value.

## Environment variables

A new VITE_ variable goes in .env.example, src/config/env.ts, the window.__ENV__
block in docker-entrypoint.sh, and docker/swarm-stack/docker-stack.yml, plus
govtool/docker-compose.fixture.yml, govtool/docker-compose.koios.yml and
tests/devnet/docker-compose.yml when those stacks need a value.
docker/docker-compose.yaml reads the frontend's .env through env_file. Miss the
entrypoint and the published image never gets the variable, while npm run dev,
the fixture stack's dev server and an image built from a checkout (which bakes
in the local .env) all still have it.

Container-only settings (TRUSTED_PROXY_CIDRS, REAL_IP_HEADER, UMAMI_*,
SEO_BACKEND_URL, SITE_URL, SEO_NOINDEX) are read by docker-entrypoint.sh for
nginx and never go through env.ts.

Page tags come from the server, not the app: nginx fills index.html's two SSI
includes (head tags, and a text summary inside #root that React replaces, which
index.html's styles show as a loading screen with the logo and the app's
spinner) from the backend's /seo routes at SEO_BACKEND_URL (a direct, internal
address: the backend refuses calls that came through a proxy, and nginx strips
the gateway's X-Forwarded-* headers before calling it), with index.html's own
seo_head_default block as the fallback, and proxies /sitemap.xml and the /og/
preview cards to it. SITE_URL fills the default og:image and robots.txt's
Sitemap line; SEO_NOINDEX=true adds X-Robots-Tag: noindex everywhere, for test
sites: nginx sends it from $seo_robots_tag, and a location with its own
add_header must repeat that line, since its add_header drops the server's. A
precompressed index.html (.br, .gz) would bypass SSI, so the entrypoint deletes
them. On first load usePageMeta leaves the server's tags alone; after in-app
navigation it updates the data-seo title, description and canonical in place. Do
not render <title> or <meta> through React: it adds a second set. nginx also
answers the URLs from before /actions with a 301 to the new route names
(nginx.conf, mirroring LEGACY_PATH_SEGMENTS), so a new legacy segment there
needs a location too. Each target starts with a fixed segment: a capture at the
start of a Location (as a /connected rule would have) lets
/connected/%5Cevil.example redirect off the site, so /connected is left to the
app. scripts/check-seo-nginx.sh checks all of this in Docker.

getEnv reads runtimeEnv[key] || import.meta.env[key], so any falsy runtime
value ("", false, 0) falls back to the build-time value; only
VITE_IS_CIP179_ENABLED honours a runtime false. It then treats blank and literal
"$VITE_X" values as unset and passes other non-strings through, so flags
compare === "true" || === true, as featureFlag.tsx does.

A new flag goes in FeatureFlagContextType, the createContext default and the
value useMemo with its dependency array, all in src/context/featureFlag.tsx. A
deploy toggle reads a VITE_IS_X_ENABLED variable; a protocol-phase toggle is a
useCallback over isInBootstrapPhase or isFullGovernance, as
areDRepVoteTotalsDisplayed is.

Values that trip people:
VITE_IS_DEV: any non-empty value, "false" included, turns on dev behaviour and
skips the maintenance check.
VITE_IS_CIP179_ENABLED: on when unset, off for any value other than true. The
surveys also hide when the backend lists survey.linkedVoting as unavailable.
VITE_IS_PROPOSAL_DISCUSSION_FORUM_ENABLED: gates only the forum and needs a
non-empty VITE_PDF_API_URL too. The budget archive uses neither.

Production builds drop every console call, warn and error included
(drop_console in vite.config.ts), so console output is not a production
diagnostic; Sentry is.

## Routes and pages

"Connected" means localStorage holds wallet_data_stake_key and wallet_data_name
(utils/checkIsWalletConnected.ts). The Playwright wallet
(tests/govtool-frontend/playwright/lib/wallet/pageWallet.ts) and the CIP-179
fixtures (tests/govtool-frontend/playwright/tests/cip179/fixtures.ts) seed the
same keys, so renaming one breaks the E2E suite and the CIP-179 check.

Every page has one URL, with or without a wallet; there is no "/connected"
path. App.tsx lists the pages that have both layouts once, in
walletOptionalRoutes, and mounts them inside the Dashboard route or on their
own as useIsWalletConnected says: a wallet is enabled, or a saved one is still
reconnecting. Pages that pick their own chrome (the forum, budget archive and
history) use the same hook. Every other page needs a wallet; the rule is
utils/walletOnlyPath.ts (/dashboard, …/new and /my/… except /my/votes).

URLs name resources: an action is /actions/gov_action1… (its CIP-129 id;
build it with getGovActionCIP129Id or getGovActionPath, read it with
parseGovActionCIP129Id), a type's list is /actions?type=…, and intents are
/actions/new, /proposals/new or under /my.

Old URLs (underscores, /connected, /actions/category/…, txHash#index, in any
letter case) and an action's CIP-129 id in hex are rewritten by
utils/getCurrentUrl.ts before any route renders. A new form of id there also goes
in the backend's src/seo/routes.ts, or its links get no title or preview card.
Only route names are renamed: a renamed first segment goes in
LEGACY_PATH_SEGMENTS and a renamed second one in LEGACY_CHILD_SEGMENTS, both in
src/consts/paths.ts.

Wallet flows (creating an action, registering, retiring, editing DRep info)
are top-level routes that redirect from a useEffect when no wallet is
connected; copy CreateGovernanceAction.tsx. Choosing a stake key
(/my/stake-key) has no such redirect: App.tsx sends it home only when a saved
wallet fails to reconnect. The dashboard pages (/dashboard and the
notification pages) sit inside the Dashboard route instead. Its layout
redirects only /dashboard; the notification pages redirect themselves
(useWalletRequired in pages/Notifications.tsx).

A new page touches src/consts/paths.ts, src/pages/index.ts, App.tsx
(walletOptionalRoutes when it has both layouts), utils/getPageTitle.ts and
en.json. It also needs NAV_ITEMS and CONNECTED_NAV_ITEMS in
src/consts/navItems.tsx when it is in the nav. The redesigned Dashboard layout
has no page title of its own, so nothing else names a page.

Home's news section (organisms/Home/HomeNews, between Outcomes and the FAQ)
lists the newsletter's four latest posts from its Ghost Content API, links to
the newsletter site for the rest, and holds the newsletter sign-up, which left
the footer. Both talk to newsletter.gov.tools directly
(services/requests/newsletter.ts, consts/links.ts NEWSLETTER): the Content API
key is Ghost's public read-only one, and signing up asks Ghost to email a
confirmation link, as its own portal does. Tests that render Home mock
useNewsletterPosts, so no test reaches that site.

Public pages and the connected Dashboard layout share one frame: TopNav (logo,
nav, Connect Wallet or the wallet menu that holds disconnect-button), the page,
Footer. Below 1024px the nav moves into the mobile drawer. Governance Actions is
one nav link; its three destinations are the Proposed, Live Voting and Outcomes
tabs (organisms/GovernanceActionsTabs.tsx), which reuse the old dropdown's test
ids, public or connected. Governance Activity (/activity, pages/GovernanceActivity.tsx,
organisms/GovernanceActivity/) is one public URL for everyone, mounted outside
the Dashboard route like Home, built from the
live list and the newest decided actions. FAQ is a footer link (faqs-link).

TopNav's search button (organisms/GlobalSearch, Ctrl+K or ⌘K) opens one dialog
over six result types: live actions (/proposal/list), DReps (/drep/list,
listed), forum proposals (the forum backend, only while the forum flag is on),
outcomes (/governance-actions), a pasted address (its stake part through
/account and the ada-holder routes) and a $handle (handle.me, only for a query
that starts with $, since the lookup sends the text there). Its reads use
GovernanceActionsAPI, so a failure stays in the dialog. The forum query (utils/globalSearch.ts) must stay
within the forum backend's PROPOSALS_ALLOWLIST. The button is hidden inside
wallet flows.

Notifications (organisms/Notifications, hooks/useNotifications.ts) have two
modes behind one hook. GET /notifications/config answering version 1 means a
notifications service runs (docs/api/notifications.md): the hook signs in with
the wallet's signData and reads the service. Anything else (404 today) means
local mode: utils/notifications.ts derives items from the routes GovTool
already reads and keeps read state, first-seen times, the last delegation and
its recent changes, and preferences in localStorage per stake key. Both modes share the model in models/notifications.ts
(kind plus data, copy in en.json), so a new kind needs the model, the
contract table and notificationContent.ts. The bell renders only for connected
wallets outside wallet flows; tests that render a connected TopNav stub it,
since it needs a QueryClient. The Notification Center and its preferences
(/my/notifications, /my/notifications/preferences) are wallet-only pages
inside the Dashboard route.

A DRep directory card (organisms/DRepCard) reads nothing per card but its
delegators (useDRepCardStats): participation needs that DRep's votes and every
/governance-actions row, so only the DRep's own dashboard shows it.
Delegators come from the row's delegatorCount (db-sync and Koios fill it), else
the delegators route once drep.delegatorList is served; with neither, the
registration date stands in.
Its menu's View Voting History opens the profile at #voting-history, which
DRepDetailsCard scrolls to. Every registration date goes through
utils/drepDashboard.ts registrationDateOf: the row's registrationDate, from the
registration certificate, or undated ("—" or left out) where it is null or not
sent. Never latestRegistrationDate, which an update moves
(docs/api/drep-dashboard.md).
Participation counts from registeredEpochOf: the row's registrationEpoch, else
the registration date placed by epoch; never latestRegistrationDate. With
neither, the rate is unknown ("—"), not counted from epoch 0. Another DRep's
name, initials and bio show nowhere once its CIP-119 document failed its check
(cards, profile, breadcrumb, Home's leaderboard, search, the delegation review,
delegation history and notifications), through
hooks/queries/useDRepMetadataStatus.ts, which shares validateMetadata's cache
key and asks again after a failed request, and utils/dRepDocument.ts
trustedDRepText. Places with no skeleton while the check runs (Home's
leaderboard, search) use checkedDRepText, which shows nothing until it answers;
the bell names a DRep only after the check passed and drops a stored name once
it fails. A wallet's own dashboard still greets it by its own name.

A registered DRep's /dashboard is organisms/DRepDashboard, tabbed by the tab
query parameter; DashboardCards still builds its wallet and action cards, and
everyone else keeps the cards. Its figures come from utils/drepDashboard.ts
over the DRep's votes and every /governance-actions row. Delegators, the full
history and delegation growth read routes no backend serves yet, and the
delegation history one only db-sync serves (docs/api/drep-dashboard.md), all
behind useIsFeatureServed in hooks/queries/useDRepDashboard.ts, which fails closed,
unlike useFeatureFlag.
Its story seeds the query cache, since the dashboard needs a wallet.
A wallet that retired as a DRep, and is neither a DRep nor a direct voter now,
gets RetiredDRepDashboard instead (utils/drepDashboard.ts isRetiredDRep). Which
role a wallet held comes from lastRole, never the was* flags alone: GovTool
switches between DRep and direct voter with an update certificate, the was*
flags read only the latest registration certificate, and the anchor in force,
which survives retirement, is what makes a registration a DRep. Retiring needs both
acknowledgements ticked (retirement-ack-voting, retirement-ack-deposit) before
continue-retirement-button enables; the Playwright retirement specs tick them.

Creating a governance action (pages/CreateGovernanceAction.tsx) is six steps in
CenteredBoxPageWrapper's frameless mode, built from
organisms/CreateGovernanceActionSteps/parts.tsx. The CIP-179 suite drives it by
continue-button, the ${type}-radio cards, the fields' name attributes,
storing-information-checkbox and metadata-download-button, so keep those.

Wallet flows sit in CenteredBoxPageWrapper. Its onClickBackToDashboard runs
the back link and also guards TopNav's logo and links, which pass the chosen
link's path. Every flow passes it, even one with nothing to lose: without it
TopNav shows search, the bell and the profile menu, which no flow shows. A
metadata check's error modals (consts/externalDataModalConfig.ts) say "Cancel
Registration", so a flow other than registration sets its own cancelText.
Leave a flow's form once its transaction is submitted, not from the success
dialog's button: the close button, Escape and a click outside close that dialog
without telling the page, whose form could then submit again. Editing DRep info
still leaves only from the button; a repeat there costs a fee, not a deposit.
The wallet can answer after the user left the step, the page or the form, so the
create form's submission is kept above them, in
context/governanceActionSubmission.tsx: compare formId before acting on "the"
form, since the page can hold another action's by then. The forum's submissions
go through src/pdf-ui/lib/submission.js, which keeps the transaction in
localStorage until the forum has recorded it; show a proposal through its
withSubmission wherever it can be edited or submitted.
Editing DRep info (pages/EditDRepMetadata.tsx) hides the back
link (hideBackLink). It asks before leaving only when the form is dirty; the
form resets to the current profile when it loads, so unchanged means clean.
It then goes to that path, or back, or to the dashboard when the page was
opened directly.

Connecting goes through organisms/Modal/ChooseWalletModal and
molecules/WalletOption: wallet.tsx's enable wrapper still opens its own modals,
and WalletOption replaces them once enable settles with the walletConnection
modal (organisms/WalletConnect: checking then a summary, or the failure read
from the error text by utils/walletConnect.ts). The wrapper also reports each
failure to Sentry unless isExpectedWalletError says it is the user's choice or
their wallet's state, so callers catch the rejection and report nothing. Its
close button keeps
confirm-modal-button, which the E2E login clicks (with several stake keys it
waits for /my/stake-key instead, then dismisses the modal Continue opens); Disconnect opens the
disconnectWallet modal (confirm-disconnect-button). The avatar opens the profile
popup (organisms/ProfileMenu) and the wallet pill the wallet popup
(organisms/ConnectedWalletCard, also in the phone drawer); there is no /profile
page. View Profile and the connection summary open the profile popup through
utils/profileMenu.ts, or go to the dashboard where no avatar is shown (phones).
Switch wallet disconnects, reloads and then reopens the wallet chooser
(hooks/useConnectedWallet.ts): several queries are keyed without the stake key,
so only a reload drops the old wallet's data, and enable does nothing while a
wallet is enabled. disconnectWallet (context/wallet.tsx) also clears the
browser storage tied to a wallet (the notification stores, the DRep welcome
flag and recent searches), unless called with keepStorage: a failed connection
and the listener for another tab's disconnect keep it, since the user did not
disconnect here. Those stores are listed by prefix in utils/walletStorage.ts; a
new store of that kind takes its prefix from there and a row in the privacy
policy's storage table (docs/docs/legal/privacy-policy.md).

Nothing loads from another host before the user asks for something from it:
mapDtoToDrep requests no DRep image (a page that shows one loads it from
imageUrl), drepSearchPhraseProcessor asks handle.me nothing about a phrase that
starts with "drep" in any case, every react-markdown use renders images through
atoms/MarkdownImage, which loads an address once it is pressed and keeps it
loaded until the page reloads (MarkdownImage.test.tsx fails on a file that
imports react-markdown without it; utils/markdownLinkedImages.ts keeps a linked
image's button out of its link; the forum's text goes through pdf-ui
lib/markdownRenderer.jsx), and Chatwoot's SDK loads on the
first Feedback click (context/chatwootContext.tsx). A new request to another
host also goes in the privacy policy's third-party content.

Each page has one main landmark, which TopNav's skip link focuses: public page
shells pass component="main" to PageContainer (or a Box), while the Dashboard
layout wraps its outlet in main, so a page rendered inside Dashboard must not
add another. A filter sidebar renders once per breakpoint (the phone panel or
the desktop column), never both, because Playwright's strict getByTestId fails
on a duplicated row id.

## Design system

The redesign's values live in src/consts/designTokens.ts (colour scales ds.*,
RADIUS, SHADOWS, FONT_FAMILY, PILL_TONES) and feed src/theme.ts; text colours
must reach 4.5:1 on their background (designTokens.test.ts pins the pairs the
design gets wrong: orange text uses 700, or 750 on the nav's orange tint, and
green or amber text uses 700, never 600); the palette
exposes them as theme.palette.ds, and the older palette keys keep their names
with the new values. The type scale is src/consts/typography.ts, used by the
Typography atom: the Figma names (paragraphSM, tagline...) plus the old names
mapped to the nearest size. Geist and Geist Mono are self-hosted through
src/fonts.ts; the app loads nothing from Google Fonts. The standalone
maintenance page (maintenance-page/index.html) still loads Poppins from there. Icons come from lucide-react, pinned to
an exact version. Rebuilt pages sit in the PageContainer atom (1180px). The
governance action lists share GovernanceActionsHeader (title, Create Governance
Action, tabs) and a search, sort and filter-sidebar frame:
GovernanceActionsListLayout for Live Voting, GovernanceActionHistorySearchFiltersSortBar
for Outcomes, whose state lives in the URL (its status filter draws
FilterSidebar's checkbox rows). An outcome's page is organisms/OutcomeDetails:
tabs in ?tab= (the action's CIP-129 id is the last path segment); each
role section keeps the ${prefix}-voting-results-data and ${title}-expand-button
ids and the Overall Outcome rows the ${prefix}-voting-results-indicator ids,
which test:governance-action-aggregates reads. See all data is a modal dialog in
a portal (in place, MUI would hide it from screen readers), so read its
${title}-*-votes ids from the page, not the section. The page shows nothing from
an anchored document that failed its check (utils/outcomeDetails.ts
outcomeContent): the backend returns the body with an INVALID_HASH status. The
Outcomes type rows show short names but keep the long names in their row ids
(FilterSidebar testLabel), which the E2E filter specs click. The forum's
Proposed list copies that frame inside pdf-ui. The header's four figures (GovernanceActionsStats)
come from every /governance-actions row and the live list. On the Proposed tab
the header's button and notice come from useProposeHeaderControls: GovTool
knows the wallet, and pdf-ui reports the forum sign-in through the App prop
onProposeStateChange (pdf-ui lib/proposeState.js). Import
tokens from @/consts/designTokens rather than @consts in components that tests
render with a mocked @consts barrel. Toasts (context/snackbar.tsx) are a compact
pill in success 700, warning 700 or error 600 (white text at 4.5:1) with a
countdown bar; keep their alert-${severity} test ids and plain message text,
which the E2E helpers read.

## Transactions

src/context/wallet.tsx is the chain-write boundary, and it moves real ada. The
builders return a certificate, vote or proposal builder; the caller passes it to
buildSignSubmitConwayCertTx, which owns UTxO selection, signing, submission and
pending-transaction registration.

Traps:
buildSignSubmitConwayCertTx returns undefined, with no error, while another
transaction is pending, though its type says Promise<string>. Check for
undefined. It throws when given no certificate, vote or proposal builder, and
the governance action builders throw when they cannot make the proposal, so a
failed builder never reaches the wallet. CSL copies what a builder hands it, so
resolve everything asynchronous before building: an unawaited callback fills an
object the proposal no longer uses.
A parameter change, hard fork, constitution, committee change or no confidence
has to name the last enacted action of its lineage (or one still open), or the
ledger refuses it; committee changes and no confidence share a lineage. The
create form reads the last enacted one from /proposal/enacted-details for those
two (useCreateGovernanceActionForm.ts readPrevGovernanceAction) and asks the
user for the rest; the forum reads it for every type.
Committee members are named by their CIP-129 cold credential ID (cc_cold1z…,
utils/coldCredential.ts), never a bare hash or an older ID: only its header byte
tells a key from a script, and the mainnet committee has both.
Their expiry epoch is checked against the current one in the form and again at
submission, with refreshEpochParams (appContext.tsx): epochParams is read once,
as the app loads, and a tab can stay open past the epoch.
The context default is {}, so a component outside CardanoProvider fails with "x
is not a function" rather than a provider error. Consume it through useCardano.
pdf-ui calls builders by name through its walletAPI prop, and nothing
type-checks those calls.

A new builder goes in CardanoContextType, the provider value and its dependency
array. A new transaction type also goes in context/pendingTransaction/types.ts,
usePendingTransaction.ts, pendingTransaction/utils.tsx (getDesiredResult,
getQueryKey, refetchData) and the alerts.<type> strings in en.json.

Registering as a DRep ends on a fifth step, Confirm
(organisms/RegisterAsDRepSteps/RegistrationConfirmation): it follows the
submitted registration through the voter info entry keyed by its transaction,
as the delegation dialog does, and shows waiting, taking longer, "You're now a
DRep" or not confirmed (utils/registrationProgress.ts). Registering as a direct
voter does the same in organisms/DirectVoterRegistrationDialog. Both pages skip
their "already registered" screen while they follow their own registration,
since the voter info flips mid-way. The waiting states keep the ids the E2E
specs read (governance-action-submitted-modal for a DRep,
registration-transaction-submitted-modal for a direct voter) and every state
keeps confirm-modal-button, which goes to the dashboard.

Delegating to a DRep goes through organisms/DelegationReviewDialog: it calls
useDelegateTodRep's delegate on "Continue to wallet", then follows
pendingTransaction.delegate and reads the delegation query entry keyed by that
transaction to tell confirmed from not confirmed. The Abstain and No Confidence
options still call delegate directly. delegate takes the DRep's hash (drepId,
which also keys the pending transaction) and the row's isScriptBased: a key DRep
and a script DRep can share a hash, and without the flag the certificate names
the key DRep.

On chain a treasury action holds one amount per reward account, and CSL's
TreasuryWithdrawals.insert replaces it, so the treasury builder adds up a
repeated address. The forum's forms refuse one, but proposals saved before that
check can hold it. pdf-ui lib/withdrawals.js reads every withdrawal error from
the rows, for the fields and for both dialogs' buttons; do not keep errors in
state as the user types, which leaves a loaded draft unchecked.

The guardrail script, its redeemers and collateral are per transaction, but held
in refs that outlive a builder call: the treasury and parameter change builders
clear them first, and the next buildSignSubmitConwayCertTx call takes and clears
them whatever its outcome, so submit either proposal before any other
transaction. A builder whose action carries the script's policy hash does the
same, and sets isGuardrailScriptUsed just before addVotingProposalToBuilder,
which otherwise adds the proposal without the script, and CSL throws.
The script's execution budget depends on the action, so each builder passes its
own from src/consts/guardrailScript.ts; one that is too small builds and signs,
and only the ledger rejects it. Both read the constitution's script first
(getGuardrailScript) and throw when that read fails, rather than guess.

wallet.test.tsx covers vote and certificate submission and some of the governance
action builders (its test names say which). Check the others on tests/devnet,
whose constitution names no guardrail script.

## pdf-ui

src/pdf-ui is vendored plain JavaScript with two entry points. App.jsx is the
proposal discussion forum, lazy-loaded at /proposals only when the
forum flag is on; it talks to govtool/govtool-pdf-backend through
VITE_PDF_API_URL. BudgetArchiveApp.jsx is the read-only 2025 budget proposals
archive, lazy-loaded by pages/BudgetProposalsArchive.tsx at /budget with no
flag.

Lint skips its .js and .jsx (--ext ts,tsx), and tsc compiles them without
type-checking (allowJs, no checkJs). App.d.ts and BudgetArchiveApp.d.ts type
their props by hand, and nothing checks them against the .jsx. pdf-ui imports
GovTool internals: @atoms, @molecules, @consts, @/theme, @/consts/colors,
@/consts/icons and others. Renaming any of those breaks it at runtime while tsc
and lint stay green, and vitest catches only the few paths pdf-ui's tests
import, so grep src/pdf-ui before renaming.
components/ThemeProviderWrapper/theme.test.js fails when pdf-ui uses a palette
path that src/theme.ts does not define.

A constitution proposal takes the document's hash from the forum backend's POST
/api/proxy (bodyHash), over the document's own bytes. Never hash the data it
returns, and never use createHash for a document: it hashes a JSON-LD object.
A constitution that names no guardrails script removes the one in force, so the
step names the proposal's or else the enacted constitution's, read together with
the previous action. When no constitution was enacted it asks before it submits
one without a script (lib/constitution.js has the checks its forms share).

The forum backend pins the query strings the forum sends, in its SPEC.md
appendix, its *.allowlists.ts files and test/helpers/pdf-ui-corpus.ts. They are
built in lib/api.js, lib/proposalList.js (the proposals list: one request across
the chosen types) and components such as ProposalsList (now only the unfinished
drafts) and CommentCard; changing a proposal, comment or poll query means
changing all of them.

The budget archive never calls the forum backend: its E2E spec fails on any
budget-discussion API request, and the shared CommentCard stays off the forum API only while the
caller passes archivedReplies. Its data, public/budget-proposals-2025, was
written once by scripts/split-bd-archive.mjs from a forum export that is not in
this repository; the script strips creators' credentials, so any new export goes
through it. The path is hard-coded in lib/budgetArchive.js, nginx.conf (404 for
a missing file, 30-day cache), the split script and
tests/govtool-frontend/playwright/lib/pages/budgetDiscussionPage.ts.

A forum proposal's page (pages/ProposedGovernanceActions/SingleGovernanceAction)
follows OutcomeDetails: it imports Card, CardTitle, MonoTag and HEADER_TINTS from
organisms/OutcomeDetails/parts and shares through ShareDialog (kind proposal).
detailsState.js decides which side card shows; the forum E2E specs read the
page's ids, and copy-link-text appears beside the share button for two seconds
after a copy, as spec 8E expects.

The forum's access JWT sits in sessionStorage (pdfUserJwt), one per tab.
context/context.jsx restores a tab that has none from the forum's refresh
cookie once the wallet is ready (helpers.js restoreSessionFromCookie) and keeps
the JWT only for that wallet's stake key, since the cookie holds whichever
account signed in last. The forum has no logout route, so a disconnect clears
only the tab's JWT.

Keep its four-space, single-quote style. lib/markdownRenderer.jsx renders raw
HTML from user content; do not copy that into GovTool code.

## Tests

Tests sit next to their source, except in src/utils/tests, src/pdf-ui/lib/tests
and src/pdf-ui/context/tests. Good examples: useGetVoterInfoQuery.test.tsx,
getSystemFeatures.test.ts, GovernanceActionVoting.test.tsx. jsdom by default; a
file that needs WebCrypto opts into node with a @vitest-environment node comment,
as validateSignature.node.test.ts does.

## Lint

--max-warnings 0 with --report-unused-disable-directives: a warning or a stale
eslint-disable comment fails. Easy to hit: console other than warn and error, a
function declaration for a component (arrow functions only), JSX in a .ts file,
a devDependency imported outside *.test.* and *.stories.*, and Airbnb's bans on
for...of and await in a loop. The React and CSS conventions lint does not check
are in docs/docs/developers/style-guides.

## Dependencies

postinstall runs patch-package. The only patch renames .js files to .jsx in
@intersect.mbo/intersectmbo.org-icons-set and its filename carries version
1.1.1, so bumping that package means regenerating the patch.
