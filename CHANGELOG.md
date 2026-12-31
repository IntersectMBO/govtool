# GovTool Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- An account menu on the connected top navigation: the avatar opens the governance profile (the DRep name or forum handle, Direct voter and DRep roles with an Active, Inactive or Retired badge, links to the dashboard, voting activity with the actions left to vote on, proposals and the DRep history log, and logout), and the wallet pill opens the connected wallet (its name and stake address, balance and voting power, switch wallet, View Profile and Disconnect). Connecting a wallet now shows what is happening: the supported wallets (or the ones to install when none is found), waiting for approval in the wallet, checking the wallet and a connection summary, and a clear reason when it fails (wrong network, declined, unsupported wallet, or the wallet's own message); choosing among several stake keys shows each one's voting power, and disconnecting asks first
- A dashboard for registered DReps with Overview, Governance, Discussions, Activity Report and History Log tabs: the DRep's profile, identity and recent votes; every vote with its outcome and rationale, CSV export, submitted proposals, delegators and the wallet's own delegation; forum threads the DRep commented on; participation, response time, a voting streak, a daily voting calendar, votes by category and per epoch; and the DRep's on-chain history. Delegators, the full history, delegation history, delegation growth and submitted proposals appear once the backend serves them (`docs/api/drep-dashboard.md`)
- Notifications for connected wallets: a bell with an unread count and a popover, a Notification Center (`/my/notifications`) with filters, read state and day groups, and notification preferences (`/my/notifications/preferences`). Until a notifications service runs they are worked out in the browser from on-chain data (the delegated DRep retiring or going inactive, delegation changes, outcomes of actions voted on, unvoted actions closing soon, a weekly digest of new actions) and kept per browser; `docs/api/notifications.md` is the contract a service implements to take over, email included
- A global search in the top navigation (the search button, or Ctrl+K / ⌘K): one dialog finds live governance actions, DReps, forum proposals (where the forum is on) and outcomes by keyword or id, shows a pasted stake or payment address's registration, delegation and voting power, and looks up an ADA handle; recent searches stay in the browser
- A Governance Activity page (`/activity`, in the top navigation): counts of open actions, deadlines in the next 7 days and the past 30 days' ratifications and enactments, the stages an action moves through, a feed of actions opening for voting and being decided, the latest ratifications with each voter group's yes share, and a searchable, filterable list of live actions with their deadlines
- Once a develop build's images are on GHCR, CI asks the GitOps repository (the `k8s-dev` environment's `GOVTOOL_ARGO_REPO` variable) to deploy that commit to k8s.dev.gov.tools
- `GET /drep/list` rows carry `delegatorCount`, the DRep's current delegators, from db-sync or Koios (null under Blockfrost and the fixture)
- Proposal drafts can be deleted from the drafts list when proposing a governance action, after a confirmation; a draft that holds unpublished changes to a published proposal says it can't be deleted on its own, since deleting it would delete the published proposal [Issue 1467](https://github.com/IntersectMBO/govtool/issues/1467)
- A governance action submitted from the proposal discussion forum lists its forum discussion as the first reference in its metadata ("Proposal discussion"), so voters can see it was discussed off chain [Issue 1590](https://github.com/IntersectMBO/govtool/issues/1590)
- Shared links and search results show each page's own title, description and preview image: nginx includes the page's tags from the backend's new /seo routes, which also draw a preview card per governance action, DRep and forum proposal and serve a sitemap; robots.txt names it, and SEO_NOINDEX keeps test sites out of search results ([#1410](https://github.com/IntersectMBO/govtool/issues/1410))
- `GET /drep/list` rows carry `registrationDate`, `registrationTxHash` and `registrationEpoch`: the time, transaction and epoch of the DRep's latest registration certificate, which a profile update does not move
- Pull requests get a Betterleaks secret scan of their commits, a dependency review that fails on high or critical vulnerabilities, and a report-only OSV-Scanner vulnerability scan
- `GET /account/{stakeKey}/delegation-history` lists an account's governance delegation certificates, newest first (the newest may no longer stand; the current delegation stays `/ada-holder/get-current-delegation`) with pages counted from 1 (`page=0` and `pageSize=0` answer 400) and at most 1,000 certificates read per account (more answers 422), and `account.delegationHistory` is served wherever the chain-data provider has the history (db-sync; not Koios, Blockfrost or the fixture) [Issue 1658](https://github.com/IntersectMBO/govtool/issues/1658)
- The DRep directory sorts by number of delegators (`GET /drep/list?sort=Delegators`, most first), offered by `/system/features` only where the provider counts delegators (db-sync and Koios) [Issue 1991](https://github.com/IntersectMBO/govtool/issues/1991)

### Changed

- While the app loads, a page shows the GovTool logo, its title and summary, and a spinner instead of unstyled text; a fast load never shows it ([#1410](https://github.com/IntersectMBO/govtool/issues/1410))
- docs.gov.tools page URLs end with a slash, as GitHub Pages serves them, so its sitemap, canonical and internal links no longer redirect; pages carry a preview image, titles read "Cardano GovTool Docs", the key guides have search descriptions, and links into gov.tools use its current URLs
- Frontend URLs name resources and are the same with or without a wallet: /dreps/:id, /actions/:id (the CIP-129 gov_action1… id), /actions?type=…, /actions/history/:id, /actions/new, /proposals, /proposals/new, /budget and /my/... for the wallet's own role (/my/drep/register, /my/votes); /connected is gone, and every old URL redirects to its new one
- The Outcomes pages follow the new design: the status filter comes first with checkboxes, the type filter shows a count per type, and an action's page has a header with each group's verdict and the action's status, Overview, Discussions, Votes and Activity tabs, a votes card with each group's threshold, a See all data table and the overall outcome, and an Action Information card. The list of individual votes waits for a backend route that serves an action's votes
- Share buttons on outcomes, live governance actions and forum proposals open the DRep share dialog, worded for what is shared, and an outcome's More menu copies the governance action ID, the CIP-129 ID and each receiving address
- DRep directory cards show each DRep's delegator count where the backend serves it (participation shows on the DRep's own dashboard, not on cards), and their menu delegates, opens the profile or its voting history and copies the DRep ID or the legacy CIP-105 ID
- Home lists the newsletter's four latest posts, with a link to the rest, and its sign-up form, which moved there from the footer
- Toast messages (Wallet connected, Copied to clipboard, transaction results) are a compact pill with an icon, a close button and a countdown bar, in colours that keep their text readable
- Registering as a DRep ends on a Confirm step that follows the transaction and shows "You're now a DRep" with your DRep ID once Cardano confirms it, and registering as a direct voter follows it in a dialog that ends with "You're registered as a Direct Voter"
- A proposal discussion's page follows the governance action pages: breadcrumb, type and status, the share dialog, a dates row, reasoning, details and links cards, and side cards for submitting or voting, sentiment and the proposal's information
- The dashboard's Useful Links line up with the cards in its main column, and a DRep's representation card shows its voting power as a small bar chart (the last six epochs once the backend serves the history)
- The proposal discussion list follows the new design: search and a date range above, an action type sidebar with counts beside a single list of proposal rows (type and status, date, share, title, abstract, proposer, comments and support) with numbered pages, instead of one carousel per type with Show all
- The governance action pages show Total Actions, Voting Now, Expiring Soon and Enacted under the title, and the Proposed tab's header holds Propose a Governance Action with a notice saying what proposing still needs (connect a wallet, sign in to the forum or create a display name), replacing the forum's own propose button
- Creating a governance action names the types as the forum does (Treasury requests, Updates to the Constitution, Motion of No Confidence) in the design's order
- Creating a governance action follows the new design step by step: an acknowledgement with the deposit, a searchable action type picker, the details in Identity, About, Address or action details, Linked survey and Links cards, a review, and a confirm step with the metadata file, the deposit, the network and the connected wallet; a declined or failed signature now offers Try again, and an error thrown as an Error object no longer leaves the loading dialog open
- Retiring as a Direct Voter follows the new design: what retirement means and the deposit refund, a progress dialog that stays until the retirement confirms, and a confirmation banner on the dashboard; a direct voter's dashboard header offers Retire as Direct Voter
- The connected top navigation shows a profile avatar instead of the voting power chip, the wallet pill and dashboard wallet card show the stake address as stake1… and the card shows the connected wallet's own icon; the Become a DRep, Reactivate and Retire as DRep buttons lose a stray blue edge
- Retiring as a DRep asks the DRep to acknowledge what retirement means before signing, then follows the transaction in a progress dialog until it confirms; a retired DRep's dashboard shows the retired status, the previous profile, a tenure summary and archived votes with a way to reactivate; registering again starts from a "Register as a DRep again" page, and a registration the wallet did not complete can be retried. The DRep dashboard's share button opens a share dialog with the public profile link and X, LinkedIn, Facebook and email links
- The frontend and docs images use nginx 1.30 instead of 1.28; the devnet's prebuilt frontend image follows
- The frontend's shell follows the new design: Geist type self-hosted instead of Poppins from Google Fonts, the new colour scale and shared components, a top navigation for every page (with a wallet menu once connected) in place of the connected sidebar, Proposed, Live Voting and Outcomes tabs on the governance action lists, and a new footer
- The governance action pages follow the new design: Live Voting as rows with DRep, SPO and CC tallies, a type filter sidebar and numbered pages; a new action details layout with vote group cards and an action information panel; Outcomes rows with type and status filters; and a "Have an idea" banner under the forum list
- The DRep directory and DRep profiles follow the new design: a card grid with status and sort controls, filter chips and a new empty state; profiles with stat cards, an identity panel, a daily voting trend and an activity table of the DRep's votes. Delegating to a DRep now shows a review of the delegation before the wallet asks to sign, and follows the transaction until Cardano confirms it
- The wallet flows (DRep registration, edit and retirement, direct voter registration and retirement, create governance action) share a new frame with the top navigation, a step indicator and one card, and leaving a flow from the navigation asks first; the connected dashboard has a welcome header, a wallet card and row-style action cards; modals follow the new design

- The redesigned pages meet WCAG AA text contrast (the active nav item, orange buttons and links, and some green labels are a shade darker), every page has a main landmark and a "Skip to main content" link, navigation regions are labelled, the dashboard's To vote and Voted on tabs work with the arrow keys, and pagination buttons are named without their arrows; leftover colours from the old palette now use the new scale

### Removed

- `govtool/govtool-metadata-service/test.txt`, an unrelated file
- `govtool/frontend/junit-report.xml` from git: test runs write it and CI regenerates it for Sonar, so it is now ignored
- The `@intersect.mbo/pdf-ui` choice in the update-intersect-package workflow: the forum UI is frontend source, not a package
- `govtool/govtool-metadata-service/deploy/docker-compose.yml`, a deploy file no longer used; GovTool runs the metadata service from `docker/swarm-stack/docker-stack.yml`
- The "Show votes" button DReps and direct voters had on a live action's page, and its dialog, which repeated the tallies the page already shows [Issue 4345](https://github.com/IntersectMBO/govtool/issues/4345)
- The proposal discussion list's likes, dislikes, comments and name sorts and its status filter; it sorts by date and lists the proposals still under discussion
- `gov-action-loader`, an old tool for submitting test governance actions that was no longer maintained, and its stack in `tests/test-infrastructure`

### Fixed

- The test metadata API returns 404 for missing files without logging each miss. Other read errors still get logged ([#4378](https://github.com/IntersectMBO/govtool/issues/4378))
- On the Outcomes page, "Oldest First" now lists actions submitted in the same epoch from earliest to latest [Issue 4391](https://github.com/IntersectMBO/govtool/issues/4391)
- The db-sync provider's DRep and pool tallies no longer hash the whole `drep_distr` table or sort every pool's updates for each epoch: those steps outgrew PostgreSQL's `work_mem` and wrote temporary files after every block
- A governance action whose transaction could not be built is no longer sent to the wallet as a transaction with no proposal in it (paying only the fee, and a stake key deposit when the key was unregistered); the form shows the builder's error instead [Issue 4332](https://github.com/IntersectMBO/govtool/issues/4332)
- A governance action reads as closed, with no vote button, from the start of its expiry epoch, when voting closes, and Home's "Ends this epoch" counts the actions whose voting closes at the end of the current epoch, with closed actions left out of its active count [Issue 4353](https://github.com/IntersectMBO/govtool/issues/4353)
- A treasury proposal that failed, or whose signing was declined, no longer leaves the guardrail script, its redeemer and collateral on the wallet's next transaction, such as a vote or a delegation, which the ledger would reject; a second treasury proposal in the same session carries only its own redeemer
- The Treasury Withdrawal form's Amount is in ada, says so, and takes at most 6 decimals; GovTool converts it to lovelace for the transaction (it went to the ledger as lovelace before, so 1000 asked for 0.001 ada) and the review step shows it with ₳ [Issue 4349](https://github.com/IntersectMBO/govtool/issues/4349)
- A treasury proposal from the discussion forum that lists the same receiving address more than once withdraws the sum of its amounts instead of only the last one. The forum's create and edit forms refuse a repeated address, an address that is not a stake address and an amount the transaction can't carry (0, a comma, more than 6 decimals), in opened drafts too, and a space around an address no longer makes the submission fail [Issue 4382](https://github.com/IntersectMBO/govtool/issues/4382)
- The Playwright specs that failed on the devnet run against develop: sorts reopen a closing menu (2K_2, 4C_2, 9C_2A), login waits for the saved wallet to reconnect (1B), the Ratified filter accepts an enacted action (9C_1A, 9C_1B), the budget archive search waits for its results (11B_1) and the vote counts read the details card (4G) [Issue 4355](https://github.com/IntersectMBO/govtool/issues/4355)
- Delegating to a script-based DRep signs a certificate for that script DRep, instead of for the key-hash DRep with the same hash [Issue 4333](https://github.com/IntersectMBO/govtool/issues/4333)
- A saved wallet that refuses to reconnect on page load (wrong network, cancelled prompt, no account set) no longer reports an error to Sentry, while an unexpected connection failure is reported from the wallet chooser too; a connection that fails on the maintenance check says why and can be tried again without a reload [Issue 1964](https://github.com/IntersectMBO/govtool/issues/1964)
- The wallet's parameter change builder attaches the guardrail script, its redeemer and collateral, as the treasury builder does, with an execution budget that covers a change to any parameter; the create governance action form still can't submit a parameter change [Issue 4376](https://github.com/IntersectMBO/govtool/issues/4376)
- A hard fork's Details tab shows the previous governance action when that action's index is 0, instead of leaving it out
- Opening another governance action from an action's page (search, a notification, back or forward) shows that action, instead of keeping the first one on screen beside the second one's vote form
- A submitted governance action's form can't send it, and pay its deposit, a second time: the create form goes to the dashboard as soon as the action is submitted, and the forum's submit form closes however its success dialog is closed. Before, closing the dialog without its button (in the forum, with Escape or a click outside) left the form ready to submit again. Nor does the create form, or the same proposal in the forum, ask the wallet again while it still waits, after leaving the step or the page and coming back [Issue 4384](https://github.com/IntersectMBO/govtool/issues/4384)
- A governance action signed after its form was left no longer replaces the form the user has opened since. Leaving the create form before the wallet is asked cancels the submission, as its dialog says, and once the wallet was asked the dialog says to decline it there too [Issue 4384](https://github.com/IntersectMBO/govtool/issues/4384)
- When the forum can't be told that a proposal was submitted, its author is told not to submit it again, and that browser shows it as submitted and tells the forum later. Before, it was offered for submission again. The forum is also asked first, so a proposal submitted or edited in another tab isn't submitted from an old page [Issue 4384](https://github.com/IntersectMBO/govtool/issues/4384)
- A transaction submitted while the browser's storage is full is no longer reported as failed [Issue 4384](https://github.com/IntersectMBO/govtool/issues/4384)
- Choosing another stake key without reloading shows that key's voting power, not the previous key's
- Wallet flow and dialog follow-ups to the redesign: a declined DRep registration's second button says it goes back to the dashboard; a returning DRep's form goes Back to "Register as a DRep again"; a direct voter retirement is confirmed once (the toast, no banner); the share dialog reports a failed copy and opens email without an empty tab; the profile and the retired dashboard label their vote count as lifetime; creating a governance action offers Edit rather than Try again when the survey link is at fault, and both when the transaction could not be built, and Try again and the metadata file's download recover from a survey check that failed as the last step opened; retirement, direct voter registration and DRep registration's loading and already registered screens hide search, the bell and the profile menu and pass nav links through like the other flows; a decided action's page no longer counts down voting; a governance action record that answers 501 is not retried; the DRep directory keeps its remembered sort and filters when entered from a DRep page opened directly; the re-register intro no longer offers the previous metadata file; /activity names the roles that vote on each opened action and lists Dropped, not Rejected; and editing a DRep profile or creating an action no longer offers "Cancel Registration" [Issue 4340](https://github.com/IntersectMBO/govtool/issues/4340)
- A forum proposal card's share menu says "Link copied" only once the browser took the copy, not when it refused it
- Submitting a forum draft that holds unpublished changes to a published proposal updates that proposal instead of creating a new one and deleting the original with its comments, votes and polls
- A Committee Change carries the members it adds and removes, scripts included (its proposals held only the new quorum); members are entered by their CIP-129 `cc_cold1z…` ID, and a wrong one is refused before the wallet is asked to sign [Issue 4373](https://github.com/IntersectMBO/govtool/issues/4373)
- A Committee Change or Motion of No Confidence made in GovTool names the last enacted committee action, without which the ledger refuses it; adding a member, removing one and changing the quorum can each be proposed alone, an expiry epoch the network would never accept is refused in the form and again at submission, by the epoch it is then, and the dialog says in plain words when the ledger refuses the previous action or the epoch [Issue 4383](https://github.com/IntersectMBO/govtool/issues/4383)
- A treasury withdrawal or parameter change is not signed when GovTool could not read whether the constitution requires the guardrails script; it says so and can be submitted again, instead of guessing [Issue 4383](https://github.com/IntersectMBO/govtool/issues/4383)
- Dependencies patched for open security advisories in cross-spawn, ws, websocket-driver, react-router, effect, glob, minimatch, terser, joi, http-proxy-middleware and fflate
- GovTool no longer contacts other hosts before the user asks: Home's DRep leaderboard and the notification bell request no DRep images, the global search sends only a `$handle` to handle.me, DRep ids are never sent to handle.me, images in a governance action's text and in the forum load only when clicked, and the support chat loads on the first Feedback click. Disconnecting or switching wallets deletes the notification, DRep welcome and recent search data kept in the browser (a connection that fails does not), and the privacy policy lists the newsletter, handle.me, DRep image hosts and this storage [Issue 4350](https://github.com/IntersectMBO/govtool/issues/4350)
- The DRep votes on a governance action no longer show negative shares and a not-voted figure above 100%. `/network/total-stake` answered 501 for every figure when the data source had no SPO stake total for the epoch, and the page then divided by minus the action's abstain stake. The db-sync and Koios providers now count a pool that db-sync leaves without a voting power, such as one that retired during the epoch, as 0 instead of dropping the SPO total; the route reports a figure it lacks as `null`; the page shows a role's amounts and says its percentages are not available while its total is unknown; and the DRep directory's Abstain and No Confidence options, which were blank, show their stake again [Issue 4321](https://github.com/IntersectMBO/govtool/issues/4321)
- The Constitutional Committee votes on a governance action no longer show a negative not-voted count at 100% and a 0% threshold while the committee size loads or cannot be loaded, and the DRep abstain figure shows a dash rather than leaving out the always-abstain stake when that is unknown [Issue 4321](https://github.com/IntersectMBO/govtool/issues/4321)
- The governance action votes say nothing about percentages while the totals load, and say why when they are missing (the totals could not be loaded, or the total stake is no larger than the stake that abstained); the totals and the committee size load in parallel, and the committee votes are gated on the backend's `dashboard.metrics` feature, which exists, instead of an id that matched nothing [Issue 4321](https://github.com/IntersectMBO/govtool/issues/4321)
- The DRep dashboard's epoch table rates each epoch by the actions open in it that the DRep had voted on by its end, so a DRep who voted on every open action reads 100% instead of 0% in the epochs it cast no vote; a changed vote counts from the epoch of the change, since only the latest vote is served [Issue 4354](https://github.com/IntersectMBO/govtool/issues/4354)
- The dashboard, its voting power chip, the DRep directory and its cards, and a DRep's page show a voting power the backend could not read, or one a DRep has no figure for in the newest snapshot, as "—" instead of ₳0, and no longer wait for it forever; the frontend no longer retries a 501, which only kept a spinner up for about 7 seconds [Issue 4321](https://github.com/IntersectMBO/govtool/issues/4321)
- A DRep, direct voter or governance action deposit the backend does not know shows as "—" instead of 0 ada when registering as a DRep or direct voter, creating a governance action, in the insufficient-balance message, and in the DRep and direct voter retirement texts [Issue 4321](https://github.com/IntersectMBO/govtool/issues/4321)
- `/network/metrics` answers `null` instead of 0 for a counter it does not have: the five no data source owns, the DRep counts and governance action total when the provider omits them, and the DRep stake total when it is missing [Issue 4321](https://github.com/IntersectMBO/govtool/issues/4321)
- `/ada-holder/get-voting-power` answers 503 when the data source fails and 501 when it cannot read voting power, instead of 0, which it keeps for an account with no record; `/drep/get-voting-power` and `/drep/voting-power-list` answer `null` rather than 0 for a DRep with no figure in the newest snapshot, and the list does for a predefined option without a figure [Issue 4321](https://github.com/IntersectMBO/govtool/issues/4321)
- Lists and pages whose data could not be loaded say so instead of claiming nothing exists ("You haven't voted", "No results", "No DReps found", an action that "does not exist"), and the DRep directory no longer shows a loader forever, nor the dashboard when the wallet's delegation or voter info cannot be read: the directory lists the DReps without marking the wallet's own, and the dashboard hides the delegation card or says it could not be loaded [Issue 4321](https://github.com/IntersectMBO/govtool/issues/4321)
- Dependencies patched for open security advisories in qs, body-parser, multer, undici, fast-uri, serialize-javascript and vite
- Submitting an Updates to the Constitution proposal from the forum puts the hash of the constitution document's own bytes on chain, instead of a hash of its text in quotes. GovTool submits nothing, and says why, when it can't read the document or its URL opens a web page instead of the document [Issue 4358](https://github.com/IntersectMBO/govtool/issues/4358)
- A constitution submitted from the forum names the proposal's new guardrails script, which was left out, or keeps the enacted constitution's when the proposal has none, instead of removing it. On a network that has enacted no constitution yet GovTool can't tell whether a script is in force, so it asks before it submits one without a script. The forum's forms refuse a script hash that isn't one, a proposal without a script can be edited, a constitution URL added to a draft saved without one is no longer lost, and edits left unsaved can't go on chain [Issue 4358](https://github.com/IntersectMBO/govtool/issues/4358)
- The forum says why a proposal's governance action was not submitted, when it could not be prepared, signed or sent, or when its new constitution is missing. Before, such a failure gave no message, unless the wallet had too little ada [Issue 4358](https://github.com/IntersectMBO/govtool/issues/4358)
- The forum backend reads `ipfs://` constitutions through `ipfs.blockfrost.dev` by default, as ipfs.io stopped answering servers on 2026-09-21. A deployment that sets `IPFS_GATEWAY` to ipfs.io has to change it [Issue 4358](https://github.com/IntersectMBO/govtool/issues/4358)
- Live DRep tallies and the DRep stake total count a DRep whose activity had lapsed at the epoch's snapshot but who voted since, which renews it: on mainnet such a DRep's 1.3M ADA was missing from every live action's Yes or No
- Live DRep tallies and the DRep stake total leave out a DRep that retired since the epoch's snapshot and has not registered again, as the ledger's next count does, instead of counting its stake as not voted until the epoch ends
- A concluded action is tallied from the state the ledger decided it from, the start of its ratified or expired epoch, so a vote, committee resignation, hot-key authorisation, DRep retirement or vote delegation during that epoch no longer changes it. Treasury withdrawal 03f67179, ratified on mainnet, no longer shows the committee failing
- The db-sync provider no longer reads db-sync's `epoch`, a table that db-sync 13.7.2.1 and later replace with a view that adds up blocks on every read. The current epoch now comes from `block`, and the date a constitution was enacted from the first block of that epoch; both also work on older db-sync versions
- The DRep directory dates a DRep by its newest registration or update certificate (`latestRegistrationDate`, `latestTxHash`, and the registration transaction on the DRep dashboard card), as GovTool did before 3.0
- Importing the proposal discussion forum from Strapi merges accounts that share a username into one, keeping each one's comments, likes and poll votes, instead of keeping the first account and skipping the others' content. The backup taken before the import leaves out the copied Strapi tables, which hold emails and password hashes
- Markdown in governance actions, the proposal discussion forum and the budget archive shows a single `$` as text, so amounts such as `$500,000 ... $250,000` no longer render as a formula; math between `$$` still renders
- A delegator viewing their DRep's details page sees how much ada they delegated to it again ("You have delegated ₳ X to …" in the delegation banner), as the DRep Directory shows; a DRep's own page still leaves out what it delegated to itself
- A retired DRep returning to Live Voting with the Back link from an action it once voted on sees the actions open for voting, as after a refresh, instead of only its old votes and no actions to vote on
- A link to a governance action that has ended opens its outcome at once instead of after about 9 seconds on an empty page, and Back from there returns to where the user came from. An action the backend has not indexed yet keeps its own page, so Back or a reload opens it once it is indexed
- A link to a governance action by its CIP-129 id in hex (`/actions/<txHash>00`) opens the action instead of saying it does not exist, with or without a slash at the end, and shares with the action's title and preview card
- The share button shows on DRep and governance action details pages on screens narrower than 1020px too, not only on desktop
- DRep metadata validation rejects a `givenName` longer than 80 characters, as CIP-119 and the registration form do, so a DRep registered elsewhere with a longer name shows the data-format message instead of the name
- Cancelling an edit of DRep info goes back to where the user came from (their profile, or the dashboard when the page was opened directly) instead of the dashboard, asks first only when something changed, with "Yes, cancel" and "No, continue editing" instead of the abandon-registration warning, and the edit screens no longer show a Back to dashboard link [Issue 910](https://github.com/IntersectMBO/govtool/issues/910)
- The proposal discussion poll asks "Poll: is this proposal ready to be submitted on chain?" and says the vote can change until the author closes the poll, so it no longer reads as a request to submit the proposal [Issue 1382](https://github.com/IntersectMBO/govtool/issues/1382)
- The proposal discussion poll's vote and results cards no longer show the author's username above the question [Issue 1383](https://github.com/IntersectMBO/govtool/issues/1383)
- Cancelling a DRep registration asks "Leave DRep registration?" with Leave and discard and Continue registration, instead of only Go to Dashboard, so the user can carry on without the close icon; leaving from a top navigation link goes to that link [Issue 1669](https://github.com/IntersectMBO/govtool/issues/1669)
- The proposal discussion forum keeps a user signed in across new tabs and browser restarts: with no sign-in in the tab, it asks the forum for a new token with its refresh cookie once the wallet is ready and keeps it only for that wallet's stake key, instead of asking the wallet to sign again [Issue 1981](https://github.com/IntersectMBO/govtool/issues/1981)
- Text fields keep a 16px font below the md breakpoint (768px), so iOS, including wallet in-app browsers, no longer zooms the page when a DRep form field, a search box or the global search is focused; from md up they keep their design size [Issue 1990](https://github.com/IntersectMBO/govtool/issues/1990)
- Submitting a governance action shows how long it will be open for voting: the confirm step reads "Open for voting until: End of epoch N, at least D days" from the current epoch and `govActionLifetime`, and the intro no longer says voting starts in the epoch after submission [Issue 2018](https://github.com/IntersectMBO/govtool/issues/2018)
- The governance action lists (Live Voting, each type's list and the dashboard's) and the DRep directory remember their sort and filters per list in the browser, so a reload or a later visit opens a list as the user left it instead of resetting it; search text is still cleared [Issue 2327](https://github.com/IntersectMBO/govtool/issues/2327)
- Blockfrost DRep list, network metrics and total stake no longer fail on a chain where nobody has delegated to Always Abstain or Always No Confidence; the missing total is 0
- Known vulnerabilities in dependencies (`axios`, `parse5`, `css-what`, `semver`, `postcss-selector-parser`, `vite`, `mysql2`, `minimatch`, and `domutils` in the frontend) across the frontend, backend, docs, forum backend, metadata service and tests

## [v3.0.0](https://github.com/IntersectMBO/govtool/compare/v2.1.0-beta.1...v3.0.0) 2026-10-17

Major release. GovTool 3.0 is the 2.1 alpha and beta pre-releases below plus
the fixes since the beta; the release notes cover upgrading an existing
installation.

### Added

- A maintenance banner: a `/var/run/maintenance.json` in the frontend container keeps GovTool up during maintenance and shows a banner over every page counting down to its `endsAt`, which says GovTool will be back soon in its last five minutes. Transactions are refused while it shows, and an open page picks it up within a minute. `/var/run/maintenance_enabled` still takes the whole site to the maintenance page

### Fixed

- The maintenance check before a wallet action asks the page's own origin, port included, so it no longer fails on any port but 80
- "Go to Data Edit Screen" in the proposal submission's URL, data mismatch and metadata error modals opens the proposal's edit form instead of only closing the submission and returning to the proposal page (playwright test 7P)
- A newly registered DRep sees its DRep ID on the dashboard as soon as the registration lands, instead of up to 10 minutes later: the backend now drops its cached DRep id searches on each new block, as it does for other wallet state
- The metadata service backs off an anchor that keeps failing, replaying the failure for 1 minute, then 10 minutes, 30 minutes, 1 hour, 6 hours and daily, instead of fetching it again and storing a new fetch report every minute; Retry keeps its one-minute window. The report picker lists the latest 10 reports
- The browser tab title of the governance action history list reads "Historical Actions" instead of "Governance Action Details"
- Submitting a hard fork proposal from the proposal discussion forum builds the transaction with the version stored on the proposal and the latest enacted hard fork, instead of stopping silently after the metadata check (playwright test 7H_5)
- A saved hard fork draft opens with its version filled in and can be continued; the forum also no longer treats version 0 as empty (7M_5)
- A DRep searched by id, such as right after registering, comes back with its name and payment address, and directory rows carry CIP-119 `doNotList`; the DRep directory asks for `listed=true`, which leaves such DReps out before the total and paging (2N, 3Q)
- Treasury withdrawal and parameter change proposals attach the guardrail script only when the enacted constitution names one, so they can be submitted on a network whose constitution has none, such as the local devnet (7H_2)
- Raw HTML in proposal discussion forum content, such as proposals and comments, is sanitized: scripts, iframes, style tags and inline styles are dropped, while highlights, inserts, superscripts, subscripts, strikethrough, math and code blocks still render ([#4292](https://github.com/IntersectMBO/govtool/pull/4292))
- "Governance Actions" in the navigation is highlighted while one of its pages (Proposals, Live Voting or Historical) is open, in the top bar, the dashboard sidebar and both mobile menus
- A governance action you have voted on shows its metadata error and "View Error Report" like any other action, instead of hiding them once your vote is recorded or while it is in progress

### Changed

- The frontend, backend, metadata service, proposal discussion backend and docs packages, the ones built into Docker images, are versioned 3.0.0
- The governance action history is labelled "Historical" in the navigation and "Historical Actions" on its page and in its breadcrumb
- A metadata error on a governance action or DRep page shows its message, a "Why am I seeing this error?" link to the error docs and a "View Error Report" button that opens the fetch report, with Retry, in a dialog. The explanation paragraph moved to the DRep error conditions docs, which now also cover Data URL Blocked, Data Too Large, Data Not Checked and governance actions
- The backend sends IP addresses with their middle hidden, such as `203.xx.xx.45`, in metadata fetch reports and failure messages and in error responses

### Removed

- Budget discussions in `govtool-pdf-backend`: the `/api/bds`, `/api/bd/versions/:id`, `/api/bd-drafts`, `/api/bd-polls`, `/api/bd-poll-votes`, `bd-*` lookup and `/api/country-lists` routes, and `bd_proposal_id` on comments. A new migration deletes budget discussion comments and drops the budget discussion tables, so their data is not kept; the 2025 proposals live on in the frontend archive

## [v2.1.0-beta.1](https://github.com/IntersectMBO/govtool/compare/v2.1.0-alpha.2...v2.1.0-beta.1) 2026-10-09

Pre-release. The new backend reaches parity with the Haskell backend, loads
governance documents in the background, and GovTool deploys as a single
Docker Swarm stack.

### Added

- Documentation site (docs.gov.tools) in `docs/`, migrated from GitBook to Docusaurus and updated to the current GovTool implementation
- `govtool-docs` Docker image, built by CI on `main`, `develop`, `test` and version tags; images from `main` and version tags always build for docs.gov.tools
- A GitHub Pages preview of the documentation, deployed from `develop` and not indexed by search engines
- Documentation checks on pull requests that touch `docs/`: the site build catches broken links and asset paths, and the Docker image is started and smoke-tested, before merge
- Guides for AI coding agents: `AGENTS.md` files, each imported by a `CLAUDE.md`, at the root and in `govtool/frontend`, `govtool/govtool-backend` and `tests`, and a rewritten `govtool/AGENTS.md`, covering checks, couplings and traps. The guide to adding a governance action type now covers the data contract, providers, backend and forum ([#4196](https://github.com/IntersectMBO/govtool/issues/4196))

### Fixed

- Developer documentation no longer describes the removed Haskell backend or claims that pull requests run unit tests; broken anchors, the backend and test suite setup docs and their `.env.example` files are corrected, and the README links support, security reporting and the license ([#4196](https://github.com/IntersectMBO/govtool/issues/4196))

### Changed

- The backend fetches every DRep's and governance action's anchored document ahead, up to 30 at a time and waiting up to 120 s for each, and the DRep directory, the governance action list, the governance action history, their searches and a DRep's vote history read them from that store instead of fetching while the request waits. Failed fetches are retried three times, and a DRep row reports the reason in `metadataError`. A name or title search answers 503 until every document has been fetched once, instead of returning partial results
- A governance action details page opened from a list row without its document reads the action again for it, so its authors show. When the document cannot be loaded, the authors line says so instead of "No data available", which now means the document lists no authors
- The DRep directory, the governance action lists, the governance action history and the voted-on tab retry a search the backend cannot run yet for about a minute, then say that search is still loading, instead of showing no results, "You haven't voted yet" or an endless spinner
- Budget discussions are now a read-only archive of the 2025 budget proposals (linked from a "2025 Budget Proposals" card in Useful links, with a read-only notice on its pages). The list, details, version history, final DRep poll totals and comments are served as static files under `/budget-proposals-2025/`, split from a mainnet export by `govtool/frontend/scripts/split-bd-archive.mjs`; the frontend makes no budget discussion requests. Old `/budget_discussion` links still resolve, `/budget_discussion/propose` redirects to the archive, and the archive is shown whether or not the proposal discussion forum is enabled
- The frontend image compresses JSON and caches the archive files for 30 days

### Removed

- The Matomo analytics snippet (analytics.gov.tools) in the frontend; Umami is the only analytics
- The unused analytics dashboard (`govtool/analytics-dashboard`), a Next.js internal dashboard outside the core deployment
- The Constitutional Committee Portal card in Useful links, replaced by the budget proposals archive card
- Creating, editing, drafting and deleting budget proposals, voting in budget proposal polls, the DRep voters list of a poll, and commenting on or replying to budget proposals in the frontend

## [v2.1.0-alpha.2](https://github.com/IntersectMBO/govtool/compare/v2.1.0-alpha.1...v2.1.0-alpha.2) 2026-10-02

Pre-release. The Haskell backend and the older TypeScript backend
(`backend-ts`) are removed. The new `govtool-backend` replaces both: it serves
the full GovTool API and reads chain data through a provider layer, with
db-sync as the default and Koios as a supported alternative.

### Added

- **Provider layer** — the backend depends on a provider-agnostic contract (`govtool-data-providers`) instead of querying db-sync directly, with one package per data source ([#4246](https://github.com/IntersectMBO/govtool/pull/4246))
  - db-sync provider (default)
  - Koios provider: set `GOVTOOL_CHAIN_DATA_PROVIDER=koios` and `GOVTOOL_KOIOS_NETWORK`; `GOVTOOL_KOIOS_TOKEN` raises the rate limit and `GOVTOOL_KOIOS_BASE_URL` points at a self-hosted instance. No db-sync database is needed. What it serves and omits is listed in `govtool/govtool-provider-koios/README.md`
  - Blockfrost provider (experimental)
  - Fixture provider over a committed mainnet capture, for development and tests without a network or database
  - `/system/capabilities` and `/system/features`, so the frontend hides what the selected provider cannot serve
- Newsletter signup button in the footer ([#4249](https://github.com/IntersectMBO/govtool/pull/4249))
- Rate limits on anonymous IPFS uploads, per client and per instance ([#4171](https://github.com/IntersectMBO/govtool/issues/4171))
- Metadata validation names the fields a document gets wrong (`issues`); cards and details pages say which field is missing or too long
- Own messages for blocked metadata URLs, documents over 2 MB and failed checks, on cards, details pages and form modals

### Fixed

- Koios committee tallies count each eligible cold member when members share an authorised hot credential
- Public governance action history stays open when a saved wallet extension is unavailable
- Committee vote indicators respect the ledger's minimum committee size outside bootstrap
- Governance action history displays each provider's action-specific vote tally independently, preserves exact threshold comparisons, and identifies unavailable historical voting data
- db-sync no longer counts a DRep vote invalidated by retirement, including after re-registration
- db-sync proposal rankings use the same retirement validity rule as the displayed vote tallies
- SPO voting results and thresholds are shown for parameter changes that only update block execution steps
- CIP-179 surveys work again: a governance action can link a survey and DReps can answer it with their vote, on db-sync, Koios and Blockfrost; with a data source that cannot serve surveys, the survey fields are hidden instead of blocking submission ([#4263](https://github.com/IntersectMBO/govtool/issues/4263))
- IPFS upload accepts only a CIP-100 JSON-LD document and no longer returns Pinata error details ([#4171](https://github.com/IntersectMBO/govtool/issues/4171))
- Server errors are logged and reported to Sentry ([#2776](https://github.com/IntersectMBO/govtool/issues/2776))
- A DRep's own vote is returned on a proposal, and voted-on actions are left out of its proposal list
- Blank CIP-108 titles and abstracts are rejected
- A format failure in a submission form no longer says the data does not match the original file
- Submission forms check that the entered URL serves the document, instead of accepting a cached copy of its hash, and a failed check shows its full fetch report
- Metadata validation answers within the frontend's timeout when the metadata service is slow, and a failed check no longer leaves a card loading
- Governance action history no longer counts automatic DRep no-confidence votes and passive pool votes twice ([#4260](https://github.com/IntersectMBO/govtool/issues/4260))
- Live-action DRep percentages divide by active DRep stake plus always-no-confidence stake again, as before the backend change ([#4260](https://github.com/IntersectMBO/govtool/issues/4260))
- Vote totals a data source cannot give for an action are shown as unavailable instead of as zero votes ([#4260](https://github.com/IntersectMBO/govtool/issues/4260))
- Governance action details show again: treasury withdrawal rows, the hard fork version, committee members, removals and threshold, and the constitution's guardrails script ([#4261](https://github.com/IntersectMBO/govtool/issues/4261))
- A governance action's authors and their signatures are shown and verified again ([#4261](https://github.com/IntersectMBO/govtool/issues/4261))
- Searching the DRep directory by name and governance actions by title, abstract, motivation or rationale finds results again ([#4262](https://github.com/IntersectMBO/govtool/issues/4262))

### Changed

- Governance action history is always available and uses the configured GovTool backend
- DRep activity sorting is offered only when the provider supplies directory activity
- `/survey/definition` responses are cached for 60 seconds (`public, max-age=60`) instead of a year as immutable, and errors are sent `no-store` ([#4263](https://github.com/IntersectMBO/govtool/issues/4263))
- `govtool-backend` is the backend: CI, the Docker image and the deployment compose use it. The image reads its db-sync connection from `GOVTOOL_DBSYNC_*` environment variables
- Governance action records are served by `govtool-backend` under `/governance-actions`
- Metadata validation is served by the backend under `/metadata`; the frontend calls it on `VITE_BASE_URL`
- The deployment compose (`docker/docker-compose.yaml`) and the Koios compose run the metadata service and its Postgres, and point the backend at it; the deployment one needs `METADATA_DB_PASSWORD`
- A CIP-108 title over 80 characters or abstract over 2500 is shown with a warning instead of being rejected

### Removed

- The obsolete `votesLastYear` DRep directory response field and the separate action-history API URL and enablement variables
- The Haskell backend (`govtool/backend`) and the TypeScript port (`govtool/backend-ts`)
- The standalone metadata validation service (`govtool/metadata-validation`) and its image
- The `VITE_METADATA_API_URL` frontend variable

## [v2.1.0-alpha.1](https://github.com/IntersectMBO/govtool/compare/v2.0.36...v2.1.0-alpha.1) 2026-09-18

Pre-release. The TypeScript backend is alpha: it ships alongside the Haskell
backend.
### Added

- **TypeScript Backend (new component)** — a NestJS implementation of the full GovTool API, shipped
  alongside the Haskell backend ready for testing. A major foundation towards [#4216](https://github.com/IntersectMBO/govtool/issues/4216)
  - Network information, metrics and total stake
  - Epoch parameters and transaction status
  - ADA holder delegation and voting power
  - DRep list, detail, filtering, votes and voting power
  - Governance proposal list and detail
  - IPFS upload
  - Metadata validation (CIP-108 / CIP-119) with BLAKE2b hash verification and SSRF-hardened fetching
  - CIP-179 survey definitions
  - Response caching with block-driven cache warming
  - Exact-integer JSON handling for values beyond 2^53
  - Docker image, Swagger UI and OpenAPI document
- Add feature-flagged CIP-179 v5 linked survey authoring, rendering and vote-response submission for governance actions ([#4184](https://github.com/IntersectMBO/govtool/pull/4184), thanks @Cerkoryn)
- Add CIP-179 user-story acceptance criteria and deterministic desktop/mobile Playwright coverage ([#4184](https://github.com/IntersectMBO/govtool/pull/4184), thanks @Cerkoryn)
- Add runtime environment injection for the Vite frontend so one image is configurable at startup ([#4163](https://github.com/IntersectMBO/govtool/pull/4163))
- Add Umami analytics integration ([#4200](https://github.com/IntersectMBO/govtool/pull/4200))
- Add Chatwoot for feedback ([#4206](https://github.com/IntersectMBO/govtool/pull/4206))
- Add a `docker compose` setup and contributing documentation for local development [Issue 2206](https://github.com/IntersectMBO/govtool/issues/2206) ([#4214](https://github.com/IntersectMBO/govtool/pull/4214))
- Add Docker image tags by branch and semantic version, and manual image builds for pull requests

### Fixed

- Complete SSRF protection in metadata-validation by blocking private, loopback and link-local fetch targets [Issue 4142](https://github.com/IntersectMBO/govtool/issues/4142) ([#4177](https://github.com/IntersectMBO/govtool/pull/4177), thanks @tianpeng-dev)
- Fix missing link on the top left icon when connected on mobile [Issue 1987](https://github.com/IntersectMBO/govtool/issues/1987) ([#3875](https://github.com/IntersectMBO/govtool/pull/3875), thanks @Ciabas)
- Release database pool resources on failed requests ([#4184](https://github.com/IntersectMBO/govtool/pull/4184), thanks @Cerkoryn)
- Fix CIP-179 survey decoding from db-sync, preserve signed vote metadata, reject empty rating answers and validate points allocations ([#4184](https://github.com/IntersectMBO/govtool/pull/4184), thanks @Cerkoryn)
- Fix workflow interpolation safety ([#4148](https://github.com/IntersectMBO/govtool/pull/4148), thanks @justinleeyang)
- Resolve the real client IP behind reverse proxies for Umami, scoped to the Umami proxy ([#4205](https://github.com/IntersectMBO/govtool/pull/4205))
- Fix mobile dashboard logo router import
- Fix delegation to script-based DReps by supporting CIP-129 identifiers [Issue 4210](https://github.com/IntersectMBO/govtool/issues/4210) ([#4242](https://github.com/IntersectMBO/govtool/pull/4242))
- Clear the metadata validation error after correcting the URL in the voting flow [Issue 4006](https://github.com/IntersectMBO/govtool/issues/4006) ([#4243](https://github.com/IntersectMBO/govtool/pull/4243))
- Add unique page titles across all pages [Issue 4073](https://github.com/IntersectMBO/govtool/issues/4073) ([#4244](https://github.com/IntersectMBO/govtool/pull/4244))
- Fix dependency vulnerabilities across frontend, backend, tests and analytics

### Changed

- Enable CIP-179 by default; deployments can opt out with `VITE_IS_CIP179_ENABLED=false` ([#4184](https://github.com/IntersectMBO/govtool/pull/4184), thanks @Cerkoryn)
- Upgrade the frontend to React 19, React Router v8, TanStack Query v5 and Storybook v10; Node >= 22.22 is now required ([#4178](https://github.com/IntersectMBO/govtool/pull/4178))
- Reintroduce "Random" sorting in the DRep Directory with pagination support ([#4113](https://github.com/IntersectMBO/govtool/pull/4113), thanks @Ojly)
- Refactor filtering of voted-on proposals in Live Voting [Issue 4105](https://github.com/IntersectMBO/govtool/issues/4105) ([#4123](https://github.com/IntersectMBO/govtool/pull/4123), thanks @Ojly)
- `GET /account/{stakeKey}` returns `isRegistered` and `isScriptBased` correctly in the TypeScript backend; the Haskell backend transposes them, so the two disagree on this endpoint ([#4217](https://github.com/IntersectMBO/govtool/pull/4217))
- Update SECURITY.md to the current org-standard policy
- Update @intersect.mbo/govtool-outcomes-pillar-ui to v1.5.10

### Removed

- Remove the maintenance ending banner and its stale imports
- Remove the Qovery-specific Dockerfile in favour of the standard one

## [v2.0.36](https://github.com/IntersectMBO/govtool/compare/v2.0.35.3...v2.0.36) 2025-10-01

### Fixed

- Fix SQL counting the number of active CC members on preview ([#4089](https://github.com/IntersectMBO/govtool/pull/4089))
- Fix invalid signature display on Governance Action details authors ([#4091](https://github.com/IntersectMBO/govtool/pull/4091), thanks @Ojly)
- Fix filter and sorting icons wrapping to a new line [Issue 4062](https://github.com/IntersectMBO/govtool/issues/4062) (thanks @MiroZiel)
- Fix DRep card being cut off [Issue 4094](https://github.com/IntersectMBO/govtool/issues/4094) (thanks @MiroZiel)

### Changed

- Update the banner text for Treasury Withdrawal
- Update @intersect.mbo/pdf-ui to 1.0.15-beta

## [v2.0.35.3](https://github.com/IntersectMBO/govtool/compare/v2.0.34...v2.0.35.3) 2025-09-18

### Added

- Add filter pills showing which filters are applied ([#4047](https://github.com/IntersectMBO/govtool/pull/4047), thanks @MiroZiel)

### Fixed

- Fix Governance Action page failing when the index is missing from the URL and no wallet is connected [Issue 4058](https://github.com/IntersectMBO/govtool/issues/4058) ([#4061](https://github.com/IntersectMBO/govtool/pull/4061), thanks @Ojly)
- Fix filter and sorting icons wrapping to a new line [Issue 4062](https://github.com/IntersectMBO/govtool/issues/4062) (thanks @MiroZiel)
- Fix Governance Action spacing ([#4082](https://github.com/IntersectMBO/govtool/pull/4082), thanks @Ojly)

### Changed

- Improve DRep search [Issue 4030](https://github.com/IntersectMBO/govtool/issues/4030) ([#4040](https://github.com/IntersectMBO/govtool/pull/4040), thanks @Ojly)
- Unify and enhance the search experience in the Live Voting section [Issue 4008](https://github.com/IntersectMBO/govtool/issues/4008) ([#4056](https://github.com/IntersectMBO/govtool/pull/4056), thanks @Ojly)
- Rename the DRep Directory sorting criterion from "Activity" to "Voting Activity" ([#4079](https://github.com/IntersectMBO/govtool/pull/4079), thanks @MiroZiel)
- Update the footer [Issue 4075](https://github.com/IntersectMBO/govtool/issues/4075) (thanks @MiroZiel)
- Update @intersect.mbo/govtool-outcomes-pillar-ui to v1.5.9 and @intersect.mbo/pdf-ui to 1.0.14-beta


## [v2.0.34](https://github.com/IntersectMBO/govtool/compare/v2.0.33.3...v2.0.34) 2025-08-19

### Fixed

- Fix search no longer working after opening Governance Action details and returning to Live Voting [Issue 4020](https://github.com/IntersectMBO/govtool/issues/4020) ([#4026](https://github.com/IntersectMBO/govtool/pull/4026), thanks @Ojly)
- Fix missing loader while typing or pasting into the search bar [Issue 4021](https://github.com/IntersectMBO/govtool/issues/4021) ([#4025](https://github.com/IntersectMBO/govtool/pull/4025), thanks @MiroZiel)


## [v2.0.33.3](https://github.com/IntersectMBO/govtool/compare/v2.0.33...v2.0.33.3) 2025-08-13


### Fixed

- Fix the Live Voting Governance Action to Outcomes redirect ([#4011](https://github.com/IntersectMBO/govtool/pull/4011), thanks @Ojly)

### Changed

- Update the top banner copy after Info Action approval [Issue 4002](https://github.com/IntersectMBO/govtool/issues/4002) ([#4003](https://github.com/IntersectMBO/govtool/pull/4003), thanks @Ojly)
- Update @intersect.mbo/govtool-outcomes-pillar-ui to v1.5.6 and @intersect.mbo/pdf-ui to 1.0.13-beta


## [v2.0.33](https://github.com/IntersectMBO/govtool/compare/v2.0.32.1...v2.0.33) 2025-08-07

### Added

- Save governance metadata in GovTool ([#3961](https://github.com/IntersectMBO/govtool/pull/3961))

### Fixed

- Fix incorrect display of new committee parameters in Governance Action details [Issue 3954](https://github.com/IntersectMBO/govtool/issues/3954) ([#3981](https://github.com/IntersectMBO/govtool/pull/3981), thanks @Ciabas)
- Handle IPFS links when validating vote context ([#3988](https://github.com/IntersectMBO/govtool/pull/3988))
- Fix an empty governance actions list when returning from details after an idle period ([#3983](https://github.com/IntersectMBO/govtool/pull/3983))
- Fix the disappearing governance actions list five minutes after returning from details ([#3986](https://github.com/IntersectMBO/govtool/pull/3986), thanks @MiroZiel)

### Changed

- Apply Haskell lint and formatting to the backend
- Update @intersect.mbo/govtool-outcomes-pillar-ui to v1.5.5 and @intersect.mbo/pdf-ui to 1.0.11-beta


## [v2.0.32.1](https://github.com/IntersectMBO/govtool/compare/v2.0.31.1...v2.0.32.1) 2025-07-26

### Fixed

- Match votes by transaction hash and index [Issue 3918](https://github.com/IntersectMBO/govtool/issues/3918) ([#3963](https://github.com/IntersectMBO/govtool/pull/3963))
- Fix the Governance Action index in the URL being treated as an HTML anchor rather than a parameter ([#3962](https://github.com/IntersectMBO/govtool/pull/3962), thanks @Ojly)
- Clear the search input when opening the DRep Directory ([#3960](https://github.com/IntersectMBO/govtool/pull/3960), thanks @MiroZiel)
- Remove double filtering of proposals in the governance actions list ([#3959](https://github.com/IntersectMBO/govtool/pull/3959))
- Refetch the proposal list when the voter changes ([#3967](https://github.com/IntersectMBO/govtool/pull/3967))
- Fix search for a wallet with no DRep ([#3969](https://github.com/IntersectMBO/govtool/pull/3969), thanks @MiroZiel)

### Changed

- Revamp the GitHub Actions workflows ([#3971](https://github.com/IntersectMBO/govtool/pull/3971))

## [v2.0.31.1](https://github.com/IntersectMBO/govtool/compare/v2.0.31...v2.0.31.1) 2025-07-24

### Fixed

- Fix opening governance actions in a new tab from the Live Voting page ([#3951](https://github.com/IntersectMBO/govtool/pull/3951), thanks @Ojly)
- Fix the "Voted on by me" search ([#3953](https://github.com/IntersectMBO/govtool/pull/3953), thanks @MiroZiel)

### Removed

- Revert the earlier "View Details and Vote" change ([#3947](https://github.com/IntersectMBO/govtool/pull/3947))

## [v2.0.31](https://github.com/IntersectMBO/govtool/compare/v2.0.30...v2.0.31) 2025-07-23

### Added

- Allow opening governance actions in a new tab from the Live Voting page ([#3937](https://github.com/IntersectMBO/govtool/pull/3937), thanks @Ojly)

### Fixed

- Fix disappearing proposals in the governance actions list for the same tx hashes [Issue 3918](https://github.com/IntersectMBO/govtool/issues/3918) ([#3938](https://github.com/IntersectMBO/govtool/pull/3938))
- Prevent caching of empty result sets in the backend ([#3942](https://github.com/IntersectMBO/govtool/pull/3942))
- Fix the comment count ([#3922](https://github.com/IntersectMBO/govtool/pull/3922), thanks @kneerose)

### Changed

- Update @intersect.mbo/govtool-outcomes-pillar-ui to v1.5.3

## [v2.0.30](https://github.com/IntersectMBO/govtool/compare/v2.0.29...v2.0.30) 2025-07-20

### Fixed

- Match the transaction hash exactly when looking up a proposal ([#3912](https://github.com/IntersectMBO/govtool/pull/3912))

### Changed

- Update @intersect.mbo/govtool-outcomes-pillar-ui to v1.5.2

## [v2.0.29](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.29) 2025-07-16


### Added

- Preserve maintenance ending banner state on the wallet connection change [Issue 3681](https://github.com/IntersectMBO/govtool/issues/3681)
- Add authors for Live Voting Governance Actions [Issue 3745](https://github.com/IntersectMBO/govtool/issues/3745)
- Add support for ed25519 author signature validation on gov actions [Issue 3745](https://github.com/IntersectMBO/govtool/issues/3745)

### Fixed

- Fix blank page on dRep details when link or identity references contain objects: { @value: ... } not strings [Issue 3733](https://github.com/IntersectMBO/govtool/issues/3733)
- Fix missing off chain references in DRep details [Issue 3490](https://github.com/IntersectMBO/govtool/issues/3490)
- Fix blank screen and type error on linkReferences when navigating to edit dRep page that has no links [Issue 3714](https://github.com/IntersectMBO/govtool/issues/3714)
- Fix adding two link input fields when editing the dRep form when no links are present initially [Issue 3709](https://github.com/IntersectMBO/govtool/issues/3709)
- Fix images in Governance Action Details are displayed at full width and height without cropping or clipping [Issue 3837](https://github.com/IntersectMBO/govtool/issues/3837)
- Fix missing page titles on subpages: DRep details and Gov Actions details [Issue 3142](https://github.com/IntersectMBO/govtool/issues/3142)

### Changed
- Adjust top menu (navbar) layout when wallet is not connected [Issue-3682](https://github.com/IntersectMBO/govtool/issues/3682)
- Unification of sections 'Receiving Address' and 'Amount' in Treasury Withdrawal Governance Action [Issue-3828](https://github.com/IntersectMBO/govtool/issues/3828)

## [v2.0.23](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.23) 2025-05-22

### Added

- Add CIP-129 support for gov_actions hashes in Live Voting (governance actions) [Issue 3619](https://github.com/IntersectMBO/govtool/issues/3619)

- Add maintenance ending banner [Issue 3647](https://github.com/IntersectMBO/govtool/issues/3647)
- Add support for the Protocol Parameter Change and Hard Fork Initiation governance actions

### Fixed

- Fix displaying proposals title in details page [Issue 3192](https://github.com/IntersectMBO/govtool/issues/3192)

## [v2.0.22](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.22) 2025-05-15

### Fixed

- Fix an issue where the submit button remained disabled after removing an invalid value from the IMAGE input field on DRrep form [Issue 3560](https://github.com/IntersectMBO/govtool/issues/3560)
- Fix app crash on unhandled wallet error [Issue 3123](https://github.com/IntersectMBO/govtool/issues/3123)
- Preserve new lines in markdown text [Issue 2712](https://github.com/IntersectMBO/govtool/issues/2712)
- Add scroll to markdown tables [Issue 3615](https://github.com/IntersectMBO/govtool/issues/3615)

## [v2.0.21](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.21) 2025-05-09

### Added

- Add support for the tables in markdown [Issue 3581](https://github.com/IntersectMBO/govtool/issues/3581)

### Fixed

- Fix invalid metadata status background on voted on card

### Changed

- Update first CTA on GovTool home page [Issue 3467](https://github.com/IntersectMBO/govtool/issues/3467)
- Change link to docs in learn more about governance [Issue 3494](https://github.com/IntersectMBO/govtool/issues/3494)

### Removed

- Remove additional canonicalization of the metadata [Issue 3591](https://github.com/IntersectMBO/govtool/issues/3591)

## [v2.0.20](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.20) 2025-04-16

### Added

- Add Proposal discussion context that manages username [Issue 3341](https://github.com/IntersectMBO/govtool/issues/3341)
- Add epochParams and ada holder balance to Proposal Discussion Pillar [Issue 2243](https://github.com/IntersectMBO/govtool/issues/2243)
- Add skeleton element to the drep and governance action cards on validation [Issue 3247](https://github.com/IntersectMBO/govtool/issues/3247)
- Add mock for the authors field in governance metadata [Issue 3307](https://github.com/IntersectMBO/govtool/issues/3307)
- Add uncontrolled image input to improve performance of large base64 encoded image strings
- Add snackbar to pdf

### Fixed

- Fix scroll on a drawer on smaller resolution
- Fix incorrect routing on connecting wallet on budget discussion page
- Fix missing validation on failed image sha generation [Issue 3246](https://github.com/IntersectMBO/govtool/issues/3246)
- Fix validating drep metadata

### Changed

- Change budget proposal nav item label

## [v2.0.19](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.19) 2025-03-31

### Added

- Add budget discussion paths in the wrapper

### Fixed

- Fix missing redirect to outcomes on wallet disconnected state [Issue 3230](https://github.com/IntersectMBO/govtool/issues/3230)

## [v2.0.18](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.18) 2025-03-26

### Added

- Add redirection to outcomes when proposal is not found [Issue 3230](https://github.com/IntersectMBO/govtool/issues/3230)
- Add DRep voting power list endpoint [Issue 3263](https://github.com/IntersectMBO/govtool/issues/3263)
- Add DRep given name to the voting power list endpoint [Issue 3273](https://github.com/IntersectMBO/govtool/issues/3273)
- Add DRep voting power list query to PDF Pillar [Issue 3277](https://github.com/IntersectMBO/govtool/issues/3277)

### Fixed

- Fix post-vote navigation to governance action list [Issue 3242](https://github.com/IntersectMBO/govtool/issues/3242)

## [v2.0.4](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.4) 2025-01-07

### Added

-

### Fixed

- Fix CIP-129 DRep view identifier for script based DReps [Issue 2583](https://github.com/IntersectMBO/govtool/issues/2583)
- Fix fetching metadata from IPFS gateway
- Fix bad request on passing the random sorting to GA list request [Issue 2535](https://github.com/IntersectMBO/govtool/issues/2535)
- Fix wrong drep activity conditions

### Changed

- Reduce CSL version to 12.1.1 [Issue 2600](https://github.com/IntersectMBO/govtool/issues/2600)

### Removed

-

## [v2.0.3](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.3) 2024-12-30

### Added

-

### Fixed

- Fix calculating DRep live voting power [Issue 2460](https://github.com/IntersectMBO/govtool/issues/2460)
- Fix link and description validation [Issue 2403](https://github.com/IntersectMBO/govtool/issues/2403)
- Revert to drep_distr for providing active voting power
- Add rewards amount in the ada holder voting power
- Fix nested @value in jsonld metadatas [Issue 2509](https://github.com/IntersectMBO/govtool/issues/2509)
- Fix fetching latest voting anchor after DRep updates

### Changed

- Split New constitution on-chain details into tabs

### Removed

-

## [v2.0.2](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.2) 2024-12-23

### Added

- Add preprod adjustments [Issue 2547](https://github.com/IntersectMBO/govtool/issues/2547)

### Fixed

- Move matomo initalization out of the react code
- Fix some non-ipfs related errors while fetching the DRep images [Issue 2546](https://github.com/IntersectMBO/govtool/issues/2546)
- Remaining mobile responsiveness issue [Issue 2493](https://github.com/IntersectMBO/govtool/issues/2493)
- Fix searching by CIP-129 identifiers [Issue 2571](https://github.com/IntersectMBO/govtool/issues/2571)

### Changed

-

### Removed

-

## [v2.0.1](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.1) 2024-12-16

### Added

- Integrate matomo analytics

### Fixed

- Fix mzero parsing error on fetching the /proposal/list [Issue 2446](https://github.com/IntersectMBO/govtool/issues/2446)
- Fix scaling gov action votes on lower resolutions
- Fix storing url missing length validation [Issue 2044](https://github.com/IntersectMBO/govtool/issues/2044)
- Fix governance action details page crash on missing data [Issue 2511](https://github.com/IntersectMBO/govtool/issues/2511)
- Fix wrong voting conditions for drep

### Changed

- Changed copy on maintenance page to remove reference to a network.

### Removed

-

## [v2.0.0](https://github.com/IntersectMBO/govtool/releases/tag/v2.0.0) 2024-12-10

### Added

-

### Fixed

-

### Changed

- Bump @intersect.mbo/pdf-ui to v0.5.5
- Change limit of active db connections

### Removed

-

## [v1.0.30](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.30) 2024-12-10

### Added

- Add stake key registration certificate to voting and gov action proposal if not registered [Issue 2490](https://github.com/IntersectMBO/govtool/issues/2490)

### Fixed

- Fix vulnerabilities in dependencies [Issue 2192](https://github.com/IntersectMBO/govtool/issues/2192)
- Optimize resources usage in frontend service build [Issue 2192](https://github.com/IntersectMBO/govtool/issues/2192)
- Fix sentry reports on multiple reloads of Governance Actions [Issue 2446](https://github.com/IntersectMBO/govtool/issues/2446)

### Changed

-

### Removed

-

## [v1.0.29](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.29) 2024-12-05

### Added

- Add support for displaying CIP-119 DRep images [Issue 1806](https://github.com/IntersectMBO/govtool/issues/1806)

### Fixed

- Fix fetching voting power of newly registerd DRep [Issue 2407](https://github.com/IntersectMBO/govtool/issues/2407)
- Fix inconsistent voting status [Issue 1713](https://github.com/IntersectMBO/govtool/issues/1713)
- Fix removing a child (link) when is not registed in DOM [Issue 2398](https://github.com/IntersectMBO/govtool/issues/2398)
- Fix blank screen on DRep delegation when UTXos are missing [Issue 2408](https://github.com/IntersectMBO/govtool/issues/2408)
- Fix broken guides links [Issue 2417](https://github.com/IntersectMBO/govtool/issues/2417)
- Fix double signing of transaction [Issue 2478](https://github.com/IntersectMBO/govtool/issues/2478)

### Changed

- Bump cardano-db-sync to 13.6.0.4 [Issue 2411](https://github.com/IntersectMBO/govtool/issues/2411)
- Bump @intersect.mbo/pdf-ui to v0.5.3
- Bump @intersect.mbo/pdf-ui to v0.5.4

### Removed

-

## [v1.0.28](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.28) 2024-11-26

### Added

- Add more useful metrics to the backend GET /network/metrics endpoint [Issue 2010](https://github.com/IntersectMBO/govtool/issues/2010)

### Fixed

- Fix ada holder voting power calculation
- Fix wrong statuses on past DRep info
- Fix listing voted-on governance actions [Issue 2379](https://github.com/IntersectMBO/govtool/issues/2379)
- Fix wronly displayed markdown on slider card [Issue 2263](https://github.com/IntersectMBO/govtool/issues/2316)
- fix ada quantities format to avoid thousands when the total is 0 [Issue 2372](https://github.com/IntersectMBO/govtool/issues/2382)
- fix inconsistent display of delegated DRep card during delegation [Issue 2332](https://github.com/IntersectMBO/govtool/issues/2332)

### Changed

- Bump CSL version to 13.1.0 [Issue 2169](https://github.com/IntersectMBO/govtool/issues/2169)
- Display supporting links below labels than in same row [Issue 2391](https://github.com/IntersectMBO/govtool/issues/2391)
- change link to support page [Issue 2292](https://github.com/IntersectMBO/govtool/issues/2292)
- Bump @intersect.mbo/pdf-ui to v0.5.0

### Removed

-

## [v1.0.27](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.27) 2024-11-19

### Added

- Handle displaying votes based on bootstrap phase, full governance and security groups [Issue 2316](https://github.com/IntersectMBO/govtool/issues/2316)
- Add support for displaying Motion of No Confidence Governance Action [Issue 1597](https://github.com/IntersectMBO/govtool/issues/1597)
- Add support for displaying Update committee/threshold Governance Action [Issue 1598](https://github.com/IntersectMBO/govtool/issues/1598)
- Add support for displaying New Constitution and/or Guardrails Script Governance Action [Issue 1599](https://github.com/IntersectMBO/govtool/issues/1598)
- Add support for ipfs in metadata validation service [Issue 1616](https://github.com/IntersectMBO/govtool/issues/1616)
- Add support for displaying array of treasury withdrawals [Issue 1602](https://github.com/IntersectMBO/govtool/issues/1602)

### Fixed

- Fix submitting treasury governance action [Issue 1845](https://github.com/IntersectMBO/govtool/issues/1845)
- Fix failing github action workflow [Issue 2277](https://github.com/IntersectMBO/govtool/issues/2277)

### Changed

- Bumped Cardano node version to `10.1.2`.
- Bumped Cardano DB Sync version to `13.6.0.1`.
- Make calculation of a DRep voting power on the backend [Issue 1960](https://github.com/IntersectMBO/govtool/issues/1960)

### Removed

-

## [v1.0.26](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.26) 2024-11-07

### Added

- add support for CIP-129 governance identifiers [Issue 2183](https://github.com/IntersectMBO/govtool/issues/2183)
- Add label to supporting links in Governance Action details [Issue 2305](https://github.com/IntersectMBO/govtool/issues/2305)

### Fixed

- Fix certificates order where vote delegation cert is before the DRep registration cert [Issue 2333](https://github.com/IntersectMBO/govtool/issues/2333)

### Changed

- Change multilanguage support to use json file [Issue 2325](https://github.com/IntersectMBO/govtool/issues/2325)
- Display full Governance Action IDs on desktop
- Support space on given name [Issue 2276](https://github.com/IntersectMBO/govtool/issues/2276)
- Display ADA in 'en-US' format [Issue 2305](https://github.com/IntersectMBO/govtool/issues/2305)

### Removed

-

## [v1.0.25](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.25) 2024-11-04

### Added

-

### Fixed

- Fix searching by DRep Given name
- Fix displaying the wallet connected modal
- Fix navigating to DRep details [Issue 2307](https://github.com/IntersectMBO/govtool/issues/2307)

### Changed

-

### Removed

-

## [v1.0.24](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.24) 2024-10-31

### Added

-

### Fixed

- Fix infinite DRep list loading [Issue 2285](https://github.com/IntersectMBO/govtool/issues/2285)

### Changed

-

### Removed

-

## [v1.0.23](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.23) 2024-10-29

### Added

- Add searching for DRep and Proposal metadatas [Issue 1893](https://github.com/IntersectMBO/govtool/issues/1783)

### Fixed

- Fix validating metadata against the CIP standard [Issue 2233](https://github.com/IntersectMBO/govtool/issues/2233)
- Fix counting the CC votes [Issue 2247](https://github.com/IntersectMBO/govtool/issues/2247)

### Changed

-

### Removed

-

## [v1.0.22](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.22) 2024-10-24

### Added

-

### Fixed

- Fix unwanted horizontal page scroll on Governance Actions page [Issue 1897](https://github.com/IntersectMBO/govtool/issues/1897)
- Fix duplicate testIds for reference errors and hints in DRep metadata form [Issue 1965](https://github.com/IntersectMBO/govtool/issues/1965)
- Eliminate duplicate DReps in the DRep Directory [Issue 2171](https://github.com/IntersectMBO/govtool/issues/2171)
- Handle script based DReps [Issue 1951](https://github.com/IntersectMBO/govtool/issues/1951)
- Fix displaying protocol parameter cost models [Issue 2191](https://github.com/IntersectMBO/govtool/issues/2191)

### Changed

- Bump to use Cardano Node `10.0.0-pre`
- Changed copy for no DRep found via search

### Removed

-

## [v1.0.21](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.21) 2024-10-15

### Added

-

### Fixed

- Fix counting epoch boundaries for Governance Actions [Issue 2125](https://github.com/IntersectMBO/govtool/issues/2125)
- Fix displaying the SPO Votes [Issue 2085](https://github.com/IntersectMBO/govtool/issues/2085)
- Fix counting ada holder voting power [Issue 2000](https://github.com/IntersectMBO/govtool/issues/2000)

### Changed

-

### Removed

-

## [v1.0.20](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.20) 2024-10-03

### Added

- Add useful external links to home page and dashboard [Issue 1995](https://github.com/IntersectMBO/govtool/issues/1995)

### Fixed

- Add missing testIds for submitted votes [Issue 1875](https://github.com/IntersectMBO/govtool/issues/1875)
- Provide workaround for iOS for downloading metadata on iOS [Issue 1989](https://github.com/IntersectMBO/govtool/issues/1989)
- Fix infinite loading in DRep Directory [Issue 2090](https://github.com/IntersectMBO/govtool/issues/2090)

### Changed

- Change constitutional committee vote totals to be constitutional for yes and unconstitutional for no [Issue 2062](https://github.com/IntersectMBO/govtool/issues/2062)
- Bump @intersect.mbo/pdf-ui to v0.4.0
- Include @language property in generated jsonld files [Issue 1856](https://github.com/IntersectMBO/govtool/issues/1856)

### Removed

-

## [v1.0.19](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.19) 2024-09-19

### Added

-

### Fixed

- Fix private policy link and get support link
- Fixed poor UTxO management when building transactions [Issue 2059](https://github.com/IntersectMBO/govtool/issues/2059)

### Changed

- Bump cardano-db-sync 13.5.0.2 [Issue 1945](https://github.com/IntersectMBO/govtool/issues/1945)
- Add Mainnet link to network banner [Issue 2002](https://github.com/IntersectMBO/govtool/issues/2002)
- Bump CSL version to 12.1.0
- Add random sorting as default sorting for DRep list [Issue 2013](https://github.com/IntersectMBO/govtool/issues/2013)

### Removed

-

## [v1.0.18](https://github.com/IntersectMBO/govtool/releases/tag/v1.0.18) 2024-09-12

### Added

- Add script for Matomo Analytics [Issue 1817](https://github.com/IntersectMBO/govtool/issues/1817)

### Fixed

- Correctly show all kinds of votes in the modal showing vote numbers [Issue 1941](https://github.com/IntersectMBO/govtool/issues/1941)
- Fixed terms and conditions link [Issue 1968](https://github.com/IntersectMBO/govtool/issues/1968)
- Hide Delegate button in DRep list and details if user has already delegated to this DRep [Issue 1982](https://github.com/IntersectMBO/govtool/issues/1982)
- Fix condition for disabling voting on different GA types [Issue 2008](https://github.com/IntersectMBO/govtool/issues/2008)
- Fix incorrect copy (ex. github) to (e.g. github) [Issue 1748](https://github.com/IntersectMBO/govtool/issues/1748)
- Fix broken translation in DRep Details [Issue 2036](https://github.com/IntersectMBO/govtool/issues/2036)

### Changed

- Bump @intersect.mbo/pdf-ui to v0.3.9
- Changed misleading text for direct voter registration [Issue 1976](https://github.com/IntersectMBO/govtool/issues/1976)
- Change base repo README header image to have correct branding and reflect mainnet launch.

## [sancho-v1.0.17](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.17) 2024-09-05

### Added

-

### Fixed

- Make testIds for link and identity references in drep form unique [Issue 1928](https://github.com/IntersectMBO/govtool/issues/1928)
- Fix saving the Do Not List checkbox value on DRep registration [Issue 1940](https://github.com/IntersectMBO/govtool/issues/1940)

### Changed

- Make displaying own DRep in DRep directory available [Issue 1934](https://github.com/IntersectMBO/govtool/issues/1934)

### Removed

-

## [sancho-v1.0.16](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.16) 2024-09-04

### Fixed

- Fix incorrect documentation link for "Learn More" button on proposal [Issue 1877](https://github.com/IntersectMBO/govtool/issues/1877)
- Fix getVotes sql to query time from vote tx instead of govAaction tx [Issue 1925](https://github.com/IntersectMBO/govtool/issues/1925)
- Map references from validation service to format expected by FE [Issue 1924](https://github.com/IntersectMBO/govtool/issues/1924)

### Changed

- Change the spelling of ADA to Ada or ada [Issue 1916](https://github.com/IntersectMBO/govtool/issues/1916)

### Removed

-

## [sancho-v1.0.15](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.15) 2024-09-03

### Added

- Add missing test DRep Details test IDs [Issue 1863](https://github.com/IntersectMBO/govtool/issues/1863)
- Add missing system banners test IDs [Issue 1839](https://github.com/IntersectMBO/govtool/issues/1839)

### Fixed

- Delete duplicate text on DRep registration form [Issue 1847](https://github.com/IntersectMBO/govtool/issues/1847)
- Fix modal content invisible on ios [Issue 1842](https://github.com/IntersectMBO/govtool/issues/1842)
- Fix counting votes by CC committee members and SPOs [Issue 1838](https://github.com/IntersectMBO/govtool/issues/1838)
- Fix displaying non relevant data in protocol parameter change Governance Action [Issue 1601](https://github.com/IntersectMBO/govtool/issues/1601)
- Fix voting on info actions in bootstrapping phase [Issue 1876](https://github.com/IntersectMBO/govtool/issues/1876)
- Fix missing DRep name whitespace validation [Issue 1873](https://github.com/IntersectMBO/govtool/issues/1873)
- Fix displaying wrongly formatted Governance Action ID [Issue 1866](https://github.com/IntersectMBO/govtool/issues/1866k)
- Make payment address optional in DRep registration and edit form [Issue 1871](https://github.com/IntersectMBO/govtool/issues/1871)
- Fix displaying wrongly formatted Governance Action ID [Issue 1866](https://github.com/IntersectMBO/govtool/issues/1866)
- Fix displaying the proper Governance Action Details on renavigating between pages
- Fix displaying protocol params Governance Action details when metadata validation fails [Issue 1889](https://github.com/IntersectMBO/govtool/issues/1889)
- Fix runtime error when navigating to GA details from Voted on by me tab [Issue 1910](https://github.com/IntersectMBO/govtool/issues/1910)

### Changed

- Replace diff library to avoid usage of `--force` in package installation
- Bump @intersect.mbo/pdf-ui to v0.3.8
- Change logo to Cardano GovTool [Issue 1851](https://github.com/IntersectMBO/govtool/issues/1851)
- Change copy to Cardano GovTool [Issue 1852](https://github.com/IntersectMBO/govtool/issues/1852)
- Replace mocked MrDRep label in DRep retired card with given name if exists, or make the description more neutral if the given name is not provided [Issue 1887](https://github.com/IntersectMBO/govtool/issues/1887)
- Change home page hero copy [Issue 1903](https://github.com/IntersectMBO/govtool/issues/1903)
- Bump cardano-node to 9.1.1 [Issue 1895](https://github.com/IntersectMBO/govtool/issues/1895)
- Bump cardano-db-sync 13.5.0.1 [Issue 1906](https://github.com/IntersectMBO/govtool/issues/1906)
- Adjust CIP119 support to match final designs [Issue 1850](https://github.com/IntersectMBO/govtool/issues/1850)

## [sancho-v1.0.14](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.14) 2024-08-26

### Added

- Add support for displaying protocol parameters governance actions [Issue 1601](https://github.com/IntersectMBO/govtool/issues/1601)
- Add SPO and CC committee total votes to gov actions [Issue 1704](https://github.com/IntersectMBO/govtool/issues/1704)
- Add support for hard fork initiation governance action details [Issue 1600](https://github.com/IntersectMBO/govtool/issues/1600)
- Add support for hard fork initiation previous governance action data [Issue 1600](https://github.com/IntersectMBO/govtool/issues/1600)
- Add support for CIP-119 on the backend and metadata validation [Issue 1758](https://github.com/IntersectMBO/govtool/issues/1758)
- Add support for CIP-119 on the frontend [Issue 1760](https://github.com/IntersectMBO/govtool/issues/1758)
- Add support for HF Initiation and Protocol Parameter Change governance action builders [Issue 1600](https://github.com/IntersectMBO/govtool/issues/1600) & [Issue 1601](https://github.com/IntersectMBO/govtool/issues/1601)

### Fixed

- Fix typescript bug leading to runtime error when entering Governance Action details page via direct link [Issue 1801](https://github.com/IntersectMBO/govtool/issues/1801)
- Fix accessing missing epochParams drep_deposit [Issue 1733](https://github.com/IntersectMBO/govtool/issues/1733)

### Changed

- Bump @intersect.mbo/pdf-ui to v0.3.7
- Decrease level of wallet related sentry reports [Issue 1699](https://github.com/IntersectMBO/govtool/issues/1699)
- Bump cardano-db-sync to 13.3.0.0 [Issue 1809](https://github.com/IntersectMBO/govtool/issues/1809)
- Update Gitbook links [Issue 1774](https://github.com/IntersectMBO/govtool/issues/1774)

## [sancho-v1.0.13](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.13) 2024-08-22

### Added

- Unsancho GovTool [Issue 1637](https://github.com/IntersectMBO/govtool/issues/1637)
- Add network metrics model to frontend service
- Added workflows to add labels to issues
- Make voting on governance actions enabled based on protocol version [Issue 1703](https://github.com/IntersectMBO/govtool/issues/1703)
- Add banner informing about network [Issue 1702](https://github.com/IntersectMBO/govtool/issues/1702)
- Add banner informing about bootstrapping phase [Issue 1708](https://github.com/IntersectMBO/govtool/issues/1708)

### Fixed

- Incorrect copy on DRep votes + other minor copy spelling mistakes
- Remove incorrect @value property to fix validating the metadata body [Issue 1687](https://github.com/IntersectMBO/govtool/issues/1687)
- Fix PDF not enabled in default deployments
- Fix displaying incorrect connected to Voltaire GovTool network
- Runtime error at /edit_drep when metadata incorrect [Issue 1675](https://github.com/IntersectMBO/govtool/issues/1675)
- Restrict access to registration routes when user s already registered and to retirement routes when the use is not registered [Issue 1183](https://github.com/IntersectMBO/govtool/issues/1183)
- Add missing data-testid attributes [Issue 1050](https://github.com/IntersectMBO/govtool/issues/1050)

### Changed

- Changed stake key registration to use the newer Conway type of certificate
- Changed and improved issue templates
- Changed wording and image in base README
- Change link to docs

## [sancho-v1.0.12](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.12) 2024-08-01

### Added

- Add network name to GET /network/metrics [Issue 1644](https://github.com/IntersectMBO/govtool/issues/1644)

### Fixed

- Fix displaying Governance Action & DRep metadatas

### Changed

- Change link to propose a governace action docs [Issue 1132](https://github.com/IntersectMBO/govtool/issues/1132)
- Change link to docs regarding DReps [Issue 1130](https://github.com/IntersectMBO/govtool/issues/1130)
- Change link to view governance actions docs [Issue 1131](https://github.com/IntersectMBO/govtool/issues/1131)
- Change link to delegate voting power docs, [Issue 1654](https://github.com/IntersectMBO/govtool/issues/1654)
- Make all the frontend build arguments mandatory [Issue 1642](https://github.com/IntersectMBO/govtool/issues/1642), [Issue 1643](https://github.com/IntersectMBO/govtool/issues/1643)
- Breaking! Remove usage of metadata validation service in Haskell Backend
- Bump @intersect.mbo/pdf-ui to v0.3.3

## [sancho-v1.0.11](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.11) 2024-07-30

### Added

-

### Fixed

- Fix unbound variable in the resync cardano node github workflow [Issue 1624](https://github.com/IntersectMBO/govtool/issues/1624)

### Changed

- bump @intersect.mbo/pdf-ui to v0.3.2

## [sancho-v1.0.10](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.10) 2024-07-29

### Added

- Add redirect to the connected DRep Directory page if a connected user enters a non-connected DRep Directory url [Issue 1117](https://github.com/IntersectMBO/govtool/issues/1117)
- Add PDF_API_URL to the frontend config [Issue 1575](https://github.com/IntersectMBO/govtool/issues/1575)
- Provide DB-Sync Postgres envs to the backend config
- Add redirects to cards on Home after user connects [Issue 1442](https://github.com/IntersectMBO/govtool/issues/1442)
- Add support for CIP-100 for context to Governance Action Vote [Issue 1582](https://github.com/IntersectMBO/govtool/issues/1582)

### Fixed

- Fix querying metadata-validation service from haskell backend [Issue 1612](https://github.com/IntersectMBO/govtool/issues/1612)
- Fix thread killed by timeout manager [Issue 1417](https://github.com/IntersectMBO/govtool/issues/1417)
- Changed use new CSL UTxO selection to take into account change

### Changed

- Set Proposal Discussion Forum Pillar enabled by default [Issue 1501](https://github.com/IntersectMBO/govtool/issues/1501)
- bump @intersect.mbo/pdf-ui to v0.3.1

## [sancho-v1.0.9](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.9) 2024-07-16

### Added

- Added 'sentryenv' field in backend config file [Issue 1401](https://github.com/IntersectMBO/govtool/issues/1401)
- Add wallet connector package [Issue 898](https://github.com/IntersectMBO/govtool/issues/898)
- Initialize Usersnap into App [Issue 546](https://github.com/IntersectMBO/govtool/issues/546)
- Integrate frontend with metadata validation service [Issue 617](https://github.com/IntersectMBO/govtool/issues/617)
- Implement a loading modal for the validation of the metadata [Issue 646](https://github.com/IntersectMBO/govtool/issues/646)
- Integrate ga displaying metadata validation with the validation service [Issue 712](https://github.com/IntersectMBO/govtool/issues/712)
- added `bio` `dRepName` `email` `references` `metadataValid` and `metadataStatus` fields to `drep/list`
- added `metadatavalidationmaxconcurrentrequests` field to the backend config
- added `metadata/validate` endpoint [Issue 876](https://github.com/IntersectMBO/govtool/issues/876)
- added pagination to `drep/list` [Issue 756](https://github.com/IntersectMBO/govtool/issues/756)
- added search query param to the `drep/getVotes` [Issue 640](https://github.com/IntersectMBO/govtool/issues/640)
- added filtering and sorting capabilities to the `drep/list` [Issue 722](https://github.com/IntersectMBO/govtool/issues/722)
- added drepView and txHash to the `ada-holder/get-current-delegation` [Issue 689](https://github.com/IntersectMBO/govtool/issues/689)
- addded latestTxHash to the `drep/info` and `drep/list` endpoints [Issue 627](https://github.com/IntersectMBO/govtool/issues/627)
- added `txHash` to `drep/getVotes` [Issue 626](https://github.com/IntersectMBO/govtool/issues/626)
- added `references` to all proposal related endpoints
- added `epochNo` and `date` to `drep/getVotes` and `proposal/get`
- Added `isRegisteredAsSoleVoter` and `wasRegisteredAsSoleVoter` fields to the drep/info response [Issue 212](https://github.com/IntersectMBO/govtool/issues/212)
- Abandoning registration as DRep [Issue 151](https://github.com/IntersectMBO/govtool/issues/151)
- Abandoning GA creation [Issue 359](https://github.com/IntersectMBO/govtool/issues/359)
- Choose GA type - GA Submiter [Issue 358](https://github.com/IntersectMBO/govtool/issues/358)
- Create Automated Voting Options component [Issue 216](https://github.com/IntersectMBO/govtool/issues/216)
- Change step 3 components [Issue 152](https://github.com/intersectMBO/govtool/issues/152)
- Add possibility to vote on behalf of myself - Sole Voter [Issue 119](https://github.com/IntersectMBO/govtool/issues/119)
- Create DRep registration page about roles [Issue 205](https://github.com/IntersectMBO/govtool/issues/205)
- Create Checkbox component. Improve Field and ControlledField [Issue 177](https://github.com/IntersectMBO/govtool/pull/177)
- Vitest unit tests added for utils functions [Issue 81](https://github.com/IntersectMBO/govtool/issues/81)
- i18next library added to FE [Issue 80](https://github.com/IntersectMBO/govtool/issues/80)
- Add possibility to vote on behalf of myself - Sole Voter [Issue 119](https://github.com/IntersectMBO/govtool/issues/119)
- Added Nix Flakes configurtion to handle unified developers setup [Issue 526](https://github.com/IntersectMBO/govtool/issues/526)
- Add missing test to utils [Issue 500](https://github.com/IntersectMBO/govtool/issues/500).
- DRep metadata builder [Issue 497](https://github.com/IntersectMBO/govtool/issues/497)
- Add generate jsonld function [Issue 451](https://github.com/IntersectMBO/govtool/issues/451)
- Create GA review subbmision page [Issue 362](https://github.com/IntersectMBO/govtool/issues/362)
- Create GA creation form [Issue 360](https://github.com/IntersectMBO/govtool/issues/360)
- Create TextArea [Issue 110](https://github.com/IntersectMBO/govtool/issues/110)
- Choose GA type - GA Submiter [Issue 358](https://github.com/IntersectMBO/govtool/issues/358)
- Add on-chain inputs validation [Issue 377](https://github.com/IntersectMBO/govtool/issues/377)
- Add hash and validation of the metadata [Issue 378](https://github.com/IntersectMBO/govtool/issues/378)
- Add githubusercontent.com and ipfs.io to content security policy header [Issue 451](https://github.com/IntersectMBO/govtool/issues/451)
- Add frontend test workflow on github actions [Issue 500](https://github.com/IntersectMBO/govtool/issues/500)
- Add type check & lint to github actions [Issue 512](https://github.com/IntersectMBO/govtool/issues/512)
- Add eslint & prettier to frontend package [Issue 166](https://github.com/IntersectMBO/govtool/issues/166)
- Add DRep list pagination [Issue 740](https://github.com/IntersectMBO/govtool/issues/740)
- Add PDF pillar [Issue 1090](https://github.com/IntersectMBO/govtool/issues/1090)
- Replace govtool-wrapper governance action creation in favor of pdf-pillar [Issue 1284](https://github.com/IntersectMBO/govtool/issues/1284)
- Add sentry environment config [Issue 1324](https://github.com/IntersectMBO/govtool/issues/1324)
- Add proposal discussion pillar to home page [Issue 1431](https://github.com/IntersectMBO/govtool/issues/1431)
- Enable coverage tests report

### Fixed

- silenced `Thread killed by timeout manager` sentry log [Issue 1417](https://github.com/IntersectMBO/govtool/issues/1417)
- silenced `Warp: Client closed connection prematurely` error [Issue 1422](https://github.com/IntersectMBO/govtool/issues/1422)
- backend is now compiled with -threaded [Issue 1148](https://github.com/IntersectMBO/govtool/issues/1148)
- drep/get-voting-power no longer throws 500 for non-existing dreps. Instead it returns 0 [Issue 1093](https://github.com/IntersectMBO/govtool/issues/1093)
- proposal/list no longer throws 500 error when proposal's url is incorrect [Issue 1073](https://github.com/IntersectMBO/govtool/issues/1073)
- drep/list sql fix (now the drep type is correct) [Issue 957](https://github.com/IntersectMBO/govtool/issues/957)
- drep/list sql fix (now the latest tx date is correct) [Issue 826](https://github.com/IntersectMBO/govtool/issues/826)
- drep/info no longer returns null values [Issue 720](https://github.com/IntersectMBO/govtool/issues/720)
- drep/getVotes no longer returns 500 [Issue 685](https://github.com/IntersectMBO/govtool/issues/685)
- drep/info no longer returns 500 [Issue 676](https://github.com/IntersectMBO/govtool/issues/676)
- proposal/list search is case insensitive now [Issue 582](https://github.com/IntersectMBO/govtool/issues/582)
- proposal/list now takes optional `search` query param [Issue 566](https://github.com/IntersectMBO/govtool/issues/566)
- Fix possible sql error when there would be no predefined drep voting pwoer [Issue 501](https://github.com/IntersectMBO/govtool/issues/501)
- Fix drep type detection when changing metadata [Issue 333](https://github.com/IntersectMBO/govtool/issues/333)
- Fix make button disble when wallet tries connect [Issue 265](https://github.com/IntersectMBO/govtool/issues/265)
- Fix drep voting power calculation [Issue 231](https://github.com/IntersectMBO/govtool/issues/231)
- Fix proposal/list and network/metrics bug that appeared when noone has delegated their funds either to drep_always_abstain or drep_always_no_confidence [Issue 231](https://github.com/IntersectMBO/govtool/issues/231)
- Fix GA details [Issue 272](https://github.com/IntersectMBO/govtool/issues/272)
- Fix copy for maintenance page [Issue 180](https://github.com/IntersectMBO/govtool/issues/180)
- Fix misleading metadata hash text [Issue 90](https://github.com/IntersectMBO/govtool/issues/90)
- Fixed vote calculation problems related to NoConfidence DRep [Issue 59](https://github.com/IntersectMBO/govtool/issues/59)
- Fixed ada-holder/get-current-delegation error when delegated to NoConfidence or AlwaysAbstain dreps. [Issue 82](https://github.com/IntersectMBO/govtool/issues/82)
- Fixed deployment scripts to address [Issue 171](https://github.com/IntersectMBO/govtool/issues/171).
- Fixed get drep voting power incorrectly executed endpoint [Issue 280](https://github.com/IntersectMBO/govtool/issues/280).
- Fixed CSP settings to allow error reports with Sentry [Issue 291](https://github.com/IntersectMBO/govtool/issues/291).
- Fix frontend package tests [Issue 500](https://github.com/IntersectMBO/govtool/issues/500).
- Fix all the existing eslint errors [Issue 514](https://github.com/IntersectMBO/govtool/issues/514)
- Fix all the existing typescript errors [Issue 514](https://github.com/IntersectMBO/govtool/issues/514)
- Fix endless spinner on a dashboard [Issue 539](https://github.com/IntersectMBO/govtool/issues/539)
- Remove wrongly appended `Yourself` filter on DRep Directory [Issue 1028](https://github.com/IntersectMBO/govtool/issues/1028)
- Fix validation of uris in metadata [Issue 1011](https://github.com/IntersectMBO/govtool/issues/1011)
- Fix wrong link to the GA Details once it is in progress [Issue 1252](https://github.com/IntersectMBO/govtool/issues/1252)
- Fix validation of the GAs with missing references [Issue 1282](https://github.com/IntersectMBO/govtool/issues/1282)
- Fix displaying the GA Markdowns [Issue 1244](https://github.com/IntersectMBO/govtool/issues/1244)
- Fix app crash on voting on the GA without the connected wallet before [Issue 1313](https://github.com/IntersectMBO/govtool/issues/1313)
- Fix the navigation to Home from Proposal pillar on disconnected wallet [Issue 1355](https://github.com/IntersectMBO/govtool/issues/1355)
- Fix navigation over Proposal discussion forum pillar [Issue 1436](https://github.com/IntersectMBO/govtool/issues/1436)
- Fix building the frontend image [Issue 1583](https://github.com/IntersectMBO/govtool/issues/1583)
- Correct text of the governance action type [Issue 651](https://github.com/IntersectMBO/govtool/issues/651)
- Fix displaying modals to not block signing transactions [Issue 710](https://github.com/IntersectMBO/govtool/issues/710)

### Changed

- `proposal.about` changed to `proposal.abstract`
- `drep/info` now returns 4 different tx hashes instead of one latest tx hash [Issue 688](https://github.com/IntersectMBO/govtool/issues/688)
- `proposal/list` allows user to search by tx hash [Issue 603](https://github.com/IntersectMBO/govtool/issues/603)
- `proposal/list` returns additional data such ass `expiryEpochNo`, `createdEpochNo`, `title`, `about`, `motivation`,
  `rationale`. `TreasuryWithdrawals` GAs also got nicely formated details. [Issue 372](https://github.com/IntersectMBO/govtool/issues/372)
- `drep/list` now return also `status` and `type` fields. Also it now returns the retired dreps, and you can search for given drep by name using optional query parameter. If the drep name is passed exactly, then you can even find a drep that's sole voter. [Issue 446](https://github.com/IntersectMBO/govtool/issues/446)
- `drep/list` and `drep/info` endpoints now return additional data such as metadata url and hash, and voting power [Issue 223](https://github.com/IntersectMBO/govtool/issues/223)
- `drep/info` now does not return sole voters (dreps without metadata) [Issue 317](https://github.com/IntersectMBO/govtool/issues/317)
- `isRegistered` and `wasRegistered` fields in the drep/info endpoint changed to `isRegisteredAsDRep` and `wasRegisteredAsDRep` respectively [Issue 212](https://github.com/IntersectMBO/govtool/issues/212)
- Update Cardano-Serialization-Lib to 12.0.0-alpha.16 [Issue 156](https://github.com/IntersectMBO/govtool/issues/156)
- Changed and improved working conventions docs, PR template and codeowners file, addressing [Issue 88](https://github.com/IntersectMBO/govtool/issues/88).
- Changed Node version from 8.7.1-pre to 8.8.0-pre and DbSync version from sancho-2-3-0 to sancho-4-0-0-fix-config, addressing also [Issue 181](https://github.com/IntersectMBO/govtool/issues/181).
- Reorganized repository to fit new conventions [Issue 85](https://github.com/IntersectMBO/govtool/issues/85).
- Renamed project from VVA to GovTool [Issue 97](https://github.com/IntersectMBO/govtool/issues/97).
- (`docs/update-working-conventions`) Addressing [Issue 25](https://github.com/IntersectMBO/govtool/issues/25) changed working conventions documentation to improve intended flows.
- Adjusted Nix configuration to meet projects needs [Issue 187](https://github.com/IntersectMBO/govtool/issues/187).
- Integrated OAuth to securely notify about deployment status in Slack [Issue 194](https://github.com/IntersectMBO/govtool/issues/194).
- Streamlined the application build and deployment process, thereby accelerating continuous delivery (CD) and reducing the resource burden [Issue 246](https://github.com/IntersectMBO/govtool/issues/246).
- Applied unified policy on Docker images tagging [Issue 320](https://github.com/IntersectMBO/govtool/issues/320).
- Reorganised deployment Makefiles in order to better document the process and easier management [Issue 385](https://github.com/IntersectMBO/govtool/issues/385).
- Added a grafana panel to track all the deploys on the target machines [Issue 361](https://github.com/IntersectMBO/govtool/issues/361).
- Check a GA metadata is valid [Issue 535](https://github.com/IntersectMBO/govtool/issues/535)
- Update Cardano Serialization Lib to 12.0.0-alpha.19 [Issue 521](https://github.com/IntersectMBO/govtool/issues/521)
- Extend the eslint config to apply to the style guide of the project [Issue 514](https://github.com/IntersectMBO/govtool/issues/514)
- Update frontend package readme to reflect recent changes [Issue 543](https://github.com/IntersectMBO/govtool/issues/543)
- Change input selection strategy to 3 (random) [Issue 575](https://github.com/IntersectMBO/govtool/issues/575)
- Changed documents to prepare for open source [Issue 737](https://github.com/IntersectMBO/govtool/issues/737)
- Changed copy on maintenance page [Issue 753](https://github.com/IntersectMBO/govtool/issues/753)
- Update link to docs [Issue 1246](https://github.com/IntersectMBO/govtool/issues/1246)
- Change label of Proposal Discussion nav item [Issue 1349](https://github.com/IntersectMBO/govtool/issues/1349)
- Change DRep without metadata name from "Sole Voter" to "Direct Voter" [Issue 880](https://github.com/IntersectMBO/govtool/issues/880)
- Change style of url button to trim the file name [Issue 655](https://github.com/IntersectMBO/govtool/issues/655)
- Change regex for parsing urls to match urls without protocol [Issue 655](https://github.com/IntersectMBO/govtool/issues/655)

### Removed

-

## [sancho-v1.0.2-alpha](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.0-alpha) 2023-04-05

## [sancho-v1.0.0](https://github.com/IntersectMBO/govtool/releases/tag/sancho-v1.0.0) 2023-12-17

- Import code to new repository
