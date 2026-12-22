Scrapsheets is a programmable data OS shaped like a spreadsheet. Every table is a queryable database, every query result
is a shareable table, every portal is a live data stream, and every sheet is an API. The library works without an
account: bundled datasets, example queries that join them with `@sheet_id` refs, live portals, and a first-run tutorial.
Where it is going: Scrapscript formulas, which are content-addressed programs, are the part nobody else can copy.
[Twinkling lights and nested loops](https://www.lri.fr/~mbl/Stanford/CS477/papers/Nardi-Twinkling-IJMMS.pdf) is the
paper behind it.

```nu
deno task build
deno task dev
deno task test
deno task status
git config core.hooksPath .githooks  # once per git clone; jj ci and jj push run the hooks without it
watch src { try { cp -vu src/* dist ; elm make src/Main.elm --debug --output=dist/index.js } }  # watch mode
```

`.githooks/pre-commit` runs every check that needs no network: gitleaks, shellcheck, format, lint, elm-review, the
schema round-trip in a throwaway Postgres, and `deno task test` with its type check. It stores the suite's CPU seconds
in `.git/suite-cpu`. `.githooks/pre-push` runs `deno audit`, which needs the network, and fails when the suite used more
than 160 CPU seconds.

`deno task status` grades every likely failure mode of the deployed service and exits nonzero when one is below 1.0. 1.0
is the minimum passing grade, and 0.0 is total failure. snitch runs it every hour and mails the result each morning. The
command gives `GET /status` 0.8 s and adds two conditions of its own: the answer came in time, and it graded enough
conditions.

The server refuses to start without `JWT_SECRET`, `TOKEN_SECRET` and `DSN_ENCRYPTION_KEY`. Each is a long random string
that stays the same across restarts. A changed value drops every session, makes every stored connection string
unreadable, and changes every webhook signing key.

Every failure is a row on `net-hook:errors`, so `select * from @net-hook:errors` is the error log. Set `OPERATOR_EMAIL`
to read all of it: `seed()` grants that address a viewer row on the next boot. Every other reader gets only the failures
that their own account caused.

## HTTP API

The base is `https://sheets-api.scrap.land`. `:id` is a sheet id, such as `table:abc`. A request carries your login, or
`scrapsheets-key` for one sheet. A refusal names the count and the limit. Past a rate limit the answer is a 429.

- `GET /status`: the grades as JSON. It answers 503 when a condition is below 1.0, and it needs no login.
- `GET /sheet/:id`, `POST /sheet/:id`: read rows, or append `{"rows":[{"city":"Oslo"}]}`, keyed by column name. An
  append checks the column types first, and a batch is all or nothing. A sheet with two columns of one name is refused
  until you rename one.
- `GET /openapi/:id`: the read and the write, generated from the sheet's own columns.
- `POST /mcp/:id`: MCP over one sheet. An agent lists, reads, queries and writes that sheet, reads the resource
  `sheet://:id`, and has the prompt `describe_sheet`.
- `GET /export/:id.csv`, `GET /export/:id.parquet`: the sheet as a file.
- `POST /library/:id/secret`: `{"name":"weather","value":"..."}` sets a secret. A second write rotates it, and the value
  before still verifies until a third write. `{"name":"api"}` with no value mints a key for this one sheet and answers
  it once; `api-read` mints the read-only key. `hook` is the webhook signing key. `hook:stripe`, `hook:github` or
  `hook:shopify` checks that provider's own signature against its own header. `GET` answers names and timestamps, never
  a value.
- `POST /net/:id`: a webhook delivery becomes a row. It must be signed, and each signature is accepted once. A `v2`
  signature covers the timestamp, the path with its query, and the body. The older `v1` covers the body alone.
  `meta.scheme` on each row says which one verified it.
- `GET /library/:id/hook`: the sheet's signing secret, and a runnable `curl` line.
- `POST /library/:id/webhook`: `{"url":"https://..."}` names a receiver. The server sends it a signed `"event":"ping"`
  and registers it only on a 2xx. Then each change to the sheet is posted there, signed as an inbound delivery is. `GET`
  lists each url with its last outcome. Ten failures in a row stop a receiver until the same `POST`. `DELETE` with the
  url removes it.
- `POST /library/:id/preflight`: `{"url","headers","method","body"}` runs a feed's request once and stores no run.
- `POST /library/:id/run`: poll a feed now. `{"cursor":"2024-01-31"}` asks the feed again from that date.
- `POST /import/preview`, `POST /import/csv?types={"col":"num"}`: the guessed type of each column of a CSV, then the
  sheet made with the types that you settled. A value that does not fit its type is refused by line.
- `POST /library/:id/link`: `{"days":7,"password":"..."}` mints a view-only link. Both are optional. The token carries
  an HMAC of the password under `TOKEN_SECRET`, never the password.
- `POST /library/:id/public`: refused, by column and row, while a cell holds an API key or personal data.
  `"personal":true` allows the personal data.
- `GET /library/freshness`: one row per feed, webhook and alert: the last run, the last success, and the runs since.
- `GET /library/lineage`: one row per query, alert or chart and the sheet it reads. `columns` names the columns it
  reads: `*` for all, `?` where nothing could check.
- `GET /sheet/library:audit`: who did what to which sheet, and `via` which door. An owner or editor reads every row
  about their sheet. A refused request is not in it.
- `POST /sell/:id`: `{"price":0,"license":"own"}` lists a sheet in the shop. `LICENSES` in `main.ts` lists the values.
- `POST /shop/:sell_id/report`: `{"reason":"..."}` reports a listing, once per account. The reports are the sheet
  `net-hook:reports`. The operator closes one with `POST /shop/:sell_id/review` and `{"action":"keep"}` or
  `{"action":"takedown"}`. `deno task status` fails while a report waits.

`library:freshness`, `library:lineage` and `library:audit` are sheets, so `select * from @library:audit` works.

```sh
curl -X POST "https://sheets-api.scrap.land/sheet/$sheet_id" -H "scrapsheets-key: $key" \
  -H 'Content-Type: application/json' -d '{"rows":[{"city":"Oslo","population":709037}]}'

body='{"hello":"world"}'
path="/net/$sheet_id"
t=$(date +%s)
sig=$(printf '%s\n%s\n%s' "$t" "$path" "$body" | openssl dgst -sha256 -hmac "$secret" -r | cut -d' ' -f1)
curl -X POST "https://sheets-api.scrap.land$path" -H 'Content-Type: application/json' \
  -H "scrapsheets-signature: t=$t,v2=$sig" -d "$body"
```

A net-http sheet is a feed. Its settings:

- `mode`: `append` keeps the whole log, and it is the default. `replace`: a good run deletes the earlier good runs, and
  a failed run deletes nothing. `upsert`: `key` names the field that identifies a row, and a run supersedes the earlier
  runs that hold the same keys.
- `rows_path` names the array that is the rows, in a JSON envelope or an XML document.
- Headers and body take `{{secret:name}}`, resolved at fetch time, so the document never holds the token. `{{cursor}}`
  in a body is the moment the last good poll started.
- `cron` and `timezone` run a feed or an alert on a calendar, such as `0 9 * * 1-5` in `America/Chicago`.
  `business_day: 3` with `0 9 * * *` runs on the third weekday of each month, and holidays are not skipped.
  `upstream: true` on an alert also runs it when a feed it reads stores a new row.
- The body is read by the type that the answer declares: CSV, TSV, NDJSON, gzip, RSS, Atom, Parquet, XML, the one table
  of an HTML page, or the one readable member of a zip. A body that its type cannot parse is a failed run.
- A run whose columns differ from the run before is one failed run that keeps its rows. `meta.shape_change` names the
  columns added, dropped and retyped.
- The same body twice is one row. A failed poll is in the feed's log and not in a query over the feed.
- The poller skips a paused sheet, and the status check leaves it out of the liveness grades.

## polite scraper

Every request this server makes to somebody else's host carries the user agent `Scrapsheets/1.0 (+this page)`. It is the
poller behind net-http sheets and the page's `/proxy`, and nothing else. The poller asks one host at most once per
`HOST_GAP_MS` (`main.ts` names the number) however many sheets point there. It reads a feed that answers in pages to its
end within that one poll, bounded by `PAGE_MAX`. It honours `Retry-After` for every sheet on that host, it follows at
most five redirects, and it stops retrying a feed after three failures in a row. To keep it off a host, block that user
agent; to ask about it, open an issue here.

## Architecture notes

- NOTE: `package.json` holds only npm `overrides`:

  ```json
  { "react-native-fs": "npm:empty-npm-package@1.0.0", "glob": "14.0.6", "uuid": "11.1.1", "parse5": "8.1.1" }
  ```

  alasql's optional `react-native-fs` pulled in react-native, shell-quote and image-size, and nothing in Deno loads
  them. rimraf 5 under the automerge nodefs adapter calls only `glob` and `globSync`, and glob 14 keeps both.
  automerge-repo calls only uuid's `v4`. jsdom 26, which only the tests load, asks for parse5 7, whose fix for
  GHSA-wp8c-jm64-5g84 is in 8.1.1. `deno.json` sets `nodeModulesDir: "none"`, because a `package.json` alone makes Deno
  want a `node_modules`. Alternative: `deno audit --ignore` for each advisory, with a reason. It keeps the vulnerable
  code in the lock, and each ignore is a promise that someone has to check again on every bump.

- NOTE: The API runs on pc at `sheets-api.scrap.land`, through the Cloudflare tunnel to pc's `scrapsheets` unit. The
  tunnel needs a Cloudflare-proxied name, and the free certificate covers one label under `scrap.land`. So the API left
  `api.sheets.scrap.land`. Alternative: keep that name with Advanced Certificate Manager. It costs about $10 a month,
  and a backlog item below holds it until it pays.

- NOTE: The `scrapsheets` unit drops every packet to loopback, the LAN, the tailnet and link-local (`IPAddressDeny` in
  `/etc/nixos/flake.nix`). It reaches Postgres on its socket, and the tunnel reaches it on `/run/scrapsheets/web.sock`.
  `safeFetch` and the codex guard check a host by DNS, then connect by name, so a name that rebinds between the two
  could reach pc's own services. The fence stops it in the kernel. Alternative: connect to the address the check
  resolved. Deno's `fetch` cannot pin an address, and a pinned TLS connection needs the name for SNI.

## TODO

A queue, not a history. An item with one code site is a `TODO:` comment at that site.

- TODO: A restart of the `scrapsheets` unit stops the old server in under 5 s.
  1. On 2026-12-20, two stops in a row reached systemd's 90 s stop timeout and ended in SIGKILL, and the API answered
     502 until then. The stop on 2026-12-16 was instant.
  2. Find why `deno serve` outlives SIGTERM: `main.ts` registers no signal listener. Check first whether it waits for
     open connections from cloudflared or the sync sockets.
  3. Then exit on SIGTERM in `main.ts`, or lower `TimeoutStopSec` in `/etc/nixos/flake.nix`.

- TODO: `deno task test` finishes in under 10 s on pc, and with another project's tests running on the Mac or on pc.
  1. Find the bottleneck first: time each jsdom file inside the parallel run, not alone. Each test in sync, library,
     page and glue costs about 0.5 s of CPU, and more workers do not help.
  2. Then cut boots or split `sync_test.ts`, keeping the `glue(` pairs even.

- TODO: You open a demo pipeline for your line of work, and it runs on live data.
  1. Decided (you, 6 Nov): the municipal budget watchdog first, on a Socrata open-data portal (public JSON, no key). The
     static half ships: `cityCheckbook` and the budget-burn queries in `src/examples.mjs`.
  2. A bundled sheet cannot poll, since `pollNetOnce` reads only `sheet` rows. Have `seed()` write one public `net-http`
     sheet, owned by the sentinel, polling a Socrata `resource/<id>.json` with `page_by: offset` and `mode: replace`.
     Pick a dataset with monthly appropriation and spend by department.
  3. Point the demo queries at that sheet, and check how the page resolves a public `@net-http:` ref (`sheets()`'s
     loader); the server resolves it through `sheet()`.
  4. The feed's liveness condition in `GET /status` then covers the demo with no new condition.
  5. Then the restaurant-group weekly P&L, fund 13F drift, the contractor WIP schedule, and the solo consultant's
     business in six sheets.
  6. Then by field: finance, health, legal, real estate, operations, commerce, civic, energy, go-to-market.

- TODO: You see timestamps in your own zone and numbers with your locale's separators, and a timestamp means the same
  instant to every reader.
  1. Decided (you, 6 Nov): two nullable columns, `usr.zone` (IANA name) and `usr.locale` (BCP 47). A null reads as UTC
     and `en-US`. Alternative: a `usr_setting` table; it adds a noun before a third setting exists. You run `db:apply`
     before the deploy.
  2. Store UTC. Make `date`, `time`, `datetime` and `timestamptz` four types in `COLUMN_TYPES`, with the three
     language-boundary copies.
  3. Render in the viewer's zone, read from that setting, never from the browser's guess. Do the arithmetic through
     `Intl.DateTimeFormat` with `timeZone`. `table:timezones` holds the offsets and does not hold the transition dates.
  4. Read the locale where `formatNumber` reads the format, so the cell, the stats row and the totals row change
     together. Today the separator is always `,` and the point is always `.`.
  5. Add a custom mask only after a second real use asks for one.

- TODO: You: Neon bills nothing for scrapsheets.
  1. Delete the Neon project `ep-soft-fog-aekyeqpn` in the Neon console. pc holds every Neon row, and no Neon API key is
     on pc.
  2. Stripe waits (you, 17 Nov). Then point the webhook at `https://sheets-api.scrap.land/stripe`.
  3. Asked 2026-11-17.

- TODO: You: The API answers at api.sheets.scrap.land again, through pc's tunnel.
  1. Buy Advanced Certificate Manager, about $10/month, once it makes economic sense. Cloudflare's free certificate
     covers `*.scrap.land`, one label deep.
  2. Add `api.sheets.scrap.land` to the advanced pack beside `sheets.scrap.land`, then a proxied CNAME to
     `5fbc95ea-fe6b-42a5-81d7-a038bea896d0.cfargotunnel.com` and an ingress line in `/etc/nixos/flake.nix`.
  3. Then decide whether `API_BASE` moves back, or both names serve.

- TODO: A table refuses a write that breaks a rule beyond one cell: a row-count range, a freshness bound, a reference.
  1. A table's `data[0]` is its column array, so a sheet-level check needs a root key, `check`, beside `type` and
     `data`. A row-count min cannot hold, since deletes arrive over sync, which refuses nothing; a max repeats
     `assertRoom` per sheet. Build it only for a sheet that needs one.
  2. Freshness bound and referential integrity wait on row identity (see the cell-note item).

- TODO: A cell holds a reference, a file, or a quantity with its unit.
  1. Reference: a cell that holds another sheet's key, checked on write. It waits on row identity (see the cell-note
     item).
  2. Attachment: waits on a file store, and none exists. Decide the store first.
  3. Unit of measure: a quantity plus a unit. Adding lbs to kg is refused the same way two currencies are.

- TODO: You add a column that is an expression over its own row, and colour a cell by a rule over that row.
  1. Decided: the glue computes on each `docChanged` and overlays read-only values before sort, filter, shade and stats
     read them. A row whose expression throws refuses the read and names the row and the column.
     - Decide first: the type, declared on the column and checked, or inferred through `selectTypes`.
  2. A computed column is an `expr` field on the column object. `src/sql.mjs` evaluates it in both hosts through AlaSQL,
     one `select (<expr>) as [v] from ?` per computed column, zipped back by row index. It is never stored.
  3. An expression refuses refs, subqueries and `SHEET(`, `AGGREGATES` calls, `over`, `?` parameters, another computed
     column, and `VOLATILE` calls. `namesIn()` checks that every name is a stored column of the same sheet, with
     `nearest()`.
  4. Coerce through `checkColumnTypes` before evaluating, or `"3" + "2"` concatenates. `GET /sheet/:id` does not run
     that check today, so adding it makes a sheet with one bad numeric cell refuse `GET`.
  5. Every read computes: `sheet()` into `named()`, and `loadRefs` in both hosts, which gains an engine argument. A
     server query must not compute twice. `GET /sheet/:id` gains the `MAX_QUERY_MS` race, and caps on computed columns
     per sheet and on expression length.
  6. Every write refuses a computed column: `POST /sheet/:id`, `write_cells`, paste, fill-down, the cleaning verbs and
     split. OpenAPI marks it `readOnly`. `atRisk` warns when a rename or delete takes a column an expression names.
  7. A colour rule over the whole row is the arrangement's `shade`, driven by a per-row expression, after step 6.
  8. Defaults and generated values (created-at, row hash, sequence) are their own item on the same field.

- TODO: You write a note on a cell and discuss it in a thread.
  1. Decide row identity first. `data` is a positional array that `rowSplices`, `rowDeletions` and the `move` patch
     address by index, so an insert above a noted row moves the note to its neighbour.
  2. Then decide where the note lives. Not an extra field on the row object: `named()` drops it from every read.
  3. The view: a marker on the cell, the note on hover or on a shortcut, and a `DocMsg`, so undo, the viewer refusal and
     sync use the paths already written.
  4. A thread is a list of notes, each with a parent and an author, stored in the same place.

- TODO: You find a sheet by what is in its cells.
  1. Cell contents need every document. Decide first whether that is a server route that spends each sheet's budget.
  2. Semantic search after that.

- TODO: You turn addresses into points, draw them on a map, and find the nearest one.
  1. Decide the geocoder first. It is an outside service with an account and a usage policy. Its key goes in the secret
     store.
  2. A geo column type: point, polygon, address. `point_in_polygon()` and `polygon_area_km2()` already take these
     shapes.
  3. Geocode and reverse geocode, with a match-confidence column. For address dedupe, reuse `soundex` and `similarity`.
  4. A map chart kind: one `CHART_KINDS` row and its `kindSpec` copy. Boundary datasets are shop tables.
  5. Nearest point without measuring every pair. Answer first: can one shared `ASOF(...)` from-function cross the host
     difference (`from.SHEET` is written three times), and how does `checkJoinRows` learn not to charge a merge?
  6. Drive time and reprojection. Each needs an outside service.

- TODO: You connect a feed behind OAuth, and a SaaS source without a code change.
  1. The OAuth authorization-code flow with automatic refresh, built on the secret store. The refresh token is a secret,
     and the access token is written back beside it, never into the document.
  2. A static egress IP. pc egresses from a home connection, so decide on a proxy before promising one.
  3. A `connector` sheet holds a definition: a name, one set of net-http fields per endpoint, and auth. Applying it
     writes the net-http documents it describes. `pollNetOnce` stays the one poller.
  4. Build Google Sheets, Airtable and Notion first, then the rest by how many demos each one unblocks: accounting,
     payments, commerce, CRM, support, project, dev, ads, HR, comms, vertical.
  5. Bidirectional sync reads the same definition in the other direction, and waits on the actions item.

- TODO: You post a form, forward an email or send a text, and it becomes a row.
  1. Decide the inbound mail and SMS providers first. Each is an account, and its webhook signature scheme is part of
     the choice.
  2. A form generated from the column types, served per net-hook sheet, with a thank-you page. It runs the bad-row
     check. A form cannot sign, so it needs `rateLimit(callerIp)` plus a spend.
  3. A filter: a predicate on the sheet drops an event before it is stored.
  4. Response templating: the sheet picks the status and the body.
  5. Email-in and SMS-in, one address per sheet, on the same path. File uploads wait on the attachment type.

- TODO: An alert reaches your phone.
  1. Waits (you, 6 Nov): build only once you can set VAPID keys in pc's `.env`, so status does not sit red. Web push
     first. Decide the signing library, and spike it: `npm:web-push` has a reported Deno failure; `jsr:@negrel/webpush`
     sends around `safeFetch`; `web-push-neo` exposes the request details so `safeFetch` can send them (the suggestion).
  2. Subscriptions are a new `schema/db.sql` table (`usr_id`, unique `endpoint`, `p256dh`, `auth`, `failures`), pruned
     on a 404 or 410. Allowlist the push services' hosts as well as `safeFetch`.
  3. VAPID keys go in pc's `.env`. Missing keys follow the `RESEND_API_KEY` pattern. `to: push` means the alert owner's
     devices, and the run row writes `push`, never an endpoint.
  4. `src/sw.js` gains `push` and `notificationclick`. `clients` may join `BROWSER_GLOBALS`, and the `sync_test.ts`
     worker tests need `registration.showNotification` on their `self`.
  5. SMS needs a carrier account. It is a sender beside `sendAlertUrl`, picked by the destination.

- TODO: A sheet sends something, you see what it will send first, and a failure is retried and kept.
  1. Decide first: an `action` sheet type is a `schema/db.sql` check-constraint change.
  2. Dry run first. An action sheet shows exactly what it would send, one row per request, and sends nothing.
  3. An HTTP action through `safeFetch`, with a templated body that resolves `{{secret:name}}`.
  4. An approval gate before a batch. A blast-radius cap refuses past N recipients, beside `sendWithinQuota`.
  5. Per row, exactly once: an idempotency key per row, a queue with bounded retries and backoff, and a dead-letter
     sheet.
  6. Built-in actions: email, Slack, a calendar event, and a codex write. Who ran what goes in `audit` through
     `record()`.

- TODO: You solve for an input with goal seek or a constrained optimizer.
  1. Decide first how the objective is named: a snippet ref, a query re-run with a bound parameter, or a Scrapscript
     lambda (none exists yet).
  2. Build goal seek on the chosen form, then add constraints.

- TODO: A model fills a column, and you ask for a query in words and read the SQL before it runs.
  1. Decide first where the key lives and how the cost cap works: a secret per account, and a `spend()`-style token
     budget checked before the call.
  2. Classify, extract, summarize or translate per row, cached by row hash so a re-run costs nothing.
  3. Words to SQL, using the schema that `describe` reads. The SQL is shown for review and never runs unseen.
  4. Document to table. Entity resolution by embedding. A prompt eval sheet is an ordinary sheet.

- TODO: A report arrives as a PDF, on a schedule.
  1. Decide the PDF writer first.
  2. A print layout: headers, page breaks, a title page.
  3. Prose with live sheet embeds: a dashboard sheet's print render.
  4. Scheduled delivery is an alert with an attachment, bounded by `sendWithinQuota`.

- TODO: You grant a group access, sign in with your company's SSO, and hand your sheets over when you leave.
  1. Decide the schema first: a `grp` table and a `grp_usr` table, with a group arm in `sheet_usr`.
  2. Teams, groups and org accounts.
  3. SSO, SAML and SCIM, through established libraries.
  4. Ownership transfer and offboarding.

- TODO: You browse the shop by category, preview a dataset before you buy it, and see where it came from.
  1. Category, source and cadence: each needs a column on `sheet`, a backfill for the seeded listings, and the
     deploy-before-constraint order.
  2. A free first-N-rows sample of a `table` listing, on a public route beside `GET /shop`. Decide first: spend the
     seller's budget or not; store the `personal` claim or scan `KEY_SHAPES` only; how to bound `audit` growth from a
     public route.
  3. Collections: curated bundles of related sheets.
  4. "Used by N sheets", and buyer ratings on a route and table of their own.
  5. A manifest per dataset: source URL, license, attribution, cadence, owner, refresh state, a redistribution flag, and
     pinned versions with a changelog.

- TODO: You buy a cleaned public dataset nobody else sells.
  1. Decide first which dataset to build first: the spines (orgs, people, parcels), the local-events table, or a
     crosswalk.
  2. Shared normalization: column names, date formats and code sets, the same across every shop dataset.
  3. Each dataset is a net-http pipeline with its source, license and cadence stated.
  4. Then by demand: government, markets, health, hazard, energy, property and trade, retail and ag, education, legal,
     tech.

- TODO: A seller gets paid, sells a feed by subscription, and sees what sells.
  1. Stripe Connect onboarding and payouts need your Stripe account setup. Today the money stays on the platform.
  2. Tax and VAT, invoices and receipts.
  3. A recurring price, then usage-based metering, then tiers, trials, coupons and refunds.
  4. A seller dashboard: revenue, subscribers, churn and per-sheet analytics.
  5. License enforcement on cancellation. Private and org-only listings, bundles and referral credit.

- TODO: You edit a sheet on a phone, and on a plane.
  1. Decide first which touch gestures replace the keyboard verbs.
  2. Responsive, touch-friendly cell editing and swipe navigation.
  3. IndexedDB-first data sync. Automerge already uses IndexedDB, and `src/sw.js` already opens the shell offline.

- TODO: A sheet lives in git, and you drive it from a CLI.
  1. The text definition is the workspace zip's `manifest.json` plus each sheet's settings JSON.
  2. A CLI: push and pull CSVs, run queries, tail run logs. Decide first the auth: a `scrapsheets-key` reaches only
     `/sheet/:id`, `/openapi/:id` and `/mcp/:id`. A CSV push suggests `POST /sheet/:id` taking `text/csv` through
     `readImport()`.
  3. Thin typed client SDKs, generated from `GET /openapi/:id`.

- TODO: You run it yourself, and you move your workspace in.
  1. A docker image, for customers who cannot send data anywhere. Decide first whether self-hosting is a product.
  2. Workspace import of the `library.zip` shape. Decide first: the body cap (one exempt path at `WORKSPACE_BYTES_MAX`),
     ids and ref rewriting, feeds paused and alerts snoozed on arrival, `enum:` types, what the zip loses (column keys,
     the arrangement, null against `""`, JSON object cells, secrets, webhooks, shares), and refusing portal, template
     and purchased sheets.
  3. Validate everything, create the N documents, then insert every `sheet` and `sheet_usr` row in one transaction,
     under `assertSheetsQuota` with an `adding` count and `assertRoom` per sheet. On failure, delete the documents.

- TODO: A large sheet scrolls, and a million-row join runs.
  1. Virtualized rendering. Decided: past 500 drawn rows, rows take a fixed height and clip wrapped text, and only the
     window plus the focus row render. Design first: the window floor (jsdom reports a zero viewport) and how the focus
     cell stays rendered for `follow`.
  2. Run a query in a Worker, with progress.
  3. Chunked execution on the server past the cap, with the page reading pages of the result.
  4. Document size limits, compaction and history pruning. Columnar storage for bulk data, and cold row archiving.
  5. Per-sheet metering (rows, bytes, compute, fetches), visible before a limit hits.
