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

- `GET /status`: the grades as JSON, from the last minute. It answers 503 when a condition is below 1.0, and it needs no
  login.
- `GET /sheet/:id`, `POST /sheet/:id`: read rows, or append `{"rows":[{"city":"Oslo"}]}`, keyed by column name. An
  append checks the column types first, and a batch is all or nothing. A sheet with two columns of one name is refused
  until you rename one.
- `GET /openapi/:id`: the read and the write, generated from the sheet's own columns.
- `POST /mcp/:id`: MCP over one sheet. An agent lists, reads, queries and writes that sheet, reads the resource
  `sheet://:id`, and has the prompt `describe_sheet`.
- `GET /export/:id.csv`, `GET /export/:id.parquet`: the sheet as a file.
- `POST /library/:id/secret`: `{"name":"weather","value":"..."}` sets a secret, on one line. A second write rotates it,
  and the value before still verifies until a third write. `{"name":"api"}` with no value mints a key for this one sheet
  and answers it once; `api-read` mints the read-only key. `hook` is the webhook signing key. `hook:stripe`,
  `hook:github` or `hook:shopify` checks that provider's own signature against its own header. `GET` answers names and
  timestamps, never a value.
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
- A run whose columns differ from the last run that answered is one failed run that keeps its rows and deletes nothing.
  `meta.shape_change` names the columns added, dropped and retyped.
- The same body twice is one row. A failed poll is in the feed's log and not in a query over the feed.
- The poller skips a paused sheet, and the status check leaves it out of the liveness grades.

## polite scraper

Every request to a URL that a user names carries the user agent `Scrapsheets/1.0 (+this page)`: feeds, pre-flight,
`/proxy`, webhooks and alert URLs. The poller asks one host at most once per `HOST_GAP_MS` (`main.ts` names the number)
however many sheets point there. It reads a feed that answers in pages to its end within that one poll, bounded by
`PAGE_MAX`. It honours `Retry-After` for every sheet on that host, it follows at most five redirects, and it stops
retrying a feed after three failures in a row. To keep it off a host, block that user agent; to ask about it, open an
issue here.

## Architecture notes

- NOTE: `package.json` holds only npm `overrides`:

  ```json
  {
    "react-native-fs": "npm:empty-npm-package@1.0.0",
    "glob": "14.0.6",
    "uuid": "11.1.1",
    "parse5": "8.1.1",
    "domutils": "4.1.2"
  }
  ```

  alasql's optional `react-native-fs` pulled in react-native, shell-quote and image-size, and nothing in Deno loads
  them. rimraf 5 under the automerge nodefs adapter calls only `glob` and `globSync`, and glob 14 keeps both.
  automerge-repo calls only uuid's `v4`. jsdom 26, which only the tests load, asks for parse5 7, whose fix for
  GHSA-wp8c-jm64-5g84 is in 8.1.1. linkedom, which reads the HTML feeds, asks for domutils 3 and 4, whose fixes are in
  4.1; its htmlparser2 takes only `getFeed` from it. `deno.json` sets `nodeModulesDir: "none"`, because a `package.json`
  alone makes Deno want a `node_modules`. Alternative: `deno audit --ignore` for each advisory, with a reason. It keeps
  the vulnerable code in the lock, and each ignore is a promise that someone has to check again on every bump.

- NOTE: The API runs on pc at `sheets-api.scrap.land`, through the Cloudflare tunnel to pc's `scrapsheets` unit. The
  tunnel needs a Cloudflare-proxied name, and the free certificate covers one label under `scrap.land`. So the API left
  `api.sheets.scrap.land`. Alternative: keep that name with Advanced Certificate Manager. It costs about $10 a month,
  and a backlog item below holds it until it pays.

- NOTE: The `scrapsheets` unit drops every packet to loopback, the LAN, the tailnet and link-local (`IPAddressDeny` in
  `/etc/nixos/flake.nix`). It reaches Postgres on its socket, and the tunnel reaches it on `/run/scrapsheets/web.sock`.
  `safeFetch` and the codex guard check a host by DNS, then connect by name, so a name that rebinds between the two
  could reach pc's own services. The fence stops it in the kernel. Alternative: connect to the address the check
  resolved. Deno's `fetch` cannot pin an address, and a pinned TLS connection needs the name for SNI.

### Tests

`deno test --parallel` runs files side by side, so the slowest file sets the suite's time. Split a file only when it is
that file. Keep the jsdom pairs even in boots: `grep -c "await boot(" page_test.ts library_test.ts`, and the same for
`glue(` in `glue_test.ts sync_test.ts`.

`--always-sparkplug` in the parallel run compiles each function once at its first call: the page files then use about a
tenth less CPU.

`NOTE:` The test task caps V8's heap in each file, because garbage was most of the memory that got a run killed on pc. A
file that outgrows the cap dies with "heap out of memory": first cut what it loads. Alternative: `DENO_JOBS=4`. It saves
more, and under load the suite came near the hook's time limit.

- `main_test.ts` and `server_test.ts` — the server, in two halves of ordered `t.step`s (the cut is before the MCP step).
  `main_harness.ts` holds the shared boot and helpers. Each half runs in its own OS process, because `main.ts` reads
  `DATABASE_URL` from `Deno.env` at import and in the codex check, steps set and delete the Stripe and Resend keys, and
  `--parallel` runs files as workers of one process. The task gives `server_test.ts` `DATABASE_URL` on `5436` and the
  `--parallel` run `5434`, each with `?max=1` (the gateway serves one PGlite session). Each half gets its own temp
  `AUTOMERGE_DIR`, removed when the task ends, so tests never write the dev `data/automerge`. The harness reads its port
  from `DATABASE_URL`; the codex PGlite is the port + 1 and a dead port is the port + 4 or + 5, so no half meets the
  other's gateway. A step depends on the steps before it in its own file only. Run `server_test.ts` alone with
  `DATABASE_URL` and a scratch `AUTOMERGE_DIR` set. `--filter` does not match step names. The empty cluster loads from
  `data/pglite-<key>.tar`, keyed by the resolved PGlite path; the first run on a machine writes it. If PGlite refuses
  it, delete the file. The codex database is cloned from that cluster, built on first connect. `serve()` gives each
  PGlite session to one connection at a time, until that connection's Terminate or a timeout. A DSN that must fail names
  a loopback port nobody listens on, never a hostname. `request()` clears `rateLimitBuckets`; the limiter steps call
  `app.request` directly.
- `examples_test.ts` — every bundled sheet through the package (`npm:alasql`) and the bundle that runs
  (`src/alasql.mjs`), row for row. Refuses a chart source with a repeated (series, x) pair.
- `page_test.ts` — the table and the query sheet: render, sort, arrange, keyboard.
- `library_test.ts` — the library, the sheets opened from it (feed, alert, chart, dashboard), the palette, the history
  modal, and the parts of `src/page.mjs` that need no page.
- `glue_test.ts` — what the glue does to a document.
- `sync_test.ts` — what arrives from outside: a CSV chosen or dropped, a socket report, a fork, a real automerge
  document and its history, promote (on `realRepo`; a second repo from `link()` edits the source), the row and column
  verbs, and `src/sw.js` over a hand-made `self`, `caches` and `fetch`.
- `page_harness.ts` — shared by the four jsdom files: compiled Elm, window globals, `boot` and its `settle(ms)`,
  `until`, the page-side engine. Refuses a `dist` older than `src`.
- `glue_harness.ts` — `glue()` runs `index.html`'s module script over jsdom with `fetch` and `WebSocket` recorded.
  `holdTimers()` holds every timer of a second or more until the test fires it: play a race or a timeout with it and a
  promise in `docs` or `respond`, never with a wait. `docs` hands it a synced document. `realRepo` swaps in real
  automerge. `deps` supplies every name `index.html` imports, under its own spelling; a renamed import is refused.
- `browser_test.ts` — no browser. `dist` is fresh, `index.html` wires the WASM and import map, every root-absolute asset
  is in `_redirects`, imports resolve, nothing reaches a CDN. Lints `index.html`'s module script and `src/sw.js` through
  `deno lint` (`BROWSER_GLOBALS` is the allowlist). Holds the language-boundary copies equal (see Limits and copies).
- `tests/MainTest.elm` via `elm_test.ts` — pure Elm.

Which harness call to use:

- `boot` for what the page renders. `rendered()` when the test writes nothing to the model.
- `glue` for what the glue does. `realRepo` when a patch must mean the same to real automerge.
- `until()` waits for something to happen. `settle(ms)` only proves that something did **not** happen, or waits on a
  named real timer.

Measured dead ends: `elm make --optimize` changes nothing; the flat `settle(ms)` waits cannot shrink; deno-dom lacks
`replaceData`. A boot costs Elm's first paint, so the levers are fewer boots or another file.

### Commands

- `deno task build` — copy `src/*` to `dist`, then `elm make`.
- `deno task dev` — build, then serve `dist`.
- `deno task test` — the whole suite. Never a bare `deno test --allow-all` over all of it: only the task sets
  `JWT_SECRET`, `TOKEN_SECRET`, `DSN_ENCRYPTION_KEY` and `DATABASE_URL`, and `main.ts` refuses to load without the first
  three. The task builds `dist` once, then runs three jobs at once: one type check (`deno test --no-run`, because
  `deno check` downloads npm packages even with `--cached-only`), the `--parallel` run (without `server_test.ts`), and
  `server_test.ts` as its own process. Every job runs `--cached-only`; on a cold cache, run `deno install` and
  `deno check main.ts *_test.ts` once. It fails if any job fails. `.githooks/pre-push` fails when it used more than 160
  CPU seconds. Time one page file with `deno test --allow-all --no-check <file>`; `main_test.ts` and `server_test.ts`
  also need the task's variables and a scratch `AUTOMERGE_DIR` (see Tests). Check `top` first: a build job on the
  machine makes every timing wrong.
- Floor on pc: the suite takes 15 to 17 s, and the hook about 20 s. The bottleneck is CPU: the suite needs about 76 s of
  it (52 s in the jsdom files, 12 s in each server half), and pc's other work holds about half of its 16 threads. More
  workers make it slower.
- `deno task review` — elm-review. Keep it at zero suppressions. It and `elm_test.ts` run under `npx -p elm@0.19.2-0`,
  because elm.json pins 0.19.2 and Homebrew's `elm` is 0.19.3; a cached `elm-stuff` hides the mismatch.
- `deno task serve` — production, on pc: the `scrapsheets` unit in `/etc/nixos/flake.nix` runs it from this clone,
  fenced off pc's network, on the socket `/run/scrapsheets/web.sock` that the Cloudflare tunnel reaches. A change to
  `.git/logs/HEAD` (a commit) restarts it. Documents live in `data/automerge`, and `data/nightly.dump` is the nightly
  `pg_dump`.
- `deno task status` — grade the deployed `GET /status`; exit nonzero below 1.0. snitch runs it every hour and mails the
  result each morning. It imports nothing, gives the endpoint 0.8 s, and always prints its own two conditions.
- `.githooks/pre-commit` — every check that needs no network. It stores the suite's CPU seconds in `.git/suite-cpu` for
  `.githooks/pre-push`. It exports a test value for every key in `.env` and refuses to run when `.env` holds a key it
  does not set, so no test reads production's `DATABASE_URL`. It runs deno `--cached-only`,
  `deno task --node-modules-dir=manual` and npx with `npm_config_offline`. The schema round-trip runs in a throwaway
  cluster on a unix socket in a temp folder.
- `deno audit` — CI and `.githooks/pre-push` fail on an advisory against `deno.lock`. A fix that is a transitive version
  goes in `package.json`'s `overrides`, then the lock is regenerated. `deno install --frozen=false` keeps a locked
  version that the override no longer allows: first drop from `deno.lock` the top specifier that pulls it and the npm
  entries on that chain.
- `deno task vendor` — rebuild the browser bundles after you bump the versions at the top of `vendor.ts`.
- `deno task db:plan` / `db:apply` — read the generated migration, then apply it. **On pc, `.env` is production's:
  `DATABASE_URL` is the `scrapsheets` database.** `db:apply` does not prompt. It allows only
  `INDEX_BUILD,INDEX_DROPPED`. For a migration with another hazard, run `pg-schema-diff apply` by hand with that one
  hazard added. Do not widen the task.
- `npx --yes elm-format@0.8.8 --yes src/Main.elm tests/MainTest.elm` — format Elm. Deno cannot run it: its `bin` is a
  native binary.
- Watch: `watch src { try { cp -vu src/* dist ; elm make src/Main.elm --debug --output=dist/index.js } }`

**Schema changes.** Edit `schema/db.sql`. DML is never generated; splice it in with `--insert-statement`. Local Postgres
is `postgresql://postgres@127.0.0.1:5434/postgres`; tests need none. Deploy first whichever half the other half needs:

- A check constraint on a column `seed()` writes: backfill, deploy the code, then `db:apply`. Postgres checks an
  upsert's proposed row before the conflict, so the reverse order fails every request.
- A table the code writes on every request (like `audit`): `db:apply`, then deploy.

### Limits and copies

- **One refusal shape.** Every 4xx/5xx is `bad(status, headline, fields)`: expected, received, source, fix. `Received`
  goes through `show()`, never `JSON.stringify`. At the boundary: a NUL in a path or query is refused before routing,
  `bodyLimit` caps bodies at `BODY_CAP`, and `jsonBody()` reads every JSON body. `cselect()` refuses a bad `limit` or
  `offset`. A surviving `throw new HTTPException` only passes through an `explain()` block. Tests wait on
  `errorLogged()`, never on a sleep.
- **One engine, two hosts.** `src/sql.mjs` and `src/alasql.mjs` run on the server (`engine.ts`) and in the page. Both
  call `toRecords()`, `loadRefs()` and `planQuery()`; where a sheet comes from is an argument. A query means the same in
  both.
- **Rows are keyed by column name at every boundary**: `GET`/`POST /sheet/:id`, every export, every MCP tool. `col.key`
  never leaves the document. Two columns of one name: refused on read, export and `write_cells`; the importer and
  `nameClash()` refuse to make one.
- **One budget per sheet.** `spend(sheet_id, what, rows, bytes, fix)` on `hookBucket()`, synchronous. Every door into a
  document sheet spends one unit: a webhook delivery, a socket report, a whole read through `sheet()`, an append and a
  `write_cells` call (each with its bytes as volume). Computed sheets are free. Spend after the access check. The
  refusal is an unlogged 429.
- **One account is bounded.** `rateLimit()` on `accountBuckets`. `assertSheetsQuota()` at claim, import and purchase: a
  priced one before its Checkout Session, and a paid one is delivered past the cap. `assertRoom()` caps rows at
  `MAX_QUERY_ROWS` at import, at append and on a `write_cells` call that appends. `sendWithinQuota()` caps alert
  deliveries a day, email and url alike. One query loads at most `QUERY_LOG_BYTES_MAX` of log bodies, summed over its
  logs and those of its query sheets, and is refused with a 413 before they load. A direct read, an export and an MCP
  read are held to the same bound over the rows of the page they ask for; `?limit=50&offset=50`, or the same arguments
  of `read_sheet`, pages a log. A refusal that changed what an account keeps or sends says "quota".
- **One definition each:** `POLL_OK`, `ALERT_OK`, `RUN_OF`, `RUN_OK`, `pauseSwitch`. `GET /status` and
  `library:freshness` read them. A `null` from `pauseSwitch` is "unknown" in freshness and "running" in status.
- **Secrets never reach a document.** A net-http header says `{{secret:name}}`, resolved at fetch time into a separate
  object. `assertNoKeys()` scans on `POST /library/:id/public` and a priced `POST /sell/:id`, after the owner check,
  bounded by `KEY_SCAN_CELLS` and `KEY_SCAN_BYTES`. `KEY_SHAPES` has no override. `PII_SHAPES` (email, phone, US SSN, a
  card `luhn()` accepts) is overridden by `personal: true`, a boolean `claimsPersonal()` checks. Refusals name the
  column and the 1-based row, never the value. A scan that cannot run refuses: the computed ids, `library:lineage` and
  the `codex-` prefix are named skips, and a document that will not load refuses the publish. A codex ref is query code,
  scanned as text; its rows never enter a document.
- **A column type is one word everywhere.** `COLUMN_TYPES` in `src/sql.mjs` is the list; an `as` alias is read and never
  written. `CANONICAL_TYPES` is what may be written. `NUMERIC_TYPES` and `JSON_TYPES` derive through `canonicalType()`.
  `checkColumnTypes` refuses a spelling outside the list. `money:` plus three capitals (`MONEY_SHAPE`, shape only) is a
  family like `enum:` and `multi:`, never a key; `numericType()` is `NUMERIC_TYPES` plus that family and is every
  numeric test (`checkColumnTypes`, xlsx, parquet, `write_cells`). `money:USD` is legal and counts as `usd`.
  `MINOR_UNITS` lists only the ISO 4217 codes whose minor unit is not 2; every other code draws 2.
- **A column's check runs at both write doors.** `check: { required, unique, min, max }` sits beside `type` in
  `data[0]`. `checkConstraints()` runs in `POST /sheet/:id` and `write_cells`, after `checkColumnTypes` and before
  `spend`, so a refusal writes and spends nothing. It blames only the rows the write touched; `unique` compares them
  with every row, ignores blanks and matches the exact value; `min` and `max` need a numeric column. All three read a
  numeric column's text as the number a query loads (`cellNumber()`, a duration's `h:mm` included). An `enum:` column is
  held to its options only where a check is present (`{}` counts, so the panel deletes an empty check). A check that
  cannot be read refuses every write. Rows are keyed by column name inside it. The socket does not enforce it: an edit
  that arrives over sync cannot be refused. The page runs it on its own edits as advice, never on a peer's. `readImport`
  makes new sheets whose columns carry no check, and `POST /net/:id` stores a body as a text row of `net`, which has no
  columns, so neither door has a check to run. The column panel runs the same function through `checkAnswer()` before it
  writes a rule.
- **Language-boundary copies.** `browser_test.ts` reads both sides as source text and fails on drift, compared as sets:
  - `CHART_KINDS` (`src/sql.mjs`) ↔ `kindSpec` (`Main.elm`)
  - `NET_METHODS` (`main.ts`) ↔ `netMethods`
  - `CODEX_OPS`'s keys ↔ `codexOps`, and `CODEX_FILTERS_MAX` ↔ `codexFiltersMax`
  - `MONEY_SHAPE` ↔ `isMoney`, and `CHECK_KEYS` ↔ `checkDecoder`
  - `MINOR_UNITS` ↔ `minorUnits`, as code and digits pairs
  - `NET_MODES` ↔ `netModes`
  - `PAGE_BY` ↔ `pageBy`
  - `ALERT_WHEN` ↔ `whenSpec`
  - `COLUMN_TYPES` ↔ `main.ts`'s `Type` union ↔ `columnTypes` / `typeAliases`
  - `SHELL` (`src/sw.js`) ↔ `_redirects`, both directions

  Held equal elsewhere: `similarity` / `soundex` (`src/sql.mjs` ↔ `Main.elm`) by the same pairs in `main_test.ts` and
  `tests/MainTest.elm`.

### Backend (`main.ts`)

One file on purpose; the header comment says why. The `// ---` sections, in file order:

`refusals` · `secrets & crypto` · `webhook signing` · `types` · `sheet & query core` · `database` · `app & middleware` ·
`seeding` · `automerge sync` · `live portals` · `public routes` · `audit` · `status` · `delivery signatures` ·
`delivery budgets` · `quotas` · `net-http polling` · `outbound webhooks` · `alerts` · `authenticated routes` ·
`shop moderation` · `freshness` · `sharing` · `pre-flight` · `run now` · `secrets` · `import` ·
`codex (external databases)` · `mcp`

**Sheets**

- Types (the check constraint in `schema/db.sql` is the list): `template`, `table`, `net-hook`, `net-http`,
  `net-socket`, `query`, `portal`, `alert`, `chart`, `dashboard`, `codex-*`. A sheet id is `type:doc_id`.
- Computed sheets answer through `sheet()` with no automerge document: `library:freshness`, `library:lineage`,
  `library:audit`, `net-hook:errors`, `net-hook:reports`. `isOperator()` is whoever reads `net-hook:errors`;
  `OPERATOR_EMAIL` gets it at seed.
- A new computed sheet registers in three places: the early return in `sheet()`, `assertNoKeys`'s skip list, and its
  `GET /library/...` route. One with a `sheet` row also goes in `GET /library.zip`'s exclusion list.

**Access**

- Auth: JWT middleware. A per-sheet `scrapsheets-key` is scoped by a path check before routing, over `/sheet/:id`,
  `/openapi/:id`, `/mcp/:id`. `POST /library/:id/secret` mints it under `API_KEY_NAMES`: `api` writes, `api-read` reads.
  `apiKeyScope` sets `key_sheet` / `key_scope` (unset under a JWT). `assertKeyWrites` refuses a read-only key where the
  verb is: the path check for `POST /sheet/:id`, and inside `write_cells`. Email through Resend.
- Sync: automerge `NodeWSServerAdapter` behind a ws-shim over Hono's `upgradeWebSocket`. `syncRole` checks access per
  message. A viewer's `sync` and `request` frames are decoded and refused if they carry changes. `grantSync` answers
  "owner" through `pendingSync` while a claim fetches its document. A 404 keeps the grant for its 30 seconds, so the
  document can still arrive for the page's retry; any other refusal clears it, and a claim that lands clears every
  account's grant on the document, so a downgrade reaches a minted key at once. One socket is one peer: frames under any
  id but the one it joined with are dropped, and a join under the id of another account's open socket is refused with
  that id in `taken`, on which the page takes a new one. A document some sheet holds is refused before the grant,
  whatever type the claim names. Before `syncRole`, every frame that names a document spends one token from a
  per-connection bucket (`FRAME_RATE` a second, `FRAME_BURST` deep, far above a real client's open) and one from
  `accountFrames`, shared by a signed-in account's connections (`ACCOUNT_FRAME_RATE`, `ACCOUNT_FRAME_BURST`, keyed by
  `usr_id`, bounded by `bound()`, swept with the rate-limit buckets; a signed-out socket has only its own bucket, since
  readers behind one address must not close together), and an `ephemeral` frame also spends one from its own
  (`EPHEMERAL_RATE`, `EPHEMERAL_BURST`) and is refused past `EPHEMERAL_BYTES_MAX` bytes. Past either frame bound the
  socket gets one `error` frame and closes, because a dropped sync frame wedges the protocol and a reconnect starts
  fresh. An ephemeral frame over its bound is dropped, with at most one `error` frame per `NOTICE_MS`, and the socket
  stays open. A document id past `DOCUMENT_ID_MAX` has no role and is never cached; one that is not text gets an `error`
  frame and is dropped before the bucket, since a throw inside the queue silences the connection. `syncRole` evicts its
  oldest cache entry through `bound()`.
- Presence stamp: every `ephemeral` frame that survives the buckets goes through `stampPresence`. The connection reads
  `peerIdentity(auth.usr_id)` once at upgrade: `usr.name` cut to `PEER_NAME_MAX`, else "someone"; no `usr_id` (signed
  out, or a share-link token) is "guest". In a `__presence` message the server sets `state.name` (and `state.colour`, a
  SHA-256 of `usr_id`, for a signed-in account) on a `snapshot`, and overwrites the value of an `update` whose channel
  is `name` (or `colour` for a signed-in account), so a client cannot claim another's name or colour. The stamp looks up
  channels with `Object.hasOwn`. A guest keeps the colour its tab sent. Any other channel (`cell`) and any frame that is
  not CBOR presence relay unchanged. `EPHEMERAL_BYTES_MAX` is checked on the frame as sent, before the stamp.
- Members: `GET /library/:id/share` answers only an account with a `sheet_usr` row on that sheet id, in any role. A
  purchase and `sheet.public` read the rows, and get a 403 that names the share route and no member. The settings panel
  reads that 403 on the list call alone as no share: `shareAction` answers `members: null`, `updateShareLoad` keeps
  `noShare` until an answer carries `members`, and the panel hides the member list, the share form and the public flag,
  and says why.
- Audit: the `audit` table, read as `library:audit`. `record()` is the one writer. HTTP routes in `AUDITED` log after
  success; a pre-flight logs before it sends; `GET /library.zip` logs `export` per sheet it holds; the socket logs
  `open` and a first `edit` per peer per document; MCP logs `mcp <tool>` on the sheet the call names; a query logs
  `query` per sheet it resolves. A row that cannot be written fails its request.

**Inbound**

- Webhook ingest: `POST /net/:id`, always signed (`scrapsheets-signature: t=…,v2=…`, or Stripe / GitHub / Shopify by the
  stored secret's name). `net_hook_signature_idx` on the verified digest refuses a replay.
- Socket health: `POST /library/:id/socket` from a browser with the tab open. States: `connected`, `error`, never a
  close. Freshness lists a `net-socket` sheet only after its first `SOCKET` run.
- Import: `readImport()` is the one CSV reader. A numeric cell goes through `checkColumnTypes()` one cell at a time, and
  the refusal names the line. `POST /import/preview` answers columns, types and first rows. `POST /import/csv?types=…`
  makes the sheet; `types` is keyed by column name and checked against `CANONICAL_TYPES`, the `money:` family and the
  `multi:` family `knownType()` accepts. Inference never guesses money. A money column imports its cells as numbers
  through `numericType()`. `inferType` proposes `multi:<options>` (first-seen order) for a column where every non-blank
  cell splits on commas into picks, no cell names a pick twice, at least one cell holds two, and at most
  `MULTI_GUESS_MAX` options exist; the guesses run num, bool, multi, text, and a column holding a zero-padded value is
  never num. `parseDelimited` turns a multi cell into its array (blank is null). `GET /openapi/:id` writes a multi
  column as `{ type: "array", items: { type: "string", enum } }`.

**Polling**

- `pollOnce` every 15 seconds under one re-entrancy flag: `pollNetOnce`, then `pollAlertOnce`. Each half catches its own
  error and spends its own cycle budget (`POLL_CYCLE_MS`, `ALERT_CYCLE_MS`). `pollNetSheet` / `pollAlertSheet` are the
  one-sheet halves the timer and `POST /library/:id/run` share.
- Request: `method` is one of `NET_METHODS`; `netRequest` refuses a GET with a body. Headers and `body` resolve
  `{{secret:name}}`; only `body` resolves `{{cursor}}`, and the `cursor` field names the URL parameter that carries the
  same watermark. A failure row's repro keeps the unresolved text. Conditional requests, per-host `Retry-After`, bounded
  retries. One `net` row per run, quiet runs too. Every row carries its verb and the watermark.
- Shape: `meta.shape` from `shapeOf`. A different shape adds `meta.shape_change` (`shapeChange`), and `POLL_OK` grades
  that run failed.
- Repeats: a good body's digest goes in `meta.sig`. `net_hook_signature_idx` refuses the repeat, and `netRow` moves the
  matched row to now, marked `repeated`.
- A query over a net-http sheet reads only `POLL_OK` rows. The sheet view and the export show the whole log.
- Paging: `pageConfig()` reads `page_by` (one of `PAGE_BY`: `page`, `offset`, `cursor`, `link`), `page_param`,
  `page_path`. `pageRows()` parses a page (a top-level array, or the one array-valued key; two is refused). `nextPage()`
  stops. The pages concatenate into one body, bounded by `PAGE_MAX` and by `BODY_CAP` on the summed parsed size. A
  `link` next page must share the sheet's origin. A failure on any page fails the whole poll and keeps nothing. Page one
  alone carries the validators, `{{cursor}}` and the host hold. Pre-flight is always one request.
- Storage: `storeConfig()` reads `mode` (one of `NET_MODES`: `append`, the default; `replace`; `upsert`), `key`
  (`upsert` only) and `rows_path`. `NET_PATH` checks every dotted path; `atNames()` walks one. `netRow()` inserts and
  supersedes in one transaction: `replace` deletes earlier `POLL_OK` rows; `upsert` writes `meta.keys` through
  `rowKeys()` (refuses a missing key and a number past `Number.MAX_SAFE_INTEGER`) and deletes earlier rows whose keys
  overlap. Only a 2xx with no `shape_change` supersedes. A 304 keeps the moved row's meta and overwrites only what
  not-modified changes.
- `namedRows()` applies `rows_path` when there is no paging. It refuses an answer that is already an array, and a row
  that is not an object.
- Pause and run: `paused: true` in `data[0]` skips a net-http or alert sheet and keeps its due entry. A paused sheet
  leaves the two liveness conditions until `OVERDUE_MAX`. `nextDue()` is the one due-time rule both pollers call:
  `interval` clamped to `INTERVAL_MIN_S`..`INTERVAL_MAX_S`, or croner's next `cron` run, narrowed to a `business_day`
  when one is set. `POST /library/:id/run` needs `assertSheetEditor`, spends `runs`, and answers the newest `net` row at
  or after a watermark from Postgres's clock, as epoch seconds (`net.created_at` has no timezone). Refusals: paused 409,
  wrong type 400, nothing recorded 409\. A body may carry `cursor`, an ISO date or a zoned date and time:
  `pollNetSheet`'s `since` replaces the stored watermark in the cursor parameter and in `{{cursor}}`, and sends no
  conditional header. A good run still writes `cursor` as now. A bad cursor is 400, a cursor on an alert 400, a cursor
  on a `replace` feed 409, a cursor on a feed with no `cursor` field and no `{{cursor}}` in its body 409. Freshness adds
  `paused` and `next_run`.
- Schedule: `cron` (five fields, `npm:croner`, `mode: "5-part"`), `timezone` (an IANA name, UTC when absent) and
  `business_day` sit in `data[0]` of a net-http or alert sheet. `cron` wins over `interval`, and croner only computes
  the time; `interval = ceil((due - now) / 1000)`. `business_day` is 1..`BUSINESS_DAY_MAX`, or the same range negated to
  count from the month's end (-1 is the last). It needs a cron with `*` in both day fields: the cron gives the time and
  the months. `nextDue()` walks croner's runs, at most `BUSINESS_DAY_WALK_MAX`, to the first whose date in the zone
  (`Intl.DateTimeFormat`) is `nthWeekday()`; a month with too few weekdays is walked past. A business day is a weekday,
  and holidays are not skipped. `nextDue()` refuses a cron or timezone that is not text, a pattern or zone croner
  refuses, a pattern that never fires again, a next run past `INTERVAL_MAX_S`, a timezone with no cron, an interval that
  is not positive, a business day that is not a whole number in range, a business day with no cron or beside a cron that
  names days, and a walk past its bound. An empty string is absent. A refusal is the feed's failure row or the alert's
  error run, and the sheet stays due in an hour. Every row both pollers write carries `meta.interval`; a feed's rides
  `carried`. The feed liveness condition grades each feed against `greatest(POLL_STALE_S, 2 * meta.interval)` off its
  newest poll; the alert one against `2 * meta.interval`.

**Feed bodies**

- `BODY_PARSERS` maps a declared content type to a reader. `readFeedBody` is the one reader, for the poller and for
  `POST /net/:id`. An unlisted type (JSON too) is stored as text. A non-2xx body is never parsed. A parsed body is
  stored as the JSON text it means.
- `BODY_CAP` bounds three numbers apart: wire bytes, decompressed bytes, and the size the body means.
- A NUL is refused as `readFeedBody`'s last check, on what is stored.
- `jsonMeant()`: a declared `application/json` is trusted. A type this server guessed (a gzip's content, a zip member's
  name) must pass `JSON.parse`. The text that arrived is stored, so `meta.sig` stays stable.
- CSV and TSV go through `parseDelimited`, shared with `readImport()`. NDJSON is one value per line.
- `expand()` is the one bounded decompressor, fed `EXPAND_SLICE` at a time. A gzip's content is Parquet if
  `parquetFramed()` finds `PARQUET_MAGIC` at both ends, else JSON if it starts with `[` or `{`, else CSV.
- Zip: `zipMembers()` reads the central directory; `zipData()` checks the length and `crc32()`. `ZIP_MEMBERS` maps
  extension to type and names no archive; with `BODY_DEPTH_MAX` that bounds nesting. Exactly one nameable member;
  directories and `__MACOSX/` are not candidates. Refused: zip64, encryption, a method other than stored or deflate. A
  member name never enters a headline and always goes through `show()`; `NAMES_MAX` bounds a list of names.
- XML: `npm:fast-xml-parser`. `xmlDoc()` runs `XMLValidator` before `XMLParser`. `parseTagValue: false`, attributes
  under `@`, `removeNSPrefix`. `xmlReaderFor(rowsPath)` holds `item`, `entry` and `rows_path` to arrays. RSS and Atom:
  `xmlRows()` collects `<item>` / `<entry>` depth first in document order, bounded by `XML_NODES_MAX`, and refuses a row
  that is not an object. `xmlFeedRoot()` refuses a root not in `XML_FEED_ROOTS`. Generic XML stores the document;
  `rows_path` picks the rows.
- HTML: `npm:linkedom`. `htmlDelimited()` takes the page's one `<table>` (more is refused, named by id, caption or
  text), orders rows by `SECTION_RANK`, reads cells through `markupCell()`, and writes a quoted file for
  `parseDelimited`. An empty table or row is refused.
- Parquet: read as bytes. `parquetRows()` checks `PARQUET_MAGIC` at both ends through `parquetFramed()`, and refuses a
  footer that declares more than `BODY_CAP` rows and values. Compressed codecs are not supported. An INT64 is a number
  inside the safe range, else decimal text. A Date is ISO text. `application/octet-stream` is not parsed.
- Encoding: `decodeAs()` is the one decoder: fatal, keeps a second BOM. `readFeedBody` honors the answer's `charset`;
  with none it decodes UTF-8 non-fatally and sniffs nothing. `markupText()` for XML and HTML: BOM or NUL sniff, then the
  answer's `charset`, then `XML_ENCODING` / `HTML_CHARSET` in the first `MARKUP_HEAD_BYTES` (comments and scripts cut),
  then UTF-8.

**Alerts**

- `sendAlertEmail` and `sendDigestEmail` give Resend 10 s. A timeout is a delivery line, as a refusal is, never a throw.
- `when` is `rows` (default), `added` or `removed`. `ALERT_WHEN` ↔ `whenSpec`. `status` is the verdict, `delivery` what
  was done. A change condition's first run is a silent baseline. It is an `error` row past what a run keeps:
  `ALERT_ROWS` rows, or as many as fit in `BODY_CAP`.
- A `to` matching `^https?://` goes through `sendAlertUrl` and `safeFetch`: Slack `{text}`, Discord `{content}`, Teams
  MessageCard (`webhook.office.com`, `*.webhook.office.com`), anything else `{sheet, name, rows}`. A digest over a url
  is refused. The run row keeps the url's host, never its path. `KEY_SHAPES`' Teams regex matches every host
  `sendAlertUrl` posts to.
- Snooze: `snoozed_until` is an ISO timestamp in `data[0]`; one that will not parse is an error run. A snoozed run is
  decided and recorded with `delivery: snoozed`, after the no-destination check and before the digest branch. `ALERT_OK`
  admits it, `sendWithinQuota` skips it, and it is `stuck`.
- Upstream: `upstream: true` in an alert's `data[0]` also makes it due when a feed it reads stores a new row; it sits
  beside `interval` or `cron` and never replaces them. A good run of an upstream alert records the net-* sheets it read
  in `alertReads` (`bound(alertReads, RATE_LIMIT_KEYS_MAX)`), with that run's clock, found after its query succeeds:
  `expandSnippets` then `scanRefs` over its code, then the same over each `query:` ref's live `data[0].code` (a query
  snippet source too, whose answer `ownerAnswer` reads as the owner), bounded by `checkRefPath`. Charts, tables and
  other alerts are not followed. `netRow` calls `upstreamChanged(sheet_id, now)` only when a 2xx run inserted its row,
  never on a repeat, a failure or a 304; `POST /net/:id` calls it when a delivery is stored. `upstreamChanged` moves
  `alertDue` to the later of now and the last run plus `INTERVAL_MIN_S`, never later than the due time already there. A
  failed run, or a run without `upstream`, drops the entry. An `upstream` that is not a boolean is an error run. After a
  restart `alertReads` is empty until each alert's first run, which is immediate because `alertDue` is empty too.

**Outbound**

- `safeFetch` is the one door out. It sends `USER_AGENT` and runs `assertPublicHost()` on the literal and every resolved
  address. Only a GET follows a redirect. `GET /proxy` reads through `readBody`, refuses past `BODY_CAP`, and answers
  under `Content-Security-Policy: sandbox`, because the content type is the origin's. A DNS not-found is a 400; any
  other resolver failure is a 502. `holdHost()` writes `hostDue`: the later of the gap and `Retry-After`.
- Webhooks: `POST /library/:id/webhook` needs a signed `ping` to answer 2xx. `flushWebhooks()` posts one signed `change`
  per hook per touched document, heard on storage `doc-saved` / `doc-compacted` (the first save after `doc-loaded` is
  not a change); a net row touches too. Signed with the sheet's `hook` key. A provider-scheme sheet cannot register.
  Spends one `webhooks` unit per hook, a sheet's hooks at once; a sheet over its budget waits for the next flush.
  `WEBHOOK_FAILS_MAX` failures disable a hook, which fails `GET /status`. `WEBHOOK_FLUSH_MAX` bounds a flush, cut after
  a whole document; the rest wait for the next. Owner or editor only.
- Exports: `GET /export/:id.{csv,json,ndjson,md,ics,xlsx,parquet}` is one route over `EXPORTS`; add a format by adding a
  row. xlsx: SheetJS 0.20.3 through `npm:@e965/xlsx` (see the `REVIEW:` note above its import), **write only, never
  read**. `xlsxCell` types by `canonicalType`, `XLSX_FORMATS` per column (a duration as a day fraction under
  `[h]:mm:ss`, a negative one as text; a `bps` as the percent it equals under `0.00%`; a `ratio` under `General":1"`,
  which SheetJS's own formatter draws without the `:1`), width bounded by `XLSX_WIDTH_MAX`, dates through `dateMs()` as
  UTC, a value past `XLSX_CELL_MAX` refused by place and length, the sheet name cut to `XLSX_NAME_MAX`. Parquet:
  `npm:hyparquet-writer`, built off `named()`. `PARQUET_TYPES` through `canonicalType`; `parquetColumn()` writes a
  column whole as STRING when any value does not fit. `exportRows()` is the one read both export routes share.
- Workspace: `GET /library.zip` is every sheet the caller owns (`sheet_usr.role = 'owner'`), less `codex-*` and the
  computed net-hook sheets, bounded by `USER_SHEETS_MAX`, as one stored zip. A table is `table/<doc_id>.csv`, byte-equal
  to its `.csv` export, one spend on its own budget. Any other sheet is `<type>/<doc_id>.json`, its `data[0]`, read
  through `docData` with no spend. `manifest.json` lists `sheet_id`, `name`, `type`, `tags`, `license`, and a table's
  columns by name and type. Member names are types and doc_ids only. Any refusal from any sheet fails the whole zip.
  `WORKSPACE_BYTES_MAX` caps it and names the member it stopped at. One `record()` row per sheet, after the zip is
  built.

**Codex (external databases)**

- A sheet keeps `DSN_KEEP` credentials. `POST /codex-db/:id` inserts and trims. `codexConnect(sheet_id, read)` is the
  one credential loop, shared by `GET /codex/:id` and its preview. It tries the newest credential first and falls back
  only when `cannotConnect()` says so (SQLSTATE 08, 28, 3D). The rollover catch wraps the session setup alone (the
  statement timeout and read-only `SET`s, where postgres.js connects), never `read`. `codexTables(far)` lists each
  public table with its columns in `ordinal_position` order.
- Preview: `GET /codex/:id/preview?table=<name>&limit=<n>` answers `{ data: [cols, ...rows] }`, keyed by column name,
  every column typed `text` as in `GET /codex/:id`. `rateLimit` and `assertSheetAccess` come first, then the type,
  `table` and `limit` checks, none of which connects. `limit` defaults to `CODEX_PREVIEW_MAX` and is refused outside
  1..`CODEX_PREVIEW_MAX` or when it is not digits. `table` must match a name `codexTables()` answers exactly; that
  membership is the injection guard. An unknown name is refused with up to `NAMES_MAX` real names and a `nearest()`
  suggestion. The statement names the columns and `public.<table>` through the driver's `sql(name)`, never `select *`. A
  table or column name holding a dot is refused, because the driver splits identifiers on `.`. It is in `AUDITED`. No
  `scrapsheets-key` reaches `/codex/`.
- Filters: `where` repeats up to `CODEX_FILTERS_MAX`, as `<column>.<op>.<value>` split on the first two dots, AND-ed.
  The ops are the keys of `CODEX_OPS`; `isnull` and `notnull` refuse a value. A `where` needs `assertSheetEditor`, and
  every filter parses before anything connects. Inside `read`, the column must be one of that table's `codexTables()`
  columns (else up to `NAMES_MAX` names and a `nearest()` suggestion), it goes through `far(column)`, the value is a
  bound parameter, and the op is a fixed fragment. A far SQLSTATE class 22, 42883, 42804 or 42846 is caught inside
  `read` and answered 400, so the run is good. The rest of class 42 (permission, a dropped table) stays a failed run.
- `checkCodexDsn()` refusals never roll over. `canonicalHost()` normalizes the host; `assertPublicHost()` checks it,
  unless our own database is on loopback. The one host postgres.js would dial must be the host `new URL` read.
- A codex table ref reads through `sheet()`: `assertSheetAccess`, then `assertSheetEditor` on the codex sheet (a viewer
  gets the 403 of a filtered preview), then `codexRead()`, the one statement `GET /codex/:id/preview` also runs
  (`codexFilters()` parses the filters for both). It asks for `CODEX_PREVIEW_MAX + 1` rows and refuses 413 when they
  come back; it never truncates. Two refs to one table with different filters are two reads. The page reads the same ref
  through `sheets()`'s `codex(url)` door: `GET <API_BASE>/codex/<id>/preview?table=&where=...` under the account's
  token, each filter decoded and encoded again so the route does not read `+` as a space. The page cannot ask for a row
  past the cap, so it refuses an answer of `CODEX_PREVIEW_MAX` rows or more. A run that read a codex ref sets
  `reads.volatile`, so no nested answer over one is cached. A page with no `codex` door refuses by name. The query
  route's fetch audits a codex ref under its codex sheet id and skips the nearest-sheet rewrite of its refusals.
- Every attempt, a read by ref included, writes a `codexRun()` row with `meta.rolled_over`; `POLL_OK` grades a rollover
  failed. No refusal quotes a DSN. A dead connection under `@codex-db:x` is a refusal, never an empty result.

**MCP**

- JSON-RPC 2.0 at `POST /mcp/:id`: `initialize`, `ping`, `tools/list`, `tools/call` (`read_sheet`, `query_sheet`,
  `list_sheets`, `write_cells`), `resources/list`, `resources/read`, `prompts/list`, `prompts/get`. JWT or one sheet's
  key.
- Under a key, the authority stops at that sheet: `mcpSheets` narrows the library, `mcpSheetId` refuses another
  `sheet_id`, and `query_sheet` refuses an `@ref` out of it on the raw text; `executeSql` runs `assertKeyRefs` again on
  the expanded text, so a snippet body cannot reach another sheet.
- A tool that takes no `sheet_id` (`list_sheets`, `query_sheet`) is audited on the sheet in the url, so it needs read
  access to that sheet.
- `write_cells` writes the way `POST /sheet/:id` does: `assertKeyWrites`, `mcpSheetId`, the table check,
  `assertSheetEditor` (owner or editor; a viewer share, a purchase and `sheet.public` are refused), every cell checked
  before one change, `assertRoom` when a cell appends, then `spend(sheet_id, "writes", …)`. A refused call spends
  nothing. `col` is a column name only. An unknown name is refused with up to `NAMES_MAX` names and a `nearest()`
  suggestion; a `col` past the handler's length bound gets no suggestion. A sheet with two columns of one name refuses
  every call, through `named()`.
- Resources are `sheet://<id>` as `text/csv`, rendered byte for byte like `GET /export/:id.csv`. The one prompt,
  `describe_sheet`, is built from `describeRows`. Both read the whole sheet through `MCP_WHOLE_SHEET`. An unknown uri is
  `-32002`; an unknown prompt `-32602`.

**Lineage (`library:lineage`)**

- A codex table ref is one edge per (codex sheet, table), whatever its filters: `depends_on` the codex sheet id,
  `depends_on_name` the table, `depends_on_type` `codex-db`, `columns` `*` on a `select *`, else `?`.
- One row per edge (`sheet_id`, `name`, `type`, `depends_on`, `depends_on_name`, `depends_on_type`, `columns`) for every
  query, alert and chart sheet the caller holds. The code comes from the live document (`data[0].code`, or `chartSql`),
  never `sheet.row_0`, through `expandSnippets` then `scanRefs`, deduped. Every snippet source, table or query, is an
  edge with `columns` `expr, name`; one outside the caller's library is the null-`depends_on` row. A query source runs
  once through `sheet()` to read its bodies: the one place lineage runs a query. Bounded by `USER_SHEETS_MAX` documents
  and `MAX_QUERY_ROWS` edges. An unloadable document is a row with null `depends_on` and the refusal in `name`.
- `columns`: the names the statement mentions (`namesIn()`) that exactly one ref holds (`readColumns()`), sorted and
  comma-joined; `*` when `SELECT_STAR` matches; `?` when a ref's columns cannot be read.

**Money**

- Marketplace: Stripe Checkout, platform side. Connect payouts are not wired. A listing needs a `license` from
  `LICENSES`. `POST /shop/:sell_id/report` adds one row per account per listing to `net-hook:reports`;
  `POST /shop/:sell_id/review` is the operator's `keep` or `takedown`; an open report fails `GET /status`.
- `GET /shop` answers `type` and `tags` and takes `?tags=`, `?name`, `?sell_type`, `?sell_price`.

### Query engine (`src/sql.mjs`)

`planQuery()` runs the pre-engine passes in order.

- Refs: `@type:doc_id` is a sheet; `@type:doc_id.column` is a scalar from a one-row sheet. `scanRefs()` is the one
  scanner, and it reads expanded text only. `spansOf()` is the one reader of strings (`'` and `"`), comments and quoted
  names, as AlaSQL lexes them: a ref in a string stays text, a comment is blanked, and a ref in an array or an
  unterminated comment is still a ref. `checkRefPath` bounds depth and names a cycle; `main.ts` imports it for the
  alert's upstream walk.
- Codex refs: `@codex-db:<id>/<table>` is a connected database's table. `?<column>.<op>.<value>&...` after it are the
  codex filters, AND-ed, up to `CODEX_FILTERS_MAX`. `scanRefs` matches `CODEX_ID` before the generic ref and returns the
  whole text as the id. `codexRef(id)` splits it (`sheet_id`, `table`, `wheres` left percent-encoded) and is null for
  every other id. A value spells any character outside `[A-Za-z0-9_.:+-]` as `%XX`, so nothing ends a ref early or
  reaches the `SHEET('...')` literal. A table name outside `[A-Za-z_][A-Za-z0-9_]*` has no ref form. There is no
  `.column` cell form. `CODEX_PREVIEW_MAX` lives in `src/sql.mjs`; `main.ts` re-exports it. One run opens at most
  `CODEX_REFS_MAX` (= `MAX_REF_DEPTH`) distinct codex refs; `loadRefs` refuses more before any fetch, on both hosts. The
  page refuses a preview answer that is not `{ data: [columns, ...rows] }`, by name.
- Snippets: `expandSnippets(code, load)` runs before `scanRefs` in every reader of raw query code: `executeSql`,
  `runSql`, `lineage()` and the alert upstream walk; a new reader calls it first. `using @table:a, @query:b` leads the
  query (elsewhere it is refused), up to `SNIPPET_SOURCES_MAX` sources (`SNIPPET_DEPTH_MAX`), each a table or a query
  sheet, each named once; a malformed list is refused as not a list of snippet sources. Each source loads through the
  engine's own loader, so a query source runs like any ref. Its answer holds text columns `name` and `expr`, validated
  whole on every use, row by row. A name two sources define is refused naming both. `{{name}}` outside a `'...'` or
  `"..."` span (backslash escapes) becomes `(expr)`, nested bodies depth first, bounded by `SNIPPET_DEPTH_MAX` and
  `SNIPPET_EXPANSIONS_MAX`; a cycle reads `{{a}} -> {{b}} -> {{a}}`. Any other `{{` outside a string is refused. An
  unaliased `{{x}}` column is named by its expanded text. The page cache's `VOLATILE` test reads the expanded text, and
  every snippet source is in `reads.deps`.
- Currency: `rejectMixedCurrency()` runs in `planQuery()` after `checkPivot`. It splits each top-level select item on
  top-level `+` and `-`, strips an alias and bare parentheses, peels `sum`, `avg`, `min`, `max`, `round`, splits what it
  peeled (a snippet body included) on its own top-level `+` and `-` (`termsOf`, bounded by `SELECT_DEPTH`), and refuses
  two columns of different currencies (`usd` is `USD`), and a name two loaded sheets type in two currencies when the
  statement adds it. It reads comparisons the same way, in the top-level where clause, each join's `on` and each `case`
  (nested ones included): both sides of a comparison, a `+`/`-` inside one, and every `then` and `else` value of one
  case must share a currency. Each `when` is a where comparison, and a `case x when y` operand is compared with each
  `y`. Parenthesised groups, `not`, `between`, `in` lists and `like` are read. The refusal names both columns and says
  "the select list", "the where clause", "a case" or "a join's on". A literal, a scalar multiple, `coalesce`, a
  subquery's own where or on, `having`, and a case inside a select-list sum pass; it is textual. A name two sheets type
  in two currencies is refused in those clauses only beside a second term. Sums are IEEE doubles: n additions err by at
  most (n-1)·2^-53 of the largest partial sum; keep amounts under 2^53 cents. `convert(amount, from, to, rate)` answers
  amount * rate in both hosts, null for a blank amount; it refuses a code that is not three capitals, a rate that is not
  positive and finite, and an amount that is not a finite number. AlaSQL reserves `convert(`, so `rewriteConvert()` in
  `planQuery()` writes it `[convert](` outside strings, and AlaSQL's own `CONVERT` cast is unreachable.
  `rejectMixedCurrency` types a `convert(...)` term by its literal `to` (else untyped) and refuses a bare column amount
  whose currency differs from a literal `from`.
- `rewriteExtremes()` runs first. It aims `min(x)` / `max(x)` at `min_text` / `max_text` when `x` is a bare column every
  loaded sheet types as one of `TEXT_TYPES`. It skips a windowed call, an expression, a name typed two ways, and a name
  the query aliases. `MAX_EXTREMES` bounds the calls.
- Windows: `rewriteWindows()` lifts each `over (…)` from the top-level select list; `applyWindows()` computes it over
  the returned rows. `qualify` rides the same pass. A window that is not its own select item is refused.
- Decomposition: `trend`, `seasonal`, `deseasonalized` (the `DECOMPOSE` list) take `(y, period)`. `decompose()` answers
  a partition once, cached in `decomposed`. A blank y is a null. Refused: period not a whole number ≥ 2, fewer than two
  cycles, an uncovered phase. Not a forecast: nothing adds a row.
- Unpivot is ours; pivot is AlaSQL's, guarded by `checkPivot()`.
- `describe @ref` and `explain <query>` are intercepted before the engine. `timed()` wraps the stages for `explain`.
- Generated names are quoted: `chartIdent(owner, name)` answers `[name]` and refuses a name that is not an identifier.
  `bare()` is the one place a bracket comes off. `rewriteUnpivot` holds its names to the same identifier shape.
- `namesIn()` answers the identifiers a statement mentions, with literals, refs and the statement's own aliases
  (everywhere spelled) blanked first. `x as x` stays. `KEYWORD` is the one list of non-column bare words; a bracketed
  name is exempt. `MAX_NAMES` bounds the count.
- `cohortSql({ source, date, key, value, grain })` writes a cohort table once, at creation, as an ordinary query's
  `code`. `grain` is a key of `COHORT_LABEL`. No input may collide with an output name or with another input.
- `rfmSql({ source, date, key, value, buckets })` writes a score table the same way: one row per key with `last_seen`,
  `orders`, the summed value under its own name, and `r`, `f`, `m`, each a separate top-level `ntile(buckets)` item. The
  highest bucket is the best. Recency orders by `last_seen`, never `now()`. It is quantile scoring, not clustering.
  `buckets` runs from 2 to `RFM_BUCKETS_MAX`. `writtenFrom()` is the one source check for `chartSql`, `cohortSql`,
  `rfmSql` and `kmeansSql`; `refuseTaken()` is the collision check for the last three.
- `kmeansSql({ source, key, columns, k })` writes a segment table the same way: every source row's key and `columns`,
  plus `kmeans_assign(m.centroids, …) as segment`, crossed with one `kmeans(k, array(c1), …)` over the source, ordered
  by `segment`, then the key. `k` runs from 2 to `KMEANS_K_MAX`, and `columns` holds 1 to `KMEANS_DIMS` names. Refused:
  a key or a column spelled `segment`, and a column that repeats the key or another column. The statement scales
  nothing.
- Types: `COLUMN_TYPES`, `knownType()` (the `enum:` and `multi:` families by prefix, with no `COLUMN_TYPES` row and no
  boundary copy). A `multi:a,b` cell is a JSON array of its options, null when blank, `[]` allowed; `multiOptions()`
  splits and trims, `knownType()` needs a non-empty list with no repeats, and `checkColumnTypes()` refuses a non-array,
  a pick outside the list and a pick twice. `POST /sheet/:id` and `write_cells` take an array only under a multi column.
  `has_pick(cell, pick)` answers whether an array cell (or its JSON text) holds the pick, null for a null cell; it
  refuses any other cell and a pick that is not text. Exports write an array as `String(array)`; json and ndjson keep
  it. `checkColumnTypes()` is where a cell becomes its column's type. A `duration` cell holds seconds; in a duration
  column the function also reads `h:mm` and `h:mm:ss`. `selectTypes()` and `WINDOW_TYPES` type a result off its select
  item.
- Dates: everything is UTC. `date()` is the one reader: a text that names no zone is UTC, and one with an offset or a
  zone's name keeps its instant. `register()` replaces AlaSQL's own date functions that read the host's zone (`year()`
  to `second()`, `dayofweek()`, `date()`, `now()`, `curdate()` and their synonyms, `dateadd()`, `datediff()`, a cast to
  a date), which answer a blank for a blank and refuse a text that is not a date. `dateadd()` and `datediff()` refuse a
  unit they do not know. A date in a query is always text, spelled `2026-01-01T00:00:00.000Z`, never a JavaScript Date,
  so AlaSQL's own operators compare, group, join and sort it. `written()` is the one speller: an invalid date is a
  blank, and a year outside 0 to 9999 is refused, because its signed text does not sort. `date(a) - date(b)` is
  milliseconds: `-` reads a whole ISO instant as its milliseconds. `date(a) + 1` is refused; write `dateadd(day, 1, a)`.
  For the milliseconds of one date write `date(a) - date('1970-01-01')`: `*`, `/`, `%`, a sign, `round()`, `abs()`,
  `Number()`, a cast to a number and a sum over a window refuse a date, and so does `<` between a date a call answers
  and a number. Everything else reads a text, so write both sides of a comparison with a day as dates:
  `date(a) <= date('2026-02-01')`, because `'2026-02-01'` sorts before that day's midnight. `min()` and `max()` take
  numbers and whole instants, a number before any date, and drop any other text, `2026-01-01` included.
- Business days: `weekday()` is the one definition, Monday to Friday in UTC, holidays included; `business_days()` counts
  through it. `nthWeekday(year, month, n)` answers the day of the nth weekday, from the end when n is negative, or null
  when the month holds fewer. `nextDue()` in `main.ts` is its only caller.
- Fits: `fit_exponential()`, `fit_power()` through `curve()`. `fit_hyperbolic()` is Arps decline by Levenberg-Marquardt,
  bounded by `HYPERBOLIC_STEPS` and `HYPERBOLIC_POINTS`, `b` in `(0, B_MAX]`.
- Regression: `ols(array(y), array(x1), …)` → `[b0, b1, …]`; `ols_predict(coefs, …)`. `logit` / `logit_predict` reweight
  the same equations, bounded by `LOGIT_STEPS`, `y` all 0 or 1, separation refused through `LOGIT_FIT`. `gauss()` is the
  shared solver and names the dependent column. `design()` is the one validator (`OLS_POINTS`, `OLS_TERMS`,
  `OLS_SINGULAR`).
- Clusters: `kmeans(k, array(x1), …)` → k centroids sorted by coordinate; `kmeans_assign(centroids, x1, …)` → the
  1-based nearest, lowest index on a tie. Raw Euclidean distance: the author scales the inputs. Start points are
  k-means++ off `seedOf()` and `mulberry32`; Lloyd's passes stop when no point moves and no cluster is empty, bounded by
  `KMEANS_STEPS`. Its bounds are its own: `KMEANS_POINTS`, and `KMEANS_K_MAX` and `KMEANS_DIMS`, which it shares with
  `kmeansSql`. Refused: fewer than k distinct points, a spread that is not finite, and in `kmeans_assign` a point whose
  distance to every centroid overflows. `closest()` is the one distance for both.
- Samplers: `sample_uniform`, `sample_normal`, `sample_triangular`, read back by `percentile()`. Never `Math.random`:
  each call seeds mulberry32 from an FNV-1a hash of the whole call. A non-finite draw is refused.
- A query is a stranger's code, and AlaSQL compiles it to JavaScript text. `confine()` in `register()` wraps
  `alasql.parse`: `checkParts()` passes one select, or one `search` with the selectors in `SELECTORS`, made of the kinds
  in `PARTS`, with no quote, backslash, tab or line break in a name. AlaSQL's file, URL and table readers are deleted,
  its statement cache is off, its variables are cleared before each parse but for `params`, `->` and `json_extract()`
  read own fields only, and a method call, an `into`, a `with` and a second statement are refused. A new kind of
  expression needs a name in `PARTS` and a hostile case in "a query is one select of data". `checkParts()` also sends
  `min`, `max`, `sum`, `total`, `avg` and `count` to `alasql.aggr`, in place of AlaSQL's inline ones, except in a pivot.
- Blanks: an aggregate skips a null, a missing value, an empty text and a NaN, and keeps a 0. One loop in `register()`
  wraps every `alasql.aggr` entry in that rule. A group with no value answers null, 0 for `count` and `total`, and an
  empty list for `array_agg`. `sum` over no rows at all answers 0. `array()`, `first()` and `last()` keep blanks.
  AlaSQL's scalars and casts answer a blank for a blank, where its own answered 0. One of our functions refuses a blank
  by name, but inside an aggregate that row is skipped. Undefined is no blank to them: it is a misspelt column, a left
  join with no match or a missing `->` field, and stays refused. `toRecords()` gives null for an absent cell of a column
  the sheet has. A blank key joins nothing, though two empty texts are equal. `keyed()` in `confine()` spells the key of
  a `using`, or of an `on` that is one equality, and there `2` pairs with `"2"`; anywhere else the two differ.
  `checkParts()` refuses a semi or an anti join, and a right or an outer join after another join: AlaSQL answers them
  with wrong rows. `datediff()` counts whole months, quarters and years by the calendar, as `dateadd()` adds them.
- On the server a query runs in `engine.ts`, a deno process with no permission and no environment, from the source that
  `main.ts` read at its start. `main.ts` never runs AlaSQL. `evaluate()` sends the plan and the rows and takes one
  answer, both as `node:v8` structured clone. A query past `MAX_QUERY_MS` is killed (504), and one that needs more than
  `ENGINE_MB` ends only its own engine (400). One spare engine waits started. The first engine sees no query: it sends
  V8's compile cache of the two libraries, which every later one loads.
- An engine is reused for `KEPT_MS`, only when the same account runs the same text: what a session typed counts as one
  text, a query sheet, chart or alert as its own. A text with a snippet and a query through an API key take a new
  engine.
- `ENGINES_MAX`, `ENGINE_MB` and `QUERY_BYTES_MAX` fit the unit's `MemoryMax`; change them together. A query takes about
  36 times the bytes of its rows. Of the waiting queries, the account with the fewest running goes first, and one
  account never holds the last engine. A query that waits `MAX_QUERY_MS` gets a 503, one past `WAITING_MAX` of its
  account a 429. The page runs a query on its own thread, where `confine()` is the only guard.
- Guards: `checkQueryRows()` caps rows loaded; `checkJoinRows()` caps each from clause's product at `MAX_JOIN_ROWS`; the
  arms of the statement's own `union all` add, and any other set operator multiplies; `range()` is refused; a `series()`
  counts its days, or `SERIES_DAYS` when `seriesEnd()` cannot date an end (a literal, `now()` or its synonyms, one
  `date_add()` or `date_trunc()` of either). A subquery in a from clause (after `from`, `join` or a from-clause `,`) is
  one row to the product around it when a `SHEET()` or a `series()` sits in its own top-level from clause, it has no
  top-level `group by`, `union`, `except` or `intersect`, and every select item holds an `AGGREGATES` call, no `over`,
  and no name `namesIn()` reads outside the calls; every ref inside it multiplies into its own product, checked on its
  own. `AGGREGATES` is AlaSQL's grammar aggregators plus every `alasql.aggr` key after `register()`; `examples_test.ts`
  holds it a superset of both engines'. `checkResultColumns()` turns a silent undefined column into an error;
  `nearest()` backs every "did you mean".
- AlaSQL gotchas: a `group by` expression sees an empty row, so bin in a subquery first. A throw inside a from-clause
  subquery is discarded; `formatQueryError()` restores it. `min()` / `max()` drop text that is not a whole date.
  `total`, `store` and `class` will not parse bare. A `min()` or `max()` of two or more arguments is the scalar, not the
  aggregate. Never patch `src/alasql.mjs`; `deno task vendor` rebuilds it.

### Frontend (`src/Main.elm`, `src/index.html`)

**Structure**

- `update` is one exhaustive `case` with no wildcard. Long branches: `updateDocMsg`, `updateKeyDown`, `updatePaste`,
  `updateShareLoad`.
- `Doc`: `Library`, `Shop`, `Tab`, `Query`, `NetHook`, `NetHttp`, `Alert`, `Chart`, `Dashboard`, `NetSocket`,
  `Codex typ` (every `codex-*`). `portal` and `template` decode to `Unviewable typ`; replace that branch in `docDecoder`
  to give one a view. `unviewable` is the message: no query reads one on either host, so it names the door that does.
- Flags: `{ api, tutorial }`. A missing `api` goes to `model.error`.
- `updateDocMsg` refuses every `DocMsg` on the library, so library verbs (`TrashSelected`, `TagSelected`,
  `FolderSelected`, `ShareSelected`) are top-level `Msg`s. They read ids through `librarySelection` (drawn order, over
  `libraryIdAtRow`). The first three fan out one `updateLibrary` each; `ShareSelected` sends one `shareMany`.

**Library**

- `library()` in `src/page.mjs` merges this browser's store under everything bundled. `seen`, `trashed`, `starred` and
  `folder` overlay a system entry when truthy; `tags` merges, bundled first. `updateLibrary` is the one port that writes
  them; a caller writes `{ noLibraryPatch | field = … }`. `Library.set` drops a null field from the patch.
- Trash is undoable and asks nothing; `deleteDoc` purges and calls `Views.drop`. A trashed sheet leaves the table, the
  demo strip and the palette. `model.trash` swaps the last column.
- `Star` is a `Type` with no `columnTypes` entry; its cell carries `{id, on}`. Starred sheets sort first only while
  `sheet.sort` is empty.
- A tag goes on many sheets from the strip: `sheet.tag`, `TagInput`, `onEnter TagSelected`. It is added, trimmed, never
  lowercased. Refused: empty, holds a comma.
- A folder is one flat string per sheet, in this browser's store only: no server field, not in `library.zip`. Many
  sheets move from the strip: `sheet.folder`, `FolderInput`, `onEnter FolderSelected`. The name is trimmed and written
  over the old one. The strip refuses an empty name; the strip and the `folder` cell both refuse a comma. Blanking the
  cell writes `""`, never null. Search matches the folder. `SheetInfo.folder` reads a non-string as `""`.
- Many sheets are shared with one person from the strip: `sheet.shareTo` (`type=email`, `aria-label` `share with`),
  `sheet.shareRole` (the `share as` select: viewer, editor, owner), `onEnter ShareSelected`. `ShareSelected` refuses an
  address with no `@` and an empty selection, then sends `shareMany { ids, email, role }`. `index.html` runs
  `shareMany(ids, send, shelf)` from `src/page.mjs` and answers `sharedMany { ids, email, shared, refused }`.
  `shareMany` throws past `SHARE_MANY_MAX`, refuses a sheet `shelf` holds a document for without sending it, sends the
  first other id alone and stops there on a 400 or 404, then sends the rest `SHARE_MANY_AT_ONCE` at a time, keeping
  every refusal in `ids` order. `send` is `POST /library/:id/share` through `API_BASE`. `SharedMany` writes a full
  success to `sheet.shareNote` (`role="status"`) and anything refused to `model.error` as one line naming each sheet by
  its library name.
- Search reads only what a cell draws: `spec`'s `drawsText` is false for `Star`, `Thumb`, `Trash`, `Restore`, `Delete`
  and `Create`, and `matchesSearch` takes the columns. A `NULL` cell matches nothing. A thumb's `names` (from
  `docThumb`, the first `THUMB_NAMES_MAX` column names, `[]` off a table) match through `thumbNames`, in the library and
  the palette. A thumb stored before `names` reads as `[]` until its sheet is next opened.
- Freshness: `index.html` reads `library:freshness` into `freshnessLoaded`. The column shows only when the answer is
  non-empty.

**Queries and the editor**

- `sheets(alasql, shelf, find, heads)` in `src/page.mjs` runs cross-sheet queries in the page. A nested `@query:` answer
  is cached; the open query is not. With `heads(doc_id)`, the `fetch` runSql passes to `loadRefs` keeps each nested
  answer in one map keyed by `[sheet id, code]`, beside `deps` (every sheet id the run read, nested runs included, with
  the first heads it read) and `depth` (the longest ref chain below it). A shelf document's heads are `"bundled"`. A hit
  reads every dep's heads again, and any difference is a miss. A hit is served only while the path above plus its
  `depth` stays under `MAX_REF_DEPTH`. `VOLATILE` tests the raw text, string literals included, and a statement it
  matches is never cached, nor is a query that reads through one, nor a refusal. `QUERY_CACHE_MAX` bounds the map. With
  no `heads`, nothing is cached. `index.html` passes the ready handle's `heads().join()`.
- A run is typed and checked against the sheets it read alone, as on the server: `runSql` answers their column names as
  `known`. Runs can overlap, so `queryDoc` drops an answer or a refusal older than the last one that landed, or for a
  sheet no longer open.
- The open query follows what it read. `queryDoc` passes `runSql` its own `reads`. After every run, a refused one
  included, `follow(id, reads.deps)` puts `refresh` on the `change` of each handle that is neither the open sheet nor a
  shelf document, after `unfollow` takes the last run's off. `follow` calls `refresh` at once when a followed handle's
  heads already differ from the ones the run read. `refresh` asks `lastRun.data` again through `queryDoc`'s debounce,
  past `runQuery`'s same-question skip, and the heads check re-runs only what sits under the change. A run that ends
  after its sheet closed follows nothing. Past `FOLLOW_MAX` (`src/page.mjs`) nothing is followed, and the refusal
  reaches `docErrored` after the answer lands. `selectDoc` takes off `watched` and the followed set before either early
  return, so the library and the shop listen to nothing.
- Every request in `index.html` goes through its own `fetch`, which shadows the browser's and stops at `FETCH_MS`.
- `changeId` and `selectDoc` count `navigation`, so a find that answers after the page moved on draws nothing.
  `closeLive` stops the open sheet's socket, poll and retry timers; `left` restarts them when the reader comes back
  before the next sheet was found.
- The editor draws the code as the textarea's child text, never `A.value`. A peer's code reaches a typed editor through
  the glue's `onChange`, only while the editor still shows the code from before the change (`shownCode`).
- Completion: `completionTrigger`, `completionRef`, `completionAt`. Columns come through the `columnsFor` /
  `columnsLoaded` port, answered by running `describe @<ref>` in the page. A failed ref logs by name and caches an empty
  answer. `ColumnsLoad` recomputes the open list. The dropdown is `id="complete"`. A `{{` with no `}}` and no space
  after it is a snippet trigger (`snippetTrigger`), outside a quoted string only, and wins over `@`. `usingRefs` reads
  the sources off the text before the cursor, each once; each is asked through `columnsFor` with the ref prefixed `{{`,
  and the glue answers `select name from @ref` under that key. Picking a name inserts the rest and `}}`. A source that
  cannot be read, or a name that is not text, logs by name and offers nothing.

**Table**

- Multi-sort, hide (`skipHidden`), resize, reorder, pin, row insert / duplicate / fill-down, find/replace, undo/redo,
  palette (Ctrl/⌘+K), shortcuts (Ctrl/⌘+/). `shortcutGroups` carries each key's `Msg`, and `paletteCommands` reads it.
- The palette opens with nothing selected (`selected = -1`). `paletteRows` adds "subscribe to this sheet" (logged in,
  over a table, query, net-http or net-hook), "build a cohort table" (a date and a key column known), "score this
  sheet's customers (RFM)" (a date, a key and a money column known, `usd` or `money:XXX`) and "segment this sheet
  (k-means)" (a key and at least two other `numericColumn`s known, `k` 3) ahead of `paletteCommands`. The last three
  read the same guesses and go through one `draft`. `newDoc` turns `data[0].cohort`, `.rfm` or `.kmeans` into `code`,
  and a `kmeans` draft keeps the first `KMEANS_DIMS` columns.
- Export chips link to `/export/<id>.<format>` for csv and xlsx.
- `arrangeControls` decides where the arrangement is offered: table, query, library, shop.
- The arrangement (sort/`rank`, `filter`, `hidden`, `pinned`, `width`, `decimals`, `format`, `shade`) lives on the
  columns: `tableHome` (position in `data[0]`) or `queryHome` (under `view`, by name), picked by `arrangeable`.
  `viewDecoder` reads it; `arrange` writes the diff against `sheet.storedView`, outside undo. Typed fields reach the
  document when the panel closes; selects write on click. An unreadable field is no arrangement, never an error.
  `followColumns` is table only: it drops the arrangement of a column that went and reads that of one that came back.
  `colViewFields` is `D.map8` plus `andThen` for `shade`.
- `arrangeDoc` writes the document first and the browser store last, and never drops a batch. When the document cannot
  hold the arrangement (bundled, or the server refused a write), `Views` keeps it under `scrapsheets-views`, held by
  `col.key`, merged back in `selectDoc` through `foldView` / `mergeView`. A `sync` frame covering the written head calls
  `Views.drop`. `decodeHeads` bridges base58 and hex heads.
- Reorder is one `move` patch through `changeDoc`, undoable, refused for a viewer; `dropOf` builds a drop's, `nudgeOf`
  an Alt+Shift+arrow's (checked in `updateKeyDown`'s arrow `case` ahead of Shift-expand, never under an open palette,
  shortcut sheet, settings, import preview, delete confirm or held rename). A block moves by moving its neighbour to its
  far side; a column's neighbour is the nearest one not hidden. `nudgeOf` refuses by name: a row move off
  `inDocumentOrder`, a row outside the data rows, either end, a sheet that is not a `Tab`. A row handle shows only while
  `inDocumentOrder`. `pinLeft` sums sticky widths, column 0 included.
- `cellValue` is the one door from typed text to a data cell: a `Multi` splits on commas, trims and drops empties, blank
  is null, every other type is the text. `cellRefusal` names a bad pick, and nothing is written. The data-cell
  `SheetWrite`, clear, paste and find/replace go through both; fill-down repeats the raw array; `cleanable` hides the
  cleaning verbs on a `Multi` column. `ClipboardCopy` copies a null cell as empty text, and `filledText` opens a blank
  cell's editor empty and sorts it first.
- Money: `Money String` draws `EUR 1,234.50`, sign first (`-EUR 12.00`), through `currency`, which `usd` shares. The
  places are the code's minor unit through `minorDigits` (`JPY 1,234`, `KWD 1.500`); a `decimals` setting wins. It is in
  `numericColumn`, the stats row and `columnTotal`. The type row takes `money:EUR` through `knownTypeName`, as it takes
  `enum:`. xlsx writes the code's digits (`"JPY "#,##0`), parquet DOUBLE, OpenAPI a number.
- Column check: `Col.check` is read by the lenient `checkDecoder`. The column panel of a `Tab` offers `required`,
  `unique`, and `min` / `max` on a numeric column. `ColumnCheck` parses the field through `setCheck` and sends
  `checkColumn { id, key, check }`; it writes nothing yet. The glue answers `checkLoaded` from
  `checkAnswer(id, key, check, data)` in `src/page.mjs`, read off the open handle or, for a bundled sheet, its library
  document. That runs `checkConstraints` over the proposed column and every row, so a rule the rows already break is
  refused. An empty check is no check. A rule on a column whose name another column shares is refused; clearing one is
  not. The answer is `{ id, key, check }`, or the same with `error`, which goes to `model.error`; an `error` that is not
  text is refused as unreadable. `CheckLoad` holds no state: an answer for a sheet not open, or a key no longer in the
  table, writes nothing. Else it finds the column by key and writes one `[0, x, "check"]` patch through `changeDoc` (a
  `del` for `noCheck`), with one `UndoEntry` whose backward restores the previous check. After `changeDoc` writes a
  batch to a synced table, the glue runs `editAdvice` (`src/page.mjs`) over the rows the batch touched and sends a
  refusal through `docErrored`. It is advice: the write stays. A header patch touches no row; a checked column with a
  twin name shows the shared-name refusal on every edit.
- Multi edit: an open `Multi` cell draws one checkbox per option beside the text input (`aria-label` the option). A
  click rewrites the text through `InputChange CellWrite`; Enter or blur commits through `SheetWrite`, so `cellValue`,
  `cellRefusal`, undo and the viewer refusal apply. A mousedown on the boxes is default-prevented so the input keeps
  focus. Unchecking the last box writes null. The import preview's select offers a guessed `multi:` spelling.
- Subtotals: `sheet.subtotal` (a column key, model only, `Nothing` on every `selectDoc`) is set by the "subtotal by this
  column" button in a Tab's column panel (`ColumnSubtotal`; again on the same column clears it; `aria-pressed`).
  `viewTableFooter` draws one `tr.subtotal` per group under the totals row, from `subtotalGroups` over the drawn rows:
  the group's raw value in the grouping column (a blank is `(blank)`), each `columnTotal` column through `formatNumber`,
  other cells empty, groups in first-seen order. Past `subtotalGroupsMax` one row says `N more groups`. A key no column
  holds draws nothing. Each `tr.subtotal` is `role="button"` with `tabindex=0` and `aria-expanded`; a click or Enter
  (stopped at the row) sends `SubtotalToggle value`, which toggles the group's `groupValue` (the raw text, `""` for the
  blank group, so a literal `(blank)` text is its own group) in `sheet.collapsed` (model only; cleared by
  `ColumnSubtotal` and on every `selectDoc`). `filterAndSortIndexed` drops a collapsed group's rows through
  `subtotalCol`, so the body, `tableBounds`, `displayYToDocY` and `undrawnRows` treat them as undrawn, like a filter.
  The totals row and the subtotal rows read the rows with `collapsed` emptied. The filter bar and the footer count rows
  with collapse ignored (`unfolded` in `view`). The blank group draws `(blank)` in `em.blank`; a literal `(blank)` draws
  plain.
- Fill-down: `fillSeries` continues dates (`justinmimbs/date`, stepped off the last seed), numbers and trailing digits,
  else repeats. `parseDay` decides a date. `blankCell` decides blank. `seriesEncoder` writes by column type.
- Resize from the keyboard: the header `.grip` is a focusable `separator` with `aria-valuenow` when the column has a
  width. Its own `keydown` (arrows only, stopped) sends `ColumnResizeStep`, model only, floored at `minColWidth`; its
  `keyup` sends `ColumnResizeEnd`, so one `arrange` per press or held run.
- Keyboard follow: a keyboard move of the focus cell (`sheet.select.b`) goes through `follow`: the arrows, Tab, Home/End
  and Ctrl+Home/End through `jump`, Shift+arrows, Alt+Shift nudges, `EditCommitMove`, `FindNext`, `FindPrev`, and
  `FindTextChange` when it selects a match. A click, Ctrl+A and a replace never follow. No follow runs under an open
  palette, shortcut sheet, settings, import preview, delete confirm or held edit; the selection still moves there. The
  scroll box is `#table-scroll`. `followIds` puts each id on at most one cell: `focus-cell`; `focus-head`, the header
  cell above a focus below the header; `focus-pin`, the last sticky column before a scrolling focus column. A hidden
  focus column gets no ids. `Dom.setViewportOf` writes what `followScroll box cover cell` answers: `Nothing` when the
  cell is in view, else the smallest scroll; a cell longer than the room aligns its top-left. The covers are where the
  sticky parts stick: the header's height less 1px, and the pin's `pinLeft` plus its measured width. `Followed` drops
  `NotFound "focus-cell"` (a view with no table, an undrawn row) and sends any other to `model.error`.
- A write reaches only a drawn row. `displayYToDocY` answers `Maybe Int`: `Nothing` for y < 1 and past the drawn rows.
  `tableBounds` bounds y by the drawn rows and `clampIndex` floors y at 1 when nothing is drawn, so the keyboard stops
  at the last drawn row. A selection can still rest on an undrawn row after the rows change under it; there a keystroke
  and Enter refuse, `updateDocMsg` collects `undrawn` (no wildcard: a new `DocMsg` names its display rows there), and
  `replaceMatches` checks its matches. Any undrawn row refuses the whole edit through `undrawnRows`, with nothing
  written. `rowSplices` takes `(Int -> Maybe Int)`. Paste appends past the drawn rows, and one undo takes it all back.
- Rename and delete warning: in `updateDocMsg`'s Tab tail, after every refusal, `atRisk` names the columns a header
  rename (`SheetWrite` at y = 0, name changed) or `SheetColumnDelete` takes away, and a promote (see Presence and
  promote) names the source's columns the fork's answer lacks. A non-empty list holds the change in `model.pending`
  (`edit : Held`, `Edit` of a `DocMsg` or `Promote`; `about` is the sheet whose dependents are asked) and sends
  `lineageFor about`. `loadLineage` in `index.html` reads `GET /library/lineage` whole and answers `lineageLoaded` with
  `{ id, rows }` or `{ id, error }`; logged out, a bundled sheet, a non-2xx, a throw and its timeout are an `error`.
  `LineageLoad` matches `held.about` and ignores an answer unless the stage is `Asking`. `dependents` keeps rows whose
  `depends_on` is this sheet and whose `columns` names a held column between separators, or is `*` or `?`. None:
  `confirmPending` writes at once. Otherwise `viewPending` names each dependent and why (a held promote reads "Promoting
  this fork, which drops ..."); an `error` is the unknown state and says why. `PendingConfirm` replays the edit through
  `updateDocMsg` under `Confirmed`, which refuses if the held names moved ("Expected the held change to land on ...").
  `PendingCancel`, Escape, `closeModals`, and `UrlChange` to another sheet or `#settings` drop it unwritten, a held
  promote at either stage. A second rename, delete or promote while one is held, or over the import preview, the delete
  confirm or the history, is refused with an error on the banner.
- Cleaning, in the column panel behind `movable`: trim, UPPER, lower, drop blank rows, split, near-duplicates.
  `SheetRowsDedupe` is in the palette. Helpers: `cellRewrites()`, `blankRows()`, `duplicateRows()` (signs a row by its
  cells), `rowDeletions()`. They read every document row and reach a table only.
- Split: `sheet.splitOn` via `ColumnSplitInput`, never the document. `SheetColumnSplit key delimiter` → `columnSplit()`:
  new text columns `<name> 1..n` keyed by `freshColKey`, the one key rule for a new column (push, paste, split); undo is
  `del`s then one `splice`. Refused with nothing written: empty delimiter, unknown key, no text cell, no match, past
  `maxSplitColumns`, `nameClash`.
- Near-duplicates: `sheet.near` via `ColumnNearInput`. `nearDuplicates` buckets by `soundex`, scores by `similarity`,
  compares against rows that stay. Bounded by `maxFuzzyPairs` and `maxFuzzyRows`. Answers a `Result`; the preview reads
  `sheet.doc` and counts unreadable rows.
- Shade: `Shade` is `Scale`, `Bars` or `Arrows`; `shadeSpec` is the table, `shade` the lenient reader. Gated by
  `numericColumn` in the panel and again where `columnExtent` is built. Extent is over the drawn rows. Drawn as
  `div.shade` inside the `td`. `Arrows` writes its glyph (▲ top third, ▬ middle or no spread, ▼ bottom third) to
  `data-icon`; `style.css` draws and colours it, so the cell's text stays its value.
- `formatNumber` is the one place a number becomes text: cell, stats row, totals row. `positional` guards non-digit
  values. `digitsOf`, `fixed`, `groupWhole`, `scientific`, `maxDecimals`. `NumberFormat` / `formatSpec` / `numberFormat`
  are the format list and reader. A format lands on top of the type, except on `Duration`: it draws `h:mm`, adds `:ss`
  when the seconds are not whole minutes, and ignores `decimals` and `format`, which its column panel does not offer.
  `Ratio` stores the plain number and draws `:1` after its digits. `Bps` stores the fraction, as `Percentage` does, and
  draws it times 10000 with `bp`. On both, `decimals` counts the digits drawn and `format` lands on top. The stats row
  and the totals row leave out `Percentage`, `Ratio` and `Bps`. Nothing parses `1.5:1` or `125 bp` on write.
- A `json` cell holding a number list draws a sparkline: `sparkValues`, `sparkMax`, `viewSpark` (shared with
  `viewThumb`).

**Sheets with settings**

- Net-http: `page_by`, `page_param`, `page_path`, `mode`, `key`, `rows_path`, `cron`, `timezone`, `business_day` sit in
  `data[0]` through `optionalField`. `pageForm` and `storeForm` are the tables of what each mode takes. `pageByDecoder`
  and `netModeDecoder` refuse unknown modes; the free-text fields are not checked. The branch is `D.map3` over two
  `D.map7`s and `business_day`, read as `Maybe Int`.
- Pre-flight: `preflight { id, url, headers, method, body }` → `POST /library/:id/preflight` → `preflightLoaded`,
  matched by id, drawn by `viewPreflight`.
- History: the `history` chip in `viewToolbar` on a `Tab` that is not `system` → `HistoryOpen` → `historyLoad id` →
  `getHistory(doc)` off the open handle, newest first, the newest `HISTORY_MAX` decoded through `.change` →
  `historyLoaded { versions: [{ hash, time, actor, seq, message, name }], left }` → `HistoryPick hash` →
  `historyView { id, hash }` → `view(doc, [hash]).data` → `historyShown { hash, columns, rows }`. Both answers are
  matched by id, and a view also by hash. The past lives in `model.history`, never `sheet`. `updateHistory` is the one
  `HistoryMsg` case. `viewHistory` draws a plain `table#past` of text cells through `viewModal`; a `time` of 0 draws
  `change <seq>`. While it is up, `updateKeyDown` answers Escape alone and `ClipboardPaste` does nothing. Under any
  other panel, `covered` refuses paste and every key but Escape, the arrows (they move the selection, never a row or
  column) and the keys that open or close a panel. The glue's refusals ride `catchy` to `model.error`, and `viewHistory`
  draws `viewError` too, because the scrim covers the banner. Under the restore button, `markRows` compares the picked
  past rows with the open `Tab`'s live rows (`sheet.doc`) by document row position and column position, and
  `viewHistory` draws `table#past` from it. A cell that differs gets `td.changed`. A live row the version lacks is drawn
  from today's cells as `tr.added`. A version row the sheet lacks is `tr.removed`. `p#past-summary` reads
  `N cells changed, A rows added, R rows removed`. The compare is by column name, since `historyShown` carries names and
  no keys. When the names differ from the live ones, the table is unmarked, there are no counts, and the line is
  `rollbackPatches`' wording (`Expected the version's columns to match today's. ...`, or
  `the same columns in another order`). A sheet that is not a `Tab` gets the unmarked table and no line. A cell compares
  as `cellText` reads it, so a null and a blank are equal. `style.css` draws the three classes under `#past`.
- Version names: `name` comes from `Stored` key `versions`, `{ sheet id: { hash: name } }`, this browser only, like
  folders; a stored name that is not text reads as none. Named versions list first. The picked version's input
  (`aria-label` `name this version`) sends `HistoryNameSave` on Enter: trimmed, refused past `versionNameMax` UTF-16
  units, else `nameVersion { id, hash, name }`; an empty name deletes it.
- Restore: the picked version's `restore these rows` chip sends `historyRestore { id, hash }`. The glue answers
  `historyRestorable { id, data: { hash, forward, backward } }`, `forward = rollbackPatches(now, past)` and `backward`
  the reverse. `HistoryRestorable`, matched by id and hash, writes `forward` through one `changeDoc`, pushes one
  `UndoEntry`, and closes the history. `rollbackPatches` (`src/page.mjs`) writes rows only, never `data[0]`: one `set`
  or `del` per differing cell at `[document row, column key]`, then at most one tail `splice`. It refuses differing
  column keys (each named, added or removed), more than `ROLLBACK_PATCHES_MAX` cell changes (a row with no cells counts
  one), and rows equal to today's.
- Run now and pause: a `paused` checkbox, `runNow` / `runLoaded`. `runLine` picks the shape by the row's `method`.
- Schedule: `NetCron`, `NetTimezone` and `NetBusinessDay` write `cron`, `timezone` and `business_day` through
  `changeDoc` on net-http and alert alike, beside `NetInterval`, with `aria-label` `cron schedule`, `cron timezone` and
  `business day of the month`. A blank business day is a `del`; one that is not a whole number goes to `model.error`.
  The page checks no range and no pattern. The alert's `upstream` checkbox (`aria-label`
  `run when a feed it reads changes`) writes through `InputChange AlertUpstream`. The alert branch is `D.map5` over a
  `D.map7`, `cron`, `timezone`, `business_day` and `upstream`.
- Alert snooze: `snoozedUntil`, `isoStamp`; stamps compare as text.
- Import: `CsvImportFile` / `importCsv`, or a drop of exactly one `.csv` file, both into `uploadCsv` →
  `POST /import/preview` → `importPreviewed` → `viewImport` → `ImportConfirm` → `POST /import/csv`. `rememberedTypes`
  under `scrapsheets-imports` keeps types by header. `parseCsv` in `Main.elm` is the clipboard, not import.

**Codex**

- A codex id is no automerge document: `changeId` skips `repo.find` for a `codex-` id, and `selectDoc` hands Elm a doc
  of `{ type }`, so a boot selects a codex twice. `DocSelect` sets `model.codex` (`id`, `tables`, `picked`) and sends
  `codexLoad`; a `DocSelect` of the codex already open keeps its tables, pick and rows and sends nothing. `CodexRefresh`
  (the "refresh" chip) asks again. Nothing polls: each list read opens a far connection and writes a `codexRun` row.
- `loadCodex` answers `codexLoaded` with `{ id, tables }` or `{ id, error }` on every path, logged out included, matched
  by id. `codexTablesDecoder` reads both server shapes through `tableDecoder` by column name.
- `viewCodex` lists `button.chip.codex-table` ("name · N columns", a `title` of each column and type, `aria-pressed` on
  the pick). `CodexPick` acts only on codex-db and sends `codexPreview { id, table, filters, apply }`; `index.html` GETs
  `/codex/<id>/preview?table=` with no `limit`, one `where=` per filter, and answers through `docQueried`. A pick's
  refusal answers `codexLoaded { id, error }` and clears the pick; an apply's (`CodexFilterApply` or Enter, any filter
  count) goes to `docErrored` and keeps the pick, the filters and the rows. `previewing` lets only the newest preview
  land, and `selectDoc` drops it for another sheet. `resolveTable` says what the grid waits on. codex-scrapsheets lists
  its tables with the buttons disabled.
- Filters: `viewCodexFilters` draws one row per `CodexFilter` (`column`, `op`, `value`) under a picked codex-db table: a
  column select, an op select over `codexOps`, a value input (none for `isnull` and `notnull`), `remove filter`; then
  `add filter` (up to `codexFiltersMax`) and `apply filters`. Only `CodexFilterApply` and Enter in a value input send,
  because every preview opens a far connection and writes an audit row. A pick, a refresh and a reopen clear the
  filters. Every reader sees the row; a viewer's apply gets the server's 403.

**Presence and promote**

- Presence: `selectDoc` starts a `Presence` on a handle that has `broadcast`, with `{ colour }`, a random `#rrggbb` per
  open that the sync server overwrites with a stable per-`usr_id` colour for a signed-in account; heartbeat 15 s, peer
  ttl 45 s. The focus cell rides the same Presence as channel `cell`: `updateCell` (the wrapper `main` runs over
  `update`) sends the `focusCell` port when `sheet.select.b` changes, and the glue broadcasts `{x,y}` (null when a
  corner is negative) at most once per `PRESENCE_CELL_MS` with a trailing send. Its `snapshot`, `update`, `goodbye` and
  `pruning` send `peersChanged { id, data }`, data `[{ colour, name, cell }]` of the other tabs, name and cell null when
  absent, sorted by colour. `selectDoc` stops it, clears the cell timer, and sends `{ id: "", data: [] }` before either
  early return. A bundled sheet and a codex have no `broadcast`. `PeersLoad` ignores another sheet's id and reads peers
  through `peersFrom`, a `Result String (List Peer)`: a value that is not a list goes to `model.error`; a peer with a
  colour other than `#` plus six lowercase hex digits is dropped; `name` is text cut to `peerNameMax`, else ""; `cell`
  is two non-negative whole numbers, else none; then `peersMax`. `viewPeers` ends `viewToolbar`: `role=status`, one
  `span.peer` per peer (colour background, `title` the name), the text `N here`, then one `span.peer-name` per peer.
  `viewTableRow` takes `cursors` (drawn `(column, row)` to colour, the later peer winning a shared cell); `cellClasses`
  adds `peer-cell` and `viewCell` sets the outline colour. A cell no row draws is outlined nowhere. The cell is in the
  peer's display coordinates, so a peer with another search, filter or sort sees it offset. Two tabs of one browser
  count as two.
- Promote: `forkDoc` writes `forked_code` (the source's `data[0].code`, when it is text) and `forked_heads`
  (`decodeHeads(handle.heads())`, hex; none for a bundled source) on a fork of a query. The `promote` chip follows
  `fork` when `isPromotable` and the doc is a `Query`, and sends `DocPromote`. With `sheet.lineage` set, `DocPromote`
  first holds the promote in `model.pending` as `Promote` at stage `Describing` and sends `columnsFor` on the source (a
  fresh read, never `queryColumns`' cache). `ColumnsLoad` then calls `promoteColumns`: the source's columns the fork's
  `sheet.table` lacks are `pending.columns`. None lost confirms at once. Some lost sends `lineageFor` on the source
  (`Pending.about`) and goes through `LineageLoad` as a rename does. An empty source answer or a fork with no answer yet
  is the unknown state, `Warning (Err reason)`. `PendingConfirm` replays through `update DocPromote` under `Confirmed`,
  which sends `promoteDoc`. The glue refuses: a fork with no `forked_code`; a bundled or unloaded source; a source whose
  code equals neither `forked_code` nor the fork's code; and, when the fork has `forked_heads`, a source whose `data[0]`
  has any key but `code` that differs (by `JSON.stringify`) from `view(source, forked_heads).data[0]`, naming the keys.
  A fork with no `forked_heads` keeps the code-only rule. A refusal writes nothing. Else it writes the source's code,
  then the fork's `forked_code` and `forked_heads` (the source's heads after the write), each side skipped when equal,
  so a rerun after a crash between them writes only the second. Then it opens the source.
- Glue harness: `fakeHandle` keeps listeners per event, records `broadcasts`, and `hear(senderId, message)` plays a
  peer's frame. `glue().link()` joins a second real repo over `Pipe`.

**Charts**

- `chartSql` builds the statement from `x`, `y`, `series`, `y2`, and `kind` (one of `CHART_KINDS`). `Chart` in `main.ts`
  and `Chart_` in `Main.elm` carry the settings.
- A chart's source must answer one row per (series, x); `examples_test.ts` checks the bundled ones.
- `chartPoints key tbl` groups by `series` in first-seen order. Labels and series cells read through the lenient
  `string`, never `D.string`.
- `y2` has its own scale and is always a dashed line; refused on `kpi`. `legendName` names columns when there are two
  scales.
- Box: `chartSql` aggregates `min`, `BOX_QUANTILES`, `max` per x and filters null y; `chartBoxes` reads it. `series` or
  `y2` on a box is refused.
- Day axis: `chartRunsIn` places by day when `chartSpan` reads every x as a day, sorts each series, and breaks a run at
  twice the median step. Bars stay ordinal. `chartFold` folds a series past `chartPointsMax` into bucket means; the
  settings count what folded. `chartSpan` over `y` and `y2` together / `chartAt` place both scales and the annotations
  alike. The x labels are both scales' too, in row order.
- Annotations: `{ at, label }` in `data[0]`, edited through `parseAnnotation`, written by `InputChange ChartAnnotations`
  through `changeDoc`. A mark with no span or no parseable day is not drawn.
- Legend: `legendLayout` wraps by estimated width, bounded by `legendMax` ("+N more"). `plotTop` grows 14 per extra row
  and is clamped. `chartColours` cycles; its first is `#468`. An unsplit chart draws no legend.

**Shell**

- Installable: `src/manifest.webmanifest` names `src/icon.svg`; both are in `src/_redirects`.
- Offline: `src/sw.js`, registered by `navigator.serviceWorker?.register("/sw.js")`; a refusal logs. Same-origin GETs go
  network first, cache second, and a network silent for ten seconds counts as gone where a copy is cached. `SHELL` is
  every `_redirects` path plus `/`, keyed by pathname. Nothing cross-origin is answered. Only the shell works offline.
- Accessibility: `viewModal` takes a label and sets `role="dialog"`, `aria-modal`, `aria-label`. One is up at a time:
  `closeModals` clears the palette, the shortcut sheet, the history and a held rename or delete, and closes settings
  through `SettingsClose`, so `#settings` leaves the URL; `UrlChange` onto `#settings` clears the other four, and one
  onto another sheet clears the history and a held edit; the toggles and `HistoryOpen` open nothing over the import
  preview, the delete confirm or a held edit. Focus stays in the modal, in the glue: `MODAL` and `FOCUSABLE` in
  `index.html` are the two selectors, and `topModal()` is the last `MODAL` in document order. A capture-phase `keydown`
  on `document` takes every Tab while a modal is up, so Elm never hears it, and focuses the next or previous `FOCUSABLE`
  through `trapStep(count, index, back)` in `src/page.mjs`, wrapping; `-1` lands on the dialog. The `MutationObserver`
  records `document.activeElement` as `opener` when a modal mounts over none, moves focus into a new modal when it is
  outside, and gives it back to `opener` when the last modal goes, if it `isConnected`. The palette input is a
  `combobox` over `#palette-list` (`listbox`) of `palette-<i>` options, and `aria-activedescendant` names a row only
  while it is drawn. Icon-only buttons, placeholder-only inputs and every `.grip` carry `aria-label`. The table is
  `role="grid"` and `aria-multiselectable`; `inSelection` decides both the `selected` class and `aria-selected`; a
  header cell is a `columnheader`.

**Known gaps**

- `ColumnCheck` builds the whole check from `col.check`, so a second rule sent before the first one's patch lands
  overwrites it. The glue answers in the same turn, so only a harness interleaves them.
- Snippets expand `{{x}}` inside a comment, so a commented-out reference to a deleted snippet is refused.
- IQD draws 3 places (ISO 4217); browsers draw 0 (CLDR).
- `convert` is typed only when `to` is a literal; a column passed as `to` leaves the sum unchecked.
- `editAdvice` reads row indexes off each patch against the final document, so a batch that moves rows before a later
  set can blame a shifted row. Elm sends no such batch today.
- Two tabs naming versions of one sheet overwrite each other's names: `nameVersion` writes the sheet's whole map.
- Subtotals hide their labels when the grouping column is hidden, and a numeric group label draws raw.
- The page checks no role before promote or restore. A viewer sees both chips, and the sync server refuses the write
  after.
- A fork made before promote shipped has no `forked_code` and shows no chip; a fork made before `forked_heads` keeps the
  code-only rule. Fork the source again.
- Promote reads the source's columns by running `describe` on its code and the fork's from its last answer. A promote
  clicked before the fork's first answer is the unknown state.
- A promote of a bundled query that drops a column shows the unknown-state warning, and the glue refuses after Confirm.
- The dependents check compares column names only: a changed type or order of a kept column warns nobody. Promote
  compares `data[0]` keys only, so the source's document name is never compared.
- More than `peersMax` peers draws `peersMax here`.
- `@library:freshness` and `@library:lineage` resolve on the server, not in the page.
- `describe` results carry no type in the page, and `WINDOW_TYPES` is server-only.
- A back or forward onto `#settings` while the import preview is up mounts both, and the Tab trap holds only the later
  one in document order.
- The rename and delete warning names only a column `library:lineage` claims: a name two joined refs both hold is
  claimed by neither, and a row with a null `depends_on` names no sheet, so neither warns.
- A refused `historyView` shows its refusal in the modal, and the modal also keeps saying it is reading that version.
- Each `Dom` call waits a frame, so a keyboard follow lands several frames after its key. Two follows that start one
  frame apart can read one cell against the other's scroll; the next key corrects it.
- `follow` plans `focus-pin`'s stuck left from the model at the key. A column nudge's document can land before the
  frame, and then a mark the plan did not expect counts where it sits.
- A codex table whose name holds a dash or space has no ref form.
- A codex ref in a page query refuses at `CODEX_PREVIEW_MAX` rows, the server at more than that.
- The history compare reads columns by name and position: a renamed column reads as one added and one removed, and two
  blank-named columns compare in position.
- Search reads a `json` cell's text, so a number list that draws a sparkline matches "1, 2", and a null nested in a
  `json` cell matches "null". `drawsText` is per type, not per cell.

### Schema (`schema/db.sql`)

- **usr** — identity, name, email (citext), password, `stripe_customer_id`.
- **sheet** — the polymorphic row. `sheet_id` is generated `type || ':' || doc_id`. Marketplace fields (`sell_id` from
  `md5(doc_id||created_by)`, `sell_type`, `sell_price`, `license`, `buy_id`, `buy_price`), `row_0`, `name`, `tags`,
  `public`.
- **sheet_usr** — membership; `role` is owner, editor or viewer.
- **db** — codex DSNs, encrypted under `DSN_ENCRYPTION_KEY`. `db_id` PK, index on `(sheet_id, created_at desc)`. No
  unique key on `sheet_id`: the newest row is current, the one before still opens.
- **secret** — a sheet's secrets, encrypted. No unique key on `(sheet_id, name)`, for the same rollover.
- **net** — rows for `net-*` sheets and the run log for `alert` and `codex-*`. `meta` is what the run cost. `net_id` PK,
  index on `(sheet_id, created_at desc)`, unique `net_hook_signature_idx`. `trimNet()` keeps the newest `NET_KEEP` per
  sheet; a sheet that keeps everything writes to a table.
- **webhook** — `url` per sheet and the last delivery's `delivered_at`, `status`, `failures`.
- **audit** — `sheet_id` (no foreign key), nullable `usr_id`, `action`, `via`, `detail`. Never trimmed.
- **payment** — marketplace transactions.

## TODO

A queue, not a history. An item with one code site is a `TODO:` comment at that site.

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
