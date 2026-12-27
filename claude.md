# claude.md

The map: files, commands, and the invariants a change must not break. It loads into every session, so it stays under
10,000 characters. How each part works is in readme.md's "Architecture notes", and the reason for a line of code is in
the comment above it. Before you change a part, read its section there: `sed -n '/^### Backend/,/^### /p' readme.md`.
The sections are Tests, Commands, Limits and copies, Backend, Query engine, Frontend and Schema.

## Project

Scrapsheets is a programmable data OS shaped like a spreadsheet. Every table is a queryable database, every query result
is a shareable table, every sheet is an API.

- Backend: Deno + Hono, `main.ts`
- Frontend: Elm, `src/Main.elm`, glued by `src/index.html`
- Database: PostgreSQL, declarative schema in `schema/db.sql`
- Real-time: Automerge CRDT (https://automerge.org/llms-full.txt), documents in `data/automerge/`

## Files

| Path               | What it is                                                                                  |
| ------------------ | ------------------------------------------------------------------------------------------- |
| `main.ts`          | The whole server: routes, sync, polling, alerts, status, MCP                                |
| `engine.ts`        | The process that runs queries, with no permission and no environment                        |
| `main_harness.ts`  | The boot and helpers `main_test.ts` and `server_test.ts` share                              |
| `src/Main.elm`     | The whole frontend: model, update, view                                                     |
| `src/index.html`   | The glue Elm cannot do: ports, the automerge repo, sockets, `fetch`                         |
| `src/page.mjs`     | The parts of `index.html` that are functions of their input, so tests can reach them        |
| `src/sql.mjs`      | The query engine both sides share: UDFs, ref resolution, the pre-engine passes, `explain()` |
| `src/examples.mjs` | Bundled datasets, reference tables and demo queries: the index of what ships                |
| `src/portals.mjs`  | The live demo feeds, `{ name, ms, init, tick }`, and the one list of portal names           |
| `src/sw.js`        | The service worker: serves the app shell from a cache when the network is gone              |
| `schema/db.sql`    | Desired schema, no data. `pg-schema-diff` diffs a live DB against it. No migration files    |
| `examples.sql`     | Shop catalogue of query templates, applied by `seed()` on first request                     |
| `vendor.ts`        | Rebuilds the vendored browser bundles in `src/` (automerge, automerge-repo, alasql)         |
| `deno.json`        | Tasks, dependencies, import map                                                             |
| `package.json`     | npm `overrides` only, so `deno audit` passes. No dependencies, no scripts                   |

## Commands

- `deno task test` — the whole suite. The task sets the secrets and `DATABASE_URL` that `main.ts` refuses to load
  without. One file: see "Tests" in readme.md.
- `deno task build`, `deno task dev` — build `dist`; build and serve it. The page tests refuse a `dist` older than
  `src`.
- `deno task review` — elm-review. Keep it at zero suppressions.
- `npx --yes elm-format@0.8.8 --yes src/Main.elm tests/MainTest.elm` — format Elm.
- `deno task status` — grade the deployed `GET /status`; exit nonzero below 1.0.
- `deno task vendor` — rebuild the browser bundles after you bump the versions at the top of `vendor.ts`.
- `deno task db:plan` / `db:apply` — read the generated migration, then apply it. **On pc, `.env` is production's:
  `DATABASE_URL` is the `scrapsheets` database**, and `db:apply` does not prompt. Read "Commands" in readme.md first.
- `.githooks/pre-commit` makes no network call and reads no production value. `.githooks/pre-push` adds `deno audit` and
  the gate on the suite's CPU seconds.
- On pc, a commit restarts the production unit: it runs from this clone.

## Tests

- `main_test.ts` and `server_test.ts` are the server, in two halves of ordered steps: a step depends on the steps before
  it in its own file. `page_test.ts`, `library_test.ts`, `glue_test.ts` and `sync_test.ts` are the page under jsdom.
  `examples_test.ts` runs every bundled sheet through both engines. `browser_test.ts` reads the source for drift.
  `tests/MainTest.elm` is pure Elm.
- `boot` for what the page renders, `rendered()` when the test writes nothing to the model. `glue` for what the glue
  does, `realRepo` when a patch must mean the same to real automerge.
- `until()` waits for something to happen. `settle(ms)` only proves that something did **not** happen. No test depends
  on a wall-clock margin: pc is busy, so hold the clock (`heldClock`, `holdTimers`) or resolve a held promise.
- A jsdom boot is the expensive part. Extend a test that already boots before you add one.

## Invariants

A change that breaks one of these is a bug even if the suite is green. The details of those marked (+) are in readme.md,
"Limits and copies".

- **One identity.** `usr_id` is a string, set in the one middleware that reads `jwtPayload.sub`. A share-link token has
  no `sub` and gets 403 before any route.
- **One refusal shape.** Every 4xx/5xx is `bad(status, headline, fields)`: expected, received, source, fix. `Received`
  goes through `show()`, never `JSON.stringify`. `bodyLimit` caps bodies at `BODY_CAP`, and `jsonBody()` reads every
  JSON body. Tests wait on `errorLogged()`, never on a sleep.
- **No refusal is an oracle.** A signature refusal never prints the secret, the expected digest, or how close a guess
  was.
- **A query is a stranger's code.** AlaSQL compiles it to JavaScript, so every engine goes through `register()`, whose
  `confine()` passes one select or search of known parts. Never call `new Function` or a second `alasql` on a query's
  text. On the server only `engine.ts` runs AlaSQL, and `evaluate()` gives an engine a second query only from one
  account and one text.
- **One engine, two hosts.** `src/sql.mjs` and `src/alasql.mjs` run on the server and in the page, and a query means the
  same in both.
- **Rows are keyed by column name at every boundary**: `GET`/`POST /sheet/:id`, every export, every MCP tool. `col.key`
  never leaves the document. Two columns of one name are refused.
- **Every jsonb write goes through `sql.json(...)`**, never `JSON.stringify`. **Every cast out of jsonb is guarded
  inside a `case`**, never beside it with `and`.
- **Every bounded map goes through `bound(map, max)`.** Every loop, retry and recursion has a bound whose message
  carries the counter.
- **One budget per sheet (+)** through `spend()`, after the access check. **One account is bounded (+).**
- **One definition each:** `POLL_OK`, `ALERT_OK`, `RUN_OF`, `RUN_OK`, `pauseSwitch`. `GET /status` and
  `library:freshness` read them.
- **The status check grades, never maximizes.** 1.0 is the minimum pass, `grade()` floors, and a condition that cannot
  compute throws by name. No condition counts usage (see the `REVIEW:` note above `DB_BYTES_CAP`).
- **Secrets never reach a document, a log or an audit row (+).** A net-http header says `{{secret:name}}`, resolved at
  fetch time into a separate object.
- **One spelling per fact.** `API_BASE` in `src/page.mjs` is the only API host. `PORTALS` is the only portal list.
  `Stored` in `index.html` is the only `localStorage` prefix. `spec` in `Main.elm` is the only per-type table, with no
  wildcard.
- **A column type is one word everywhere (+).** `COLUMN_TYPES` in `src/sql.mjs` is the list. A column's declared type is
  never rewritten: `col.raw` is the document's spelling, and a header write patches `[0, x, "name"]`, never the whole
  column object.
- **A column's check runs at both write doors (+)**: `POST /sheet/:id` and `write_cells`.
- **Language-boundary copies (+)** are held equal by `browser_test.ts`.
- **No runtime CDN.** The page loads only what we serve. Automerge stays external in the repo bundles so all three share
  one WASM copy.
