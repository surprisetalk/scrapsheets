// The whole server, in one file on purpose.
//
// It was measured against splitting at the `// ---` sections below. Every
// candidate -- polling, status, the MCP endpoint -- needs `sql`, `app`, `sheet`
// and `safeFetch`, all defined here, so each new file either imports back from
// this one (a cycle) or takes them as arguments (which changes the signatures
// main_test.ts calls). Both cost more than the size does. The section comments
// are the navigation; keep them accurate and keep new code inside one of them.

import { HTTPException } from "@hono/hono/http-exception";
import { bodyLimit } from "@hono/hono/body-limit";
import { Context, Hono } from "@hono/hono";
import { logger } from "@hono/hono/logger";
import { cors } from "@hono/hono/cors";
import { jwt, sign, verify } from "@hono/hono/jwt";
import type { JwtVariables } from "@hono/hono/jwt";
import pg from "postgresjs";
import { upgradeWebSocket } from "@hono/hono/deno";
import { Repo } from "@automerge/automerge-repo";
import * as Automerge from "@automerge/automerge";
import * as AM from "@automerge/automerge-repo";
import type { AnyDocumentId } from "@automerge/automerge-repo";
import { NodeWSServerAdapter } from "@automerge/automerge-repo-network-websocket";
import { NodeFSStorageAdapter } from "@automerge/automerge-repo-storage-nodefs";
import { XMLParser, XMLValidator } from "fast-xml-parser";
// Pure JS, so there is no WASM to instantiate on a cold start, and it matched
// html5ever on every malformed table tried -- an implicitly closed `<tr>`, a
// nested table, a `<table>` written inside a `<script>`. Parsing HTML is what
// "never hand-roll anything that parses" is about.
import { parseHTML } from "linkedom";
import * as path from "@std/path";
import { Buffer } from "node:buffer";
import { deserialize, serialize } from "node:v8";
import type { Answer, Ask, Libraries, Plan } from "./engine.ts";
import engineSource from "./engine.ts" with { type: "text" };
import examplesSql from "./examples.sql" with { type: "text" };
import alasqlSource from "./src/alasql.mjs" with { type: "text" };
import sqlSource from "./src/sql.mjs" with { type: "text" };
import { DATASETS } from "./src/examples.mjs";
import { PORTALS } from "./src/portals.mjs";
import {
  bound,
  CANONICAL_TYPES,
  canonicalType,
  chartSql,
  checkColumnTypes,
  checkConstraints,
  checkQueryRows,
  checkRefPath,
  checkResultColumns,
  CODEX_PREVIEW_MAX,
  codexRef,
  COLUMN_TYPES,
  DECOMPOSE,
  DESCRIBE_COLUMNS,
  describeRef,
  describeRows,
  expandSnippets,
  explain,
  formatQueryError,
  knownType,
  loadRefs,
  MAX_QUERY_MS,
  MAX_QUERY_ROWS,
  MINOR_UNITS,
  MONEY_SHAPE,
  multiOptions,
  namesIn,
  nearest,
  nthWeekday,
  NUMERIC_TYPES,
  numericType,
  planQuery,
  PROFILE_COLUMNS,
  profileRef,
  profileRows,
  scanRefs,
  selectTypes,
  show,
  timed,
  toRecords,
  WINDOW_TYPES,
} from "./src/sql.mjs";
import Stripe from "stripe";
// Written with, never read with: every advisory SheetJS carries is in its
// parsers, and no route here calls one.
// REVIEW: SheetJS 0.20.3 from `npm:@e965/xlsx`, a republish whose code files match cdn.sheetjs.com's tarball byte for
// byte; the exact pin and deno.lock's hash hold it there. Alternative: import cdn.sheetjs.com's xlsx.mjs by URL. It
// needs `--allow-import` on every `deno check` and on `deno task serve`.
import * as XLSX from "xlsx";
// Parquet both ways, out of one pair: hyparquet-writer depends on exactly this
// hyparquet, so one copy loads. Pure JS with snappy built in, so there is no
// WASM to instantiate on a cold start -- the reason linkedom is here. Both are
// imported by the `/src/index.js` path because that is the browser export
// condition: the default one pulls node:fs.
import { parquetMetadataAsync, parquetReadObjects } from "hyparquet";
import { parquetWriteBuffer } from "hyparquet-writer";
// croner: MIT, no dependencies, its own types, IANA zones through Intl; cron-parser pulls in luxon.
import { Cron } from "croner";

// --- refusals
//
// Every refusal this server raises is one call, and every one carries the four
// fields: what was expected, what arrived, where it came from, and what to do
// about it. A message without them is visibly the odd one out here, which is
// the point -- a vague error outranks the bug behind it.
//
// The few `throw new HTTPException` left are passthroughs: their message is an
// explain() block src/sql.mjs already built, and re-wrapping it would replace a
// message about the query with one about the request.

type Status = ConstructorParameters<typeof HTTPException>[0];
type Fields = Record<string, string | undefined>;

// The type annotation is on the binding rather than the arrow, which is what
// lets a call read as terminal: TypeScript narrows control flow past a
// never-returning call only when the callee is declared that way, and without
// it every `bad()` standing in for a `throw` would leave the code after it
// re-checking values the refusal already ruled out.
const bad: (status: Status, headline: string, fields: Fields) => never = (status, headline, fields) => {
  throw new HTTPException(status, { message: explain(headline, fields) });
};

// What a caught thing has to say for itself. `throw "nope"` is legal and lands
// here as the string, rather than as "undefined".
const reason = (err: unknown) => (err instanceof Error ? err.message : String(err));

// --- secrets & crypto

// A secret-less boot is not a recoverable state, so it is not a warning. These
// three used to fall back to Math.random(), which meant a restart silently
// re-rolled them: every session dropped, every encrypted DSN unreadable, and --
// since TOKEN_SECRET is the root hookSecret() derives every sender's signing key
// from -- every webhook delivery refused with a message blaming the sender.
export const requireSecret = (name: string): string => {
  const value = Deno.env.get(name);
  if (!value) {
    throw new Error(explain(`The server cannot start without ${name}.`, {
      Received: "an unset environment variable",
      Expected: `${name} set to a long random string, the same one across every restart`,
      Source: "the process environment",
      Fix: "add it to .env locally, or to the deployment's environment, then start again",
    }));
  }
  return value;
};

const JWT_SECRET = requireSecret("JWT_SECRET");
const JWT_ALG = "HS256";
const TOKEN_SECRET = requireSecret("TOKEN_SECRET");
const DSN_KEY = requireSecret("DSN_ENCRYPTION_KEY");

const b64 = (buf: Uint8Array): string => {
  let s = "";
  for (const byte of buf) s += String.fromCharCode(byte);
  return btoa(s);
};
const unb64 = (s: string): Uint8Array<ArrayBuffer> => {
  const bin = atob(s);
  const buf = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) buf[i] = bin.charCodeAt(i);
  return buf;
};

const dsnAesKey = crypto.subtle
  .digest("SHA-256", new TextEncoder().encode(DSN_KEY))
  .then((bits) => crypto.subtle.importKey("raw", bits, "AES-GCM", false, ["encrypt", "decrypt"]));

// Application-level AES-256-GCM under DSN_ENCRYPTION_KEY, for the two things
// that must not sit in the database in the clear: a codex connection string and
// a sheet's own secrets. `what` is only ever read back in the failure message,
// which has to name the thing that could not be decrypted -- one key, two
// kinds of value, and "could not decrypt" alone does not say which.
const encrypt = async (plain: string): Promise<string> => {
  const iv = crypto.getRandomValues(new Uint8Array(12));
  const cipher = new Uint8Array(
    await crypto.subtle.encrypt({ name: "AES-GCM", iv }, await dsnAesKey, new TextEncoder().encode(plain)),
  );
  const buf = new Uint8Array(iv.length + cipher.length);
  buf.set(iv);
  buf.set(cipher, iv.length);
  return b64(buf);
};

const decrypt = async (what: string, stored: string): Promise<string> => {
  try {
    const buf = unb64(stored);
    const plain = await crypto.subtle.decrypt(
      { name: "AES-GCM", iv: buf.slice(0, 12) },
      await dsnAesKey,
      buf.slice(12),
    );
    return new TextDecoder().decode(plain);
  } catch {
    bad(500, `Could not decrypt the ${what}.`, {
      Received: "ciphertext this key does not open",
      Expected: "a value encrypted under the current DSN_ENCRYPTION_KEY",
      Source: "DSN_ENCRYPTION_KEY, which every stored secret and DSN is sealed with",
      Fix: `restore the previous DSN_ENCRYPTION_KEY, or save the ${what} again under this one`,
    });
  }
};

const PBKDF2_ITERS = 210_000;
const hashPassword = async (password: string): Promise<string> => {
  const salt = crypto.getRandomValues(new Uint8Array(16));
  const key = await crypto.subtle.importKey("raw", new TextEncoder().encode(password), "PBKDF2", false, ["deriveBits"]);
  const bits = new Uint8Array(
    await crypto.subtle.deriveBits({ name: "PBKDF2", hash: "SHA-256", salt, iterations: PBKDF2_ITERS }, key, 256),
  );
  return `pbkdf2$${PBKDF2_ITERS}$${b64(salt)}$${b64(bits)}`;
};
const verifyPassword = async (password: string, stored: string | null): Promise<boolean> => {
  if (!stored) return false;
  const [scheme, iters, salt, want] = stored.split("$");
  if (scheme !== "pbkdf2") return false;
  const key = await crypto.subtle.importKey("raw", new TextEncoder().encode(password), "PBKDF2", false, ["deriveBits"]);
  const bits = new Uint8Array(
    await crypto.subtle.deriveBits(
      { name: "PBKDF2", hash: "SHA-256", salt: unb64(salt), iterations: parseInt(iters) },
      key,
      256,
    ),
  );
  return b64(bits) === want;
};

const hex = (buf: Uint8Array): string => Array.from(buf).map((b) => b.toString(16).padStart(2, "0")).join("");

// --- webhook signing
//
// A net sheet's signing secret is derived from TOKEN_SECRET and the sheet_id
// rather than stored. Nothing new is persisted, and the secret never enters the
// automerge document -- which a viewer, or anyone holding a share link, can
// read. The cost is that rotating one sheet's secret means rotating
// TOKEN_SECRET, which also invalidates every outstanding email-verification
// token, since createToken() hashes the same secret. Per-sheet rotation is its
// own item.
const hmacKey = (secret: string) =>
  crypto.subtle.importKey("raw", new TextEncoder().encode(secret), { name: "HMAC", hash: "SHA-256" }, false, [
    "sign",
    "verify",
  ]);

const hookMac = async (secret: string, message: Uint8Array<ArrayBuffer>): Promise<Uint8Array> =>
  new Uint8Array(await crypto.subtle.sign("HMAC", await hmacKey(secret), message));

// The "hook:" prefix domain-separates this from createToken(), which derives
// email-verification tokens from the same root secret. One secret, two uses,
// and neither may be able to produce the other's output.
export const hookSecret = async (sheet_id: string): Promise<string> =>
  hex(await hookMac(TOKEN_SECRET, new TextEncoder().encode(`hook:${sheet_id}`)));

// What is actually signed. v1 is the timestamp exactly as it appears in the
// header, a dot, then the body's own bytes. v2 puts the request target between
// them, because under v1 a delivery's identity was the body alone: two
// genuinely different deliveries carrying the same body in the same second were
// one delivery, so a fan-out that discriminates by query string lost every copy
// after the first to a replay refusal. The delimiter is a newline, since a URL
// cannot carry a raw one while a path can carry any number of dots.
//
// Bytes rather than a decoded string, because decoding a non-UTF-8 payload
// replaces characters and would make a correctly signed delivery unverifiable.
const hookMessage = (scheme: "v1" | "v2", t: string, target: string, body: Uint8Array): Uint8Array<ArrayBuffer> => {
  const prefix = new TextEncoder().encode(scheme === "v1" ? `${t}.` : `${t}\n${target}\n`);
  const message = new Uint8Array(prefix.length + body.length);
  message.set(prefix);
  message.set(body, prefix.length);
  return message;
};

/** The `scrapsheets-signature` header value for one delivery, in the current
 * scheme. Takes the secret rather than the sheet id, because that is what a
 * sender holds -- and because a sheet's secret is no longer always the derived
 * one. Exported so the tests sign the same way a sender does. */
export const hookSign = async (
  secret: string,
  target: string,
  body: string,
  t: number = Math.floor(Date.now() / 1000),
): Promise<string> => {
  const mac = await hookMac(secret, hookMessage("v2", String(t), target, new TextEncoder().encode(body)));
  return `t=${t},v2=${hex(mac)}`;
};

// crypto.subtle.verify does the comparison, so no digest equality is written by
// hand. The signature reaches here already matched against [0-9a-f]{64}; a pair
// that is not hex would silently become a zero byte, so it throws instead.
const hookVerify = async (secret: string, message: Uint8Array<ArrayBuffer>, signature: string): Promise<boolean> => {
  const bytes = Uint8Array.from((signature.match(/../g) ?? []).map((pair) => {
    const byte = parseInt(pair, 16);
    if (!Number.isInteger(byte)) throw new Error(`Expected two hex digits in a signature digest, received ${pair}.`);
    return byte;
  }));
  return await crypto.subtle.verify("HMAC", await hmacKey(secret), bytes, message);
};

// Simple in-memory rate limiter (token bucket algorithm)
export const rateLimitBuckets = new Map<string, { tokens: number; lastRefill: number }>();
// Accounts apart from addresses: a map evicts its oldest key when it fills,
// and an account's key is older than every address that has sent since, so a
// flood from ten thousand addresses would evict the one key meant to bound it.
export const accountBuckets = new Map<string, { tokens: number; lastRefill: number }>();
const RATE_LIMIT_MAX_TOKENS = 1000; // Max burst per address, and per account (debounced queries fire per keystroke)
const RATE_LIMIT_REFILL_RATE = 100; // Tokens per second
const RATE_LIMIT_WINDOW_MS = 60_000; // Cleanup old entries after 1 minute of inactivity

const rateLimit = (identifier: string, buckets = rateLimitBuckets): boolean => {
  const now = Date.now();
  let bucket = buckets.get(identifier);

  if (!bucket) {
    bucket = { tokens: RATE_LIMIT_MAX_TOKENS, lastRefill: now };
    buckets.set(identifier, bucket);
    bound(buckets, RATE_LIMIT_KEYS_MAX);
  }

  // Refill tokens based on time elapsed
  const elapsed = (now - bucket.lastRefill) / 1000;
  bucket.tokens = Math.min(RATE_LIMIT_MAX_TOKENS, bucket.tokens + elapsed * RATE_LIMIT_REFILL_RATE);
  bucket.lastRefill = now;

  if (bucket.tokens < 1)
    return false; // Rate limited

  bucket.tokens -= 1;
  return true;
};

// How many keys one traffic-keyed map may hold. Shared by the rate-limit
// buckets, the per-sheet delivery budgets and the poller's two due-time maps,
// because a second number would be a second thing to tune and none of the four
// wants a different one.
export const RATE_LIMIT_KEYS_MAX = 10_000;

// --- the query engine
//
// A query is a stranger's code, and AlaSQL compiles it to JavaScript. It runs in a process of its own that has no
// permission and no environment, and that ends by a signal when its time is up or its memory is full.
// NOTE: A process. Alternative: a Web Worker. The server would not need `--allow-run=deno`, but terminate() does not
// interrupt a worker that computes (Deno 2.9), and one that runs out of memory ends the server.
// NOTE: The process gets the source that this one read at its start. Alternative: the files. The server runs from the
// clone, so each save of a file would then reach the running server.
// The vendored bundle is a module with one export. As a script it is a function call that returns it.
const [, bundle, exported] = alasqlSource.match(/^([\s\S]*)export\s*\{\s*([\w$]+) as default\s*\};?/) ??
  bad(500, "The AlaSQL bundle has no default export.", {
    Expected: "src/alasql.mjs to end with `export { name as default }`",
    Source: "src/alasql.mjs",
    Fix: "read what `deno task vendor` wrote",
  });
const names = [...sqlSource.matchAll(/^export const (\w+)/gm)].map(([, name]) => name);
if (/^(?:import|export (?!const ))/m.test(sqlSource)) {
  throw new Error(
    "Expected no import, and no export but `export const`. Source: src/sql.mjs, which main.ts turns into a script for engine.ts. Fix: write the export as a const.",
  );
}
const libraries: Libraries = {
  source: `({ ala: (() => {"use strict";${bundle}\nreturn ${exported};})(), ...(() => {"use strict";${
    sqlSource.replace(/^export const /gm, "const ")
  }\nreturn { ${names} };})() })`,
};
let packed = serialize(libraries);
// The unit has 1 GB. A query takes about 36 times the bytes of its rows, in this process and its engine together, so 16 MB
// of rows fit beside the server, and so do two engines that fill their memory.
const ENGINES_MAX = 2;
const ENGINE_MB = 256;
const QUERY_BYTES_MAX = 16 * 1024 * 1024;
export const engineArgs = (program: string) => [
  "run",
  "--no-prompt",
  "--no-config",
  "--no-lock",
  "--no-remote",
  "--no-npm",
  `--v8-flags=--max-old-space-size=${ENGINE_MB}`,
  `data:application/typescript,${encodeURIComponent(program)}`,
];
export const spawnEngine = (program: string, stderr: "null" | "inherit" = "null") => {
  const child = new Deno.Command("deno", {
    args: engineArgs(program),
    clearEnv: true,
    env: { DENO_NO_UPDATE_CHECK: "1" },
    stdin: "piped",
    stdout: "piped",
    stderr,
  }).spawn();
  child.unref();
  return child;
};
const within = async <T>(ms: number, work: Promise<T>, status: Status, headline: string, fields: () => Fields) => {
  let timer: ReturnType<typeof setTimeout> | undefined;
  const late = new Promise<"late">((resolve) => timer = setTimeout(() => resolve("late"), ms));
  const first = await Promise.race([work, late]).finally(() => clearTimeout(timer));
  return first === "late" ? bad(status, headline, fields()) : first as T;
};
const live = new Set<{ end: () => void }>();
// A computing engine does not notice that the server is gone.
addEventListener("unload", () => live.forEach((engine) => engine.end()));
const startEngine = (stderr?: "inherit") => {
  const child = spawnEngine(engineSource, stderr);
  const writer = child.stdin.getWriter(), reader = child.stdout.getReader();
  const send = async (body: Uint8Array) => {
    const head = new Uint8Array(4);
    new DataView(head.buffer).setUint32(0, body.length);
    // Queued at once, so that two frames never mix.
    await Promise.all([writer.write(head), writer.write(body)]);
  };
  const stopped = async (): Promise<never> => {
    const { code, signal } = await child.status;
    return bad(400, "This query stopped the query engine.", {
      Received: `the engine ended with ${signal ?? `exit code ${code}`} and no answer`,
      Limit: `${ENGINE_MB} MB of memory per query`,
      Source: "the SQL in this query sheet",
      Fix: "select fewer columns or rows, or filter each @sheet in its own query sheet first",
    });
  };
  // A process that ended refuses its input. ask() says why.
  send(packed).catch(() => {});
  const ask = async <T = Answer>(body?: Uint8Array): Promise<T> => {
    if (body) send(body).catch(() => {});
    const chunks: Uint8Array[] = [];
    let have = 0, size = 4;
    for (let headed = false; have < size || !headed;) {
      const { value, done } = await reader.read();
      if (done) return await stopped();
      chunks.push(value);
      have += value.length;
      if (headed || have < 4) continue;
      headed = true;
      size += Buffer.concat(chunks).readUInt32BE(0);
      if (size > QUERY_BYTES_MAX) {
        bad(400, "This query answers too much.", {
          Received: `an answer of ${size} bytes`,
          Limit: `${QUERY_BYTES_MAX} bytes`,
          Source: "the SQL in this query sheet",
          Fix: "select fewer columns, or add a limit",
        });
      }
    }
    return deserialize(Buffer.concat(chunks).subarray(4, size));
  };
  const end = () => {
    try {
      child.kill("SIGKILL");
    } catch (err) {
      // It ended by itself.
      if (!(err instanceof TypeError) && !(err instanceof Deno.errors.NotFound)) throw err;
    }
    // Without these the two pipes stay open until the garbage collector runs.
    reader.cancel().catch(() => {});
    writer.abort().catch(() => {});
  };
  const engine = { ask, end, gone: false };
  live.add(engine);
  child.status.then(() => {
    engine.gone = true;
    live.delete(engine);
  });
  return engine;
};
type Engine = ReturnType<typeof startEngine>;
// One waits started, so a query that comes alone does not wait for the engine to load.
const cache = await within(
  MAX_QUERY_MS,
  startEngine("inherit").ask<Uint8Array>().catch((err) => {
    throw new Error("The query engine did not start. Source: engine.ts, whose own error is above.", { cause: err });
  }),
  500,
  "The query engine did not start.",
  () => ({
    Received: `no compile cache in ${MAX_QUERY_MS / 1000}s`,
    Source: "engine.ts, started by main.ts",
    Fix: "check the load of this machine, then run engine.ts by hand",
  }),
);
packed = serialize({ ...libraries, cache });
let spare = startEngine();
// NOTE: An engine that ran one text for an account may run it again for that account, and what the account typed is one
// text. Whoever wrote it can only touch the answers to it. Alternative: a new engine for every query, at 0.1 s of CPU.
const kept = new Map<string, { engine: Engine; idle: ReturnType<typeof setTimeout> }>();
const KEPT_MS = 60_000;
const drop = (key: string) => {
  const one = kept.get(key);
  if (!one) return;
  clearTimeout(one.idle);
  one.engine.end();
  kept.delete(key);
};
const keep = (key: string, engine: Engine) => {
  drop(key);
  const idle = setTimeout(() => drop(key), KEPT_MS);
  Deno.unrefTimer(idle as unknown as number);
  kept.set(key, { engine, idle });
  if (kept.size > ENGINES_MAX) drop(kept.keys().next().value!);
};

// Of the queries that wait, the account with the fewest running goes first, and then the oldest. One engine is always left
// to the other accounts.
const WAITING_MAX = 100;
type Turn = { who: string; bytes: number };
const running = new Set<Turn>();
const waiting = new Map<Turn, () => void>();
const admit = () => {
  const busy = (who: string) => [...running].filter((turn) => turn.who === who).length;
  while (running.size < ENGINES_MAX) {
    const free = [...running].reduce((n, one) => n - one.bytes, QUERY_BYTES_MAX);
    // NOTE: A small query passes a large one that does not fit yet. Alternative: strict order. One large query would then
    // hold up every account while an engine is free.
    const fit = [...waiting].filter(([{ who, bytes }]) => bytes <= free && busy(who) < ENGINES_MAX - 1);
    if (!fit.length) return;
    const [turn, enter] = fit.reduce((a, b) => busy(b[0].who) < busy(a[0].who) ? b : a);
    waiting.delete(turn);
    running.add(turn);
    enter();
  }
};

// `text` names who can write the query: TYPED, or the sheet that holds it. Without one its engine takes no other query.
export const evaluate = async (who: string, text: string | undefined, ask: Ask, ms = MAX_QUERY_MS): Promise<Answer> => {
  const mine = [...waiting.keys()].filter((turn) => turn.who === who).length;
  if (mine >= WAITING_MAX) {
    bad(429, "This account has too many queries waiting.", {
      Received: `${mine} queries of this account already wait`,
      Limit: `${WAITING_MAX} waiting queries per account`,
      Source: "the query engine",
      Fix: "wait for an answer before you send the next query",
    });
  }
  const body = serialize(ask);
  // The engine gets this copy, so a large sheet is not held twice. A profile still counts its rows.
  if (!ask.profiled) { for (const id in ask.docs) delete ask.docs[id]; }
  if (body.length > QUERY_BYTES_MAX) {
    bad(400, "This query loads too much data.", {
      Received: `${body.length} bytes in ${ask.loaded} rows`,
      Limit: `${QUERY_BYTES_MAX} bytes per query`,
      Source: "the @sheet refs in this query",
      Fix: "split the sheet, or move its unused columns to another sheet",
    });
  }
  const turn = { who, bytes: body.length };
  try {
    const entered = new Promise<void>((enter) => waiting.set(turn, enter));
    admit();
    await within(ms, entered, 503, "The server is busy with other queries.", () => ({
      Received: `no free engine in ${ms / 1000}s, with ${running.size} queries running`,
      Limit: `${ENGINES_MAX} queries at once, over ${QUERY_BYTES_MAX} bytes of rows together`,
      Source: "the query engine",
      Fix: "run the query again in a minute",
    }));
    const key = text && `${who} ${text}`;
    const again = key && kept.get(key);
    let engine = spare;
    if (again && !again.engine.gone) {
      clearTimeout(again.idle);
      kept.delete(key);
      engine = again.engine;
    } else {
      if (spare.gone) engine = startEngine();
      spare = startEngine();
    }
    // An idle engine holds memory too.
    while (kept.size && running.size + kept.size > ENGINES_MAX) drop(kept.keys().next().value!);
    let done = false;
    try {
      const answer = await within(
        ms,
        engine.ask(body),
        504,
        "This query ran longer than one request is allowed.",
        () => ({
          Received: `still running after ${ms / 1000}s over ${ask.loaded} loaded rows`,
          Limit: `${ms / 1000}s per query`,
          Source: "the SQL in this query sheet",
          Fix: "narrow the joins, or filter each @sheet in its own query sheet first",
        }),
      );
      done = true;
      return answer;
    } finally {
      if (done && key) keep(key, engine);
      else engine.end();
    }
  } finally {
    waiting.delete(turn);
    running.delete(turn);
    admit();
  }
};

// Names the sheet that a query's text was read from.
const SHEET_TEXT = "x-sheet-text";
const TYPED = "typed";

type Tag<T extends string, X extends Row[]> = {
  type: T;
  data: X;
};

// --- types

// The compile-time half of COLUMN_TYPES in src/sql.mjs, which is the runtime
// list. TypeScript cannot read a union out of an untyped .mjs, so the names are
// written twice here and browser_test.ts fails when the two stop agreeing.
export type Type =
  | "text"
  | "num"
  | "int"
  | "float"
  | "usd"
  | "percentage"
  | "ratio"
  | "bps"
  | "duration"
  | "bool"
  | "date"
  | "timestamp"
  | "json"
  | "link"
  | "image"
  | "sheet_id"
  | "form"
  | "create"
  // The read-only aliases. They are here because a document holds them and this
  // is the type a Col carries. Nothing writes one, which COLUMN_TYPES says.
  | "number"
  | "string"
  | "pct"
  | "percent"
  | "datetime"
  | `multi:${string}`
  | `money:${string}`
  | ["array", Type]
  | ["tuple", Type[]]
  | { [k: string]: Type };
type Row<T = unknown> = Record<string | number, T>;
export type Col = {
  name: string;
  type: Type;
  key: string | number;
  check?: { required?: boolean; unique?: boolean; min?: number; max?: number };
};
export type Table = [Row<Col>, ...Row[]];
type Args = { key: string; value: unknown }[];
export type Template =
  | Tag<"template", [Template]>
  | Tag<"table", [Row<Col>]>
  | Tag<"query", [Query]>
  | Tag<"net-hook", []>
  | Tag<"net-http", [NetHttp]>
  | Tag<"net-socket", [NetSocket]>
  | Tag<`codex-${string}`, []>;
export type Query = { lang: "sql"; code: string; args: Args };
// The verbs a feed may be polled with. A sheet spelling anything else is
// refused by name where it is read: a verb this server does not send would go
// out as a GET, which a feed answers with the wrong thing rather than not at
// all. `netMethods` in `src/Main.elm` is the copy the language boundary forces.
const NET_METHODS = ["GET", "POST", "PUT"] as const;
export type Method = typeof NET_METHODS[number];
// The ways a feed hands out its pages, and the one list of them. A sheet
// spelling anything else is refused by name where it is read, the way a method
// outside NET_METHODS is: a scheme this server cannot follow would read page
// one forever and call the feed complete.
const PAGE_BY = ["page", "offset", "cursor", "link"] as const;
type PageBy = typeof PAGE_BY[number];
// What a good run does to the runs before it, and the one list of them. A sheet
// spelling anything else is refused by name where it is read, the way a page
// mode outside PAGE_BY is: a mode this server does not know would append under
// a sheet that says it replaces, and the sheet would read as a log of every
// poll instead of the answer it asked to hold. `netModes` in `src/Main.elm` is
// the copy the language boundary forces.
const NET_MODES = ["append", "replace", "upsert"] as const;
type NetMode = typeof NET_MODES[number];
// `cursor` names the query parameter this feed takes a since-value in. The
// watermark itself is not here: it is the poller's, not the user's. `body` is
// templated the way a header is: `{{secret:name}}` out of the secret table, and
// `{{cursor}}` the same watermark the cursor parameter carries.
//
// `page_by` says how this feed hands out its pages, and a sheet without one is
// the one request it always was. `page_param` names the query parameter the
// page number, the offset or the next-page cursor is sent in, which `page`,
// `offset` and `cursor` each need and `link` does not: a link feed names the
// whole url itself. `page_path` is the dotted path in the answer where the next
// cursor sits, such as `meta.next`, and it is read under `cursor` alone.
//
// `mode` says what a good run does to the runs before it, and a sheet without
// one appends the way it always did. `key` is the path into one row that says
// which earlier runs a new one supersedes, which `upsert` needs and no other
// mode takes. `rows_path` is where in an envelope the rows sit, for a feed that
// hands back two arrays and names neither as the answer.
//
// `paused` is the sheet's own switch. A paused feed is stepped over by the
// poller without a fetch and without a row, and POST /library/:id/run refuses
// it by name, so nothing runs a sheet somebody asked to stop.
export type NetHttp = {
  url: string;
  interval: number;
  headers?: string;
  cursor?: string;
  method?: Method;
  body?: string;
  page_by?: PageBy;
  page_param?: string;
  page_path?: string;
  mode?: NetMode;
  key?: string;
  rows_path?: string;
  paused?: boolean;
  cron?: string;
  timezone?: string;
  business_day?: number;
};
// An alert is a query plus somewhere to send it. The condition is the query's
// own where clause: it fires when the query returns a row, which is the only
// definition that needs no second language.
// `snoozed_until` is the sheet's own silence: an ISO timestamp until which a
// run is decided and recorded and delivered to nobody. It is not `paused` --
// a paused sheet does not run at all, and a snoozed one still moves the
// baseline the `added` and `removed` conditions diff against.
export type Alert = {
  code: string;
  to: string;
  interval: number;
  digest?: boolean;
  when?: When;
  paused?: boolean;
  snoozed_until?: string;
  cron?: string;
  timezone?: string;
  business_day?: number;
  upstream?: boolean;
};
// A chart is a sheet: where the numbers come from, which columns to draw, and
// -- when the rows hold more than one thing -- the column that names which
// series each row belongs to. `y2` is a second column on a scale of its own, and
// `annotations` are the moments marked on a time axis; both are the page's to
// draw, and both are here so a document carrying them still types.
type Chart = {
  source: string;
  kind: string;
  x: string;
  y: string;
  y2?: string;
  series?: string;
  annotations?: { at: string; label: string }[];
};
// A dashboard owns no data: it names the sheets to show, and each tile is that
// sheet. Its own rows are therefore the list of what it names.
type Dashboard = { tiles: string[] };
type NetSocket = { url: string };
export type Sheet =
  | Tag<"template", [Template]>
  | Tag<"table", Table>
  | Tag<"net-hook", []>
  | Tag<"net-http", [NetHttp]>
  | Tag<"net-socket", [NetSocket]>
  | Tag<"query", [Query]>
  | Tag<"portal", Args>
  // A prefix, the way Template already spells it and the way the sheet table's
  // own check constraint reads it. No sheet is ever typed the bare "codex":
  // that arm named a type that cannot exist while refusing the two that do.
  | Tag<`codex-${string}`, []>;

type Page = {
  data: Table;
  count: number;
  offset: number;
};

export const arrayify = <T>(arr: Array<T>): Record<number, T> => {
  const obj: Record<number, T> = {};
  for (const i in arr) obj[i] = arr[i];
  return obj;
};

// --- sheet & query core

// Direct access, or derived access through a purchase (the buyer's sheet
// points back at the seller's via buy_id = sell_id).
const assertSheetAccess = async (c: Context, sheet_id: string): Promise<void> => {
  const [access] = await sql`
    select true from sheet_usr su
    where su.usr_id = ${c.get("usr_id")}
      and (
        su.sheet_id = ${sheet_id}
        or exists (
          select 1 from sheet b
          inner join sheet s on s.sell_id = b.buy_id
          where b.sheet_id = su.sheet_id and s.sheet_id = ${sheet_id}
        )
      )
    union all
    select true from sheet where sheet_id = ${sheet_id} and public
  `;
  if (!access) {
    // Deliberately no owner emails: any signed-in user can name any sheet_id, so
    // the message says how access is granted without saying who holds it.
    const [exists] = await sql`select type from sheet where sheet_id = ${sheet_id}`;
    bad(403, `You do not have read access to ${sheet_id}.`, {
      Received: exists ? `no membership, no purchase, and the sheet is not public` : `no sheet with that id exists`,
      Expected: "a share on the sheet, a purchase of its listing, or sheet.public",
      Source: "sheet_usr, the payment-derived buy_id/sell_id link, and sheet.public",
      Fix: exists
        ? `ask an owner to run POST /library/${sheet_id}/share with your email, or POST /library/${sheet_id}/public`
        : "check the id: it is type:doc_id, e.g. table:abc123",
    });
  }
};

// Owner-only actions (sharing, publishing) check this rather than created_by, so
// ownership can be transferred later without touching every call site.
const assertSheetOwner = async (c: Context, sheet_id: string): Promise<void> => {
  const [owner] = await sql`
    select true from sheet_usr su
    inner join sheet s using (sheet_id)
    where su.sheet_id = ${sheet_id}
      and su.usr_id = ${c.get("usr_id")}
      and (su.role = 'owner' or s.created_by = ${c.get("usr_id")})
  `;
  if (!owner) {
    const [mine] = await sql`select role from sheet_usr where sheet_id = ${sheet_id} and usr_id = ${c.get("usr_id")}`;
    bad(403, `Only an owner can change ${sheet_id}.`, {
      Received: mine ? `your role on this sheet is ${mine.role}` : "you have no role on this sheet",
      Expected: "role owner, or having created the sheet",
      Source: "sheet_usr.role and sheet.created_by",
      Fix: `ask an owner to run POST /library/${sheet_id}/share with your email and role owner`,
    });
  }
};

const sheet = async (
  c: Context,
  sheet_id: string,
  { limit, offset }: Record<string, string>,
  // The @sheet refs already being resolved above this call, so a query sheet
  // that reaches itself is reported as a cycle instead of blowing the stack.
  path_: string[] = [],
  // The bytes of log text loaded so far, one count for a query and every query sheet under it.
  logs = { bytes: 0 },
): Promise<Page> => {
  const [type, doc_id] = sheet_id.split(":");
  // Sheets the server computes rather than stores answer before the document
  // lookup: they have no automerge document and no sheet row, and their own
  // where clause is the access rule.
  if (sheet_id === FRESHNESS_SHEET) return await freshness(c, { limit, offset });
  if (sheet_id === LINEAGE_SHEET) return await lineage(c);
  if (sheet_id === AUDIT_SHEET) {
    const usr_id = c.get("usr_id");
    return await cselect({
      cols: null,
      select: sql`select a.created_at, a.sheet_id,
                         coalesce(u.email, case a.via when 'link' then 'share link' else 'anonymous' end) as who,
                         a.action, a.via, a.detail::text as detail`,
      from: sql`from audit a left join usr u using (usr_id)`,
      where: [sql`(a.usr_id = ${usr_id} or a.sheet_id in (
        select su.sheet_id from sheet_usr su where su.usr_id = ${usr_id} and su.role in ('owner', 'editor')))`],
      order: sql`order by a.audit_id desc`,
      limit,
      offset,
    });
  }
  // The failure log answers before the membership check, because a caller with
  // no share on it still owns the failures their own requests caused. The where
  // clause is the access rule: the operator reads every row through their
  // viewer grant, everybody else reads the rows their own account caused, and a
  // failure nobody was signed in for carries no usr_id, so it stays the
  // operator's alone. Safe to widen because the row stores header and query
  // names only, never values.
  if (sheet_id === ERROR_SHEET) {
    // A string, always: the auth middleware refuses a token that names no
    // account, so no route reaching this line has an anonymous caller.
    const usr_id = c.get("usr_id");
    const operator = await isOperator(usr_id);
    return await cselect({
      cols: null,
      // A 5xx body is the stack `onError` recorded: file paths, line numbers,
      // dependency internals, and the failing SQL out of a postgres.js error.
      // The 500 response deliberately answers "Sorry, something went wrong",
      // and this read must not undo that. A 4xx body is the explain() block
      // about the caller's own request and is theirs to read.
      select: operator
        ? sql`select n.created_at, n.body, n.method,
                     n.req_headers::text, n.query_params::text, n.meta::text`
        : sql`select n.created_at,
                     case when coalesce(substring(n.meta->>'status' from '^[0-9]{1,9}$')::int, 500) < 500
                          then n.body
                          else 'The server failed on this request. The message is in the operator log.' end as body,
                     n.method, n.req_headers::text, n.query_params::text, n.meta::text`,
      from: sql`from net n`,
      where: operator
        ? [sql`n.sheet_id = ${ERROR_SHEET}`]
        : [sql`n.sheet_id = ${ERROR_SHEET}`, sql`n.meta->>'usr_id' = ${usr_id}`],
      order: sql`order by n.created_at desc, n.net_id desc`,
      limit,
      offset,
    });
  }
  if (sheet_id === REPORT_SHEET) {
    const usr_id = c.get("usr_id");
    const operator = await isOperator(usr_id);
    return await cselect({
      cols: null,
      select: sql`select n.created_at, n.meta->>'sell_id' as sell_id, n.meta->>'status' as status,
                         n.meta->>'review' as review, n.body`,
      from: sql`from net n`,
      where: operator
        ? [sql`n.sheet_id = ${REPORT_SHEET}`]
        : [sql`n.sheet_id = ${REPORT_SHEET}`, sql`n.meta->>'usr_id' = ${usr_id}`],
      order: sql`order by n.created_at desc, n.net_id desc`,
      limit,
      offset,
    });
  }
  // A codex table ref is no sheet row of its own: the codex sheet's membership is
  // the access rule, and only an editor reads it, as only an editor filters a preview.
  const ref = codexRef(sheet_id);
  if (ref) {
    await assertSheetAccess(c, ref.sheet_id);
    await assertSheetEditor(c, ref.sheet_id, "read a table of");
    // REVIEW: Ask for one row past the cap and refuse when it comes back. Alternative: truncate at the cap. A query would then answer a total over a silent slice.
    let wheres: string[];
    try {
      wheres = ref.wheres.map(decodeURIComponent);
    } catch {
      bad(400, `A codex ref holds a % escape that is not text.`, {
        Expected: "%XX escapes that spell UTF-8, e.g. %20 for a space",
        Received: show(ref.wheres.join("&")),
        Source: `@${sheet_id} in this query`,
        Fix: "spell the value with valid escapes, e.g. status.eq.in%20stock",
      });
    }
    const { columns, rows } = await codexRead(ref.sheet_id, ref.table, codexFilters(wheres), CODEX_PREVIEW_MAX + 1);
    if (rows.length > CODEX_PREVIEW_MAX) {
      bad(413, `The table ${ref.table} has more rows than a ref reads.`, {
        Expected: `at most ${CODEX_PREVIEW_MAX} rows`,
        Received: `more than ${CODEX_PREVIEW_MAX} rows from ${ref.sheet_id}`,
        Source: `@${sheet_id} in this query`,
        Fix: `narrow it with a filter, e.g. @${ref.sheet_id}/${ref.table}?<column>.eq.<value>`,
      });
    }
    return {
      data: [arrayify(columns.map((name) => ({ name, type: "text" as Type, key: name }))), ...rows],
      count: rows.length,
      offset: 0,
    };
  }
  await assertSheetAccess(c, sheet_id);
  // A whole read of the sheet -- GET /sheet, an export, an MCP read -- spends
  // one row of its budget, after the access check so a stranger's 403 spends
  // nothing. A sheet a query resolves on the way is not charged again: the
  // query's own sheet was.
  if (!path_.length) spend(sheet_id, "reads", 1, 0, "read it less often, or read it over the sync socket");
  const hand = await automerge
    .find<{ data: Sheet["data"] }>(doc_id as AnyDocumentId)
    .catch(() => ({
      doc: () => {
        bad(404, `Sheet ${sheet_id} has a row but no document.`, {
          Expected: "an automerge document",
          Received: "none",
          Source: `doc_id ${doc_id}`,
          Fix:
            `the document is missing or unreadable; re-create the sheet, or claim it again with PUT /library/${sheet_id}`,
        });
      },
    }));
  switch (type) {
    case "table": {
      const [colsRow, ...rows] = docData(hand, sheet_id) as Table;
      const cols = Object.values(colsRow ?? {}) as Col[];
      // Values with no names left to key them by. Every read is name-keyed, so
      // this sheet's rows would come back as one empty object each -- N rows of
      // nothing, reported as a healthy answer. Refused instead, and refused
      // only when there is something to lose: an empty sheet is empty, and a
      // document with no column row at all is handed back as it is, because the
      // callers that refuse that by name read data[0] to decide.
      if (!cols.length && rows.length) {
        bad(400, `Sheet ${sheet_id} holds rows under no columns.`, {
          Received: `${rows.length} rows and a column row naming nothing`,
          Expected: "one column per value in a row",
          Source: "data[0] of the automerge document",
          Fix: "undo the column deletion in the sheet, which is where the values are still reachable",
        });
      }
      if (!colsRow) return { data: hand.doc().data as Table, count: 0, offset: 0 };
      // Keyed by name, the way every other branch of this switch already
      // answers -- cselect stamps `key: col.name` off the postgres column and
      // executeSql stamps AlaSQL's columnid -- and the way POST /sheet/:id
      // already takes them. `key` is the document's own spelling: minted as a
      // position, stable across a rename, and none of the caller's business. It
      // stays inside the document, which is what the page syncs and edits.
      //
      // Restamped onto the column row as well, so every consumer that reads a
      // cell as row[col.key] -- toRecords, all five exports -- keeps working
      // off the answer rather than off a second convention.
      return {
        data: [arrayify(cols.map((col) => ({ ...col, key: col.name }))), ...named(sheet_id, cols, rows)],
        count: rows.length,
        offset: 0,
      };
    }
    case "net-hook":
    case "net-http":
    case "net-socket":
    case "alert": {
      const where = [
        sql`(su.sheet_id,su.usr_id) = (${sheet_id},${c.get("usr_id")})`,
        // A query over a feed reads its good runs. The log the sheet shows
        // keeps every run, failures first among them; a query that read the
        // failure rows too joined on an error page and emptied whatever was
        // built on it, silently, while freshness alone knew why.
        ...(type === "net-http" && path_.length ? [POLL_OK()] : []),
      ];
      // NOTE: A read is refused by the bytes of the logs it reads, measured before they load. Alternative: cap the rows of each log. A query would then answer a total over a silent slice, and an export would be a file with rows missing.
      // Without an order the heap decides, so paging a log repeats and skips rows.
      const order = sql`order by n.created_at desc, n.net_id desc`;
      const rows = pageNumber("limit", limit);
      // A shorter page cannot pass the bound, whatever its rows hold.
      if (path_.length || rows > QUERY_LOG_BYTES_MAX / BODY_CAP) {
        const [{ bytes }] = await sql`
          select coalesce(sum(octet_length(body)), 0)::float8 as bytes from (
            select n.body from sheet_usr su inner join net n using (sheet_id)
            where ${where.reduce((all, one) => sql`${all} and ${one}`)}
            ${order} limit ${rows} offset ${pageNumber("offset", offset)}
          ) page
        `;
        logs.bytes += bytes;
        if (logs.bytes > QUERY_LOG_BYTES_MAX) {
          bad(413, `This read loads more log text than one run is allowed.`, {
            Expected: `at most ${QUERY_LOG_BYTES_MAX} bytes across every log in one read`,
            Received: `${logs.bytes} bytes, the last ${bytes} of them from @${sheet_id}`,
            Source: "the bodies of the log rows this read asks for, those of its query sheets included",
            Fix: path_.length
              ? "keep fewer or smaller runs: set the feed's mode to replace, point it at a smaller answer, " +
                "or query a smaller feed"
              : `ask for a shorter page: ?limit=50&offset=50 on GET /sheet/${sheet_id} or GET /export/${sheet_id}.csv, ` +
                "or the limit and offset of the read_sheet tool over MCP",
          });
        }
      }
      return await cselect({
        cols: null,
        // Appended after body, so existing `select body from @net-hook:x` queries
        // and existing column positions are untouched. `meta` is how a run reads
        // as a run: status, milliseconds, bytes.
        //
        // Cast to text on the way out. These three are jsonb in the table, so the
        // status check can read `meta->>'status'` in SQL, but a cell holds text --
        // and `json_extract(req_headers, '$.names')` is how a sheet reads one,
        // which needs the string postgresjs would otherwise have parsed away.
        select: sql`select n.created_at, n.body, n.method,
                           n.req_headers::text, n.query_params::text, n.meta::text`,
        from: sql`from sheet_usr su inner join net n using (sheet_id)`,
        where,
        order,
        limit,
        offset,
      });
    }
    case "dashboard": {
      const { tiles } = (docData(hand, sheet_id)[0] ?? {}) as Dashboard;
      const rows = (Array.isArray(tiles) ? tiles : []).map((tile) => ({ tile: String(tile).replace(/^@/, "") }));
      return {
        data: [arrayify([{ name: "tile", type: "text" as Type, key: "tile" }]), ...rows],
        count: rows.length,
        offset: 0,
      };
    }
    // A chart's rows are the query its settings describe, so it reads, pages and
    // exports like any other sheet -- the picture is the page's job, not the API's.
    case "chart": {
      const config = (docData(hand, sheet_id)[0] ?? {}) as Chart;
      let code: string;
      try {
        code = chartSql(config);
      } catch (err) {
        throw new HTTPException(400, { message: reason(err) });
      }
      return await executeSql(c, code, path_, logs, sheet_id);
    }
    case "query":
      return await querify(c, (docData(hand, sheet_id)[0] ?? {}) as Query, path_, logs, sheet_id);
    case "template":
      return bad(400, `A template is a listing, not a sheet with rows.`, {
        Expected: "a readable sheet",
        Received: `the template ${sheet_id}`,
        Source: "the type prefix on this sheet id",
        Fix: "buy it with POST /buy/:sell_id and read the copy you get back",
      });
    case "portal":
      return bad(400, `A portal has no stored rows.`, {
        Expected: "a readable sheet",
        Received: `the portal ${sheet_id}`,
        Source: "the type prefix on this sheet id",
        Fix: `read it live over GET /portal/${doc_id}/sync, or through GET /portal/:id if you bought it`,
      });
    default:
      bad(400, `That is not a sheet type this server can read.`, {
        Expected: "table, net-hook, net-http, net-socket, alert, chart, dashboard, or query",
        Received: show(type),
        Source: `the type prefix on sheet id ${sheet_id}`,
        Fix: "fix the type prefix on the id",
      });
  }
};

// A key opens one sheet. A ref is not a way around that, and neither is a
// snippet body: executeSql checks again on the expanded text.
const assertKeyRefs = (c: Context, ids: string[]) => {
  const key_sheet = c.get("key_sheet");
  const foreign = key_sheet ? ids.find((id) => id !== key_sheet) : undefined;
  if (foreign === undefined) return;
  bad(403, `This key opens ${key_sheet} and nothing else.`, {
    Received: `a query referencing @${foreign}`,
    Expected: `@${key_sheet} alone`,
    Source: `the ${API_KEY_HEADER} request header, which names the one sheet it is for`,
    Fix: `select from @${key_sheet}, or run this with the Authorization header of an account that can ` +
      `reach @${foreign}`,
  });
};

const executeSql = async (
  c: Context,
  sqlCode: string,
  path_: string[] = [],
  logs = { bytes: 0 },
  text?: string,
): Promise<Page> => {
  // A check that fires on the query itself is the author's problem: 400. One
  // that came out of loading a sheet already carries its own status -- 403 for a
  // sheet that is not theirs, 404 for one that is not there -- and re-wrapping
  // it would turn "you cannot see this" into "your SQL is wrong".
  const asBadRequest = (err: unknown): never => {
    if (err instanceof HTTPException) throw err;
    throw new HTTPException(400, { message: reason(err) });
  };

  // `describe @table:abc` never reaches the engine: it loads the one sheet it
  // names and reports its shape. `explain <query>` runs the query and answers
  // with its profile. Both are shared with the page.
  const described = describeRef(sqlCode);
  const started = performance.now();
  let profiled: string | undefined;
  try {
    profiled = profileRef(sqlCode);
  } catch (err) {
    asBadRequest(err);
  }
  const stages = profiled === undefined ? undefined : [] as Record<string, unknown>[];

  // Source column types by name, and then what each select item makes of them.
  // Two sheets with a column of one name and two types still collide here; the
  // select list is read last, so a query's own alias wins over both.
  const nameToType: Record<string, Type> = {};
  let loaded = 0;
  const opts = {
    path: path_,
    describing: false,
    stages,
    // Where a sheet comes from is the only real difference between the engines:
    // here it is sheet(), which enforces access and recurses into a query sheet
    // on its own; in the page it is a library entry or an automerge document.
    // A query is a read of every sheet it selects from, and the log says so
    // per sheet: the route alone would say "POST /query" about nothing.
    fetch: (sheet_id: string) =>
      // One past the cap, so onLoad refuses a longer log rather than answer over a slice.
      sheet(c, sheet_id, { limit: String(MAX_QUERY_ROWS + 1) }, [...path_, sheet_id], logs)
        .then(async (r) => {
          // A codex ref is audited under its codex sheet, the id its members read the log by.
          await record(codexRef(sheet_id)?.sheet_id ?? sheet_id, c.get("usr_id"), "query", c.get("via") ?? "jwt");
          return r.data;
        })
        .catch(async (err) => {
          // Only a codex ref holds a "/", and its refusals already name the table.
          if (sheet_id.includes("/")) throw err;
          // A mistyped @ref reads as "no access". Name the sheet the author meant.
          const mine: { sheet_id: string }[] = await sql`
          select sheet_id from sheet_usr where usr_id = ${c.get("usr_id")}
        `;
          const hit = nearest(sheet_id, mine.map((r) => r.sheet_id));
          if (!hit) throw err;
          bad(400, `I could not load the sheet "@${sheet_id}".`, {
            "Did you mean": `@${hit}`,
            Source: "the @sheet refs in this query",
            Fix: `write @${hit} instead`,
          });
        }),
    // The row budget, spent as each sheet lands rather than after all of them:
    // this is the guard that stops a runaway before it starts, so it has to
    // refuse while there is still something left to refuse.
    onLoad: (sheet_id: string, rows: Record<string, unknown>[]) => {
      loaded = checkQueryRows(loaded + rows.length, sheet_id);
    },
  };
  type Loaded = { docs: Record<string, Record<string, unknown>[]>; colsOf: Record<string, Col[]> };
  // Snippets expand before the scan, so a body's @ref is loaded, scoped and
  // audited like one the author wrote. The snippet table loads through the same
  // door as any ref.
  let query = profiled ?? sqlCode;
  let snippets = false;
  if (!described) {
    try {
      const expanded = await expandSnippets(query, (id: string) => loadRefs([id], opts) as Promise<Loaded>);
      query = expanded.code;
      snippets = expanded.used.length > 0;
      if (c.get("key_sheet") && path_.length === 0) assertKeyRefs(c, [...expanded.used, ...scanRefs(query).ids]);
    } catch (err) {
      asBadRequest(err);
    }
  }
  // scanRefs is shared with the page, so @type:doc_id resolves identically here.
  const { sql: scanned, ids: sheet_ids, cells } = described
    ? { sql: "", ids: [described], cells: [] }
    : scanRefs(query);
  const { docs, colsOf } = await (loadRefs(sheet_ids, { ...opts, describing: !!described }) as Promise<Loaded>)
    .catch(asBadRequest);

  for (const cols of Object.values(colsOf)) for (const col of cols) nameToType[col.name] = col.type;
  // The columns the referenced sheets actually have, taken before anything the
  // query invents is mixed in: this is what a typo is matched against, and a
  // name only this query knows is not evidence that the sheets hold it.
  // `min(code) as lowest` typed itself text and so excused its own empty column.
  const known = Object.keys(nameToType);
  // The author's own text, not the scanned rewrite, so the page infers from the
  // same characters. An item selectTypes cannot type is left out, which leaves
  // the source column of that name below -- what typing did before this existed.
  Object.assign(nameToType, selectTypes(query, nameToType) as Record<string, Type>);

  if (described) {
    const rows = ((): Record<string, unknown>[] => {
      try {
        return describeRows(described, colsOf[described], docs[described]);
      } catch (err) {
        return asBadRequest(err);
      }
    })();
    return {
      data: [
        arrayify(
          DESCRIBE_COLUMNS.map((name) => ({
            name,
            type: (["rows", "nulls"].includes(name) ? "int" : "text") as Type,
            key: name,
          })),
        ),
        ...rows,
      ],
      count: rows.length,
      offset: 0,
    };
  }

  // Everything the engine cannot be trusted with, in the order it has to happen.
  // planQuery is shared with the page, which is what keeps that order one fact
  // rather than two.
  let plan: Plan;
  try {
    plan = await timed(stages, "plan", loaded, () => planQuery(scanned, cells, docs, colsOf), () => loaded);
  } catch (err) {
    return asBadRequest(err);
  }
  for (const w of plan.windows) {
    const declared = (WINDOW_TYPES as Record<string, Type | null>)[w.fn];
    const followed = nameToType[w.args[0]] ?? "num";
    // An average of whole numbers is not a whole number, and neither is a moving
    // average or a seasonal index of them. The one demotion itemType() makes for
    // a select item, made here too, because a window and a select item spelling
    // one name have to mean one type.
    const fractional = w.fn === "avg" || DECOMPOSE.includes(w.fn);
    nameToType[w.alias] = declared ?? (fractional && followed === "int" ? "num" : followed);
  }

  const answer = await evaluate(c.get("usr_id"), snippets ? undefined : text, {
    plan,
    docs,
    loaded,
    profiled: !!stages,
  });
  if ("failed" in answer) {
    throw new HTTPException(400, {
      message: answer.failed === "engine" ? formatQueryError(new Error(answer.why), query) : answer.why,
    });
  }
  const { columns: cols, data: rows } = answer.result;
  stages?.push(...answer.stages);
  try {
    checkResultColumns(cols, rows, known, query);
  } catch (err) {
    return asBadRequest(err);
  }

  if (stages) {
    const profile = profileRows(stages, docs, started);
    const profileTypes: Record<string, Type> = { stage: "text", rows_in: "int", rows_out: "int", ms: "num" };
    return {
      data: [
        arrayify(PROFILE_COLUMNS.map((name) => ({ name, type: profileTypes[name], key: name }))),
        ...profile,
      ],
      count: profile.length,
      offset: 0,
    };
  }

  return {
    data: [
      Object.fromEntries(
        cols.map((col, i) => [
          i,
          {
            name: col.columnid,
            type: nameToType[col.columnid] ?? "text",
            key: col.columnid,
          },
        ]),
      ),
      ...rows,
    ],
    count: rows.length,
    offset: 0,
  };
};

const querify = async (
  c: Context,
  { lang, code }: Query,
  path_: string[] = [],
  logs = { bytes: 0 },
  text?: string,
): Promise<Page> => {
  if (lang !== "sql") {
    bad(400, `A query sheet is SQL.`, {
      Expected: `"sql"`,
      Received: show(lang ?? null),
      Source: `the "lang" field of this query sheet`,
      Fix: `set lang to "sql"; it is the only language this engine runs`,
    });
  }
  if (typeof code !== "string" || !code.trim()) {
    bad(400, `A query sheet needs SQL to run.`, {
      Expected: `a "code" string holding a select statement`,
      Received: show(code ?? null),
      Source: `the "code" field of this query sheet`,
      Fix: `set code to a statement, such as select * from @table:countries`,
    });
  }
  return await executeSql(c, code, path_, logs, text);
};

export const createJwt = async (usr_id: string) =>
  await sign(
    {
      sub: usr_id,
      exp: Math.floor(Date.now() / 1000) + 60 * 60 * 24 * 7,
    },
    JWT_SECRET,
    JWT_ALG,
  );

export const createToken = async (
  email: string,
  ts: Date = new Date(),
): Promise<string> => {
  const epoch = Math.floor(ts.getTime() / 1000);
  const hash = await crypto.subtle.digest(
    "SHA-256",
    new TextEncoder().encode(`${epoch}:${email}:${TOKEN_SECRET}`),
  );
  return `${epoch}:${hex(new Uint8Array(hash))}`;
};

const sendVerificationEmail = async (email: string) => {
  const key = Deno.env.get(`RESEND_API_KEY`);
  if (!key) {
    bad(503, `This server cannot send email.`, {
      Expected: "RESEND_API_KEY",
      Received: "nothing",
      Source: "the process environment",
      Fix: "set RESEND_API_KEY and restart",
    });
  }
  const unsent = (received: string) =>
    bad(502, `The verification email was not sent.`, {
      Expected: "Resend to accept it within 10 seconds",
      Received: received,
      Source: "api.resend.com",
      Fix: "check RESEND_API_KEY and the sender domain, or try again if Resend is down",
    });
  const token = await createToken(email);
  const res = await fetch("https://api.resend.com/emails", {
    method: "POST",
    signal: AbortSignal.timeout(10_000),
    headers: {
      Authorization: `Bearer ${key}`,
      "Content-Type": "application/json",
    },
    body: JSON.stringify({
      to: email,
      from: "hello@sheets.scrap.land",
      subject: "Verify your email",
      text: `` +
        `Welcome to scrap.land` +
        `\n\n` +
        `Please verify your email: ` +
        `https://sheets.scrap.land/password` +
        `?email=${encodeURIComponent(email)}` +
        `&token=${encodeURIComponent(token)}`,
    }),
  }).catch((err) => unsent(reason(err)));
  if (res.ok) return;
  const answer = (await res.text().catch(reason)).slice(0, 200);
  // The address is the only part of the request a caller picks, so a 422 is
  // about the address. A 400 is also what Resend answers for a bad key, so that
  // one has to name the field.
  if (res.status === 422 || (res.status === 400 && answer.includes("`to`"))) {
    bad(400, `Resend will not deliver to that address.`, {
      Expected: "an address that takes mail, e.g. you@example.com",
      Received: `${show(email)}, refused with ${res.status}: ${answer}`,
      Source: "the email query parameter",
      Fix: "check the spelling and sign up again",
    });
  }
  unsent(`${res.status}: ${answer}`);
};

// --- database

const databaseUrl = Deno.env.get("DATABASE_URL");
const poolMax = URL.parse(databaseUrl ?? "")?.searchParams.get("max") ?? (databaseUrl ? "10" : "1");
if (!/^[1-9][0-9]{0,2}$/.test(poolMax)) {
  throw new Error(
    `DATABASE_URL asks for a pool of ${JSON.stringify(poolMax.slice(0, 20))} connections.\n\n` +
      `  Expected: ?max= a whole number from 1 to 999\n  Received: ${JSON.stringify(poolMax.slice(0, 20))}\n` +
      `  Source:   the max parameter of DATABASE_URL\n  Fix:      write ?max=1 for the test gateway, or remove it`,
  );
}
export const sql = pg(
  databaseUrl ?? "postgresql://postgres@127.0.0.1:5434/postgres",
  {
    // The default (test) gateway is a single PGlite session, so concurrent
    // queries must serialize onto one connection. The second test process
    // sets DATABASE_URL and asks for that with `?max=1`. postgres.js reads
    // `max` from the url only as a string, so this reads it as a number.
    // REVIEW: Read `?max=` here. Alternative: a DATABASE_POOL_MAX env. It is one more setting for production to own.
    max: Number(poolMax),
    fetch_types: true,
    onnotice: (msg: { severity?: string }) => msg.severity !== "DEBUG" && console.log(msg),
  },
);
type Sql = typeof sql;

// deno-lint-ignore no-explicit-any
type SqlFragment = any;

const pgType = (oid: number): Type =>
  [1700, 790].includes(oid)
    ? "usd" // numeric, money
    : [23, 20, 21, 700, 701].includes(oid)
    ? "int" // int2, int4, int8, float4, float8
    : [114, 3802].includes(oid)
    ? "json" // json, jsonb
    : "text";

// Straight off the query string, so a limit of "abc" or an offset of -1
// reached Postgres as bigint text and came back as an unexplained 500 from
// every paged route at once.
const pageNumber = (name: "limit" | "offset", value: string = name === "limit" ? "50" : "0"): number => {
  const n = value.trim() === "" ? NaN : Number(value);
  if (!Number.isSafeInteger(n) || n < 0) {
    bad(400, `That ${name} is not a page.`, {
      Received: show(value),
      Expected: "a whole number, zero or more",
      Source: `the ${name} query parameter`,
      Fix: `send ?${name}=${name === "limit" ? "50" : "0"}`,
    });
  }
  return n;
};

const cselect = async ({
  cols,
  select,
  from,
  where,
  order,
  limit,
  offset,
}: {
  cols: Col[] | null;
  select: SqlFragment;
  from: SqlFragment;
  where: SqlFragment[];
  order?: SqlFragment;
  limit: string;
  offset: string;
}): Promise<Page> => {
  const limit_ = pageNumber("limit", limit);
  const offset_ = pageNumber("offset", offset);
  const where_ = where.filter((x) => x).length
    ? sql`where true ${where.filter((x) => x).map((x: SqlFragment) => sql`and ${x}`)}`
    : sql``;
  const rows = await sql`${select} ${from} ${where_} ${order ?? sql``} limit ${limit_} offset ${offset_}`;
  const cols_: Row<Col> = arrayify(
    rows.columns.map((col: { name: string; type: number }) => ({
      name: col.name,
      type: pgType(col.type),
      key: col.name,
    })),
  );
  const [{ count }] = await sql`select count(*)::int as count ${from} ${where_}`;
  return {
    data: [(cols as unknown as Row<Col>) ?? cols_, ...rows],
    count,
    offset: offset_,
  };
};

const page = (c: Context) => ({ data, offset, count }: Page) => {
  // data[0] is the column row, and "*" is how the header spells no rows.
  c.header("Content-Range", `${data.length > 1 ? `${offset}-${offset + data.length - 2}` : "*"}/${count}`);
  return c.json({ data }, 200);
};

// --- app & middleware

export const app = new Hono<{
  Variables: JwtVariables & { usr_id: string; via: Via; key_sheet?: string; key_scope?: "read" | "write" };
}>();

app.use("*", logger());

/** The address a rate-limit bucket is keyed on. The **rightmost**
 * x-forwarded-for entry, not the leftmost: the rightmost is the one the proxy in
 * front of us appended, and the leftmost is whatever the caller typed -- so
 * keying on it let a flood rotate its own bucket for free, one header value per
 * request. No header at all means nothing proxied us, so the socket's own peer
 * is the caller. x-real-ip is gone for the same reason: nothing in front of us
 * sets it, so a caller who sets it chooses its own bucket. */
export const callerIp = (c: Context): string =>
  c.req.header("x-forwarded-for")?.split(",").at(-1)?.trim() ||
  (c.env as { remoteAddr?: { hostname?: string } } | undefined)?.remoteAddr?.hostname ||
  "127.0.0.1";

app.use("*", async (c, next) => {
  if (!rateLimit(callerIp(c))) {
    bad(429, `Too many requests from this address.`, {
      Expected: `a burst of at most ${RATE_LIMIT_MAX_TOKENS}, refilling at ${RATE_LIMIT_REFILL_RATE} per second`,
      Received: "one request past that",
      Source: "the address this request arrived from",
      Fix: "wait a second and send it again",
    });
  }

  await next();
});

/** The path as sent, percent-decoded. One that cannot be decoded is left as it
 * is: it is not any sheet's path either, and the refusal that follows says so
 * rather than a URIError and a 500. */
const decodePath = (path: string): string => {
  try {
    return decodeURIComponent(path);
  } catch {
    return path;
  }
};

// Postgres text cannot hold a NUL, so a percent-encoded one in a path or a
// query string reached a SQL comparison through every :id there is and came
// back as an unexplained 500 -- and, through pg-gateway, took the connection
// behind it down with it. Refused before routing, so no handler has to
// remember: POST /net/:id refuses one in a body the same way, and syncRole one
// in a document id.
app.use("*", async (c, next) => {
  const line = [decodePath(c.req.path), ...Object.values(c.req.query())];
  const at = line.findIndex((part) => part.includes("\0"));
  if (at >= 0) {
    bad(400, "That request names something no id can hold.", {
      Received: `a NUL byte in ${at === 0 ? "the path" : "the query string"}, ${show(line[at])}`,
      Expected: "a path and a query string with no NUL bytes",
      Source: at === 0 ? "the request path" : "the query string",
      Fix: "check the id; every id this server mints is base58",
    });
  }
  await next();
});

// One delivery may not be larger than this. The net table has no retention policy
// yet, so an unbounded body is an unbounded table.
export const BODY_CAP = 1_048_576;

// One cap for every body, whatever route reads it. POST /net/:id had one and
// every JSON route parsed whatever arrived, which made the one theatre.
// Checked against content-length when there is one and counted off the wire
// when there is not, so a sender that lies about the size is refused mid-read.
app.use(
  "*",
  bodyLimit({
    maxSize: BODY_CAP,
    onError: (c) =>
      bad(413, "That request body is too large to take.", {
        Received: c.req.header("content-length")
          ? `${c.req.header("content-length")} bytes declared`
          : `more than ${BODY_CAP} bytes`,
        Limit: `${BODY_CAP} bytes per request`,
        Source: "the request body",
        Fix: "send the payload in pages, or post a URL the sheet can fetch instead",
      }),
  }),
);

/** The request body as the one JSON object every route past the middleware
 * takes. A body that was not JSON threw a SyntaxError out of the handler, and
 * a JSON null threw a TypeError out of the destructuring on the next line;
 * both answered 500 to a caller holding a real credential. */
const jsonBody = async (c: Context): Promise<Record<string, unknown>> => {
  const text = await c.req.text();
  // No body is no fields, which every route here takes: a link minted with
  // nothing but its defaults is the common case, not a malformed one.
  if (text.trim() === "") return {};
  // Postgres text cannot hold a NUL, and most of these fields are stored as
  // text; one that got through answered 500 to a caller who could have fixed it.
  if (text.includes("\0")) {
    bad(400, "That request body carries a byte no field can hold.", {
      Received: `a NUL byte at offset ${text.indexOf("\0")} of ${text.length}`,
      Expected: "a JSON object with no NUL bytes",
      Source: "the request body",
      Fix: "remove the \\u0000 from the field that carries it",
    });
  }
  let body: unknown;
  try {
    body = JSON.parse(text);
  } catch (err) {
    bad(400, "That request body is not JSON.", {
      Received: show(text.slice(0, 80)) + (text.length > 80 ? "…" : ""),
      Expected: "a JSON object",
      Source: "the request body",
      Fix: `send Content-Type: application/json and a JSON object; the parser said: ${reason(err)}`,
    });
  }
  if (typeof body !== "object" || body === null || Array.isArray(body)) {
    bad(400, "That request body is not a JSON object.", {
      Received: show(body),
      Expected: "a JSON object",
      Source: "the request body",
      Fix: "put the fields in an object: {...}",
    });
  }
  return body as Record<string, unknown>;
};

/** Automerge reads a whole number past 2^53 back as a BigInt, which no JSON
 * writer takes. */
const numbered = (v: unknown): unknown =>
  typeof v === "bigint"
    ? Number(v)
    : Array.isArray(v)
    ? v.map(numbered)
    : v !== null && typeof v === "object" && Object.getPrototypeOf(v) === Object.prototype
    ? Object.fromEntries(Object.entries(v).map(([k, x]) => [k, numbered(x)]))
    : v;

/** A document's rows, or a refusal. A claimed document is the caller's own, so
 * `data` may be anything, and one without it threw out of a destructure. */
const docData = (hand: { doc: () => { data?: unknown } | undefined }, sheet_id: string): unknown[] => {
  const data = hand.doc()?.data;
  if (!Array.isArray(data)) {
    bad(400, `Sheet ${sheet_id} has a document with no rows in it.`, {
      Expected: "a document whose data is a list: a header row, then rows",
      Received: show(data),
      Source: `the automerge document behind ${sheet_id}`,
      Fix: `re-create the sheet, or claim it again with PUT /library/${sheet_id}`,
    });
  }
  return numbered(data) as unknown[];
};

// --- seeding

// Every sheet seed() puts in the shop. Named rather than inlined because the
// status check grades how many of them are still there.
const SEEDED = [
  ...DATASETS,
  { doc_id: "webhook-inbox", name: "webhook inbox", tags: ["example", "net"], doc: { type: "net-hook", data: [] } },
];

// Idempotent: examples.sql and every dataset upsert on doc_id.
export const seed = async () => {
  // schema/db.sql is schema only, so pg-schema-diff can diff it. This sentinel
  // user owns every seeded sheet and must exist before examples.sql runs.
  await sql`insert into usr (name, email) values ('Scrapsheets', '') on conflict (email) do nothing`;
  await sql.unsafe(examplesSql);
  for (const { doc_id, name, tags, doc } of SEEDED) {
    await sql`
      insert into sheet (sell_price, license, created_by, type, name, tags, doc_id, row_0)
      values (0, 'public-domain', (select usr_id from usr where email = ''), 'template', ${name}, ${tags},
              ${"dataset-" + doc_id}, ${sql.json({ name, ...doc })})
      on conflict (doc_id) do update set name = excluded.name, tags = excluded.tags, row_0 = excluded.row_0,
                                         license = excluded.license
    `;
  }
  // The operator's failure log. It is a net-hook sheet because that is already
  // "a sheet whose rows live in the net table" -- so it reads, pages, exports
  // and trims with no new code, and `select * from @net-hook:errors` works the
  // day it lands. The sentinel owns it and has no password, so reading it in
  // the app means sharing it to a real account once.
  for (const [doc_id, name] of [[ERROR_DOC, "errors"], [REPORT_DOC, "reports"]]) {
    await sql`
      insert into sheet (created_by, type, doc_id, name, tags)
      values ((select usr_id from usr where email = ''), 'net-hook', ${doc_id}, ${name}, '{"system"}')
      on conflict (doc_id) do nothing
    `;
  }
  // The sentinel cannot be logged into, so the log needs a reader who can. The
  // account row is created here rather than waited for: an operator who has not
  // signed up yet would otherwise get nothing, and signing up later adopts this
  // row, because POST /signup/:token upserts on the email.
  const operator = Deno.env.get("OPERATOR_EMAIL")?.trim();
  if (operator) {
    await sql`insert into usr (email) values (${operator}) on conflict (email) do nothing`;
    await sql`
      insert into sheet_usr (sheet_id, usr_id, role)
      select ${ERROR_SHEET}, usr_id, 'viewer' from usr where email = ${operator}
      on conflict (sheet_id, usr_id) do nothing
    `;
  }
};

let seeded: Promise<unknown> | undefined;
app.use("*", async (_c, next) => {
  await (seeded ??= seed().catch((err) => {
    seeded = undefined;
    throw new Error(`seed() failed applying examples.sql/DATASETS: ${reason(err)}`);
  }));
  await next();
});

// --- automerge sync

// The official NodeWSServerAdapter drives node-ws-shaped sockets; these shims
// make Hono/Deno WebSockets fit that shape.
type WsEventHandler = (...args: unknown[]) => void;

class WsSocketShim {
  isAlive = true;
  private handlers: Record<string, WsEventHandler[]> = {};
  // deno-lint-ignore no-explicit-any
  constructor(private ws: any) {}
  on(event: string, handler: WsEventHandler): void {
    (this.handlers[event] ??= []).push(handler);
  }
  emit(event: string, ...args: unknown[]): void {
    for (const handler of this.handlers[event] ?? []) handler(...args);
  }
  send(data: ArrayBuffer | Uint8Array): void {
    this.ws.send(data);
  }
  close(): void {
    this.ws.close();
  }
  terminate(): void {
    this.ws.close();
  }
  ping(): void {
    // Deno reaps dead sockets itself; answer the adapter's keepalive locally.
    this.emit("pong");
  }
  get readyState(): number {
    return this.ws.readyState;
  }
}

const wss = {
  clients: new Set<WsSocketShim>(),
  handlers: {} as Record<string, WsEventHandler[]>,
  on(event: string, handler: WsEventHandler): void {
    (this.handlers[event] ??= []).push(handler);
  },
  emit(event: string, ...args: unknown[]): void {
    const handlers = this.handlers[event] ?? [];
    if (event === "connection" && !handlers.length)
      throw new Error("A WebSocket connected before the automerge adapter subscribed to the server.");
    for (const handler of handlers) handler(...args);
  },
};

// deno-lint-ignore no-explicit-any
const wsAdapter = new NodeWSServerAdapter(wss as any);

// senderId (client-chosen peer ID from the join message) -> authenticated usr + owning socket
const peerUserMap = new Map<AM.PeerId, { auth: WsAuth; shim: WsSocketShim }>();

// Per-document access for sync. sharePolicy only governs proactive announcements
// in automerge-repo; explicit requests are enforced in the /library/sync message
// path below, so both call this.
type Role = "owner" | "editor" | "viewer";

const DOCUMENT_ID_MAX = 128; // automerge ids are about 30 characters
// Exported so a test can count the lookups a flood causes: one entry per distinct document id.
export const syncAccessCache = new Map<string, { role: Role | null; expires: number }>();

// PUT /library/:id must fetch a client-created doc over sync BEFORE its sheet
// row exists; grantSync bridges that window (and clears any cached denial).
const invalidateSync = (documentId: string): void => {
  for (const key of syncAccessCache.keys()) if (key.endsWith(`/${documentId}`)) syncAccessCache.delete(key);
};

// Exported so a test can see that a finished claim leaves no grant, the way
// hookBuckets, netDue and hostDue are exported.
export const pendingSync = new Map<string, number>();
const grantSync = (usr_id: string, documentId: string): void => {
  pendingSync.delete(`${usr_id}/${documentId}`);
  pendingSync.set(`${usr_id}/${documentId}`, Date.now() + 30_000);
  bound(pendingSync, RATE_LIMIT_KEYS_MAX);
  invalidateSync(documentId);
};

// The role a peer holds on a document, or null for no access. Membership,
// purchase-derived access and public sheets all resolve here, so sync and HTTP
// stop disagreeing about who may read what.
const syncRole = async (auth: WsAuth, documentId: string): Promise<Role | null> => {
  const { usr_id, share } = auth;
  // Postgres text cannot hold a NUL, so a document id carrying one has no row
  // to look up and no role -- asking threw, and closed the socket asking.
  if (documentId.includes("\0")) return null;
  // The id is part of a cache key kept 30 s, so an id of any length is memory a peer chooses.
  if (documentId.length > DOCUMENT_ID_MAX) return null;
  if (usr_id && (pendingSync.get(`${usr_id}/${documentId}`) ?? 0) > Date.now()) return "owner";
  const key = `${usr_id ?? "-"}:${share ?? "-"}/${documentId}`;
  const hit = syncAccessCache.get(key);
  if (hit && hit.expires > Date.now()) return hit.role;
  const [access] = await sql`
    select coalesce(
      (select su.role from sheet_usr su inner join sheet s using (sheet_id)
        where s.doc_id = ${documentId} and su.usr_id = ${usr_id}),
      -- A purchased sheet reads the seller's original, but never edits it.
      (select 'viewer' from sheet_usr su
         inner join sheet b on b.sheet_id = su.sheet_id
         inner join sheet s on s.sell_id = b.buy_id
        where su.usr_id = ${usr_id} and s.doc_id = ${documentId}),
      (select 'viewer' from sheet s where s.doc_id = ${documentId} and s.public),
      (select 'viewer' from sheet s where s.doc_id = ${documentId} and s.sheet_id = ${share})
    ) as role
  `;
  const role = (access?.role ?? null) as Role | null;
  // Delete first so a refreshed key moves to the back; bound() evicts from the front.
  syncAccessCache.delete(key);
  syncAccessCache.set(key, { role, expires: Date.now() + 30_000 });
  bound(syncAccessCache, 10_000);
  return role;
};

// True when a sync frame would actually mutate the document. Read-only sync
// traffic (heads, "have you got this?") carries no changes and must keep
// flowing, or a viewer could never load the sheet at all.
const carriesChanges = (msg: { type?: string; data?: unknown }): boolean => {
  // automerge-repo applies the changes in a "request" the way it applies a "sync"'s.
  if (msg.type !== "sync" && msg.type !== "request") return false;
  if (msg.data === undefined) return false;
  // automerge reads any array of numbers as bytes, and no real client sends one.
  if (!(msg.data instanceof Uint8Array)) return true;
  try {
    return Automerge.decodeSyncMessage(msg.data).changes.length > 0;
  } catch {
    // An unreadable payload from a viewer is not something to forward on faith.
    return true;
  }
};

const peerCanSync = async (peerId: AM.PeerId, documentId?: AM.DocumentId): Promise<boolean> => {
  const auth = peerUserMap.get(peerId)?.auth;
  return documentId && auth ? (await syncRole(auth, documentId)) !== null : false;
};

const SERVER_PEER_ID = `server-${Deno.hostname()}` as AM.PeerId;

// automerge-repo relays an "ephemeral" frame to every peer on the document
// with no bound of its own. Presence cursors are far below both numbers.
const EPHEMERAL_BYTES_MAX = 4096;
const EPHEMERAL_RATE = 10; // frames per second, per connection
const EPHEMERAL_BURST = 2 * EPHEMERAL_RATE;
const PRESENCE_KEY = "__presence"; // automerge-repo's Presence wraps every message under this key
const PEER_NAME_MAX = 40;
const NOTICE_MS = 1000; // one error frame per connection per second, for either bucket
// Every frame that names a document costs syncRole a database query when the
// id is new to the cache. A real client opening 10 documents sends 32 frames
// (about 3 each, measured in main_test.ts); a burst of 500 covers a library of
// over a hundred sheets opened at once. Past it the socket closes: a dropped
// sync frame would wedge the stateful protocol, and a reconnect starts fresh.
const FRAME_RATE = 100; // frames per second, per connection
export const FRAME_BURST = 5 * FRAME_RATE;
// One account opens several tabs, and every tab is a connection with its own
// bucket above; N connections would cost N times the lookups. Twice the
// per-connection numbers leaves two busy tabs room and stops the third from
// multiplying the cost.
const ACCOUNT_FRAME_RATE = 2 * FRAME_RATE;
export const ACCOUNT_FRAME_BURST = 2 * FRAME_BURST;
// Keyed by usr_id and swept with the rate-limit buckets. A signed-out socket has
// only its own bucket: many readers share one office or school address, and one
// address-wide bucket would close them together (owner decision, run 14).
const accountFrames = new Map<string, { tokens: number; lastRefill: number }>();

// Who the peers of a document see. A signed-in account is its usr.name (or
// "someone"), with one colour per usr_id; a signed-out reader is "guest" and
// keeps the colour its tab picked. REVIEW: the colour is derived and stamped here, beside the name. Alternative: derive it in the glue with crypto.subtle. That needs the glue to know its usr_id, and a client could still send another's colour.
const peerIdentity = async (usr_id: string | null): Promise<{ name: string; colour: string | null }> => {
  if (!usr_id) return { name: "guest", colour: null };
  const [row] = await sql`select name from usr where usr_id = ${usr_id}`;
  const digest = new Uint8Array(await crypto.subtle.digest("SHA-256", new TextEncoder().encode(usr_id)));
  const name = [...String(row?.name ?? "").trim()].slice(0, PEER_NAME_MAX).join("");
  return {
    name: name || "someone",
    colour: "#" + hex(digest.slice(0, 3)),
  };
};

// A client's presence message says whatever it likes; the name and the colour
// it relays are the server's. A frame that is not presence passes unchanged.
const stampPresence = (
  data: Uint8Array,
  who: { name: string; colour: string | null },
): Uint8Array => {
  let frame: { data?: unknown };
  try {
    frame = AM.cbor.decode(data);
  } catch {
    // Not a CBOR frame, so not presence: automerge-repo's own decoder refuses it downstream.
    return data;
  }
  const inner = frame.data instanceof Uint8Array ? frame.data : null;
  if (!inner) return data;
  let message: Record<string, Record<string, unknown>>;
  try {
    message = AM.cbor.decode(inner);
  } catch {
    // Ephemeral payloads of other users of the channel need not be CBOR; only presence is stamped.
    return data;
  }
  const presence = message?.[PRESENCE_KEY];
  if (!presence || typeof presence !== "object") return data;
  const stamp: Record<string, unknown> = { name: who.name };
  if (who.colour) stamp.colour = who.colour;
  if (presence.type === "snapshot") {
    const state = presence.state && typeof presence.state === "object" ? presence.state : {};
    presence.state = { ...state, ...stamp };
  } else if (
    presence.type === "update" && typeof presence.channel === "string" && Object.hasOwn(stamp, presence.channel)
  ) {
    presence.value = stamp[presence.channel];
  }
  return AM.cbor.encode({ ...frame, data: AM.cbor.encode(message) });
};

export const automerge = new Repo({
  network: [wsAdapter],
  // AUTOMERGE_DIR keeps two test processes off one directory.
  storage: new NodeFSStorageAdapter(
    Deno.env.get("AUTOMERGE_DIR") ?? `${path.dirname(path.fromFileUrl(Deno.mainModule))}/data/automerge`,
  ),
  peerId: SERVER_PEER_ID,
  // access gates the synchronizer's outbound sharing too, not just announcements.
  shareConfig: { announce: peerCanSync, access: peerCanSync },
});

app.get(
  "/library/sync",
  upgradeWebSocket(async (c) => {
    const query = c.req.query();
    const auth = await verifyWsAuth(query.auth, query.pass);
    const who = await peerIdentity(auth.usr_id);
    let shim: WsSocketShim | undefined;
    let joined: AM.PeerId | undefined;
    let queue = Promise.resolve();
    // Documents this connection has been audited on, as doc_id and doc_id:edit.
    const audited = new Set<string>();
    const ephemeral = { tokens: EPHEMERAL_BURST, at: Date.now() };
    const frames = { tokens: FRAME_BURST, at: Date.now() };
    let noticed = 0;
    const cleanup = () => {
      if (!shim) return;
      wss.clients.delete(shim);
      if (joined && peerUserMap.get(joined)?.shim === shim) peerUserMap.delete(joined);
      shim.emit("close");
      shim = undefined;
    };
    const refuse = (message: string, why: { taken?: string } = {}) => {
      console.error(`/library/sync (usr ${auth.usr_id}): ${message}`);
      shim?.send(AM.cbor.encode({ type: "error", senderId: SERVER_PEER_ID, message, ...why }));
      shim?.close();
    };
    return {
      onOpen(_event, ws) {
        if (ws.raw) ws.raw.binaryType = "arraybuffer";
        shim = new WsSocketShim(ws);
        wss.clients.add(shim);
        wss.emit("connection", shim);
      },
      onMessage(event) {
        if (!shim) throw new Error("Sync frame arrived with no open socket (already closed or never opened).");
        const raw = event.data;
        const data = typeof raw === "string"
          ? new TextEncoder().encode(raw)
          : raw instanceof Uint8Array
          ? raw
          : raw instanceof ArrayBuffer
          ? new Uint8Array(raw)
          : null;
        if (!data) throw new Error(`Unsupported WebSocket frame: ${raw?.constructor?.name}`);
        // Messages queue so the async access check cannot reorder the sync protocol.
        let relay: Uint8Array = data;
        queue = queue.then(async () => {
          if (!shim) return;
          let msg: { type?: string; senderId?: string; documentId?: string } | undefined;
          try {
            msg = AM.cbor.decode(data) as typeof msg;
          } catch {
            // Not CBOR; the adapter closes invalid connections itself.
            shim.emit("message", data);
            return;
          }
          // One socket is one peer. The adapter gives a peer id to whichever socket joined under it last, so a second join, or a join under the id of another account's open socket, would be sent that peer's documents. Text only: a list of one id is the same key to the adapter.
          if (!joined) {
            if (msg?.type !== "join" || typeof msg.senderId !== "string" || !msg.senderId) {
              refuse(
                `The first frame of a sync socket is a join that names its peer id as text. Reconnect and send one.`,
              );
              return;
            }
            const peerId = msg.senderId as AM.PeerId;
            const holder = peerUserMap.get(peerId)?.auth;
            if (holder && (holder.usr_id !== auth.usr_id || holder.share !== auth.share)) {
              // The page takes a new id when `taken` is its own.
              refuse(`Another account is connected under this peer id. Reconnect under a new random peer id.`, {
                taken: peerId,
              });
              return;
            }
            joined = peerId;
            peerUserMap.set(joined, { auth, shim });
          } else if (msg?.senderId !== joined) { return; }
          // A frame is untrusted CBOR: a number or a map here would throw inside
          // syncRole, and a rejected link in `queue` ends every later frame.
          if (msg?.documentId !== undefined && typeof msg.documentId !== "string") {
            shim.send(AM.cbor.encode({
              type: "error",
              senderId: SERVER_PEER_ID,
              targetId: msg.senderId,
              message: `Sync frames name a document by its text id. This one named a ${
                Array.isArray(msg.documentId) ? "list" : typeof msg.documentId
              }, so it was dropped. Send the document id as a string.`,
            }));
            return;
          }
          if (msg?.documentId) {
            // Before the access check: syncRole caches by document id, so a flood
            // that varies the id would cost a database query per frame.
            const now = Date.now();
            frames.tokens = Math.min(FRAME_BURST, frames.tokens + Math.max(0, now - frames.at) / 1000 * FRAME_RATE);
            frames.at = now;
            let account = auth.usr_id ? accountFrames.get(auth.usr_id) : undefined;
            if (auth.usr_id && !account) {
              account = { tokens: ACCOUNT_FRAME_BURST, lastRefill: now };
              accountFrames.set(auth.usr_id, account);
              bound(accountFrames, RATE_LIMIT_KEYS_MAX);
            }
            if (account) {
              account.tokens = Math.min(
                ACCOUNT_FRAME_BURST,
                account.tokens + Math.max(0, now - account.lastRefill) / 1000 * ACCOUNT_FRAME_RATE,
              );
              account.lastRefill = now;
            }
            if (frames.tokens < 1 || (account && account.tokens < 1)) {
              const message = frames.tokens < 1
                ? `Sync frames are limited to ${FRAME_RATE} a second with a burst of ${FRAME_BURST}, so this connection was closed. Reconnect, and open fewer documents at once.`
                : `Sync frames are limited to ${ACCOUNT_FRAME_RATE} a second with a burst of ${ACCOUNT_FRAME_BURST} across all connections of one account, so this connection was closed. Close other tabs, reconnect, and open fewer documents at once.`;
              console.error(`/library/sync (usr ${auth.usr_id}): ${message}`);
              shim.send(AM.cbor.encode({
                type: "error",
                senderId: SERVER_PEER_ID,
                targetId: msg.senderId,
                documentId: msg.documentId,
                message,
              }));
              shim.close();
              return;
            }
            frames.tokens -= 1;
            if (account) account.tokens -= 1;
            if (msg.type === "ephemeral") {
              ephemeral.tokens = Math.min(
                EPHEMERAL_BURST,
                ephemeral.tokens + (now - ephemeral.at) / 1000 * EPHEMERAL_RATE,
              );
              ephemeral.at = now;
              const tooBig = data.length > EPHEMERAL_BYTES_MAX;
              if (tooBig || ephemeral.tokens < 1) {
                if (now - noticed >= NOTICE_MS) {
                  noticed = now;
                  shim.send(AM.cbor.encode({
                    type: "error",
                    senderId: SERVER_PEER_ID,
                    targetId: msg.senderId,
                    documentId: msg.documentId,
                    message: tooBig
                      ? `Ephemeral frames hold at most ${EPHEMERAL_BYTES_MAX} bytes, and this one held ${data.length}, so it was dropped. Send less presence data per frame.`
                      : `Ephemeral frames are limited to ${EPHEMERAL_RATE} a second with a burst of ${EPHEMERAL_BURST}, so this one was dropped. Send presence less often.`,
                  }));
                }
                return;
              }
              ephemeral.tokens -= 1;
              relay = stampPresence(data, who);
            }
            const role = await syncRole(auth, msg.documentId);
            if (!shim) return;
            // Once per document per connection: the open on the first frame
            // about it, the edit on the first frame carrying a change the
            // server will take. A refused change is not an edit.
            if (role !== null && !audited.has(msg.documentId)) {
              audited.add(msg.documentId);
              await recordDoc(auth, msg.documentId, "open");
            }
            if (role !== null && role !== "viewer" && !audited.has(`${msg.documentId}:edit`) && carriesChanges(msg)) {
              audited.add(`${msg.documentId}:edit`);
              await recordDoc(auth, msg.documentId, "edit");
            }
            if (role === null) {
              shim.send(AM.cbor.encode({
                type: "doc-unavailable",
                senderId: SERVER_PEER_ID,
                targetId: msg.senderId,
                documentId: msg.documentId,
              }));
              return;
            }
            // shareConfig gates reads. A viewer may still *send*, so the write is
            // refused here, by looking at whether the payload carries changes.
            if (role === "viewer" && carriesChanges(msg)) {
              shim.send(AM.cbor.encode({
                type: "error",
                senderId: SERVER_PEER_ID,
                targetId: msg.senderId,
                documentId: msg.documentId,
                message:
                  `You have viewer access to this sheet, so your edit was not saved. Ask an owner for editor access.`,
              }));
              return;
            }
          }
          if (shim) shim.emit("message", relay);
        }).catch((err) => {
          // A dropped sync message wedges the stateful protocol; close so the
          // client reconnects with fresh state instead of waiting forever.
          console.error(`/library/sync (usr ${auth.usr_id}):`, err);
          shim?.close();
        });
      },
      onClose: cleanup,
      onError: cleanup,
    };
  }),
);

// A share link is a JWT claiming one sheet at viewer level, so the read path is
// the ordinary sync socket rather than a second, parallel way in.
type WsAuth = { usr_id: string | null; share: string | null };

// What a share-link password is proved against. The "link:" prefix
// domain-separates it from hookSecret(), which derives every sender's signing
// key from the same root: one secret, two uses, and neither may produce the
// other's output. The sheet id is inside the message, so a password that opens
// one link does not open a link to another sheet.
const linkMessage = (sheet_id: string, password: string): Uint8Array<ArrayBuffer> =>
  new TextEncoder().encode(`link:${sheet_id}:${password}`);

const verifyWsAuth = async (auth: string | undefined, pass?: string): Promise<WsAuth> => {
  if (!auth) return { usr_id: null, share: null };
  const token = auth.startsWith("Bearer ") ? auth.slice(7) : auth;
  const payload = await verify(token, JWT_SECRET, JWT_ALG).catch(() => null);
  // An unreadable or expired token is anonymous, not an error: an expired
  // share link has to read as "no access", which is what expiring it means.
  if (!payload) return { usr_id: null, share: null };
  const share = (payload.share as string) ?? null;
  const lock = payload.lock as string | undefined;
  // This is the one place the share claim is read, so it is the one place the
  // lock can be enforced -- a link gated on the socket and open anywhere else
  // is worse than no gate. A locked link is refused rather than quietly
  // downgraded to no access, so the reader is told which check failed instead
  // of watching a sheet never load. Neither refusal prints the password or the
  // digest: the digest is what an offline guesser would grind against, and the
  // same oracle rule the webhook signature refusals follow applies here.
  if (share && lock) {
    if (!pass) {
      bad(401, `This link to ${share} is locked.`, {
        Received: "a link with no password beside it",
        Expected: "the password the link was minted with",
        Source: "the lock claim on the share token",
        Fix: "add &pass=<password> to the link, or ask whoever sent it for the password",
      });
    }
    // crypto.subtle.verify does the comparison, so no digest equality is
    // written by hand here either.
    if (!await hookVerify(TOKEN_SECRET, linkMessage(share, pass), lock)) {
      bad(401, `That password does not open this link to ${share}.`, {
        Received: `a password of ${pass.length} characters`,
        Expected: "the password the link was minted with",
        Source: "the lock claim on the share token, recomputed under the server's own key",
        Fix: "check the password for a typo, or ask the owner to mint a new link",
      });
    }
  }
  return { usr_id: (payload.sub as string) ?? null, share };
};

// --- live portals

// deno-lint-ignore no-explicit-any
const portal = (name: string, ms: number, init: () => any, tick: (s: any) => { cols: any[]; rows: any[] }) =>
  app.get(
    `/portal/${name}/sync`,
    upgradeWebSocket(async (c) => {
      const { auth, pass } = c.req.query();
      // A portal is a public synthetic stream: this validates the token and
      // discards the role on purpose, since a portal honours no share claim and
      // an absent token is anonymous rather than an error. `pass` rides along so
      // that a locked share link is not refused by the one socket where it was
      // never going to grant anything anyway.
      await verifyWsAuth(auth, pass);
      const state = init();
      let interval: ReturnType<typeof setInterval> | undefined;
      return {
        onOpen: (_event, ws) => {
          interval = setInterval(() => {
            const { cols, rows } = tick(state);
            ws.send(JSON.stringify({ type: "table", data: [cols, ...rows] }));
          }, ms);
        },
        onClose: () => clearInterval(interval),
      };
    }),
  );

// The feeds themselves are synthetic demo data with no server logic in them,
// so they live in src/portals.mjs beside the rest of the bundled make-believe.
// This loop and the wrapper above are the server's half: one socket per feed,
// and the auth check.
for (const feed of PORTALS) portal(feed.name, feed.ms, feed.init, feed.tick);

// --- public routes

app.use("*", cors());

app.notFound((c) => {
  bad(404, `No route answers that.`, {
    Expected: "a known path and method",
    Received: `${c.req.method} ${new URL(c.req.url).pathname}`,
    Source: "this request line",
    Fix: "check the path and the method",
  });
});

// Every failure lands here as a row, so "what is breaking, how often, on which
// path" is a query instead of a scroll through a console that has already
// scrolled. Header values are never stored, only their names: a caller's
// Authorization must not sit in a log forever. trimNet bounds it at NET_KEEP.
const ERROR_DOC = "errors";
const ERROR_SHEET = `net-hook:${ERROR_DOC}`;

// Every report on a listing lands here as a row, the way every failure lands on
// the error log: a net-hook sheet so it reads, pages and exports with no new
// code. The reporter reads their own rows and the operator reads them all.
const REPORT_DOC = "reports";
const REPORT_SHEET = `net-hook:${REPORT_DOC}`;

// --- audit
//
// One log of who did what to which sheet, and the only one: an agent's write
// and a key's read are rows in it beside a person's. Every read and write over
// HTTP lands here by route, through the middleware below the auth middlewares;
// the sync socket records an open and a first edit per peer per document; MCP
// records the tool it ran. A refused request did nothing and writes nothing.
// It is read as the sheet library:audit, where an owner or editor reads every
// row about their sheet and everybody reads the rows they made themselves.
const AUDIT_SHEET = "library:audit";
type Via = "jwt" | "key" | "mcp" | "sync" | "link" | "public";

const record = async (
  sheet_id: string,
  usr_id: string | null,
  action: string,
  via: Via,
  detail: Record<string, unknown> = {},
): Promise<void> => {
  await sql`insert into audit ${sql({ sheet_id, usr_id, action, via, detail: sql.json(detail) })}`;
};

/** The sync socket knows a document and not a sheet. A document with no row is
 * one being claimed, and the claim that makes the row is itself audited. No
 * account is a share-link holder when the token named a sheet, and an
 * anonymous reader of a public sheet otherwise: an owner told "a link was
 * used" when the sheet was simply public would be told wrong. */
const recordDoc = async (auth: WsAuth, doc_id: string, action: "open" | "edit"): Promise<void> => {
  const [row] = await sql`select sheet_id from sheet where doc_id = ${doc_id}`;
  if (row) await record(row.sheet_id, auth.usr_id, action, auth.usr_id ? "sync" : auth.share ? "link" : "public");
};

/** Whoever reads the error log. OPERATOR_EMAIL is granted that at seed time,
 * and it is the one authority this server has above a sheet's own owner. */
const isOperator = async (usr_id: string): Promise<boolean> =>
  (await sql`select true from sheet_usr where sheet_id = ${ERROR_SHEET} and usr_id = ${usr_id}`).length > 0;

// How many log writes have failed in a row. It resets on the next success, so
// it reads as "the log is broken right now" rather than "it was once". Without
// it, a log that cannot be written grades as a service with no failures: the
// two conditions below it are counted out of this very sheet.
let logWriteFailures = 0;

// One row per (status, path) per minute. Every 4xx used to cost an insert and a
// trimNet behind it, so refusing a request was more expensive than serving it --
// which is the wrong way round for the path that exists to shed load. The count
// a suppressed minute hid rides the next row that key writes, as `meta.folded`,
// and the two conditions counted out of this sheet add it back.
//
// Two things folding costs, both of them real:
//
// The row keeps one message per key per minute. A different failure that shares
// a status and a path inside that minute is counted but its own message is not
// kept -- and on /query, where a debounced editor fires one request per
// keystroke, that is most of them. The alternative is a key that includes the
// message, which folds nothing at all on exactly the flood it exists for.
//
// A message is kept for the first failure of a window and not for the rest, so
// the count is complete and the diagnosis is a sample. flushFolds below is what
// keeps the count complete when a burst stops rather than retrying.
export const LOG_EVERY_MS = 60_000;
// Bounded, because a scanner walking unknown paths mints a key per request.
// Insertion order is iteration order, so the oldest key is the first one out.
const LOG_KEYS_MAX = 1_000;
const logSeen = new Map<string, { at: number; folded: number }>();

/** Writes one failure to the error sheet. Answers whether a row actually
 * landed: a suppressed call resolves like a written one, and `logWriteFailures`
 * may only be cleared by a write that happened. Cleared by a suppression, a
 * database that is refusing every insert reads as a service with no failures --
 * which is the one thing this log cannot report about itself. */
const logFailure = async (c: Context, status: number, message: string): Promise<boolean> => {
  const path = new URL(c.req.url).pathname;
  const usr_id = c.get("usr_id");
  const key = `${status} ${path}`;
  const seen = logSeen.get(key) ?? { at: 0, folded: 0 };
  const at = Date.now();
  if (seen.at && at - seen.at < LOG_EVERY_MS) {
    seen.folded++;
    return false;
  }
  // Deleted first so the key moves to the back: Map.set on a key it already
  // holds keeps its original position, which would evict a busy key ahead of an
  // idle one.
  const folded = seen.folded;
  seen.at = at;
  logSeen.delete(key);
  logSeen.set(key, seen);
  bound(logSeen, LOG_KEYS_MAX);
  await sql`insert into net ${
    sql({
      sheet_id: ERROR_SHEET,
      body: message,
      method: c.req.method,
      // Names, never values, on both. A query string carries secrets here by
      // design -- the sync socket takes ?auth=<jwt> and a share link rides the
      // same parameter -- so a failing request would otherwise write a live
      // token into a sheet that can be shared and exported.
      req_headers: sql.json({ names: [...c.req.raw.headers.keys()].sort().join(", ") || "(none)" }),
      query_params: sql.json({ names: Object.keys(c.req.query()).sort().join(", ") || "(none)" }),
      // Who caused it, so a caller can read back their own failures without a
      // share on the operator's sheet. Absent on an unauthenticated failure and
      // on one the jwt middleware itself raised, which is the honest answer:
      // nobody owns it.
      meta: sql.json({ status, path, ...(folded ? { folded } : {}), ...(usr_id ? { usr_id } : {}) }),
    })
  }`;
  // Subtract what this row carried rather than zeroing: onError does not await
  // this call, so every failure arriving during the insert's round trip has
  // already folded onto the same entry, and zeroing would drop occurrences that
  // were never written. A throw above skips this line entirely, so the count
  // stays on the entry for the next row that key writes.
  seen.folded -= folded;
  await trimNet(ERROR_SHEET);
  return true;
};

/** Writes what a burst that stopped never got to say. logFailure folds repeats
 * onto the entry in `logSeen`, and they ride the next row that key writes --
 * which never comes once the burst ends, so 6,000 refused deliveries inside one
 * minute that then stops used to read as one.
 *
 * A row in this sheet stands for itself plus its folds, because that is how the
 * two conditions counted out of it add suppression back (`sum(1 + folded)`). So
 * `n` pending occurrences are written as `folded: n - 1`: declaring `n` would
 * count the burst once too often, which is the same lie in the other direction.
 *
 * No usr_id and no header names: the key is a status and a path, so the row may
 * span several callers and there is no request left to read anything off. That
 * is also what tells "one failure" apart from "one failure we kept a message
 * for". */
export const flushFolds = async (now = Date.now()): Promise<void> => {
  for (const [key, seen] of logSeen) {
    if (now - seen.at < LOG_EVERY_MS) continue;
    if (!seen.folded) {
      // An expired window with nothing pending has nothing left to say, and the
      // next failure on this key writes a fresh row anyway. This is the only
      // eviction by time logSeen has; LOG_KEYS_MAX is the one by count.
      logSeen.delete(key);
      continue;
    }
    // Claimed synchronously, before the await. logFailure subtracts after its
    // insert instead, because it sets `seen.at` first and so every failure
    // arriving during the round trip is suppressed onto the same entry. This
    // one leaves `at` expired on purpose -- the next failure on this key should
    // write a row with its own message -- so a failure landing mid-flush takes
    // the write path, and both writers would carry the same count. Zeroing
    // first is what makes the flush the only owner of it.
    const folded = seen.folded;
    seen.folded = 0;
    const cut = key.indexOf(" ");
    const status = Number(key.slice(0, cut));
    const path = key.slice(cut + 1);
    try {
      await sql`insert into net ${
        sql({
          sheet_id: ERROR_SHEET,
          body: `${folded} more failures on this status and path inside one minute. The first kept its ` +
            `message; this row is the rest of the count.`,
          method: "FOLD",
          req_headers: sql.json({ names: "(none)" }),
          query_params: sql.json({ names: "(none)" }),
          meta: sql.json({ status, path, ...(folded > 1 ? { folded: folded - 1 } : {}) }),
        })
      }`;
      logWriteFailures = 0;
      await trimNet(ERROR_SHEET);
    } catch (err) {
      // Added back rather than assigned, because a failure suppressed during
      // the round trip has folded onto the entry since it was claimed.
      seen.folded += folded;
      // A logging failure must never replace the failure being logged, and
      // there is no response here to replace it with. It is counted instead,
      // which is the one fact about this log that cannot be read out of it.
      logWriteFailures++;
      console.error(`error log ${ERROR_SHEET}:`, err);
    }
  }
};

// One broom, every RATE_LIMIT_WINDOW_MS. It evicts rate-limit buckets and
// per-sheet delivery budgets that have gone idle, drops the host holdoffs that
// have already passed, and flushes the fold counts of bursts that stopped
// -- every one of those maps grows with traffic, every one is capped by bound(),
// and every one is swept on the same minute LOG_EVERY_MS folds on. An idle
// budget is a full one, so dropping it loses nothing.
setInterval(() => {
  const now = Date.now();
  for (const buckets of [rateLimitBuckets, accountBuckets, accountFrames]) {
    for (const [key, bucket] of buckets)
      if (now - bucket.lastRefill > RATE_LIMIT_WINDOW_MS) buckets.delete(key);
  }
  for (const [key, bucket] of hookBuckets) {
    if (now - bucket.lastRefill > HOOK_WINDOW_S * 1000)
      hookBuckets.delete(key);
  }
  // A holdoff already past says exactly what the map's absence says. A feed's
  // due time does not: the poller takes the longest overdue first.
  for (const [key, due] of hostDue) if (due <= now) hostDue.delete(key);
  flushFolds().catch((err) => console.error("fold flush:", err));
}, RATE_LIMIT_WINDOW_MS);

// The error-log writes still in flight, so a test can wait for the log rather
// than sleep and hope: a sleep long enough on one machine is a flaky test on
// the next. Nothing in production reads it.
const logging = new Set<Promise<void>>();
export const errorLogged = () => Promise.all([...logging]).then(() => {});

app.onError((err, c) => {
  const known = err instanceof HTTPException;
  const res = known ? err.getResponse() : c.json({ error: "Sorry, something went wrong." }, 500);
  if (!known) console.error(err);
  // 429 is the one status that is not logged. Shedding load is the cheap path
  // by definition, and paying two round trips to record each shed request
  // inverts the point of shedding it.
  //
  // Not awaited: when the database is what failed, the error response must not
  // wait for the logger to discover that too. And a failure to write the log
  // must never replace the failure being logged -- which happens, because the
  // rate limiter throws before seed() has run, so the sheet row may not exist.
  if (res.status !== 429) {
    const write: Promise<void> = logFailure(c, res.status, known ? err.message : String(err?.stack ?? err))
      .then((wrote) => {
        if (wrote) logWriteFailures = 0;
      })
      .catch((logErr) => {
        logWriteFailures++;
        console.error(`error log ${ERROR_SHEET}:`, logErr);
      })
      .finally(() => logging.delete(write));
    logging.add(write);
  }
  return res;
});

// --- status
//
// One graded condition per likely failure mode. 1.0 is the minimum passing
// grade and 0.0 is total failure, so a number above 1.0 is headroom rather than
// a score to maximize -- which is the whole point: a check written to be
// maximized measures the wrong thing the moment somebody notices it.
//
// Each key is the sentence the grade is about. Each value maps a seconds-ago
// offset to the grade as of then, so the reader sees a trend and not a
// snapshot. A condition that can only be measured now carries "0" alone.
// What a good run looks like, for each of the two kinds of run there are. Both
// GET /status and the library:freshness sheet read these, because two hand-
// copied copies had already drifted: a run that said "sent" with a delivery
// that failed was a failure to one and a success to the other, so the sheet
// whose whole job is naming the rotten alert read healthy on exactly that one.
//
// Both name the alias `n`, and every read out of jsonb is guarded inside a
// case rather than beside it with `and`: Postgres does not promise to evaluate
// `and` left to right, so a guard next to the cast is a guard the planner may
// run second.
// A rolled-over codex run answered, and is graded failed all the same: the
// newest credential is dead, and a green freshness would hide that until the
// next rotation retires the one holding the sheet up.
const POLL_OK = () =>
  sql`substring(n.meta->>'status' from '^[0-9]{1,9}$')::int between 200 and 299 and n.meta->>'shape_change' is null
      and n.meta->>'rolled_over' is distinct from 'true'`;
// A snoozed run delivered nothing on purpose, so it is a good run: graded the
// other way, silencing an alert for a day is an outage for a day.
const ALERT_OK = () =>
  sql`(case when n.body is json then n.body::jsonb end)->>'status' <> 'error'
      and ((case when n.body is json then n.body::jsonb end)->>'delivery' in ('sent', 'snoozed', ${HELD})
           or (case when n.body is json then n.body::jsonb end)->>'status' in ('clear', 'unchanged', 'idle'))`;

// Which rows of `net` are one sheet's runs, and which of those went well --
// per sheet type, because a run is a different event for each. A net-http
// sheet's run is the poll it made; an alert's is the tick it fired; a codex
// sheet's is the connection GET /codex/:id opened; a net-socket sheet's is a
// browser reporting what it saw of the socket; a net-hook sheet's run is
// the delivery it was sent, and every delivery that reached the table landed,
// since a refused one is never stored. Both name `s` and `n`, and RUN_OF is
// spliced into freshness() three times -- the count subquery and both laterals
// -- and into /status twice, so it lives here rather than as five hand-copied
// copies, which is exactly how POLL_OK and ALERT_OK came to live here. The
// net-http arm reads NET_METHODS and not 'GET': a feed polled with POST wrote
// rows RUN_OF matched none of, so it read as never-run in freshness and could
// not fail /status while it was dead. A signed delivery to a net-http sheet is a
// POST too, and only a delivery's meta carries `scheme`.
//
// Searched rather than `case s.type when`, because a codex type is a prefix
// (codex-db, codex-scrapsheets) and not one string to compare against. A codex
// run is graded by POLL_OK: it records the same `meta.status` a poll does, so
// grading it by a second predicate spelling the same rule is how the two copies
// this pair exists to prevent get made.
const RUN_OF = () =>
  sql`case when s.type = 'alert' then n.method = 'ALERT'
           when s.type = 'net-http' then n.method = any(${NET_METHODS as unknown as string[]}) and n.meta->>'scheme' is null
           when s.type like 'codex-%' then n.method = 'CODEX'
           when s.type = 'net-socket' then n.method = 'SOCKET'
           else true end`;
const RUN_OK = () =>
  sql`case when s.type = 'alert' then (${ALERT_OK()})
           when s.type = 'net-http' or s.type = 'net-socket' or s.type like 'codex-%' then (${POLL_OK()})
           else true end`;

// Whether the owner of a net-http or alert sheet has switched it off. It lives
// here for the reason the predicates above do: GET /status and
// library:freshness both ask it, and a paused sheet writes no run, so this is
// the one fact about a run that cannot be recorded beside one.
//
// Answers true, false, or null when the document did not answer -- and the two
// callers read that null differently, on purpose. freshness() reports the
// unknown as unknown, because naming the sheet is its job. status() grades it
// as running, because an unreadable document must never excuse a dead feed.
//
// The wait is raced from outside find() rather than through find's own
// { signal }: an aborted find caches a failed progress that a later find can
// subscribe to after the terminal notification and never settle. automerge's
// own handle timeout is 60 seconds, so without a shorter wait one unreachable
// document holds GET /status for a minute. `deno task status` gives up on the
// endpoint at 0.8 s and grades that as a failed probe. The timer is cleared in a finally or Deno's op sanitizer reports it as a
// leaked timer in every test that reaches this.
const pauseSwitch = async (sheet_id: string, deadline: number): Promise<boolean | null> => {
  let timer: ReturnType<typeof setTimeout> | undefined;
  const config = await Promise.race([
    automerge.find<{ data: [{ paused?: boolean } | null] }>(sheet_id.split(":")[1] as AnyDocumentId)
      .then((hand) => hand.doc()?.data?.[0]),
    new Promise<undefined>((done) => {
      timer = setTimeout(() => done(undefined), Math.max(0, deadline - Date.now()));
    }),
  ]).catch(() => undefined).finally(() => clearTimeout(timer));
  // The same truthiness the two pollers read the field with, so this read and
  // the thing it reports on cannot say different things about one document:
  // `paused: "yes"` stops the poller, and a strict === true here called it
  // running.
  //
  // Checked against both, not just the timeout's undefined: only a viewer's
  // changes are refused at the sync socket, so an editor can write data[0]
  // itself away to null, and a document that loaded is not a document that
  // answered. `null.paused` throws, and an uncaught throw here is the one
  // path through liveness() and status() that was never wrapped in a catch --
  // this endpoint is the alarm, so that throw was a 500 standing in for the
  // outage this check exists to name.
  return config === undefined || config === null ? null : !!config.paused;
};

const STATUS_AGO = [0, 3600, 86400];

// The numbers each condition's sentence quotes. They are read into the sentence
// rather than typed into it twice, so a changed limit cannot leave a sentence
// claiming the old one. DB_BYTES_CAP bounds this database's share of pc's
// disk, and HEAP_BYTES_CAP sits under the `scrapsheets` unit's MemoryMax in
// /etc/nixos/flake.nix: both live outside this code, which is why they are
// written down rather than derived.
// 250, not 100: at 100 a hosted database's network jitter alone failed one run
// in four. On pc's socket a select 1 is under a millisecond, so 250 means the
// database is degraded -- a saturated pool, a query queue -- not a slow packet.
const LATENCY_MS = 250;
const REFUSALS_MAX = 20;
// One open report fails the grade; this many is total failure.
const REPORTS_OPEN_MAX = 10;
// One account at a quota fails the grade; this many hits is total failure.
const QUOTAS_HIT_MAX = 10;
export const POLL_STALE_S = 7200;
// Three jobs, one number. It is the `limit` each of the two overdue lists is
// read under; it caps the documents a walk opens, per list rather than per
// call, so one status() answers at most twice it and the deadline below is what
// bounds the pair; and it is the bar the condition below grades against -- so
// the switch that quiets the two liveness conditions cannot quiet them without
// end: pausing sheets walks this grade down the whole way to the cap, and past
// the cap the liveness conditions stop asking about the switch at all and grade
// from the worst sheet.
export const OVERDUE_MAX = 10;
// The wait a document gets before it counts as no answer: the whole of one
// status() call's walk, and one row's own budget in freshness(), where a page
// of rows is already bounded by the page it was asked for.
const PAUSE_LOOKUP_MS = 5_000;
// REVIEW: No usage conditions (a sheet made, a signup, a signup who made a sheet, a payment, a non-operator audit row).
// With no traffic each scored 0 and held the status red every day, so a real outage hid in it. Alternative: keep them.
// It keeps a goal visible, at the cost of a report that is never green. Restore from git when real users arrive.
const DB_BYTES_CAP = 4_000_000_000;
const HEAP_BYTES_CAP = 512_000_000;

// Floor, not round: a condition half a percent short of its own bar would
// otherwise report exactly 1.0 and pass. A grade that will not compute is a
// broken check, and a broken check that answers "fine" is worse than no check.
const grade = (condition: string, n: number): number => {
  const value = Math.floor(Number(n) * 100) / 100;
  if (!Number.isFinite(value)) {
    throw new Error(explain(`The status condition "${condition}" did not grade to a number.`, {
      Received: show(n),
      Expected: "a finite grade, where 1.0 is the minimum pass",
      Source: "status()",
      Fix: "check the SQL alias this condition reads; a renamed column grades as undefined",
    }));
  }
  return value;
};

export const status = async (): Promise<Record<string, Record<string, number>>> => {
  // A round trip, not a workload: timing the aggregates below would grade the
  // heaviest statement in the file as "a query".
  //
  // The first one is thrown away: a pool that has just started pays connection
  // setup and auth on it. Timing that graded how cold the caller was, not how
  // fast the database answers. Connection setup is a different failure mode,
  // and the endpoint timing out is where it already shows.
  await sql`select 1`;
  const started = Date.now();
  await sql`select 1`;
  const dbMs = Date.now() - started;

  // One round trip per shape: the historical conditions are the same SQL
  // evaluated at three instants, so the offsets are a join rather than three
  // queries.
  //
  // Every cast out of jsonb is guarded, because a single row this code did not
  // write would otherwise take the whole endpoint to 500 -- and an uptime
  // checker cannot tell that from a dead server. `substring(x from
  // '^[0-9]{1,9}$')` answers null rather than raising, and `is json` sits in
  // the where clause, which an aggregate's filter is evaluated after.
  //
  // Nine digits, not `+`: shape is not magnitude, and `'99999999999999999999'`
  // is all digits and still out of range for an int. That took this endpoint to
  // 500 on one row nobody here wrote, which is the exact failure this guard is
  // for -- and this endpoint is the alarm.
  const overTime = await sql`
    with at as (select seconds, now() - make_interval(secs => seconds) as t
                from unnest(${STATUS_AGO}::int[]) as seconds)
    select
      at.seconds,
      -- Each row stands for itself plus whatever logFailure folded into it, or
      -- suppression would turn "how many requests failed" into "how many
      -- minutes did failures span", and any burst inside REFUSALS_MAX minutes
      -- would pass at any volume.
      1.0 / (1 + (
        select coalesce(sum(1 + coalesce(substring(n.meta->>'folded' from '^[0-9]{1,9}$')::int, 0)), 0) from net n
        where n.sheet_id = ${ERROR_SHEET}
          and n.created_at > at.t - interval '1 hour' and n.created_at <= at.t
          and substring(n.meta->>'status' from '^[0-9]{1,9}$')::int >= 500
      )) as no_5xx,
      ${REFUSALS_MAX}::numeric / greatest(1, (
        select coalesce(sum(1 + coalesce(substring(n.meta->>'folded' from '^[0-9]{1,9}$')::int, 0)), 0) from net n
        where n.sheet_id = ${ERROR_SHEET}
          and n.created_at > at.t - interval '1 hour' and n.created_at <= at.t
          and substring(n.meta->>'status' from '^[0-9]{1,9}$')::int = 401
          and n.meta->>'path' like '/net/%'
      )) as refusals,
      (select case when count(*) = 0 then 1
                   else count(*) filter (where ${POLL_OK()})::numeric / count(*) end
       from net n inner join sheet s using (sheet_id)
       where s.type = 'net-http' and (${RUN_OF()})
         and n.created_at > at.t - interval '1 hour' and n.created_at <= at.t) as polls_ok,
      (select case when count(*) = 0 then 1
                   else count(*) filter (where ${ALERT_OK()})::numeric / count(*) end
       from net n
       where n.method = 'ALERT' and n.body is json
         and n.created_at > at.t - interval '1 day' and n.created_at <= at.t) as alerts_delivered
    from at
  `;

  // Current state, with no history to read it against: how stale the feeds are,
  // how full the disk is, whether the seed is intact.
  //
  // The two liveness grades are spelled once, as a CTE each, because three
  // things read them: the floor the condition falls back to, the list of
  // sheets that are actually failing, and the count of those. Written as three
  // scalar subqueries the per-sheet grade would be copied three times, which is
  // how POLL_OK and RUN_OF came to live in one place. Still one round trip,
  // healthy or not.
  const [live] = await sql`
    -- Each feed against the longer of POLL_STALE_S and twice the interval its
    -- newest poll recorded. greatest() skips a null, so a row written before
    -- polls recorded one is graded against POLL_STALE_S alone.
    with feeds as (
      select sheet_id,
             greatest(${POLL_STALE_S}, 2 * interval_s)::numeric
               / greatest(1, extract(epoch from (now() - last))) as fresh
      from (select s.sheet_id, max(n.created_at) as last,
                   (array_agg(case when n.meta->>'interval' ~ '^[0-9]{1,9}$' then (n.meta->>'interval')::bigint end
                              order by n.created_at desc))[1] as interval_s
            from sheet s inner join net n using (sheet_id)
            where s.type = 'net-http' and (${RUN_OF()}) group by s.sheet_id) polls
    ),
    -- Each alert against its own interval, taken off its newest run rather
    -- than an automerge document. Twice, not once: one missed tick is a slow
    -- poll, two in a row is a poller that stopped.
    --
    -- A left join, so an alert that has never run at all is graded from the
    -- moment it was created. An inner join would have excluded exactly the
    -- failure this condition is for -- a poller that never fired once, on a
    -- cold isolate -- and an empty set grades as a pass. The 3600 an
    -- interval-less run falls back to is pollAlertOnce's own default, so a
    -- sheet that never said otherwise is graded against what it would use.
    alerts as (
      select sheet_id,
             (2 * interval_s)::numeric / greatest(1, extract(epoch from (now() - last))) as fresh
      from (select s.sheet_id, coalesce(max(n.created_at), s.created_at) as last,
                   coalesce(
                     (array_agg(substring(n.meta->>'interval' from '^[0-9]{1,9}$')::int
                                order by n.created_at desc))[1], 3600) as interval_s
            from sheet s left join net n on n.sheet_id = s.sheet_id and n.method = 'ALERT'
            where s.type = 'alert' group by s.sheet_id, s.created_at) runs
    ),
    lives as (select sheet_id, fresh from feeds union all select sheet_id, fresh from alerts)
    select
      -- The floor a liveness condition lands on when every sheet below 1.0
      -- turns out to be paused: the minimum among the ones that are not
      -- failing, which is 1.0 or better by construction, and 1.0 when there is
      -- no sheet of that kind at all.
      coalesce((select min(fresh) filter (where fresh >= 1) from feeds), 1) as polls_floor,
      coalesce((select min(fresh) filter (where fresh >= 1) from alerts), 1) as alerts_floor,
      -- The sheets that are actually failing, worst first, one past the cap so
      -- liveness() can tell "at the cap" from "past it". fresh is cast to
      -- float8 inside the object so what comes back is a JS number and not a
      -- numeric's text.
      (select coalesce(jsonb_agg(jsonb_build_object('sheet_id', sheet_id, 'fresh', fresh::float8)
                                 order by fresh, sheet_id), '[]'::jsonb)
       from (select sheet_id, fresh from feeds where fresh < 1
             order by fresh, sheet_id limit ${OVERDUE_MAX + 1}) b) as polls_behind,
      (select coalesce(jsonb_agg(jsonb_build_object('sheet_id', sheet_id, 'fresh', fresh::float8)
                                 order by fresh, sheet_id), '[]'::jsonb)
       from (select sheet_id, fresh from alerts where fresh < 1
             order by fresh, sheet_id limit ${OVERDUE_MAX + 1}) b) as alerts_behind,
      (select count(*) from lives where fresh < 1) as overdue,
      ${NET_KEEP}::numeric / greatest(1, coalesce(
        (select max(c) from (select count(*) as c from net group by sheet_id) logs), 0)) as log_capped,
      ${DB_BYTES_CAP}::numeric / greatest(1, pg_database_size(current_database())) as db_size,
      (select count(*) from sheet where doc_id like 'dataset-%')::numeric / ${SEEDED.length} as datasets_present,
      1 - least(${REPORTS_OPEN_MAX}, (select count(*) from net n
        where n.sheet_id = ${REPORT_SHEET} and n.meta->>'status' = 'open'))::numeric / ${REPORTS_OPEN_MAX} as reports_reviewed,
      -- The quotas that change what an account keeps or sends: a sheet or a
      -- row past the cap is a 413 on the error log, and an email past the day's
      -- is the alert run's own delivery line. A 429 is shed and never logged,
      -- so the request and sheet budgets are not here, by design.
      1 - least(${QUOTAS_HIT_MAX}, (
        select count(*) from net n
        where n.sheet_id = ${ERROR_SHEET} and n.created_at > now() - interval '1 day'
          and n.meta->>'status' = '413' and n.body like '%quota%'
      ) + (
        select count(*) from net n inner join sheet s using (sheet_id)
        where s.type = 'alert' and n.method = 'ALERT' and n.created_at > now() - interval '1 day'
          and (case when n.body is json then n.body::jsonb end)->>'delivery' like '%quota%'
      ))::numeric / ${QUOTAS_HIT_MAX} as quotas_hit,
      (select case when count(*) = 0 then 1
                   else count(*) filter (where status between 200 and 299)::numeric / count(*) end
       from webhook where delivered_at > now() - interval '1 day' or failures >= ${WEBHOOK_FAILS_MAX}) as webhooks_ok
  `;

  const byAgo = (
    condition: string,
    pick: (row: Record<string, number>) => number,
  ): [string, Record<string, number>] => [
    condition,
    Object.fromEntries(
      overTime.map((row: Record<string, number>) => [String(row.seconds), grade(condition, pick(row))]),
    ),
  ];
  const now = (condition: string, n: number): [string, Record<string, number>] => [condition, {
    "0": grade(condition, n),
  }];

  // A liveness condition, with the sheets their owners switched off taken out
  // of it. `paused` lives only in the automerge document, so the only way to
  // read it is to open one -- and both conditions are a min over per-sheet
  // grades, so a sheet at or above 1.0 cannot change the answer. Only the
  // overdue ones are walked, worst first, stopping at the first that is not
  // paused: that sheet is the minimum. A healthy account opens nothing, and a
  // real outage worse than every paused sheet opens one.
  //
  // Past OVERDUE_MAX it opens nothing either and grades from the worst sheet:
  // pausing is somebody's own switch up to the cap and an outage past it.
  //
  // It never throws, which is a deliberate reading of "crash loudly" and not an
  // omission here: this endpoint is the alarm, a bad() would answer 500 where
  // the alarm answers 503, and an uptime checker cannot tell a 500 from a dead
  // server. A document that will not open grades as running.
  //
  // The walk is bounded twice, by the SQL limit that built the list and by one
  // deadline shared across both conditions.
  const lookupBy = Date.now() + PAUSE_LOOKUP_MS;
  const liveness = async (
    condition: string,
    floor: number,
    behind: { sheet_id: string; fresh: number }[],
  ): Promise<[string, Record<string, number>]> => {
    if (behind.length > OVERDUE_MAX) return now(condition, behind[0].fresh);
    for (const sheet of behind) {
      if (Date.now() > lookupBy) return now(condition, sheet.fresh);
      if ((await pauseSwitch(sheet.sheet_id, lookupBy)) !== true) return now(condition, sheet.fresh);
    }
    return now(condition, floor);
  };

  return Object.fromEntries([
    now(`The database answers a query in under ${LATENCY_MS}ms.`, LATENCY_MS / Math.max(1, dbMs)),
    byAgo("No request failed with a 5xx in the past hour.", (r) => r.no_5xx),
    // Deliveries refused, not requests rejected: a scanner walking unknown
    // paths would otherwise hold this red with nothing broken, and an alarm
    // anyone can trigger is an alarm that gets muted. A 401 on /net/ is a real
    // sender that cannot sign -- usually a rotation nobody finished.
    byAgo(`No more than ${REFUSALS_MAX} deliveries were refused in the past hour.`, (r) => r.refusals),
    now("Every failure is reaching the error log.", 1 / (1 + logWriteFailures)),
    byAgo("Every net-http poll in the past hour returned 2xx in the shape the feed had before.", (r) => r.polls_ok),
    await liveness(
      `Every net-http sheet that has ever polled and is not paused did so within twice its own interval, or within ${
        POLL_STALE_S / 3600
      } hours if that is longer.`,
      live.polls_floor,
      live.polls_behind,
    ),
    byAgo("Every alert run in the past day either delivered or had nothing to deliver.", (r) => r.alerts_delivered),
    await liveness(
      "Every alert sheet that is not paused ran within twice its own interval.",
      live.alerts_floor,
      live.alerts_behind,
    ),
    now(
      `No more than ${OVERDUE_MAX} net-http or alert sheets are overdue, paused ones included.`,
      OVERDUE_MAX / Math.max(1, Number(live.overdue)),
    ),
    now("No sheet's net log has grown past its retention cap.", live.log_capped),
    now(`The database is under ${DB_BYTES_CAP / 1e9} GB.`, live.db_size),
    now(`The server heap is under ${HEAP_BYTES_CAP / 1e6} MB.`, HEAP_BYTES_CAP / Deno.memoryUsage().heapUsed),
    now("Every seeded dataset is still in the shop.", live.datasets_present),
    now("No shop report is waiting for review.", live.reports_reviewed),
    now("No account hit a quota in the past day.", live.quotas_hit),
    now("Every webhook's last delivery in the past day was accepted.", live.webhooks_ok),
  ]);
};

// Public, because an uptime check carries no bearer token. It answers grades and
// no rows -- no ids, no names, no addresses -- though a grade is a ratio against
// a limit named in this file, so a reader can invert one back to the count it
// came from. 503 rather than 200 when any condition is below 1.0 now, so a
// checker that reads only the status line still learns the answer, and
// `deno task status` reads exactly that rather than deciding again.
// NOTE: The answer is the grades of the last minute. Alternative: grade each request. After a quiet hour Postgres reads
// what status() asks for from a busy disk, which took 2 s. The check gives 0.8 s, so it was red with nothing broken.
// Grades that three ticks in a row did not renew are dropped, and the request grades for itself.
const GRADE_MS = 60_000;
let graded: { grades: Awaited<ReturnType<typeof status>>; at: number } | undefined;
export const keepGrades = (grades: Awaited<ReturnType<typeof status>>, at: number) => graded = { grades, at };
app.get("/status", async (c) => {
  const grades = graded && Date.now() - graded.at < 3 * GRADE_MS ? graded.grades : await status();
  const failing = Object.values(grades).filter((series) => !(series["0"] >= 1));
  return c.json(grades, failing.length ? 503 : 200);
});

app.post("/signup", async (c) => {
  const { email } = c.req.query();
  if (!/^[^\s@]+@[^\s@]+$/.test(email ?? "")) {
    bad(400, `Signing up takes an email address.`, {
      Expected: "?email=you@example.com",
      Received: show(email ?? null),
      Source: "the email query parameter",
      Fix: "send the address the account is for",
    });
  }
  await sendVerificationEmail(email);
  return c.json(null, 200);
});

app.post("/signup/:token{.+}", async (c) => {
  const token = c.req.param("token");
  const { email, password } = await credentials(c);
  const [ts, _hash] = token.split(":");
  const epoch = parseInt(ts);
  if (Date.now() / 1000 - epoch > 86400) return c.json(null, 401);
  if (token !== (await createToken(email, new Date(epoch * 1000))))
    return c.json(null, 401);
  await sql`
    insert into usr ${sql({ email, password: await hashPassword(password) })}
    on conflict (email) do update set password = excluded.password
  `;
  return c.json(null, 200);
});

/** The one body POST /login and POST /signup/:token take. A boolean where
 * the email goes reached Postgres declared boolean and answered 500, from a
 * caller with no account at all. */
const credentials = async (c: Context): Promise<{ email: string; password: string }> => {
  const { email, password } = await jsonBody(c);
  if (typeof email !== "string" || !email || typeof password !== "string" || !password) {
    bad(400, "Signing in takes an email and a password.", {
      Received: `email ${show(email)}, password ${typeof password === "string" ? "a string" : show(password)}`,
      Expected: '{"email": "you@example.com", "password": "..."}',
      Source: "the request body",
      Fix: "send both as strings",
    });
  }
  return { email, password };
};

app.post("/login", async (c) => {
  const { email, password } = await credentials(c);
  const [usr] = await sql`select usr_id, password from usr where email = ${email}`;
  if (!usr || !(await verifyPassword(password, usr.password))) return c.json(null, 401);
  return c.json(
    { data: { usr_id: usr.usr_id, jwt: await createJwt(usr.usr_id) } },
    200,
  );
});

const stripeCall = async <T>(what: string, run: () => Promise<T>): Promise<T> => {
  try {
    return await run();
  } catch (err) {
    if (err instanceof HTTPException) throw err;
    bad(502, `Stripe did not answer.`, {
      Expected: `Stripe to ${what}`,
      Received: reason(err),
      Source: "api.stripe.com",
      Fix: "check STRIPE_SECRET_KEY and that api.stripe.com is reachable",
    });
  }
};

const fulfillPurchase = async (
  tx: Sql,
  {
    usr_id,
    sell_id,
    amount,
    stripe_session_id,
    stripe_payment_intent_id,
  }: {
    usr_id: string;
    sell_id: string;
    amount: number;
    stripe_session_id: string | null;
    stripe_payment_intent_id: string | null;
  },
): Promise<string> => {
  // A paid Checkout Session is a contract: deliver even if the seller unsold
  // after the buyer paid. $0 buys still require a live listing.
  const live = stripe_session_id ? sql`` : sql`and sell_price >= 0`;
  const [sheet] = await tx`select * from sheet where sell_id = ${sell_id} ${live}`;
  if (!sheet) {
    bad(404, `No shop listing with that sell_id.`, {
      Expected: `a live listing with sell_id ${sell_id}`,
      Received: "no row",
      Source: "the sheet table, where a listing is a row with a sell_id",
      Fix: "the listing may have been taken down; re-read GET /shop",
    });
  }
  if (stripe_session_id) {
    await tx`
      insert into payment (buyer_id, seller_id, sell_id, amount, stripe_session_id, stripe_payment_intent_id)
      values (
        ${usr_id}, ${sheet.created_by}, ${sell_id}, ${amount}, ${stripe_session_id}, ${stripe_payment_intent_id}
      )
      on conflict (stripe_session_id) do nothing
    `;
    const [pay] = await tx`select sheet_id from payment where stripe_session_id = ${stripe_session_id} for update`;
    if (pay?.sheet_id) return pay.sheet_id;
  }
  if (!sheet.sell_type) {
    bad(400, `That listing does not say what it sells.`, {
      Expected: `a sell_type on listing ${sell_id}`,
      Received: "null",
      Source: "the sheet row behind this listing",
      Fix: "only templates and live sheets can be sold; the seller must re-list it",
    });
  }
  // On the transaction's own connection: the test database has one, and a
  // query on the pool while the transaction holds it waits forever.
  // A paid buyer was checked before the Checkout Session: refusing here would keep the money.
  if (!stripe_session_id) await assertSheetsQuota(usr_id, tx);
  const row_0 = sheet.type === "template" ? sheet.row_0.data : [];
  const doc_id = sheet.sell_type.startsWith("codex-")
    ? Math.random().toString().slice(2)
    : automerge.create({ type: sheet.sell_type, data: row_0 }).documentId;
  const [bought] = await tx`
    with buy as (
      insert into sheet (created_by, type, doc_id, name, buy_id, buy_price, row_0)
      select ${usr_id}, sell_type, ${doc_id}, name, sell_id, ${amount}, ${row_0}
      from sheet where sell_id = ${sell_id} ${live}
      returning sheet_id, created_by
    ), buy_usr as (
      insert into sheet_usr (sheet_id, usr_id, role) select sheet_id, created_by, 'owner' from buy
    )
    select sheet_id from buy
  `;
  if (!bought?.sheet_id) {
    bad(403, `That listing is not yours to buy.`, {
      Expected: `listing ${sell_id} to be purchasable by usr ${usr_id}`,
      Received: "no row",
      Source: "the insert selects from sheet where sell_id matches and the listing is live",
      Fix: "the listing was taken down, or you already own it, or you are its seller",
    });
  }
  const { sheet_id } = bought;
  if (stripe_session_id) {
    await tx`
      update payment set sheet_id = ${sheet_id}, stripe_payment_intent_id = ${stripe_payment_intent_id}
      where stripe_session_id = ${stripe_session_id} and sheet_id is null
    `;
  } else {
    await tx`
      insert into payment (buyer_id, seller_id, sell_id, sheet_id, amount, stripe_session_id, stripe_payment_intent_id)
      values (${usr_id}, ${sheet.created_by}, ${sell_id}, ${sheet_id}, ${amount}, null, null)
    `;
  }
  return sheet_id;
};

app.post("/stripe", async (c) => {
  const secret = Deno.env.get("STRIPE_WEBHOOK_SECRET");
  if (!secret) {
    bad(500, `This server cannot verify a Stripe webhook.`, {
      Expected: "STRIPE_WEBHOOK_SECRET, a Stripe webhook signing secret starting with whsec_",
      Received: "nothing",
      Source: "the process environment",
      Fix: "set STRIPE_WEBHOOK_SECRET in the environment and restart",
    });
  }
  const sig = c.req.header("stripe-signature");
  if (!sig) {
    bad(400, `This delivery is not signed.`, {
      Expected: "a stripe-signature header",
      Received: "none",
      Source: "the request headers",
      Fix: "Stripe signs every webhook; configure the endpoint and STRIPE_WEBHOOK_SECRET",
    });
  }
  const raw = await c.req.text();
  let event: Stripe.Event;
  try {
    event = await Stripe.webhooks.constructEventAsync(raw, sig, secret);
  } catch (err) {
    bad(400, `That stripe-signature does not verify.`, {
      Expected: "a stripe-signature matching STRIPE_WEBHOOK_SECRET",
      Received: reason(err),
      Source: "the raw request body, as sent",
      Fix: "check STRIPE_WEBHOOK_SECRET and that the raw body is not parsed before verification",
    });
  }
  if (event.type !== "checkout.session.completed") return c.json(null, 200);
  const session = event.data.object;
  if (session.payment_status !== "paid") return c.json(null, 200);
  if (typeof session.id !== "string" || !session.id) {
    bad(400, `That event carries no Checkout Session id.`, {
      Expected: "a checkout.session id",
      Received: show(session.id),
      Source: "the Stripe event body",
      Fix: "create the session through POST /buy/:id",
    });
  }
  const usr_id = session.metadata?.usr_id;
  const sell_id = session.metadata?.sell_id;
  if (!usr_id || !sell_id) {
    bad(400, `That Checkout Session says nothing about what was bought.`, {
      Expected: "metadata.usr_id and metadata.sell_id",
      Received: show(session.metadata),
      Source: "the Checkout Session's metadata",
      Fix: "create the session through POST /buy/:id",
    });
  }
  const [buyer] = await sql`select usr_id from usr where usr_id::text = ${usr_id}`;
  if (!buyer) {
    bad(400, `That Checkout Session names no buyer this server knows.`, {
      Expected: "metadata.usr_id to be a usr",
      Received: show(usr_id),
      Source: "the usr table",
      Fix: "create the session through POST /buy/:id",
    });
  }
  const amount_total = session.amount_total;
  if (typeof amount_total !== "number" || !Number.isInteger(amount_total) || amount_total < 1) {
    bad(400, `That Checkout Session names no amount.`, {
      Expected: "amount_total, a whole number of cents above zero",
      Received: show(amount_total),
      Source: "the Checkout Session",
      Fix: "the session must be a paid Checkout Session",
    });
  }
  const payment_intent = session.payment_intent;
  const sheet_id = await sql.begin((tx: Sql) =>
    fulfillPurchase(tx, {
      usr_id: String(buyer.usr_id),
      sell_id,
      amount: amount_total / 100,
      stripe_session_id: session.id,
      stripe_payment_intent_id: typeof payment_intent === "string" ? payment_intent : payment_intent?.id ?? null,
    })
  );
  invalidateSync(sheet_id.split(":")[1]);
  return c.json({ data: sheet_id }, 200);
});

app.get("/shop", async (c) => {
  const { limit, offset, ...qs } = c.req.query();
  // Two numbers with a dash between. Anything else reached Postgres as a cast
  // of "undefined" or of a word, and answered 500.
  const range = qs.sell_price === undefined ? null : qs.sell_price.match(/^(\d+(?:\.\d+)?)-(\d+(?:\.\d+)?)$/);
  if (qs.sell_price !== undefined && !range) {
    bad(400, "A price range is two numbers with a dash between.", {
      Received: show(qs.sell_price),
      Expected: "min-max, such as 0-20",
      Source: "the sell_price query parameter",
      Fix: "send ?sell_price=0-20",
    });
  }
  return page(c)(
    await cselect({
      cols: [
        { name: "name", type: "text", key: "name" },
        { name: "price", type: "usd", key: "sell_price" },
        { name: "license", type: "text", key: "license" },
        // The two facets the shop is browsed by. They are columns rather than a
        // second filter UI: the column panel is what filters a table here, and
        // the page asks for the whole catalogue so it filters over all of it.
        { name: "type", type: "text", key: "sell_type" },
        { name: "tags", type: "text", key: "tags" },
        { name: "", type: "create", key: "row_0" },
      ],
      select: sql`select created_at, sell_id, sell_type, sell_price, license, name, tags, row_0`,
      from: sql`from sheet s`,
      where: [
        sql`sell_price >= 0`,
        sql`sell_type is not null`,
        qs.name && sql`name ilike ${qs.name + "%"}`,
        qs.sell_type && sql`sell_type = ${qs.sell_type}`,
        qs.tags && sql`${qs.tags}::text = any(tags)`,
        range && sql`sell_price between ${range[1]}::numeric and ${range[2]}::numeric`,
      ],
      // name is not unique, so it cannot decide the order on its own.
      order: sql`order by name, sell_id`,
      limit,
      offset,
    }),
  );
});

// How far a delivery's signed timestamp may sit from ours. It is replay
// protection only in the crude sense -- a delivery id dedupe is a separate item
// -- but it bounds how long a captured request stays usable.
const HOOK_SKEW = 300;

// Rows kept per sheet. Everything that writes to `net` trims behind itself, so
// a webhook that fires every second cannot fill the disk. It is a cap on the
// log, not on the data: a sheet that must keep everything should write to a
// table, which is never trimmed.
export const NET_KEEP = 1_000;
const QUERY_LOG_BYTES_MAX = 64 * BODY_CAP; // a loaded body costs a few times its bytes in heap

// Deletes the rows past the cap for one sheet. By created_at first: a repeat
// moves an older row to now and keeps its net_id.
export const trimNet = async (sheet_id: string): Promise<void> => {
  await sql`
    delete from net
    where sheet_id = ${sheet_id}
      and net_id not in (
        select net_id from net where sheet_id = ${sheet_id} order by created_at desc, net_id desc limit ${NET_KEEP}
      )
  `.catch((err: unknown) => console.error(`net retention ${sheet_id}:`, err));
};

// --- delivery signatures
//
// Ours is one scheme and every provider signs its own way, so a sheet's stored
// secrets decide which verifier runs. Never the request: a header the sender
// chose must not be able to pick the check it is measured against, or a spoofed
// stripe-signature would select the verifier for a secret nobody set.
const HOOK_HEADERS: Record<string, string> = {
  "hook": "scrapsheets-signature",
  "hook:stripe": "stripe-signature",
  "hook:github": "x-hub-signature-256",
  "hook:shopify": "x-shopify-hmac-sha256",
};

// Current and previous, tried in that order. Two is what a rollover needs and
// one more than that is a secret nobody meant to leave working.
const SECRET_KEEP = 2;

type HookKey = { value: string; at: string };

/** Which scheme this sheet is signed with, and the keys a delivery may carry,
 * newest first.
 *
 * The derived key rides along as the implicit previous one until a second
 * rotation retires it. Without that, storing a sheet's first secret would drop
 * every sender still using the derived one at the instant it was written --
 * which is the missed delivery the rollover exists to avoid. */
const hookKeys = async (sheet_id: string): Promise<{ name: string; keys: HookKey[] }> => {
  const rows = await sql`
    select name, value_encrypted, created_at from secret
    where sheet_id = ${sheet_id} and (name = 'hook' or name like 'hook:%')
    order by created_at desc, secret_id desc
  `;
  const names: string[] = [...new Set<string>(rows.map((row: { name: string }) => String(row.name)))];
  if (names.length > 1) {
    // POST /library/:id/secret refuses the second one, so reaching here means
    // the table was written around the route. Guessing which scheme was meant
    // is the one thing this must not do.
    bad(500, `Sheet ${sheet_id} is configured for more than one signing scheme.`, {
      Received: `secrets named ${names.sort().join(", ")}`,
      Expected: "at most one of " + Object.keys(HOOK_HEADERS).join(", "),
      Source: "the secret table",
      Fix: `delete the ones that do not apply with DELETE /library/${sheet_id}/secret`,
    });
  }
  const name = names[0] ?? "hook";
  if (!HOOK_HEADERS[name]) {
    bad(500, `Sheet ${sheet_id} names a signing scheme this server does not know.`, {
      Received: `a secret named ${JSON.stringify(name)}`,
      Expected: Object.keys(HOOK_HEADERS).join(", "),
      Source: "the secret table",
      Fix: `delete it with DELETE /library/${sheet_id}/secret`,
    });
  }
  const keys: HookKey[] = [];
  for (const row of rows.slice(0, SECRET_KEEP)) {
    keys.push({
      value: await decrypt(`${name} secret`, String(row.value_encrypted)),
      at: new Date(row.created_at as string).toISOString(),
    });
  }
  if (name === "hook" && keys.length < SECRET_KEEP) keys.push({ value: await hookSecret(sheet_id), at: "derived" });
  return { name, keys };
};

// bad(401) under a name that says which refusal it is. None of these prints the
// secret or the expected digest: a rejection that does is a signing oracle. Each
// names its own check, because "401" tells a sender nothing about which half of
// the handshake it got wrong.
const unsigned: (message: string, fields: Fields) => never = (message, fields) => bad(401, message, fields);

const skewed = (sheet_id: string, sent: number): void => {
  const nowSec = Math.floor(Date.now() / 1000);
  if (Math.abs(nowSec - sent) > HOOK_SKEW) {
    unsigned(`The signature on this delivery to ${sheet_id} is outside the replay window.`, {
      Received: `t=${sent}, which is ${Math.abs(nowSec - sent)} seconds ${sent < nowSec ? "old" : "in the future"}`,
      Expected: `a t within ${HOOK_SKEW} seconds of ${nowSec}, this server's clock`,
      Source: "the t field of the signature header",
      Fix: "sign with the current time rather than a stored header, and check the sender's clock",
    });
  }
};

/** Checks one delivery against the sheet's own scheme and its own keys, and
 * answers which scheme and which key said yes -- both of which ride the row, so
 * "is anyone still sending the old secret" is a query rather than a guess, and
 * a rollover has a visible end. */
const verifyDelivery = async (
  c: Context,
  sheet_id: string,
  raw: Uint8Array<ArrayBuffer>,
  size: number,
  heard: string,
): Promise<{ scheme: string; secret_at: string; sig: string }> => {
  const { name, keys } = await hookKeys(sheet_id);
  const provider = name.slice("hook:".length);
  const header = HOOK_HEADERS[name];
  const url = new URL(c.req.url);
  const target = url.pathname + url.search;
  const signature = c.req.header(header);
  if (!signature) {
    unsigned(`This delivery to ${sheet_id} is not signed.`, {
      Received: `headers ${heard}`,
      Expected: name === "hook"
        ? "a scrapsheets-signature header, formatted t=<unix seconds>,v2=<64 lowercase hex characters>"
        : `a ${header} header, which is what ${provider} signs with`,
      Source: `the request headers, checked against this sheet's ${name} secret`,
      Fix: name === "hook"
        ? `read this sheet's signing secret with GET /library/${sheet_id}/hook, then sign ` +
          `"<t>\\n<path and query>\\n<body>" with HMAC-SHA256`
        : `send this delivery from ${provider}, or delete the ${name} secret to use scrapsheets' own scheme`,
    });
  }

  if (name === "hook") {
    // Lowercase only. parseInt is case-insensitive, so an upper-cased digest
    // verifies against the same secret while reading as a different string --
    // and the uniqueness that refuses a replay is over the header as sent, so
    // every one of the 2^64 case variants of one captured signature was a free
    // replay. A hex digest has one canonical spelling; this is where it is
    // required.
    //
    // v1 is still accepted: it is what every sender writing against the old
    // readme implements, and refusing it would be the missed delivery this
    // whole section exists to avoid. It signs the body alone, so it keeps the
    // old identity semantics -- no worse than before, and meta.scheme is how
    // you find out who is still on it.
    const parts = signature.match(/^t=(\d{1,10}),(v1|v2)=([0-9a-f]{64})$/);
    if (!parts) {
      unsigned(`The signature on this delivery to ${sheet_id} is malformed.`, {
        Received: show(signature),
        Expected: "t=<unix seconds>,v2=<64 lowercase hex characters>, in that order, with no spaces",
        Source: "the scrapsheets-signature header",
        Fix: 'build it as `t=$(date +%s),v2=$(printf "%s\\n%s\\n%s" "$t" "$path" "$body" | openssl dgst -sha256 ' +
          `-hmac "$secret" -r | cut -d' ' -f1)\``,
      });
    }
    const t = parts[1];
    // The regex above admits v1 and v2 and nothing else, which is what makes
    // this narrowing total rather than a default.
    const scheme = parts[2] as "v1" | "v2";
    const digest = parts[3];
    skewed(sheet_id, Number(t));
    for (const key of keys) {
      if (await hookVerify(key.value, hookMessage(scheme, t, target, raw), digest))
        return { scheme, secret_at: key.at, sig: `t=${t},${scheme}=${digest}` };
    }
    unsigned(`The signature on this delivery to ${sheet_id} does not match its body.`, {
      Received: `${scheme} starting ${digest.slice(0, 8)}, over ${size} bytes`,
      Expected: scheme === "v2"
        ? `HMAC-SHA256 of "${t}\\n${target}\\n<body>" under this sheet's signing secret`
        : `HMAC-SHA256 of "${t}.<body>" under this sheet's signing secret`,
      Source: `the ${scheme} field of the scrapsheets-signature header, tried against ${keys.length} current keys`,
      // The target is the path as it travels, percent-encoding and all, which
      // is not the spelling `type:doc_id` has in a sheet id.
      Fix: "sign the exact bytes you send, unmodified, sign the path exactly as it appears in the request line, " +
        "and check the secret is this sheet's",
    });
  }

  if (name === "hook:stripe") {
    // Stripe's header is a comma-separated scheme list and may carry more than
    // one v1, which is exactly how it rolls its own secrets over. Every one is
    // tried.
    const stamp = signature.match(/(?:^|,)t=(\d{1,10})(?=,|$)/);
    const digests = [...signature.matchAll(/(?:^|,)v1=([0-9a-f]{64})(?=,|$)/g)].map((m) => m[1]);
    if (!stamp || !digests.length) {
      unsigned(`The stripe-signature on this delivery to ${sheet_id} is malformed.`, {
        Received: show(signature),
        Expected: "t=<unix seconds> and at least one v1=<64 lowercase hex characters>, comma separated",
        Source: "the stripe-signature header",
        Fix: "forward the header Stripe sent, unmodified",
      });
    }
    skewed(sheet_id, Number(stamp[1]));
    for (const key of keys) {
      for (const digest of digests) {
        if (await hookVerify(key.value, hookMessage("v1", stamp[1], target, raw), digest))
          return { scheme: "stripe", secret_at: key.at, sig: `t=${stamp[1]},v1=${digest}` };
      }
    }
    unsigned(`The stripe-signature on this delivery to ${sheet_id} does not match its body.`, {
      Received: `${digests.length} v1 digests over ${size} bytes`,
      Expected: `HMAC-SHA256 of "${stamp[1]}.<body>" under this sheet's stored Stripe signing secret`,
      Source: `the stripe-signature header, tried against ${keys.length} stored keys`,
      Fix: "check the endpoint secret stored on this sheet is the one for this Stripe endpoint",
    });
  }

  // GitHub and Shopify sign no timestamp, so neither has a replay window and
  // the unique index is the whole of their replay protection -- which trimNet
  // can eventually free on a very busy sheet. Said out loud because it is a
  // real difference from our own scheme, not an oversight.
  const digest = name === "hook:github"
    ? signature.match(/^sha256=([0-9a-f]{64})$/)?.[1]
    : /^[A-Za-z0-9+/]{43}=$/.test(signature)
    ? signature
    : undefined;
  if (!digest) {
    unsigned(`The ${header} on this delivery to ${sheet_id} is malformed.`, {
      Received: show(signature),
      Expected: name === "hook:github"
        ? "sha256=<64 lowercase hex characters>"
        : "a base64 HMAC-SHA256 digest, 44 characters",
      Source: `the ${header} header`,
      Fix: `forward the header ${provider} sent, unmodified`,
    });
  }
  for (const key of keys) {
    if (name === "hook:github") {
      if (await hookVerify(key.value, raw, digest))
        return { scheme: provider, secret_at: key.at, sig: `sha256=${digest}` };
    } else {
      // Re-encoded from the bytes, not taken from the header. The last base64
      // character of a 32-byte digest carries four data bits and two ignored
      // ones, so four header spellings decode to the same digest -- and
      // Shopify signs no timestamp, so each of those spellings would be a
      // replay that never goes stale.
      const bytes = unb64(digest);
      if (await crypto.subtle.verify("HMAC", await hmacKey(key.value), bytes, raw))
        return { scheme: provider, secret_at: key.at, sig: b64(bytes) };
    }
  }
  unsigned(`The ${header} on this delivery to ${sheet_id} does not match its body.`, {
    Received: `a digest over ${size} bytes`,
    Expected: `HMAC-SHA256 of the body alone under this sheet's stored ${provider} signing secret`,
    Source: `the ${header} header, tried against ${keys.length} stored keys`,
    Fix: `check the secret stored on this sheet is the one ${provider} signs this endpoint with`,
  });
};

// --- delivery budgets
//
// BODY_CAP bounds one delivery and trimNet bounds one sheet, but nothing
// bounded the sender: inside the global limiter's 100 requests a second, one
// machine churns all NET_KEEP rows in ten seconds and every delivery the sheet
// held before it is gone. The key is the **sheet**, not callerIp(): a webhook
// sender is one machine that will not rotate its address, and what is being
// protected is this sheet's row budget rather than this caller's share of the
// server.
//
// Two bounds, because they fail differently. A count alone lets one 1 MB body a
// second through; a byte budget alone lets a million empty rows through. They
// share one bucket rather than two maps: one key, one refill, one broom, one
// thing to bound.
export const hookBuckets = new Map<string, { rows: number; bytes: number; lastRefill: number }>();
export const HOOK_WINDOW_S = 60;
export const HOOK_ROWS_PER_WINDOW = 60;
export const HOOK_BYTES_PER_WINDOW = 4 * BODY_CAP;

/** This sheet's budget, refilled for the time since it was last read. Exported
 * because the test drives the key cap through the same function the handler
 * calls, rather than a second one that could agree with a bug in the first. */
export const hookBucket = (sheet_id: string): { rows: number; bytes: number; lastRefill: number } => {
  const now = Date.now();
  let bucket = hookBuckets.get(sheet_id);
  if (!bucket) {
    bucket = { rows: HOOK_ROWS_PER_WINDOW, bytes: HOOK_BYTES_PER_WINDOW, lastRefill: now };
    hookBuckets.set(sheet_id, bucket);
    // A sheet id is not mintable at will, but a bound nothing enforces is not a
    // bound.
    bound(hookBuckets, RATE_LIMIT_KEYS_MAX);
  }
  const elapsed = (now - bucket.lastRefill) / 1000;
  bucket.rows = Math.min(HOOK_ROWS_PER_WINDOW, bucket.rows + elapsed * HOOK_ROWS_PER_WINDOW / HOOK_WINDOW_S);
  bucket.bytes = Math.min(HOOK_BYTES_PER_WINDOW, bucket.bytes + elapsed * HOOK_BYTES_PER_WINDOW / HOOK_WINDOW_S);
  bucket.lastRefill = now;
  return bucket;
};

// --- quotas
//
// What one account may have of the service, so that one account cannot
// exhaust it for the rest. The sheet budget bounds one sheet; these bound the
// account across every sheet it owns, and each is a count the refusal names
// beside the limit. Requests ride rateLimit() keyed on the account beside the
// address; the rest are counted where they are made. Fetches need no count of
// their own: a feed polls at most once a minute, so an account's fetches are
// bounded by its sheets, which are. A refusal that changed what an account
// keeps or sends carries the word "quota" where GET /status reads it: the
// sheet and row caps on the error log, the delivery cap on the alert's own run.
// A 429 is shed and never logged, so the request and sheet budgets are not.
export const USER_SHEETS_MAX = 500;
export const USER_ALERTS_PER_DAY = 200;

/** Refuses a sheet past the account's cap. Nothing deletes a sheet through the
 * API yet, so the fix is the operator's number and not the caller's. */
const assertSheetsQuota = async (usr_id: string, db = sql): Promise<void> => {
  const [{ n }] = await db`select count(*)::int as n from sheet where created_by = ${usr_id}`;
  if (n >= USER_SHEETS_MAX) {
    bad(413, `This account holds its quota of sheets.`, {
      Received: `${n} sheets on this account`,
      Limit: `${USER_SHEETS_MAX} sheets per account`,
      Source: "sheet.created_by, counted for this account",
      Fix: "the cap is the operator's to raise; a sheet cannot be deleted through the API yet",
    });
  }
};

/** Refuses rows past what one sheet may hold: the engine's own MAX_QUERY_ROWS,
 * because a sheet past it could not be queried, and a sheet that cannot be
 * queried is storage and nothing else. */
const assertRoom = (sheet_id: string, have: number, adding: number): void => {
  if (have + adding > MAX_QUERY_ROWS) {
    bad(413, `That would push ${sheet_id} past its quota of rows.`, {
      Received: `${have} rows held plus ${adding} arriving`,
      Limit: `${MAX_QUERY_ROWS} rows per sheet, which is also the most rows a query reads`,
      Source: "MAX_QUERY_ROWS in src/sql.mjs",
      Fix: "start a new sheet for the rows that follow, and select from both",
    });
  }
};

/** Checks and charges a sheet's budget in one step, or refuses by name. One
 * step because the check and the charge are what a budget is, and an await
 * between them is a window every concurrent sender walks through: thirty
 * deliveries against a budget of one landed twenty-seven. `what` is the noun
 * the refusal counts in -- deliveries, reports, reads, rows -- and every door
 * into a sheet spends the one budget, so a busy API and a busy feed on one
 * sheet slow each other down rather than either running away. A 429 is the
 * one status app.onError does not log. */
const spend = (sheet_id: string, what: string, rows: number, bytes: number, fix: string): void => {
  const budget = hookBucket(sheet_id);
  if (budget.rows < rows) {
    bad(429, `Sheet ${sheet_id} has taken too many ${what}.`, {
      Received: `${what}: ${rows} asked, ${Math.floor(budget.rows)} left in this window`,
      Limit: `${HOOK_ROWS_PER_WINDOW} ${what} per ${HOOK_WINDOW_S} seconds, for this sheet`,
      Source: "this sheet's budget, which refills continuously and is shared by every door into the sheet",
      Fix: `${fix}, or retry in ${Math.ceil((rows - budget.rows) * HOOK_WINDOW_S / HOOK_ROWS_PER_WINDOW)} seconds`,
    });
  }
  if (budget.bytes < bytes) {
    bad(429, `Sheet ${sheet_id} has taken too many bytes.`, {
      Received: `${bytes} bytes against ${Math.floor(budget.bytes)} left in this window`,
      Limit: `${HOOK_BYTES_PER_WINDOW} bytes per ${HOOK_WINDOW_S} seconds, for this sheet`,
      Source: "this sheet's byte budget, which refills continuously",
      Fix: `send a smaller body, or retry in ${
        Math.ceil((bytes - budget.bytes) * HOOK_WINDOW_S / HOOK_BYTES_PER_WINDOW)
      } seconds`,
    });
  }
  budget.rows -= rows;
  budget.bytes -= bytes;
};

app.post("/net/:id", async (c) => {
  const sheet_id = c.req.param("id");
  const heard = [...c.req.raw.headers.keys()].sort().join(", ") || "(none)";
  // Every rejection below names the delivery, not just the status: a webhook
  // sender sees only the response body, so the body has to carry the diagnosis.
  //
  // This 404 and the 400 under it answer before the signature is checked, which
  // is an existence oracle to anyone already holding a doc_id. Accepted: a
  // doc_id is 22 unguessable characters, and a sender who cannot tell "no such
  // sheet" from "wrong secret" has nothing to debug with.
  const [target] = await sql`select type from sheet where sheet_id = ${sheet_id}`;
  if (!target) {
    bad(404, `No sheet with id ${sheet_id} accepts deliveries.`, {
      Received: `POST /net/${sheet_id} carrying headers ${heard}`,
      Expected: "the sheet_id of an existing net-hook, net-http, or net-socket sheet",
      Source: "the sheet table",
      Fix: `create the sheet first with PUT /library/net-hook:<doc_id>, then post to /net/net-hook:<doc_id>`,
    });
  }
  if (!String(target.type).startsWith("net-")) {
    bad(400, `Sheet ${sheet_id} does not accept deliveries.`, {
      Received: `a ${target.type} sheet`,
      Expected: "a net-hook, net-http, or net-socket sheet",
      Source: "sheet.type",
      Fix: "post to a net-hook sheet, or change this sheet's type prefix",
    });
  }
  // Bytes, not text: the signature covers what was sent, and decoding a
  // non-UTF-8 payload first would replace characters and make a correctly
  // signed delivery unverifiable. The column is text, so it is decoded after.
  // Bounded by the body cap every route gets, before routing.
  const raw = new Uint8Array<ArrayBuffer>(await c.req.arrayBuffer());
  const size = raw.byteLength;
  // Every delivery is signed. There is no per-sheet opt-out: without this,
  // anyone who learns a net sheet's id can append rows to it. Which scheme is
  // checked comes off the sheet's stored secrets, never off the request.
  const { scheme, secret_at, sig } = await verifyDelivery(c, sheet_id, raw, size, heard);
  // Checked and charged here, in one step, after the signature and before the
  // write. After verifyDelivery so that a 401 spends nothing -- charging every
  // attempt would let one attacker posting junk at an id it guessed exhaust
  // the budget of the sender that sheet belongs to, the opposite of what the
  // budget protects. Charging first and refunding a 401 would keep the secret
  // lookup behind the budget, but every junk request in flight would hold the
  // sender's budget down until its refund, which is that same attack in
  // miniature. So a spent budget pays the secret lookup before it refuses,
  // and callerIp()'s limiter is what bounds a flood per source. Not before the
  // body is read: the byte bound must spend the bytes actually sent rather
  // than the content-length a flooder declares.
  spend(sheet_id, "deliveries", 1, size, "batch the events into fewer deliveries");
  // What the delivery means, off the type it declares: the reader a poll uses,
  // so a sender that posts CSV and a feed that answers CSV land the same rows.
  // After the signature, which covers the bytes as they were sent: decompressing
  // an unverified body is work anyone holding a doc_id could ask us for.
  const body = await readFeedBody(raw, c.req.header("content-type") ?? "", `POST /net/${sheet_id}`);
  // The skew window bounds a replay to HOOK_SKEW seconds, which is not the same
  // as never: a delivery captured off the wire can be sent again, unchanged,
  // until its t goes stale. The unique index on (sheet_id, signature) is what
  // refuses the repeat, and the insert is what asks -- selecting first and
  // inserting after would let ten parallel copies of one captured delivery all
  // see no prior row and all land.
  //
  // The one hole is the log's own retention: trimNet keeps NET_KEEP rows per
  // sheet, so a sheet taking more than that can evict the record and free the
  // signature -- at which point the skew check has long since refused it anyway.
  // Given back on the two exits after the charge that store nothing: a replay,
  // or one captured delivery sent over and over could exhaust the budget of
  // the sender it was captured from; and an insert that fails, or our outage
  // would answer the sender's next delivery with a 429 blaming the sender.
  // Read again rather than refunding the object above: the insert spans an
  // eviction, and a bucket the map no longer holds refills full on its own.
  const refund = () => {
    const bucket = hookBucket(sheet_id);
    bucket.rows = Math.min(HOOK_ROWS_PER_WINDOW, bucket.rows + 1);
    bucket.bytes = Math.min(HOOK_BYTES_PER_WINDOW, bucket.bytes + size);
  };
  let stored;
  try {
    [stored] = await sql`insert into net ${
      sql({
        sheet_id,
        body,
        method: c.req.method,
        req_headers: sql.json(Object.fromEntries(c.req.raw.headers)),
        query_params: sql.json(c.req.query()),
        // Which scheme and which key said yes, and the exact signature that did.
        // The first two make "is anyone still sending the old secret, or the old
        // scheme" a query, so a rollover has a visible end. The third is what the
        // unique index keys on: a header name cannot be the key once a sheet may
        // be signed by a provider, because then the sender chooses which header
        // the index reads and a replay costs one junk header.
        meta: sql.json({ bytes: size, scheme, secret_at, sig }),
      })
    } on conflict (sheet_id, (meta->>'sig')) do nothing returning net_id`;
  } catch (err) {
    refund();
    throw err;
  }
  if (stored) {
    touch(sheet_id.split(":")[1]);
    upstreamChanged(sheet_id, Date.now());
  }
  if (!stored) {
    refund();
    bad(409, `This delivery to ${sheet_id} has already been stored.`, {
      Received: "a signature this sheet has already accepted",
      // Under v2 a signature covers the second, the request target and the
      // bytes, so what identifies a delivery is what the sender varies. Under
      // v1 it was the bytes alone, which made two genuinely different
      // deliveries carrying the same body in the same second one delivery.
      Expected: scheme === "v2"
        ? "one delivery per signature, where a signature is this second, this path and these bytes"
        : scheme === "v1"
        ? "one delivery per signature, where a v1 signature is this second and these bytes alone"
        : `one delivery per ${scheme} signature`,
      Source: "the signature header, against this sheet's log",
      Fix: scheme === "v2"
        ? "put a delivery id in the body or the query string; this exact request has already landed"
        : scheme === "v1"
        ? "sign with v2, which covers the path and query too, or put a delivery id in the body"
        : `${scheme} sends each delivery one signature; this one has already landed`,
    });
  }
  await trimNet(sheet_id);
  return c.json(null, 200);
});

// Reject loopback, private, link-local (incl. cloud metadata 169.254.169.254), CGNAT, and IPv6 ULA/link-local ranges.
const ipBlocked = (ipRaw: string): boolean => {
  const raw = ipRaw.toLowerCase();
  // One address, three spellings, all of them IPv4: dotted; IPv4-mapped the way
  // a resolver prints it (::ffff:127.0.0.1); and IPv4-mapped the way new URL()
  // prints it (::ffff:7f00:1), which is what a url's [::ffff:127.0.0.1] arrives
  // as and therefore the only one that ever reached here from a url. That last
  // one used to fall through to the IPv6 rules, where loopback and
  // 169.254.169.254 are not written down, and out.
  const hex = raw.match(/^::(?:ffff:)?(?:([0-9a-f]{1,4}):)?([0-9a-f]{1,4})$/);
  const [hi, lo] = hex ? [parseInt(hex[1] ?? "0", 16), parseInt(hex[2], 16)] : [0, 0];
  const ip = hex
    ? [hi >> 8, hi & 255, lo >> 8, lo & 255].join(".")
    : raw.match(/^::(?:ffff:)?(\d+\.\d+\.\d+\.\d+)$/)?.[1] ?? raw;
  if (ip.includes(".")) {
    const [a, b] = ip.split(".").map(Number);
    return a === 0 || a === 127 || a === 10 || a === 169 && b === 254 ||
      a === 172 && b >= 16 && b <= 31 || a === 192 && b === 168 || a === 100 && b >= 64 && b <= 127;
  }
  return raw === "::" || raw === "::1" || /^f[cd]/.test(raw) || /^fe[89ab]/.test(raw);
};

// How many hops one fetch may follow. Named rather than written twice: the
// refusal at the end of the loop quotes the same number the loop counts to.
const REDIRECT_MAX = 5;

// Who we are, to every host we fetch, and where that is explained. A host that
// wants us gone blocks this string; the readme says what we do and how often.
export const USER_AGENT = "Scrapsheets/1.0 (+https://github.com/surprisetalk/scrapsheets#polite-scraper)";

/** Refuses a host inside this server's own network, by literal address and by
 * every address its name resolves to. safeFetch asks it on every hop and the
 * codex guard asks it for a DSN's host, so the two doors out of this server
 * share one answer. `what` is the word the refusal names the thing by, and
 * `source` where it came from. */
const assertPublicHost = async (hostname: string, what: string, source: string): Promise<void> => {
  const host = hostname.replace(/^\[|\]$/g, "");
  if (host === "localhost" || host.endsWith(".local")) {
    bad(400, `That ${what} points inside this server's own network.`, {
      Expected: "a public host",
      Received: hostname,
      Source: source,
      Fix: "point it at a host reachable from the public internet",
    });
  }
  const isLiteral = /^[0-9.]+$/.test(host) || host.includes(":");
  // Two lookups, and what each one has to say for itself when it fails. Only
  // "this name has no such record" is an answer about the host: a resolver
  // that timed out or is not there at all is ours, and folding the two into
  // one empty array told every feed's owner to check a spelling that was
  // right. A host with A records and no AAAA is the ordinary case, so the
  // resolver's own failure is reported only when nothing resolved at all.
  const answers: (string[] | Error)[] = isLiteral ? [[host]] : await Promise.all(
    (["A", "AAAA"] as const).map((t) =>
      Deno.resolveDns(host, t).catch((err) => (err instanceof Deno.errors.NotFound ? [] : err as Error))
    ),
  );
  const ips = answers.flatMap((answer) => Array.isArray(answer) ? answer : []);
  // An empty answer is not "no blocked address among them": Deno's resolver
  // reads neither /etc/hosts nor the OS resolver, so a name only this machine
  // knows resolves to nothing here and to loopback in the fetch below.
  if (!ips.length) {
    const broke = answers.find((answer) => !Array.isArray(answer)) as Error | undefined;
    if (broke) {
      bad(502, `This server's resolver could not answer for that host.`, {
        Expected: "a DNS answer for the host this url names",
        Received: `the resolver said ${reason(broke)}`,
        Source: `the DNS lookup of ${hostname}`,
        Fix: "nothing here says the host is wrong; this is ours, so try again",
      });
    }
    bad(400, `That host has no address.`, {
      Expected: "a host that resolves to a public address",
      Received: `${hostname}, which resolved to no address at all`,
      Source: `the DNS answer for ${hostname}`,
      Fix: "check the spelling of the host, or point it at a host reachable from the public internet",
    });
  }
  if (ips.some(ipBlocked)) {
    bad(400, `That host resolves inside this server's own network.`, {
      Expected: "a host resolving to a public address",
      Received: `${hostname} -> ${ips.join(", ")}`,
      Source: `the DNS answer for ${hostname}`,
      Fix: "point it at a host reachable from the public internet",
    });
  }
};

// SSRF guard: block internal hosts by literal IP and by resolved DNS; follow redirects manually re-validating each hop.
export const safeFetch = async (
  start: string,
  headers: Record<string, string> = {},
  method: Method = "GET",
  body?: string,
): Promise<Response> => {
  let url = start;
  for (let hop = 0; hop < REDIRECT_MAX; hop++) {
    const u = new URL(url);
    if (!["http:", "https:"].includes(u.protocol)) {
      bad(400, `That is not a url this server will fetch.`, {
        Expected: "an http:// or https:// url",
        Received: show(u.protocol),
        Source: "the url this sheet was pointed at",
        Fix: "point it at an http or https url",
      });
    }
    await assertPublicHost(u.hostname, "url", "the url this sheet was pointed at");
    const res = await fetch(url, {
      method,
      body,
      redirect: "manual",
      // Ten seconds, not thirty: the poller runs on a 15s tick, and a request
      // that can outlive two of them is a cycle that overlaps the next. The
      // page waiting on /proxy has less patience than that anyway.
      signal: AbortSignal.timeout(10_000),
      headers: {
        "User-Agent": USER_AGENT,
        "Accept": "application/json, application/xml, text/xml, application/atom+xml, */*",
        // Caller headers may carry credentials: never replay them to a host an
        // origin redirected to.
        ...(u.origin === new URL(start).origin ? headers : {}),
      },
    });
    // Only a GET is followed: a webhook that redirects is a webhook set wrong,
    // and a redirect that turns a POST into a GET drops the body.
    const location = method === "GET" && res.status >= 300 && res.status < 400 ? res.headers.get("location") : null;
    if (!location) return res;
    url = new URL(location, url).href;
  }
  bad(400, `That url redirected too many times.`, {
    Expected: `at most ${REDIRECT_MAX} redirects`,
    Received: `${REDIRECT_MAX} of them, still not a final answer`,
    Source: `the redirect chain from ${url}`,
    Fix: "fetch the url the chain ends at directly",
  });
};

// --- net-http polling

export const parseNetHeaders = (raw = ""): Record<string, string> =>
  Object.fromEntries(
    raw.split("\n").filter((line) => line.trim()).map((line) => {
      const m = line.match(/^([^:\s]+):\s*(.+)$/);
      if (!m) throw new Error(`Header line is not "Name: value": ${JSON.stringify(line)}`);
      return [m[1], m[2].trim()];
    }),
  );

// A header value may name a secret instead of carrying one. The document keeps
// the reference and never the value, which is the whole point: sync hands that
// document to every viewer and every share-link holder, so a token written into
// a header is a token a share link can be pointed at.
const SECRET_REF = /\{\{secret:([a-z0-9][a-z0-9:_-]{0,63})\}\}/g;

/** What to actually send -- headers, or the one-field record a body is --
 * with every `{{secret:name}}` replaced by the newest secret of that name on
 * this sheet. Answers a fresh object rather than editing the one it was given,
 * so the caller keeps the unresolved text and only names can reach a log. */
const resolveSecrets = async (
  sheet_id: string,
  headers: Record<string, string>,
): Promise<Record<string, string>> => {
  const wanted = [
    ...new Set<string>(Object.values(headers).flatMap((v) => [...v.matchAll(SECRET_REF)].map((m) => m[1]))),
  ];
  if (!wanted.length) return headers;
  // Newest per name, which is the same current-secret rule hookKeys reads by:
  // rotating a key a feed uses is a write, not an outage.
  const rows = await sql`
    select distinct on (name) name, value_encrypted from secret
    where sheet_id = ${sheet_id} and name in ${sql(wanted)}
    order by name, created_at desc, secret_id desc
  `;
  const held = new Map<string, string>();
  for (const row of rows) held.set(String(row.name), await decrypt(`secret ${row.name}`, String(row.value_encrypted)));
  const missing = wanted.filter((name) => !held.has(name));
  if (missing.length) {
    // Sending the request without the header instead would come back as
    // somebody else's 401 and read as the API's fault. This names ours.
    throw new Error(
      explain(`This sheet's request names ${missing.length > 1 ? "secrets" : "a secret"} it does not hold.`, {
        Received: missing.map((name) => `{{secret:${name}}}`).join(", "),
        Expected: `a secret of ${missing.length > 1 ? "each of those names" : "that name"} on this sheet`,
        Source: "the headers and body of this net-http sheet, against the secret table",
        Fix: `store it with POST /library/${sheet_id}/secret, or take the reference out of the header`,
      }),
    );
  }
  return Object.fromEntries(
    Object.entries(headers).map(([k, v]) => [k, v.replace(SECRET_REF, (_, name) => held.get(name)!)]),
  );
};

/** The method and body a request is made with, from wherever the two fields
 * arrive: a net-http sheet's document, or a pre-flight's JSON. */
const netRequest = (config: { method?: unknown; body?: unknown }): { method: Method; body?: string } => {
  const { method = "GET", body } = config;
  if (typeof method !== "string" || !(NET_METHODS as readonly string[]).includes(method)) {
    bad(400, `That is not a method this server sends.`, {
      Received: show(method),
      Expected: `one of ${NET_METHODS.join(", ")}, or no method at all for a GET`,
      Source: "the method on this net-http request",
      Fix: `spell it ${NET_METHODS.join(" or ")}`,
    });
  }
  if (body !== undefined && typeof body !== "string") {
    bad(400, `A request body is text.`, {
      Received: show(body),
      Expected: "a string, or no body at all",
      Source: "the body on this net-http request",
      Fix: "write the body out as text; its templates are resolved into it just before it is sent",
    });
  }
  // An empty box is no body at all, which is what a sheet that was never given
  // one means.
  const sending = body || undefined;
  // Refused here, where the sheet's own text is still what is held, rather than
  // in safeFetch, which is handed the body after `{{secret:name}}` resolved: a
  // poller's refusal is written to the sheet's run log, and a size measured on
  // the resolved text is an oracle on the secret behind it, refreshed every
  // interval for every viewer of the sheet to read.
  if (method === "GET" && sending !== undefined) {
    bad(400, `A GET carries no body.`, {
      Received: `a GET with ${new TextEncoder().encode(sending).byteLength} bytes of body`,
      Expected: "a POST or a PUT for a request with a body",
      Source: "the method and body on this net-http request",
      Fix: "set the method to POST or PUT, or take the body out",
    });
  }
  return { method: method as Method, body: sending };
};

// A failure the user can reproduce. The curl line names the header keys the sheet
// sent but never their values: a net-http header may carry a token. The body is
// the sheet's own text, `{{secret:name}}` and all, for that rule in reverse: the
// resolved one is the token the log must not learn.
const curlFor = (url: string, headers: Record<string, string>, method: Method, body?: string): string => {
  // One apostrophe in the value otherwise ends the quoting, and the line the
  // user pastes runs as something else.
  const quoted = (value: string) => `'${value.replace(/'/g, "'\\''")}'`;
  return [
    "curl -i",
    ...(method === "GET" ? [] : [`-X ${method}`]),
    // The name goes through it too: an apostrophe is a valid HTTP token
    // character, so a header name can end the quoting the same way a url can.
    ...Object.keys(headers).map((k) => `-H ${quoted(`${k}: <value>`)}`),
    ...(body === undefined ? [] : [`--data ${quoted(body)}`]),
    quoted(url),
  ].join(" ");
};

const fetchFailure = (
  url: string,
  headers: Record<string, string>,
  res: Response | null,
  detail: string,
  method: Method = "GET",
  body?: string,
): Record<string, unknown> => ({
  error: res ? `HTTP ${res.status}${res.statusText ? " " + res.statusText : ""}` : detail,
  status: res?.status ?? null,
  // The URL actually fetched, which is not the configured one once a redirect ran.
  url: res?.url || url,
  content_type: res?.headers.get("content-type") ?? null,
  body: res ? detail.slice(0, 1000) : null,
  repro: curlFor(res?.url || url, headers, method, body),
});

// Both hold a due time: one entry per net-http sheet that ever polled
// and one per host that ever answered, deleted sheets and dead hosts included,
// so neither is bounded by anything the deployment holds. Evicting a live entry
// re-polls that sheet or host early and loses nothing, which is what makes
// insertion order a safe thing to evict on -- the oldest key can go without
// asking what it was for.
export const netDue = new Map<string, number>();
// A host that asks to be retried later asked every sheet pointed at it, not
// only the one that heard it. Two sheets on one API otherwise take turns
// stampeding the host that just said stop.
export const hostDue = new Map<string, number>();
// The least time between two of the poller's requests to one host, however
// many sheets point there: the next sheet on a host waits for the next cycle.
// The poller's alone, and not the proxy's: a proxy call is one person asking
// once, and letting it write here would let an anonymous caller hold a feed's
// host in the future forever, or mint hosts until the broom evicts a real
// Retry-After.
export const HOST_GAP_MS = 1_000;

/** A host was just asked, or asked to wait: the later of the two holds. A plain
 * set let a Retry-After of 0 erase the gap on the one host that had said stop. */
const holdHost = (host: string, until: number): void => {
  hostDue.set(host, Math.max(hostDue.get(host) ?? 0, until));
  bound(hostDue, RATE_LIMIT_KEYS_MAX);
};

// The most failures in a row one feed retries before it stops and waits for its
// own interval again. The row that gives up names this number and the count.
const RETRY_MAX = 3;
// The first retry delay, doubled per attempt. A retry is scheduled and never
// slept: a cycle that waited here would still be waiting when the next tick
// arrived, and a Retry-After of an hour would hold every other sheet with it.
const RETRY_BACKOFF_MS = 30_000;
// A cycle's feed half starts no further sheets past this. That budget, plus the
// single request a sheet makes and safeFetch's 10s timeout, is how the half
// stays inside the 15s tick that drives it; the tick itself refuses to start a
// second cycle while one is still running, which covers a database that hangs
// too.
const POLL_CYCLE_MS = 3_000;
// The alert half's own budget, spent the same way. Its own number and not a
// share of the feed half's: the two halves run one after the other, so a pile
// of slow feeds would otherwise leave every alert on the server unrun.
const ALERT_CYCLE_MS = 3_000;
// The far end of an interval field, net-http and alert alike. Past this, `now
// + interval * 1000` risks a value `Date` cannot hold, and library:freshness
// turning that into `next_run` would then throw for every sheet on the
// account rather than just this one -- so both pollers clamp here the same
// way they already clamp the near end.
const INTERVAL_MAX_S = 86_400 * 3650;
const INTERVAL_MIN_S = 60;
// The most weekdays a month holds: a 31-day month that starts Monday to Wednesday.
const BUSINESS_DAY_MAX = 23;
// The most cron runs nextDue() walks to reach a business day: a year of a daily
// cron, which covers any month list.
const BUSINESS_DAY_WALK_MAX = 400;

// When a net-http or alert sheet is due next, and the gap to it in seconds,
// which both pollers record as `meta.interval`. Whole and at most
// INTERVAL_MAX_S, because GET /status reads it through a nine-digit guard. A
// `cron` wins over `interval`, which stays in the document because the page's
// net-http decoder requires it. croner only computes the time: the poller
// stays the one timer. Its `timezone` defaults to the host's zone, so an
// absent one is passed as UTC. `mode: "5-part"` refuses a seconds field. The
// page's inputs write "" when a field is cleared, so "" is absent.
const nextDue = (
  sheet_id: string,
  config: { interval?: unknown; cron?: unknown; timezone?: unknown; business_day?: unknown },
  now: number,
): { due: number; interval: number } => {
  const cron = config.cron ?? "";
  const timezone = config.timezone ?? "";
  if (typeof cron !== "string") {
    throw new Error(explain(`The cron on ${sheet_id} is not text.`, {
      Received: show(config.cron),
      Expected: "a five-field cron pattern such as 0 9 * * 1-5, or no cron at all",
      Source: "data[0].cron on the sheet's document",
      Fix: "write the pattern as text in the cron field, or clear it",
    }));
  }
  if (typeof timezone !== "string") {
    throw new Error(explain(`The timezone on ${sheet_id} is not text.`, {
      Received: show(config.timezone),
      Expected: "an IANA zone name such as America/Chicago, or no timezone at all for UTC",
      Source: "data[0].timezone on the sheet's document",
      Fix: "write the zone's name in the timezone field, or clear it",
    }));
  }
  const businessDay = config.business_day ?? null;
  if (
    businessDay !== null &&
    !(Number.isInteger(businessDay) && businessDay !== 0 && Math.abs(businessDay as number) <= BUSINESS_DAY_MAX)
  ) {
    throw new Error(explain(`The business day on ${sheet_id} is not a weekday a month can hold.`, {
      Received: show(config.business_day),
      Expected:
        `a whole number from 1 to ${BUSINESS_DAY_MAX}, or from -1 to -${BUSINESS_DAY_MAX} counted from the month's end, or no business day at all`,
      Source: "data[0].business_day on the sheet's document",
      Fix: "write 3 for the third weekday of the month, or -1 for the last",
    }));
  }
  const nth = businessDay as number | null;
  if (cron === "") {
    if (timezone !== "") {
      throw new Error(explain(`The timezone on ${sheet_id} has no cron to apply to.`, {
        Received: `timezone ${show(timezone)} and no cron`,
        Expected: "a cron beside the timezone, or neither",
        Source: "data[0].timezone and data[0].cron on the sheet's document",
        Fix: "write a cron pattern such as 0 9 * * 1-5, or clear the timezone",
      }));
    }
    if (nth !== null) {
      throw new Error(explain(`The business day on ${sheet_id} needs a cron for its time and months.`, {
        Received: `business_day ${show(nth)} and no cron`,
        Expected: "a cron such as 0 9 * * * beside the business day, which gives the time and the months",
        Source: "data[0].business_day and data[0].cron on the sheet's document",
        Fix: "write a cron pattern such as 0 9 * * *, or clear the business day",
      }));
    }
    if (config.interval !== undefined && config.interval !== null && !(Number(config.interval) > 0)) {
      throw new Error(explain(`The interval on ${sheet_id} is not a number of seconds.`, {
        Received: show(config.interval),
        Expected: "a positive number of seconds, or no interval at all for the default 3600",
        Source: "data[0].interval on the sheet's document",
        Fix: "put seconds in the interval cell, or clear it",
      }));
    }
    const interval = Math.max(INTERVAL_MIN_S, Math.min(INTERVAL_MAX_S, Math.round(Number(config.interval) || 3600)));
    return { due: now + interval * 1000, interval };
  }
  let schedule: Cron;
  try {
    schedule = new Cron(cron, { timezone: timezone || "UTC", mode: "5-part" });
  } catch (err) {
    throw new Error(explain(`The cron on ${sheet_id} is not a pattern croner can read.`, {
      // croner's message quotes the whole pattern back, sometimes twice.
      Received: `${show(cron)}, refused with: ${reason(err).slice(0, 200)}`,
      Expected: "five fields: minute, hour, day of month, month, day of week, such as 0 9 * * 1-5",
      Source: "data[0].cron on the sheet's document",
      Fix: "fix the pattern, or clear it to poll every interval",
    }));
  }
  const [, , dayOfMonth, , dayOfWeek] = cron.trim().split(/\s+/);
  if (nth !== null && (dayOfMonth !== "*" || dayOfWeek !== "*")) {
    throw new Error(explain(`The cron on ${sheet_id} names days, and its business day names the day too.`, {
      Received: `${show(cron)} with business_day ${show(nth)}`,
      Expected: "* in the cron's day-of-month and day-of-week fields, such as 0 9 * * *",
      Source: "data[0].cron and data[0].business_day on the sheet's document",
      Fix: "write * in both day fields and let the business day pick the day, or clear the business day",
    }));
  }
  let next: Date | null;
  // croner reads the zone only here, so a bad zone throws here and not above.
  try {
    next = schedule.nextRun(new Date(now));
  } catch (err) {
    throw new Error(explain(`The timezone on ${sheet_id} is not a zone croner knows.`, {
      // croner's message quotes the whole zone back.
      Received: `${show(timezone)}, refused with: ${reason(err).slice(0, 200)}`,
      Expected: "an IANA zone name such as America/Chicago, or no timezone at all for UTC",
      Source: "data[0].timezone on the sheet's document",
      Fix: "spell the zone the way the IANA database does",
    }));
  }
  // croner has no business-day field, so its runs are walked until one falls,
  // as a date in the sheet's zone, on the month's nth weekday. A month that
  // holds fewer weekdays has no such run and is walked past.
  if (nth !== null) {
    const local = new Intl.DateTimeFormat("en-US", {
      timeZone: timezone || "UTC",
      year: "numeric",
      month: "numeric",
      day: "numeric",
    });
    for (let walked = 0; next !== null; walked++) {
      const at = Object.fromEntries(local.formatToParts(next).map((p) => [p.type, p.value]));
      if (nthWeekday(Number(at.year), Number(at.month), nth) === Number(at.day)) break;
      if (walked === BUSINESS_DAY_WALK_MAX) {
        throw new Error(explain(`The cron on ${sheet_id} never reached business day ${nth} in ${walked} runs.`, {
          Received: `${show(cron)} with business_day ${show(nth)}, walked from ${new Date(now).toISOString()}`,
          Expected: `business day ${nth} within ${BUSINESS_DAY_WALK_MAX} of the cron's runs`,
          Source: "data[0].cron and data[0].business_day on the sheet's document",
          Fix: "fire once a day, or name months that hold that many weekdays",
        }));
      }
      next = schedule.nextRun(next);
    }
  }
  if (next === null) {
    throw new Error(explain(`The cron on ${sheet_id} never fires again.`, {
      Received: show(cron),
      Expected: `a pattern with a run after ${new Date(now).toISOString()}`,
      Source: "data[0].cron on the sheet's document",
      Fix: "name a date that exists, such as a day of month every month holds",
    }));
  }
  const interval = Math.ceil((next.getTime() - now) / 1000);
  if (interval > INTERVAL_MAX_S) {
    throw new Error(explain(`The cron on ${sheet_id} next fires further away than a schedule may reach.`, {
      Received: `${show(cron)}, next at ${next.toISOString()}, ${interval} seconds away`,
      Expected: `a next run at most ${INTERVAL_MAX_S} seconds away`,
      Source: "data[0].cron on the sheet's document",
      Fix: "choose a pattern that fires more often",
    }));
  }
  return { due: next.getTime(), interval };
};
// A body arrives in chunks, and a host that trickles empty ones is a loop the
// byte cap alone cannot end.
const BODY_CHUNKS_MAX = 10_000;

// RFC 9110: Retry-After is a delay in seconds or an HTTP-date. One that is
// neither is this sheet's failure row -- the poller keeps its other sheets.
const retryAfterMs = (raw: string, now: number): number => {
  // Nine digits, because shape is not magnitude and this value is multiplied.
  if (/^[0-9]{1,9}$/.test(raw.trim())) return Number(raw.trim()) * 1000;
  const at = Date.parse(raw);
  if (Number.isNaN(at)) {
    throw new Error(
      explain("This host asked to be retried at a time that cannot be read.", {
        Received: `Retry-After: ${JSON.stringify(raw)}`,
        Expected: "a delay in seconds, or an HTTP-date",
        Source: "the response headers on this poll",
        Fix: "the header is the host's to fix; until it is, this sheet waits its own interval",
      }),
    );
  }
  // A date already past means now.
  return Math.max(0, at - now);
};

// A validator is only worth keeping if it can be sent back exactly as it
// arrived, so an absurd one is dropped rather than stored and replayed forever.
const validator = (raw: string | null): string | null => (raw && raw.length <= 200 ? raw : null);

// The body, up to one byte past the cap. That byte is all it takes to know the
// response is too large, and reading the rest of a runaway is the cost the cap
// exists to refuse.
const readBody = async (res: Response): Promise<Uint8Array<ArrayBuffer>> => {
  const reader = res.body?.getReader();
  if (!reader) return new Uint8Array();
  const chunks: Uint8Array[] = [];
  let size = 0;
  for (let chunk = 0; size <= BODY_CAP; chunk++) {
    if (chunk >= BODY_CHUNKS_MAX) {
      throw new Error(
        explain("This response arrived in more pieces than a body may take.", {
          Received: `${chunk} chunks holding ${size} bytes`,
          Expected: `at most ${BODY_CHUNKS_MAX} chunks`,
          Source: "the response stream on this poll",
          Fix: "the host is trickling or sending empty chunks; point the sheet at another endpoint",
        }),
      );
    }
    const { done, value } = await reader.read();
    if (done) break;
    chunks.push(value);
    size += value.byteLength;
  }
  await reader.cancel().catch(() => {});
  const buf = new Uint8Array(size);
  let offset = 0;
  for (const chunk of chunks) {
    buf.set(chunk, offset);
    offset += chunk.byteLength;
  }
  return buf;
};

// What a body means, off the type it declares. A feed answers rows in more than
// one language and every reader downstream speaks one -- shapeOf, the digest,
// pageRows, the export, a query over the sheet -- so a body on this list is
// parsed into the JSON it means and stored as that, and a body on none of it is
// stored as the text it arrived as. The type read is the answer's own: nothing a
// sheet holds can know what a host will answer with next week.
const BODY_PARSERS: Record<
  string,
  "csv" | "tsv" | "ndjson" | "gzip" | "zip" | "xml" | "rss" | "atom" | "html" | "parquet"
> = {
  "text/csv": "csv",
  "text/tab-separated-values": "tsv",
  "application/x-ndjson": "ndjson",
  "application/jsonl": "ndjson",
  "application/gzip": "gzip",
  "application/x-gzip": "gzip",
  "application/zip": "zip",
  "application/x-zip-compressed": "zip",
  "application/xml": "xml",
  "text/xml": "xml",
  "application/rss+xml": "rss",
  "application/atom+xml": "atom",
  "text/html": "html",
  "application/xhtml+xml": "html",
  // The three spellings parquet is served under. `application/octet-stream` is
  // deliberately absent although most parquet on the web arrives as one: the
  // type read is the answer's own, and naming it here would hand every unknown
  // binary body to a parquet reader that has to refuse it.
  "application/vnd.apache.parquet": "parquet",
  "application/x-parquet": "parquet",
  "application/parquet": "parquet",
};

// Compressed bytes handed to the decompressor at a time. Small, because it is
// what bounds how far past the cap one read can carry: deflate writes at most
// about a thousand bytes for one, so this is half a cap of slack and not the
// whole of whatever a bomb expands to.
const EXPAND_SLICE = 512;

/** What compressed bytes expand to, bounded. Fed a slice at a time, and read
 * through the same bounded reader every response body takes. Both halves are
 * the cap: handed the whole of a bomb at once the decompressor answers the whole
 * of what it expands to in one chunk, and the cap is spent after a gigabyte is
 * already in memory. A slice bounds one read to what one slice expands to, which
 * deflate caps near a thousandfold, and the reader stops on the first read past
 * the cap. A gzip body and the one member of a zip both come through here, so
 * the bomb bound has one home rather than two copies of a subtlety that only
 * shows up under attack. */
const expand = async (
  raw: Uint8Array<ArrayBuffer>,
  format: "gzip" | "deflate-raw",
  source: string,
): Promise<Uint8Array<ArrayBuffer>> => {
  // Sliced before the stream exists, so `pull` can only dequeue and the catch
  // below can only be about the decompressor.
  const slices: Uint8Array<ArrayBuffer>[] = [];
  for (let at = 0; at < raw.byteLength; at += EXPAND_SLICE) slices.push(raw.subarray(at, at + EXPAND_SLICE));
  let fed = 0;
  const feeding = new ReadableStream<BufferSource>({
    pull(into) {
      if (fed >= slices.length) return into.close();
      into.enqueue(slices[fed++]);
    },
  });
  const bytes = await readBody(new Response(feeding.pipeThrough(new DecompressionStream(format))))
    .catch((err: unknown) => {
      // readBody's own refusal is an Error it has already named. A TypeError is
      // the decompressor saying these bytes are not the stream it reads.
      if (!(err instanceof TypeError)) throw err;
      return bad(400, `This body does not decompress as ${format === "gzip" ? "gzip" : "deflate"}.`, {
        Received: `${raw.byteLength} bytes the ${format} reader refused: ${reason(err)}`,
        Expected: `the bytes ${
          format === "gzip" ? "gzip" : "a zip writer"
        } wrote, because this body declares itself so`,
        Source: source,
        Fix: "send what the compressor wrote, or declare the type the body actually is",
      });
    });
  if (bytes.byteLength > BODY_CAP) {
    bad(413, `This body decompresses to more than can be stored.`, {
      Received: `${raw.byteLength} compressed bytes holding at least ${bytes.byteLength}`,
      Limit: `${BODY_CAP} bytes per body, decompressed`,
      Source: source,
      Fix: "compress a paged or filtered answer, or give the sheet a cursor",
    });
  }
  return bytes;
};

// One reader for every XML body. Text stays text: XML says nothing about types,
// and checkColumnTypes is the one place a cell becomes what its column says --
// coercing here reads an id of `007` as 7 and one past 2^53 as a number the feed
// never sent. Attributes are kept under an `@` prefix because half of Atom's
// payload lives in them (`<link href=...>` carries the url). A namespace prefix
// is dropped: `<a:entry>` is an entry, and a reader matching the literal name
// answered nothing at all for a prefixed feed -- which is most of them. It also
// makes a prefixed element addressable at all, since `rows_path` is checked
// against NET_PATH and a colon is not in it. `item` and `entry` are always an
// array, so a feed answering one row and a feed answering ten answer the same
// shape: collapsing the single one to an object is how a reader breaks on the
// quiet day rather than on the day it was written.
// `rows_path` closes over the same list: a generic XML feed names no row element
// of its own, so the sheet's own path is the only thing that says which element
// is a row -- and without it `rows_path: "data.row"` over a day that answers one
// `<row>` is an object where every other day is an array, with `shapeOf`
// reporting `{data: "object"}` either way, so nothing ever grades it. `jpath` is
// the dotted path of the element being read, which is the spelling `rows_path`
// is already written in. Building one per body costs under two microseconds.
const xmlReaderFor = (rowsPath: string) =>
  new XMLParser({
    ignoreAttributes: false,
    attributeNamePrefix: "@",
    parseTagValue: false,
    parseAttributeValue: false,
    ignoreDeclaration: true,
    ignorePiTags: true,
    removeNSPrefix: true,
    // The reader types its second argument as a string or a matcher view. It
    // hands a string for every element; the check says so rather than casting,
    // because a cast here would silently stop matching if that ever changed.
    isArray: (name: string, jpath: unknown) =>
      name === "item" || name === "entry" || (typeof jpath === "string" && jpath === rowsPath),
  });

// How much of a body is read looking for its declared encoding. Both
// declarations belong near the top of the document and are ASCII by definition,
// so both are in hand well before this. HTML's may sit after a `<title>`, which
// is why it is the longer read of the two.
const MARKUP_HEAD_BYTES = 1024;
const XML_ENCODING = /^\s*<\?xml\s[^?>]*encoding\s*=\s*["']([\w.:-]{1,40})["']/;
const HTML_CHARSET = /<meta[^>]+charset\s*=\s*["']?([\w.:-]{1,40})/i;
// The `charset` parameter of the answer's own content-type header, which outranks
// what the document says about itself.
const CHARSET_PARAM = /;\s*charset\s*=\s*"?([\w.:-]{1,40})/i;

/** Bytes as the text an encoding label says they are, or the refusal naming
 * which of the two is wrong. Fatal, because a replacement character kept as a
 * cell cannot be told from a character the feed actually sent. Every label this
 * server reads is one of the three regexes above, so it is at most forty
 * characters of `[\w.:-]` and carries no newline into a headline the way a zip
 * member's name does. */
const decodeAs = (bytes: Uint8Array<ArrayBuffer>, label: string, source: string): string => {
  let decoder: TextDecoder;
  try {
    decoder = new TextDecoder(label, { fatal: true });
  } catch {
    return bad(400, `This body declares an encoding this server cannot read.`, {
      Received: show(label),
      Expected: "an encoding label this runtime has, such as utf-8, iso-8859-1 or windows-1252",
      Source: source,
      Fix: "serve the feed as UTF-8, or declare the encoding it is actually in",
    });
  }
  try {
    // A decoder takes a byte-order mark off the front itself, for every encoding
    // that has one, so nothing here strips one: a U+FEFF that survives is a
    // second mark, which is a character the feed sent.
    return decoder.decode(bytes);
  } catch (err) {
    return bad(400, `This body is not ${label} text.`, {
      Received: `${bytes.byteLength} bytes the ${label} decoder refused: ${reason(err)}`,
      Expected: `bytes in the ${label} this body says it is in`,
      Source: source,
      Fix: "serve the feed as UTF-8, or declare the encoding it is actually in",
    });
  }
};

/** A markup body as text, decoded the way the document says to decode it. XML
 * and HTML are the two formats here that state their own encoding inside
 * themselves, and Latin-1 feeds of both are still common: a bare UTF-8 decode
 * turns every accented character in one into U+FFFD and stores that as data,
 * which is a guess made against evidence sitting in the first line of the
 * body. */
const markupText = (bytes: Uint8Array<ArrayBuffer>, source: string, declaring: RegExp, answered: string): string => {
  // A sixteen-bit document cannot be sniffed for its own prolog as UTF-8 -- every
  // other byte of `<?xml` is a NUL and the regex never matches -- so the width is
  // read off the first bytes the way the XML spec says to: a byte-order mark, or
  // failing that the NUL beside the `<` that opens every XML document. Without
  // this a genuine UTF-16 feed was refused as "not XML" on every poll forever,
  // with a refusal naming the wrong cause.
  const wide = bytes[0] === 0xFF && bytes[1] === 0xFE
    ? "utf-16le"
    : bytes[0] === 0xFE && bytes[1] === 0xFF
    ? "utf-16be"
    : bytes[0] === 0x3C && bytes[1] === 0x00
    ? "utf-16le"
    : bytes[0] === 0x00 && bytes[1] === 0x3C
    ? "utf-16be"
    : null;
  const head = new TextDecoder(wide ?? "utf-8").decode(bytes.subarray(0, MARKUP_HEAD_BYTES))
    // A `<meta charset>` written inside a comment or a script string is not a
    // declaration, and this scan runs before there is a parser that could know
    // that -- so the two places one can hide are cut out first. An unclosed one
    // cuts to the end of what was read, because the rest of it is inside
    // whatever did not close.
    .replace(/<!--[\s\S]*?(?:-->|$)/g, "")
    .replace(/<script\b[\s\S]*?(?:<\/script>|$)/gi, "");
  // A sixteen-bit document's declared label is the width it is already being read
  // at, so the mark wins: the two cannot disagree about a document that parsed.
  // Then the answer's own `charset`, which outranks the document's declaration --
  // the order the web reads these in, and what lets a Latin-1 page carrying no
  // `<meta charset>` be read at all rather than refused on its first accent.
  return decodeAs(bytes, wide ?? (answered || head.match(declaring)?.[1] || "utf-8"), source);
};

/** The document an XML body means, or the refusal saying where it stopped being
 * XML. Validated before it is read: this reader takes `<a><b></a>` as
 * `{a:{b:""}}` rather than raising, and a body silently half-read is the blob
 * this whole list exists to stop. Custom entities are never expanded, so the
 * billion-laughs body is stored as the text `&lol2;` and not as a gigabyte. */
const xmlDoc = (text: string, source: string, rowsPath: string): unknown => {
  const checked = XMLValidator.validate(text);
  if (checked !== true) {
    // An empty body answers a line and no column, so the column is named only
    // where there is one: a stringified `undefined` reads as a place in the
    // document and is not one.
    const at = checked.err.col === undefined
      ? `line ${checked.err.line}`
      : `line ${checked.err.line}, column ${checked.err.col}`;
    bad(400, `This body is not XML.`, {
      Received: `${text.length} characters refused at ${at}: ${checked.err.msg}`,
      Expected: "a well-formed XML document, because this body declares itself XML",
      Source: source,
      Fix: "fix the document at that line, or declare the type the body actually is",
    });
  }
  try {
    return xmlReaderFor(rowsPath).parse(text);
  } catch (err) {
    // The reader's own bounds, raised after the validator has already called the
    // document well formed: a nesting depth, and a declared external entity this
    // server never fetches. Its own words are the message -- naming one of those
    // causes sent the owner flattening a document one level deep.
    return bad(400, `This body is XML this reader will not take.`, {
      Received: `${text.length} characters: ${reason(err)}`,
      Expected: "an XML document this reader reads",
      Source: source,
      Fix: "the reader's own words are above: flatten the document, drop the entity declaration, or point the sheet" +
        " at an endpoint that answers rows",
    });
  }
};

// What each feed format roots its document at, prefixes already dropped. RSS 2.0
// is `<rss>`, RSS 1.0 is `<rdf:RDF>` and RSS 0.91 may be a bare `<channel>`.
const XML_FEED_ROOTS: Record<"rss" | "atom", string[]> = { rss: ["rss", "RDF", "channel"], atom: ["feed"] };

/** Refuses a body that is not the feed it says it is. Without this, a well-formed
 * HTML holding page served with a feed content-type -- which is what a provider
 * behind a 200-ing proxy answers -- parsed, found no `<item>`, and stored `[]`
 * under a green run row, with no shape and so no shape_change either: a sheet
 * empty forever and a status check that never said why. Worse under
 * `mode: replace`, where the one run that does get graded takes every earlier
 * row with it. An empty answer from a format that names its own row element is
 * not something to guess about. */
const xmlFeedRoot = (parsed: unknown, reading: "rss" | "atom", source: string): void => {
  const named = typeof parsed === "object" && parsed !== null
    ? Object.keys(parsed).filter((key) => !key.startsWith("@"))
    : [];
  if (named.some((key) => XML_FEED_ROOTS[reading].includes(key))) return;
  bad(400, `This body is not ${reading === "rss" ? "an RSS" : "an Atom"} feed.`, {
    Received: named.length ? `a document rooted at ${named.map((key) => `<${key}>`).join(", ")}` : "no element at all",
    Expected: `${XML_FEED_ROOTS[reading].map((key) => `<${key}>`).join(" or ")}, because this body declares itself ${
      reading === "rss" ? "application/rss+xml" : "application/atom+xml"
    }`,
    Source: source,
    Fix: "point the sheet at the feed itself, or declare the type the body actually is",
  });
};

// The most nodes one XML body may be walked through looking for its rows. A
// document wide enough to exhaust this is past what BODY_CAP carries; the walk
// is bounded like every other loop here and its refusal carries the counter.
const XML_NODES_MAX = 100_000;

/** Every `<item>` (RSS) or `<entry>` (Atom) in the document, in the order the
 * document wrote them. RSS 2.0 puts them under `<channel>` and RSS 1.0 directly
 * under the root, so a reader that knew one of those addresses answered nothing
 * at all for the other. Depth-first with the children pushed reversed, which is
 * what makes a stack hand them back in document order -- breadth-first returned
 * a nested feed's rows before the ones written above them. A row is taken whole
 * and never walked into, so an `<item>` inside an `<item>` is that row's data
 * rather than a second row. This is the one guess neither format needs: the
 * element that holds a row is named by the standard, which is why rss and atom
 * answer their rows where a generic XML body answers its whole document. */
const xmlRows = (parsed: unknown, name: string, source: string): unknown[] => {
  const rows: unknown[] = [];
  const stack: { value: unknown; row: boolean }[] = [{ value: parsed, row: false }];
  for (let walked = 0; stack.length;) {
    if (walked++ >= XML_NODES_MAX) {
      bad(413, `This body holds more XML nodes than one body may.`, {
        Received: `${walked} nodes walked looking for <${name}>`,
        Limit: `${XML_NODES_MAX} nodes per body`,
        Source: source,
        Fix: "point the sheet at a paged or filtered endpoint",
      });
    }
    const { value, row } = stack.pop()!;
    if (row) {
      // A text-only `<item>hello</item>` and a self-closed `<item/>` parse to a
      // string. A row keyed by nothing is not a row, and stored as one it made
      // shapeOf answer null for the whole run -- which also left the run after
      // it with no shape to be compared against.
      if (typeof value !== "object" || value === null || Array.isArray(value)) {
        bad(400, `A <${name}> in this feed holds no named fields.`, {
          Received: `${show(value)} as <${name}> number ${rows.length + 1}`,
          Expected: `every <${name}> to hold named fields, because a row keyed by nothing is not a row`,
          Source: source,
          Fix: "point the sheet at the feed itself, or declare the type the body actually is",
        });
      }
      rows.push(value);
      continue;
    }
    if (Array.isArray(value)) {
      for (let i = value.length - 1; i >= 0; i--) stack.push({ value: value[i], row: false });
      continue;
    }
    if (typeof value !== "object" || value === null) continue;
    const entries = Object.entries(value);
    for (let i = entries.length - 1; i >= 0; i--) {
      const [key, child] = entries[i];
      if (key === name && Array.isArray(child)) {
        for (let j = child.length - 1; j >= 0; j--) stack.push({ value: child[j], row: true });
        // A scalar child is a leaf and holds no rows. Pushing it spent the node
        // budget on every string in the document and made the counter mean
        // something other than what its refusal says.
      } else if (typeof child === "object" && child !== null) { stack.push({ value: child, row: false }); }
    }
  }
  return rows;
};

/** JSON this server decided was JSON, checked. A body that declares its own
 * content type is taken at its word: the NUL check downstream has a better
 * refusal for the one byte Postgres cannot hold than "not JSON" does, and it is
 * the sender's own claim either way. A gzip's contents and a zip member's name
 * are this server's own guess at a type, and an unchecked guess stored an HTML
 * error page verbatim under a green run row. */
const jsonMeant = (text: string, source: string, why: string): string => {
  try {
    JSON.parse(text);
  } catch (err) {
    bad(400, `This body is not JSON.`, {
      Received: `${text.length} characters the JSON parser refused: ${reason(err)}`,
      Expected: `JSON, because ${why}`,
      Source: source,
      Fix: "fix the body, or say what it actually holds",
    });
  }
  return text;
};

// What this reader reaches for in a parsed document. linkedom types `parseHTML`
// as a whole Window, which is neither true of what comes back nor useful, so the
// shape is declared here and cast once: types at the boundary, inference inside.
type Markup = {
  getAttribute: (name: string) => string | null;
  querySelector: (query: string) => Markup | null;
  querySelectorAll: (query: string) => Markup[];
  replaceWith: (text: string) => void;
  before: (text: string) => void;
  parentNode: { tagName?: string } | null;
  textContent: string | null;
};

// In HTML, whitespace is layout and not content. Collapsing it is also what keeps
// a newline out of the delimited file built below.
//
// A `<br>` and a block element are a break in the text and `textContent` gives
// neither any width of its own, so `10<br>20` read as the single number 1020 --
// two numbers silently merged into a third that was in neither cell -- and
// `<p>a</p><p>b</p>` read as `ab`. Each becomes a space before the text is taken.
const markupCell = (node: Markup | null): string => {
  if (node) {
    for (const br of node.querySelectorAll("br")) br.replaceWith(" ");
    for (const block of node.querySelectorAll("p,div,li")) block.before(" ");
  }
  return String(node?.textContent ?? "").replace(/\s+/g, " ").trim();
};

// Where a row sits decides its order, not where it was written. HTML 4.01 told
// authors to write `<tfoot>` before `<tbody>` so a browser could paint the foot
// before the rows arrived, and plenty of pages still do: read in tree order, that
// footer becomes the header and the real header becomes a row. Anything outside a
// section keeps the middle rank, so a table written without one is untouched.
const SECTION_RANK: Record<string, number> = { THEAD: 0, TFOOT: 2 };

// TODO: You poll an XLSX or a PDF and get rows, not one cell.
// 1. XLSX: SheetJS 0.20.3 carries no known advisory, so `XLSX.read` is now allowed. Decide first how a workbook with
//    many sheets picks one, like `rows_path`.
// 2. PDF: a PDF whose tables a converter turns into HTML reads through `htmlDelimited()`. A scanned PDF does not.
/** The one table in an HTML document, written back out as a delimited file. HTML
 * is the one format here whose rows already are a header and a grid, so they go
 * through `parseDelimited` -- the reader a CSV feed and an uploaded file both
 * take -- and a table's digits are numbers, its blanks are nulls and a row that
 * does not match its header is refused by number, all of it worded the way a
 * CSV's is. Every field is quoted, so a cell holding the delimiter needs no
 * thought. The first row is the header, which is the rule a CSV already has. */
const htmlDelimited = (text: string, source: string): string => {
  const doc = (parseHTML(text) as unknown as { document: Markup }).document;
  const tables = doc.querySelectorAll("table");
  // Exactly one, for the reason a zip takes exactly one member it can name:
  // which table is the rows is the sheet owner's answer to give, and a reader
  // that picked the first would pick a different one the week a page gains a
  // layout table above it.
  if (tables.length !== 1) {
    const named = tables.slice(0, NAMES_MAX).map((table, at) => {
      const id = table.getAttribute("id");
      const caption = markupCell(table.querySelector("caption"));
      const first = markupCell(table.querySelector("th,td"));
      const how = id ? `id ${show(id)}` : caption ? show(caption) : first ? `starting ${show(first)}` : "";
      return `table ${at + 1}${how ? ` (${how})` : ""}`;
    });
    bad(400, `This HTML body holds ${tables.length === 0 ? "no table" : `${tables.length} tables`}.`, {
      Received: tables.length === 0
        ? "a document holding no <table> at all"
        : `${named.join(", ")}${tables.length > NAMES_MAX ? `, and ${tables.length - NAMES_MAX} more` : ""}`,
      Expected: "exactly one <table>, so that no guess is made about which one holds the rows",
      Source: source,
      Fix: "point the sheet at a page or a fragment whose only table is the data",
    });
  }
  // Sorted by section and then by where it was written, so the header is the
  // header whatever order the sections came in, and a footer row lands last
  // rather than first. Nothing is dropped: a `<tfoot>` total is a row of the
  // table, and skipping it would be this reader deciding what the data means.
  const rows = tables[0].querySelectorAll("tr")
    .map((row, at) => ({ row, at, rank: SECTION_RANK[String(row.parentNode?.tagName ?? "")] ?? 1 }))
    .sort((a, b) => a.rank - b.rank || a.at - b.at)
    .map(({ row }) => row);
  if (!rows.length) {
    bad(400, `The table in this HTML body holds no rows.`, {
      Received: "a <table> holding no <tr>",
      Expected: "a header row, and a row under it for each record",
      Source: source,
      Fix: "point the sheet at a page whose table is the data",
    });
  }
  return rows.map((row, at) => {
    const fields = row.querySelectorAll("th,td");
    // A `<tr>` holding no cells writes an empty line, which the delimited reader
    // passes over -- and a row silently passed over is a row the sheet lost.
    if (!fields.length) {
      bad(400, `Row ${at + 1} of the table in this HTML body holds no cells.`, {
        Received: "a <tr> holding no <th> or <td>",
        Expected: "every row to hold the cells its header names",
        Source: source,
        Fix: "point the sheet at a page whose table is the data",
      });
    }
    return fields.map((cell) => `"${markupCell(cell).replace(/"/g, '""')}"`).join(",");
  }).join("\n");
};

// What this reader takes out of an archive, by the extension its member is named
// with: a zip names its members and nothing else in it says what any of them
// holds, so the name is the only thing there is to read a type off -- a claim to
// check and never one to trust, which is what `jsonMeant` is for. `zip` is
// deliberately absent, which is the table's half of the recursion bound below.
const ZIP_MEMBERS: Record<string, string> = {
  csv: "text/csv",
  tsv: "text/tab-separated-values",
  json: "application/json",
  ndjson: "application/x-ndjson",
  jsonl: "application/jsonl",
  xml: "application/xml",
  parquet: "application/vnd.apache.parquet",
};

// How many names a refusal spells out before it counts the rest: an archive may
// hold thousands of members and a page may hold hundreds of tables, and a refusal
// nobody can read says nothing.
const NAMES_MAX = 10;

// The end-of-central-directory record is the only fixed point in a zip -- every
// member is found through it -- and it sits at the very end behind a comment of
// up to 64k, so it is found by scanning back for its signature.
const ZIP_EOCD = 0x06054b50;
const ZIP_ENTRY = 0x02014b50;
const ZIP_LOCAL = 0x04034b50;
const ZIP_COMMENT_MAX = 65_535;

// The one value a 32-bit zip field takes to say "read this from the zip64 record
// instead", which this reader does not read.
const ZIP64 = 0xffffffff;

// CRC-32, which is the only thing a zip carries that says its bytes arrived
// whole: raw deflate has no checksum of its own, and a stored member has nothing
// at all. Ten lines rather than a dependency, and without it a member corrupted
// on the wire lands in the sheet under a green run row -- while the same payload
// gzipped is refused, because DecompressionStream checks gzip's own trailer.
const CRC_TABLE = new Uint32Array(256);
for (let i = 0; i < 256; i++) {
  let c = i;
  for (let bit = 0; bit < 8; bit++) c = c & 1 ? 0xEDB88320 ^ (c >>> 1) : c >>> 1;
  CRC_TABLE[i] = c >>> 0;
}
const crc32 = (bytes: Uint8Array): number => {
  let c = 0xFFFFFFFF;
  for (const byte of bytes) c = CRC_TABLE[(c ^ byte) & 0xFF] ^ (c >>> 8);
  return (c ^ 0xFFFFFFFF) >>> 0;
};

type ZipMember = {
  name: string;
  method: number;
  local: number;
  stored: number;
  size: number;
  crc: number;
  encrypted: boolean;
};

/** One refusal shape for every way an archive is not one. A member name is
 * sender-supplied text of up to 64k that may hold newlines, so it goes through
 * `show()` -- which quotes and bounds it -- and never into a headline: spliced
 * raw it forged an extra `Fix:` line in the block and put 64k of somebody else's
 * text into a failure row and the error log. */
const zipBad = (source: string, headline: string, received: string, fix: string): never =>
  bad(400, headline, {
    Received: received,
    Expected: "the bytes a zip writer wrote, because this body declares itself a zip",
    Source: source,
    Fix: fix,
  });

/** What a zip says it holds, read from its central directory rather than by
 * walking local headers: a member written with a data descriptor carries zeroes
 * for its sizes in the local header, and the directory is the copy that is
 * always right. Every offset is checked against the bytes actually in hand, so a
 * truncated or lying archive is a named refusal and never a read past the end. */
export const zipMembers = (raw: Uint8Array<ArrayBuffer>, source: string): ZipMember[] => {
  const view = new DataView(raw.buffer, raw.byteOffset, raw.byteLength);
  const names = new TextDecoder();
  let end = -1;
  let scanned = 0;
  for (let at = raw.byteLength - 22; at >= 0 && at >= raw.byteLength - 22 - ZIP_COMMENT_MAX; at--, scanned++) {
    // The comment length must account for every byte after the record, which is
    // how a real record is told from the same four bytes sitting inside a
    // member's compressed data or inside the comment itself. Taking the first
    // signature found read a one-member archive as an archive of none.
    if (view.getUint32(at, true) === ZIP_EOCD && at + 22 + view.getUint16(at + 20, true) === raw.byteLength) {
      end = at;
      break;
    }
  }
  if (end < 0) {
    zipBad(
      source,
      `This body is not a zip.`,
      `${raw.byteLength} bytes whose last ${scanned} hold no end-of-central-directory record`,
      "send what a zip writer wrote, or declare the type the body actually is",
    );
  }
  const count = view.getUint16(end + 10, true);
  let at = view.getUint32(end + 16, true);
  // A zip64 archive names its real counts and sizes in an extra record this does
  // not read. Either field saying so is enough: 0xffff members is 65,535 of them
  // and fits in a small archive, while 0xffffffff is four gigabytes of one.
  if (count === 0xffff || at === ZIP64) {
    zipBad(
      source,
      `This zip is a zip64 archive.`,
      `a central directory of ${count} members at offset ${at}`,
      `send a plain zip of fewer than 65535 members under ${BODY_CAP} bytes, which is the cap a body carries anyway`,
    );
  }
  const members: ZipMember[] = [];
  for (let i = 0; i < count; i++) {
    if (at + 46 > raw.byteLength || view.getUint32(at, true) !== ZIP_ENTRY) {
      zipBad(
        source,
        `A member of this zip is not where its directory says.`,
        `no directory entry for member ${i + 1} of ${count} at offset ${at} of ${raw.byteLength} bytes`,
        "send an archive whose central directory is intact",
      );
    }
    const nameLen = view.getUint16(at + 28, true);
    if (at + 46 + nameLen > raw.byteLength) {
      zipBad(
        source,
        `A member of this zip names itself past the end of the archive.`,
        `a ${nameLen}-byte name for member ${i + 1} of ${count} at offset ${at + 46} of ${raw.byteLength} bytes`,
        "send an archive whose central directory is intact",
      );
    }
    const member = {
      name: names.decode(raw.subarray(at + 46, at + 46 + nameLen)),
      method: view.getUint16(at + 10, true),
      local: view.getUint32(at + 42, true),
      stored: view.getUint32(at + 20, true),
      size: view.getUint32(at + 24, true),
      crc: view.getUint32(at + 16, true),
      // Bit 0 of the general purpose flags. An encrypted member is refused by
      // name: there is nowhere to put a passphrase, and reading it as text would
      // store the ciphertext under a green run.
      encrypted: (view.getUint16(at + 8, true) & 1) === 1,
    };
    // A per-member size marked zip64 escaped the check above and was refused as
    // a truncated archive, which told the owner to resend a complete one.
    if (member.stored === ZIP64 || member.size === ZIP64 || member.local === ZIP64) {
      zipBad(
        source,
        `This zip is a zip64 archive.`,
        `member ${i + 1} of ${count} names a zip64 size or offset`,
        `send a plain zip under ${BODY_CAP} bytes, which is the cap a body carries anyway`,
      );
    }
    members.push(member);
    at += 46 + nameLen + view.getUint16(at + 30, true) + view.getUint16(at + 32, true);
  }
  return members;
};

/** One member's bytes, checked against what the directory said they would be.
 * The local header is read for its own name and extra lengths only -- the data
 * begins past them, and they are the two fields a writer is free to spell
 * differently there than in the directory. */
export const zipData = async (
  raw: Uint8Array<ArrayBuffer>,
  member: ZipMember,
  source: string,
): Promise<Uint8Array<ArrayBuffer>> => {
  const view = new DataView(raw.buffer, raw.byteOffset, raw.byteLength);
  const named = `member ${show(member.name)}`;
  if (member.local + 30 > raw.byteLength || view.getUint32(member.local, true) !== ZIP_LOCAL) {
    zipBad(
      source,
      `A member of this zip is not where its directory says.`,
      `no local header for ${named} at offset ${member.local} of ${raw.byteLength} bytes`,
      "send an archive whose central directory is intact",
    );
  }
  const from = member.local + 30 + view.getUint16(member.local + 26, true) + view.getUint16(member.local + 28, true);
  if (from + member.stored > raw.byteLength) {
    zipBad(
      source,
      `A member of this zip runs past the end of the archive.`,
      `${named}, ${member.stored} bytes at offset ${from} of ${raw.byteLength} bytes`,
      "send the whole archive; this one is truncated",
    );
  }
  const body = raw.slice(from, from + member.stored);
  if (member.method !== 0 && member.method !== 8) {
    zipBad(
      source,
      `A member of this zip is compressed a way this reader does not take.`,
      `${named}, compression method ${member.method}`,
      "store the member or deflate it, which is what every zip writer does by default",
    );
  }
  const bytes = member.method === 0 ? body : await expand(body, "deflate-raw", `${member.name} in ${source}`);
  // The directory says how long the member is and what it checksums to. Neither
  // deflate nor a stored member carries a checksum of its own, so without this a
  // member corrupted in transit is rows in the sheet under a green run row.
  if (bytes.byteLength !== member.size) {
    zipBad(
      source,
      `A member of this zip is not the length its directory says.`,
      `${named} read as ${bytes.byteLength} bytes where the directory says ${member.size}`,
      "send the whole archive; this one is truncated or was rewritten after it was indexed",
    );
  }
  const summed = crc32(bytes);
  if (summed !== member.crc) {
    zipBad(
      source,
      `A member of this zip does not match its own checksum.`,
      `${named} sums to ${summed.toString(16)} where the directory says ${member.crc.toString(16)}`,
      "send the archive again; these bytes were corrupted in transit or at the origin",
    );
  }
  return bytes;
};

// The four bytes every parquet file opens and closes with. The footer is found
// by reading back from the end, so a body missing either copy is refused here
// rather than read past what arrived.
const PARQUET_MAGIC = "PAR1";

const parquetFramed = (bytes: Uint8Array) => {
  const magic = new TextEncoder().encode(PARQUET_MAGIC);
  const carries = (start: number) => magic.every((byte, i) => bytes[start + i] === byte);
  return bytes.byteLength >= magic.length * 2 && carries(0) && carries(bytes.byteLength - magic.length);
};

/** The rows of a parquet body. A body that declares parquet and is not one is a
 * refusal, the way xmlFeedRoot refuses a document that is not the feed it says
 * it is: an empty green run row says nothing and is never corrected. */
const parquetRows = async (bytes: Uint8Array<ArrayBuffer>, source: string): Promise<Record<string, unknown>[]> => {
  if (!parquetFramed(bytes)) {
    // Hex, because whatever is there instead is arbitrary bytes and a refusal is
    // read by a person.
    const hex = (start: number) =>
      [...bytes.subarray(start, start + PARQUET_MAGIC.length)].map((byte) => byte.toString(16).padStart(2, "0"))
        .join(" ");
    bad(400, `This body is not a parquet file.`, {
      Received: `${bytes.byteLength} bytes opening ${hex(0)} and ending ${
        hex(Math.max(0, bytes.byteLength - PARQUET_MAGIC.length))
      }`,
      Expected: `${PARQUET_MAGIC} at byte 0 and at the last four bytes, which every parquet file carries`,
      Source: source,
      Fix: "point the sheet at the parquet file itself, or declare the type this body actually is",
    });
  }
  let rows: Record<string, unknown>[];
  try {
    // An AsyncBuffer over the bytes already in hand: the reader takes the footer
    // off the end and then the pages the footer names, and every one of those
    // reads is a slice of these.
    const file = {
      byteLength: bytes.byteLength,
      slice: (start: number, end?: number) => bytes.slice(start, end).buffer,
    };
    const metadata = await parquetMetadataAsync(file);
    // One repeated value costs a few bytes however many rows hold it, so what
    // the footer declares is bounded before any of it is decoded. A stored row
    // is at least `{"":1},`, a stored cell `"":1,` and a list item `1,`, so
    // rows, cells and items past this bound never fit BODY_CAP. Only a file of
    // mostly empty nested lists, which declare values they do not store, could
    // have fitted and is refused.
    // TODO: A parquet file crafted with a false footer or page header is refused before it fills the server's memory.
    // NOTE: Bound what the footer declares. Alternative: bound the page headers too. That does not close the crafted file: hyparquet writes an RLE run of any length past the count its page declares (5 bytes became 20 million items), and its thrift reader builds a list of any declared length out of a truncated footer. Closing it takes a decoder with its own bounds, or a decode in a process with a memory cap, which the serve task's permissions do not allow.
    const held = metadata.row_groups.reduce((n, group) => n + Number(group.num_rows), 0);
    const values = metadata.row_groups.flatMap((group) => group.columns)
      .reduce((n, column) => n + Number(column.meta_data?.num_values ?? 0), 0);
    if (held + values > BODY_CAP) {
      bad(413, `This body means more rows than can be stored.`, {
        Received: `${bytes.byteLength} bytes declaring ${held} rows and ${values} values`,
        Limit: `${BODY_CAP} rows and values together, because a body is stored in ${BODY_CAP} bytes`,
        Source: source,
        Fix: "send a paged or filtered answer",
      });
    }
    rows = await parquetReadObjects({ file, metadata });
  } catch (err) {
    if (err instanceof HTTPException) throw err;
    // The codecs this reader has are snappy and none. gzip, zstd and brotli need
    // hyparquet-compressors, which is a second dependency for files this server
    // never writes, so the codec is named and the poll fails rather than 500ing.
    const codec = /compression codec:?\s*(\S+)/.exec(reason(err))?.[1];
    bad(400, codec ? `This parquet body uses a codec this server cannot read.` : `This parquet body will not open.`, {
      Received: reason(err),
      Expected: codec ? "snappy, or no compression at all" : "a parquet file this reader can open",
      Source: source,
      Fix: codec
        ? `write the file with snappy rather than ${codec}`
        : "send the file to whoever wrote it; these bytes carry the magic but not the structure",
    });
  }
  // JSON.stringify throws on a BigInt, and one arrives from an INT64 column at
  // any depth a schema nests it -- a list or a struct field carries one exactly
  // as a top-level column does, and a value read out of one and left untouched
  // crashed this door with no refusal at all rather than the 400 a bad body
  // gets everywhere else. So this walks the whole value rather than mapping
  // `Object.entries` once. Inside the safe range a BigInt is the number it is;
  // outside it, its decimal text and never a rounded number -- the worry
  // rowKeys() has about 2^53, since two distinct ids that round together are
  // one id downstream. A Uint8Array is left alone: it is a BYTE_ARRAY read with
  // no UTF8 logical type, and out of scope here.
  const parquetValue = (val: unknown): unknown =>
    typeof val === "bigint"
      ? (Number.isSafeInteger(Number(val)) ? Number(val) : val.toString())
      : val instanceof Date
      ? val.toISOString()
      : Array.isArray(val)
      ? val.map(parquetValue)
      : val !== null && typeof val === "object" && !ArrayBuffer.isView(val)
      ? Object.fromEntries(Object.entries(val as Record<string, unknown>).map(([k, v]) => [k, parquetValue(v)]))
      : val;
  return rows.map((row) => parquetValue(row) as Record<string, unknown>);
};

// How many containers deep a body may nest. ZIP_MEMBERS names no archive, so
// this is one already -- but that is a fact about a table two screens up, and a
// row added to it is exactly what this table is shaped to make easy.
const BODY_DEPTH_MAX = 2;

/** A body as the text a row stores: the JSON it means. Both doors into a net
 * sheet read through this one function, so a CSV a sender posts and a CSV a feed
 * answers land as the same rows. `source` is what a refusal names -- the url a
 * poll fetched, or the route a delivery arrived on. */
const readFeedBody = async (
  raw: Uint8Array<ArrayBuffer>,
  contentType: string,
  source: string,
  rowsPath = "",
  depth = 0,
): Promise<string> => {
  if (depth >= BODY_DEPTH_MAX) {
    bad(400, `This body nests containers deeper than one may.`, {
      Received: `${depth} containers opened before ${show(contentType)}`,
      Limit: `${BODY_DEPTH_MAX} containers per body`,
      Source: source,
      Fix: "send the file itself rather than an archive of an archive",
    });
  }
  // The type alone: a charset or a boundary rides the same header, and a
  // parameter is not part of the name.
  const how = BODY_PARSERS[contentType.split(";")[0].trim().toLowerCase()];
  if (how === "zip") {
    const members = zipMembers(raw, source);
    const named = members.flatMap((member) => {
      // A directory entry holds no bytes, and a Mac writes an AppleDouble
      // sidecar beside every member it zips -- `__MACOSX/._data.csv` next to
      // `data.csv` -- which is two members this can name where whoever made the
      // archive put one.
      const leaf = member.name.slice(member.name.lastIndexOf("/") + 1);
      if (member.name.endsWith("/") || member.name.startsWith("__MACOSX/") || leaf.startsWith("._")) return [];
      const dot = leaf.lastIndexOf(".");
      const type = dot < 0 ? undefined : ZIP_MEMBERS[leaf.slice(dot + 1).toLowerCase()];
      // The type travels with the member it was read off, because computing it
      // twice is how the filter and the read come to disagree -- and a
      // disagreement here is `undefined` handed on as a content type.
      return type === undefined ? [] : [{ member, type }];
    });
    if (named.length !== 1) {
      const held = named.length ? named.map(({ member }) => member) : members;
      const listed = held.slice(0, NAMES_MAX).map((member) => show(member.name)).join(", ");
      bad(400, `This zip holds ${named.length === 0 ? "nothing" : `${named.length} files`} this reader can take.`, {
        Received: `an archive of ${members.length} members${listed ? `: ${listed}` : ""}${
          held.length > NAMES_MAX ? `, and ${held.length - NAMES_MAX} more` : ""
        }`,
        Expected: `exactly one member named .${Object.keys(ZIP_MEMBERS).join(", .")}`,
        Source: source,
        Fix: "zip the one file this sheet is for, or point the sheet at that file itself",
      });
    }
    const { member, type } = named[0];
    if (member.encrypted) {
      bad(400, `A member of this zip is encrypted.`, {
        Received: `member ${show(member.name)}, with its encryption flag set`,
        Expected: "an archive this server can open, because there is nowhere to keep a passphrase",
        Source: source,
        Fix: "zip the file without a password",
      });
    }
    const inside = await zipData(raw, member, source);
    const where = `${member.name} in ${source}`;
    // Nothing but the member's name said this is JSON, and this server read that
    // name itself, so the claim is checked here rather than handed on: there is
    // no parser for `application/json` to hand it to. A zip member carries no
    // content type of its own, so neither this decode nor the recursive read
    // below has a declared encoding to honour: what is handed on is a
    // `ZIP_MEMBERS` name with no parameter on it.
    if (type === "application/json")
      return jsonMeant(new TextDecoder().decode(inside), where, "the member is named .json");
    return await readFeedBody(inside, type, where, rowsPath, depth + 1);
  }
  const bytes = how === "gzip" ? await expand(raw, "gzip", source) : raw;
  const xmlish = how === "xml" || how === "rss" || how === "atom";
  // The answer's own `charset`, read whatever the type is: a Latin-1 CSV served
  // as one landed as U+FFFD in a cell, which nothing downstream can tell from a
  // character the feed sent. A body that declares nothing is not sniffed -- it
  // takes the non-fatal UTF-8 decode it always took -- so the only feed this
  // moves is one whose stated label is wrong, and that one is storing the
  // replacement character today.
  const answered = contentType.match(CHARSET_PARAM)?.[1] ?? "";
  // What a gzip holds is the one thing neither door can be told: one header says
  // the body is compressed and nothing says what came out of it. Parquet is the
  // one content that says so itself, with its magic at both ends -- both, so a
  // CSV whose first header opens with those four letters stays a CSV.
  const parquet = how === "parquet" || (how === "gzip" && parquetFramed(bytes));
  const text = parquet
    // There is no text in a parquet body to decode: it is read as bytes by the
    // arm below, and a fatal decode here would refuse every file there is.
    ? ""
    : xmlish
    ? markupText(bytes, source, XML_ENCODING, answered)
    : how === "html"
    ? markupText(bytes, source, HTML_CHARSET, answered)
    : answered
    ? decodeAs(bytes, answered, source)
    : new TextDecoder().decode(bytes);
  // Past parquet, the first character that is not whitespace is the whole of a
  // gzip's sniff -- JSON opens with a bracket or a brace, and everything else is
  // read as a delimited file.
  const reading = parquet ? "parquet" : how === "gzip" ? (/^\s*[[{]/.test(text) ? "json" : "csv") : how;
  let meant: string;
  if (reading === undefined) {
    // A type on none of the list is answered as the text it arrived as, which is
    // what a JSON feed hands us already. Every other branch answers
    // `JSON.stringify` of what it read, so this is the one answer that can still
    // hold a byte nothing here has looked at.
    meant = text;
  } else if (reading === "json") {
    // Checked, and then the text that arrived is what is stored: re-serialising
    // it would change the digest that rides `meta.sig`, and a repeated body would
    // stop being recognised as one.
    meant = jsonMeant(text, source, "what came out of the gzip opens a JSON value");
  } else if (reading === "ndjson") {
    const rows: unknown[] = [];
    const lines = text.split("\n");
    for (let i = 0; i < lines.length; i++) {
      const line = lines[i].trim();
      // A blank line is no record. Every other one is a record or a refusal: a
      // line skipped for not parsing is a row the sheet silently lost.
      if (!line) continue;
      try {
        rows.push(JSON.parse(line));
      } catch (err) {
        bad(400, `Line ${i + 1} of this body is not JSON.`, {
          Received: `${show(line.slice(0, 200))}, which the JSON parser refused: ${reason(err)}`,
          Expected: "one JSON value a line, because this body declares itself NDJSON",
          Source: source,
          Fix: "fix that line, or declare the type the body actually is",
        });
      }
    }
    meant = JSON.stringify(rows);
  } else if (reading === "rss" || reading === "atom") {
    const parsed = xmlDoc(text, source, rowsPath);
    xmlFeedRoot(parsed, reading, source);
    meant = JSON.stringify(xmlRows(parsed, reading === "rss" ? "item" : "entry", source));
  } else if (reading === "xml") {
    // The whole document, not a guess at which element is the rows: generic XML
    // names no row element the way RSS and Atom do. A paged or upsert sheet says
    // where they sit with `rows_path`; on any other sheet the document is what is
    // stored and a query over it is what reads the rows out.
    meant = JSON.stringify(xmlDoc(text, source, rowsPath));
  } else if (reading === "parquet") {
    // The bytes, never `text`: parquet is the one body on this list with no text
    // in it.
    meant = JSON.stringify(await parquetRows(bytes, source));
  } else {
    // Keyed by column name, which is what every reader downstream keys on and
    // what a JSON feed hands them. `col.key` is the document's own spelling and
    // stays with the importer, the one door that writes a document.
    // An HTML table is a header and a grid already, so it is written back out as
    // a delimited file and read by the one reader every delimited body takes.
    const delimited = reading === "html" ? htmlDelimited(text, source) : text;
    const { cols, rows } = parseDelimited(delimited, {}, reading === "tsv" ? "\t" : ",", source);
    meant = JSON.stringify(rows.map((row) => Object.fromEntries(cols.map((col) => [col.name, row[col.key]]))));
  }
  // The cap on what the body means, which is what lands in the column: a body
  // arrives naming its columns once and is stored naming them on every row, so a
  // few kilobytes on the wire is megabytes here. Neither door's own check can
  // stand in for this one -- the poller's is on the bytes that arrived and
  // bodyLimit's is on the request.
  const stored = new TextEncoder().encode(meant).byteLength;
  if (stored > BODY_CAP) {
    bad(413, `This body means more rows than can be stored.`, {
      Received: `${raw.byteLength} bytes holding ${stored} once every row is keyed by column name`,
      Limit: `${BODY_CAP} bytes per body, as it is stored`,
      Source: source,
      Fix: "send a paged or filtered answer, or shorten the column names every row now carries",
    });
  }
  // Postgres text cannot hold a NUL, and the column is text because a body is
  // a body. Bytes that cannot be stored used to reach the insert and come back
  // as an unexplained 500 at the delivery door -- the one 500 a sheet's own
  // owner can trigger by accident, by pointing a protobuf sender at it -- and
  // as a failure row carrying a driver's words at the polling one. Asked of
  // what is stored rather than of what arrived: a gzip body is full of NULs and
  // what is stored is the rows that came out of it.
  const nul = meant.indexOf("\0");
  if (nul >= 0) {
    bad(400, `This body carries a byte that cannot be stored.`, {
      Received: `a NUL byte at offset ${nul} of ${meant.length}`,
      Expected: "a body with no NUL bytes; every other byte, valid UTF-8 or not, is kept as sent",
      Source: source,
      Fix: "send text or JSON; base64 the payload if it is binary",
    });
  }
  return meant;
};

// The most pages one poll reads. A feed that still has a next page here is a
// feed that never says "last", which is a loop and not a backlog: the row that
// gives up carries the page it stopped on, the sheet keeps nothing from that
// poll, and the next scheduled one starts at page one again.
export const PAGE_MAX = 100;

type Paging = { by: PageBy; param: string; path: string };

// A dotted path into an answer: at most eight names, each at most 64
// characters. `page_path`, `rows_path` and `key` are all spelled this way, and
// all three are refused against this one regex rather than three copies of it.
const NET_PATH = /^\w[\w-]{0,63}(\.\w[\w-]{0,63}){0,7}$/;

/** The value at a dotted path, or undefined where the path runs out or runs
 * through something that holds no names. Which of the two it was is the
 * caller's refusal to make: it is the one that knows what it was looking for. */
const atNames = (value: unknown, path: string): unknown => {
  let at: unknown = value;
  for (const name of path.split(".")) {
    if (typeof at !== "object" || at === null || Array.isArray(at)) return undefined;
    at = (at as Record<string, unknown>)[name];
  }
  return at;
};

/** How this feed hands out its pages, or null for the one request a sheet with
 * no `page_by` makes. Refused here, off the document, the way netRequest
 * refuses a method: a poll that cannot be built is this sheet's failure row
 * rather than a request sent wrong. */
const pageConfig = (config: { page_by?: unknown; page_param?: unknown; page_path?: unknown }): Paging | null => {
  const { page_by, page_param, page_path } = config;
  // An empty box is no paging at all, which is what a sheet that was never
  // given one means.
  if (page_by === undefined || page_by === null || page_by === "") return null;
  if (typeof page_by !== "string" || !(PAGE_BY as readonly string[]).includes(page_by)) {
    throw new Error(
      explain("That is not a way this server reads a feed's pages.", {
        Received: show(page_by),
        Expected: `one of ${PAGE_BY.join(", ")}, or nothing at all for a feed that answers in one page`,
        Source: "the page_by field on this net-http sheet",
        Fix: `spell it ${PAGE_BY.join(" or ")}`,
      }),
    );
  }
  const by = page_by as PageBy;
  // A link feed names the whole url of its next page, so it needs no parameter
  // and is not asked for one.
  if (by !== "link" && !(typeof page_param === "string" && /^[A-Za-z0-9_.-]{1,64}$/.test(page_param))) {
    throw new Error(
      explain(`A ${by}-paged feed is asked for its next page by a query parameter.`, {
        Received: show(page_param),
        Expected: "letters, digits, dot, dash or underscore, at most 64 of them",
        Source: "the page_param field on this net-http sheet",
        Fix: by === "cursor"
          ? "name the parameter this feed takes its next-page cursor in, such as `cursor` or `page_token`"
          : `name the parameter this feed takes its ${by} in, such as \`${by}\``,
      }),
    );
  }
  if (by === "cursor" && !(typeof page_path === "string" && NET_PATH.test(page_path))) {
    throw new Error(
      explain("A cursor-paged feed names where in its answer the next cursor sits.", {
        Received: show(page_path),
        Expected: "a dotted path of at most eight names, such as `meta.next`",
        Source: "the page_path field on this net-http sheet",
        Fix: "write the path to the field this feed holds its next-page cursor in",
      }),
    );
  }
  return {
    by,
    param: by === "link" ? "" : String(page_param),
    path: by === "cursor" ? String(page_path) : "",
  };
};

type Storing = { mode: NetMode; key: string; rowsPath: string };

/** What a good run does to the runs before it, and where in an answer its rows
 * sit. Refused here, off the document, the way pageConfig refuses a paging
 * mode: a poll that cannot be built is this sheet's failure row rather than a
 * request sent wrong. An empty box is what a sheet that was never given one
 * means -- append, the whole log, which is what every feed did before there
 * was a mode. */
const storeConfig = (config: { mode?: unknown; key?: unknown; rows_path?: unknown }): Storing => {
  const { mode, key, rows_path } = config;
  const spelled = mode === undefined || mode === null || mode === "" ? "append" : mode;
  if (typeof spelled !== "string" || !(NET_MODES as readonly string[]).includes(spelled)) {
    throw new Error(
      explain("That is not a way this server stores a feed's runs.", {
        Received: show(mode),
        Expected: `one of ${NET_MODES.join(", ")}, or nothing at all for a feed that keeps every run`,
        Source: "the mode field on this net-http sheet",
        Fix: `spell it ${NET_MODES.join(" or ")}`,
      }),
    );
  }
  const storing = spelled as NetMode;
  const named = key === undefined || key === null ? "" : key;
  if (storing === "upsert" && !(typeof named === "string" && NET_PATH.test(named))) {
    throw new Error(
      explain("An upsert feed names the field its rows are identified by.", {
        Received: show(key),
        Expected: "a dotted path of at most eight names, such as `id` or `attributes.id`",
        Source: "the key field on this net-http sheet",
        Fix: "write the path to the field every row of this feed holds its identity in",
      }),
    );
  }
  // A key under a mode that supersedes nothing is a sheet whose owner believes
  // it is deduplicating. Refused rather than ignored: the belief is the bug.
  if (storing !== "upsert" && named !== "") {
    throw new Error(
      explain(`A ${storing} feed supersedes nothing by key.`, {
        Received: `mode ${storing} beside key ${show(key)}`,
        Expected: "a key under upsert alone, which is the mode that reads one",
        Source: "the mode and key fields on this net-http sheet",
        Fix: "set the mode to upsert, or take the key out",
      }),
    );
  }
  const path_ = rows_path === undefined || rows_path === null ? "" : rows_path;
  if (path_ !== "" && !(typeof path_ === "string" && NET_PATH.test(path_))) {
    throw new Error(
      explain("That is not where in an answer this server reads a feed's rows.", {
        Received: show(rows_path),
        Expected: "a dotted path of at most eight names, such as `data`, or nothing at all",
        Source: "the rows_path field on this net-http sheet",
        Fix: "name the field this feed holds its rows in, or take rows_path out",
      }),
    );
  }
  return { mode: storing, key: String(named), rowsPath: String(path_) };
};

const withParam = (url: string, param: string, value: string): string => {
  const target = new URL(url);
  target.searchParams.set(param, value);
  return target.href;
};

/** The value at a dotted path in a page's parsed body: the cursor the next page
 * is asked for by. Nothing, null and "" all mean this page was the last, which
 * is the whole of a cursor feed's stop condition -- but only where the path
 * itself was hollow, a name genuinely missing from an object that held the
 * names before it. A name met along the way that is not an object (a string,
 * a number, an array) is not a missing field; it is page_path aimed at
 * something that was never going to hold a next name, and reading that the
 * same way as "done" would run a misconfigured feed one page short forever,
 * a 200 in its log and nothing to say why. */
const atPath = (parsed: unknown, path: string, url: string, number: number): string | null => {
  let at: unknown = parsed;
  const names = path.split(".");
  for (const [i, key] of names.entries()) {
    if (at === null || at === undefined) {
      // A name before the last that page one does not hold is a path this feed
      // never had -- an envelope renamed under a stored page_path read as "no
      // next page" on every poll, and the feed was one page long forever with
      // a green run row. A later page dropping the envelope is the feed's own
      // way of saying there is no next, and stays one.
      if (number === 1 && i > 0) {
        throw new Error(
          explain("This feed's first page holds nothing where page_path says the next cursor sits.", {
            Received: `nothing at ${names.slice(0, i).join(".")} on page 1`,
            Expected: `an object at ${
              names.slice(0, i).join(".")
            }, on page 1 at least; a later page may drop it to say there is no next`,
            Source: url,
            Fix: "point page_path at the field this feed holds its next-page cursor in",
          }),
        );
      }
      return null;
    }
    if (typeof at !== "object" || Array.isArray(at)) {
      throw new Error(
        explain("This feed's page_path runs through a field that is not an object.", {
          Received: `${path} passes through ${show(at)}`,
          Expected: "an object at every name before the last",
          Source: url,
          Fix: "point page_path at the field this feed holds its next-page cursor in",
        }),
      );
    }
    at = (at as Record<string, unknown>)[key];
  }
  if (at === null || at === undefined || at === "") return null;
  if (typeof at === "string" || typeof at === "number") return String(at);
  throw new Error(
    explain("This feed's next-page cursor is not a value that can be sent back.", {
      Received: `${path} holds ${show(at)}`,
      Expected: "text or a number at that path, or nothing at all on the last page",
      Source: url,
      Fix: "point page_path at the field this feed holds its next-page cursor in",
    }),
  );
};

// RFC 8288: `<url>; rel="next"`, among however many other links one header
// carries. The quotes are optional, the parameters come in any order, and a
// rel may name several relations at once, space-separated inside the one
// quoted value.
const LINK = /<([^>]+)>([^,<]*)/g;
const REL = /rel\s*=\s*"?([^",]*)"?/i;
const linkNext = (header: string | null): string | null => {
  for (const [, target, params] of (header ?? "").matchAll(LINK)) {
    // Split into whole tokens rather than testing the value for the
    // substring "next": `\bnext\b` alone still matches inside "x-next" or
    // "archive-next", since a hyphen is a word boundary on both sides.
    const rels = (params.match(REL)?.[1] ?? "").trim().toLowerCase().split(/\s+/);
    if (rels.includes("next")) return target.trim();
  }
  return null;
};

/** The rows a feed that makes one request named with `rows_path`. The paged path
 * reads the same field through `pageRows`, and a sheet with no `page_by` read it
 * nowhere at all: the envelope was stored whole and a `rows_path` set on it did
 * nothing, which is the shape a generic XML feed and a JSON feed answering an
 * envelope both land in. There is no guess here and none in `pageRows` either --
 * the sheet said where its rows are, and an answer that holds something else
 * there is this poll's failure row. */
const namedRows = (text: string, rowsPath: string, url: string): unknown[] => {
  let parsed: unknown;
  try {
    parsed = JSON.parse(text);
  } catch (err) {
    throw new Error(
      explain("This feed names where its rows sit, and its answer is not JSON.", {
        Received: `${text.length} characters the JSON parser refused: ${reason(err)}`,
        Expected: `an answer holding an array of rows at ${rowsPath}`,
        Source: url,
        Fix: "take rows_path out, or point the sheet at an endpoint whose answer holds its rows in a field",
      }),
    );
  }
  // An answer that is already the rows has no envelope for rows_path to name, and
  // reading the setting as satisfied would hide the sheet that is wrong about its
  // own feed. An RSS or Atom body arrives here as the items, a CSV as its rows,
  // so this is the sheet saying something its feed cannot mean.
  if (Array.isArray(parsed)) {
    throw new Error(
      explain("This feed already answers an array of rows, and rows_path names a field around one.", {
        Received: `${parsed.length} rows, under a sheet whose rows_path is ${rowsPath}`,
        Expected: "an answer holding its rows in a named field, or no rows_path at all",
        Source: url,
        Fix: "take rows_path out: an RSS or Atom feed, a CSV and a bare JSON array each answer their rows already",
      }),
    );
  }
  const at = atNames(parsed, rowsPath);
  if (!Array.isArray(at)) {
    throw new Error(
      explain("This feed's answer holds no rows where rows_path says they sit.", {
        Received: `${rowsPath} holds ${show(at)}`,
        Expected: `an array of rows at ${rowsPath}`,
        Source: url,
        Fix: "point rows_path at the field this feed holds its rows in, or take rows_path out",
      }),
    );
  }
  // The guard `xmlRows` puts on an `<item>`, for the same reason: a row keyed by
  // nothing is not a row, and an array of scalars stored as rows makes `shapeOf`
  // answer null for the whole run -- so there is never a shape, never a
  // `shape_change`, and POLL_OK grades the sheet healthy at zero usable rows for
  // as long as it exists.
  for (let i = 0; i < at.length; i++) {
    const row = at[i];
    if (typeof row !== "object" || row === null || Array.isArray(row)) {
      throw new Error(
        explain("A row this feed names holds no named fields.", {
          Received: `${show(row)} as row ${i + 1} of ${at.length} at ${rowsPath}`,
          Expected: `every row at ${rowsPath} to hold named fields, because a row keyed by nothing is not a row`,
          Source: url,
          Fix: "point rows_path at the field this feed holds its records in, or take rows_path out",
        }),
      );
    }
  }
  return at;
};

/** One page's rows, and what the whole page parsed to. Every page is JSON: the
 * array named by `rows_path`, or the array of rows itself, or -- under `cursor`
 * and `link`, whose next page is named in an envelope around the rows -- an
 * object whose one array-valued key holds them. Two arrays is a guess this
 * refuses by name: `{warnings: [], items: [...]}` read as no rows at all, every
 * page, with a green run row, and `rows_path` is how a feed that answers two on
 * purpose (JSON:API's `data` beside `included`) says which one is the answer. A
 * page that is neither is this poll's failure row, naming the page it arrived
 * on and what arrived instead. */
const pageRows = (
  paging: Paging,
  rowsPath: string,
  text: string,
  number: number,
  url: string,
): { rows: unknown[]; parsed: unknown } => {
  let parsed: unknown;
  try {
    parsed = JSON.parse(text);
  } catch (err) {
    throw new Error(
      explain(`Page ${number} of this feed is not JSON.`, {
        Received: `${text.length} characters the JSON parser refused: ${reason(err)}`,
        Expected: "one page of JSON rows",
        Source: url,
        Fix: "point the sheet at an endpoint that answers JSON, or take its page_by out",
      }),
    );
  }
  // Named, so nothing is guessed: the sheet says where its rows are and every
  // page answers there or the poll says so. Read before the array itself, since
  // a feed whose envelope holds the rows under `data` may also answer a bare
  // array on a page that is empty, and reading that as the rows would hide the
  // page that dropped the envelope.
  if (rowsPath) {
    const at = atNames(parsed, rowsPath);
    if (!Array.isArray(at)) {
      throw new Error(
        explain(`Page ${number} of this feed holds no rows where rows_path says they sit.`, {
          Received: `${rowsPath} holds ${show(at)}`,
          Expected: `an array of rows at ${rowsPath}, on every page`,
          Source: url,
          Fix: "point rows_path at the field this feed holds its rows in, or take rows_path out",
        }),
      );
    }
    return { rows: at, parsed };
  }
  if (Array.isArray(parsed)) return { rows: parsed, parsed };
  const envelope = typeof parsed === "object" && parsed !== null ? parsed as Record<string, unknown> : null;
  // The envelope is an answer only where the next page is named inside it. A
  // `page` or an `offset` feed says "no more" with an empty array, and an
  // object arriving where that array belongs is a feed answering something
  // else -- an error page, a count, a single record.
  const arrays = envelope && (paging.by === "cursor" || paging.by === "link")
    ? Object.entries(envelope).filter(([, value]) => Array.isArray(value))
    : [];
  if (arrays.length === 1) return { rows: arrays[0][1] as unknown[], parsed };
  if (arrays.length > 1) {
    throw new Error(
      explain(`Page ${number} of this feed holds more than one array.`, {
        Received: `arrays at ${arrays.map(([key]) => key).join(", ")}`,
        Expected:
          "one array of rows in the envelope, or the array itself, so that no guess is made about which one is the rows",
        Source: url,
        Fix: "point the sheet at the endpoint that answers the rows themselves",
      }),
    );
  }
  throw new Error(
    explain(`Page ${number} of this feed is not an array of rows.`, {
      Received: envelope ? `an object holding ${Object.keys(envelope).join(", ") || "nothing"}` : show(parsed),
      Expected: paging.by === "cursor" || paging.by === "link"
        ? "a JSON array of rows, or an object holding one"
        : "a JSON array of rows",
      Source: url,
      Fix: "point the sheet at the endpoint that answers the rows themselves",
    }),
  );
};

/** Where this feed's next page is, or null when the page just read was the last
 * one. Each mode says so its own way: a `page` and an `offset` feed answer an
 * empty array, a `cursor` feed holds nothing at page_path, and a `link` feed
 * stops naming one. */
const nextPage = (
  paging: Paging,
  from: string,
  origin: string,
  res: Response,
  page: { rows: unknown[]; parsed: unknown },
  read: number,
  number: number,
): string | null => {
  switch (paging.by) {
    case "page":
      return page.rows.length ? withParam(from, paging.param, String(number + 1)) : null;
    case "offset":
      return page.rows.length ? withParam(from, paging.param, String(read)) : null;
    case "cursor": {
      const next = atPath(page.parsed, paging.path, from, number);
      return next === null ? null : withParam(from, paging.param, next);
    }
    case "link": {
      const named = linkNext(res.headers.get("link"));
      if (named === null) return null;
      const target = URL.parse(named, from);
      // safeFetch refuses a private address on every page whatever this says,
      // so this is not the SSRF guard. It is the rule that a feed cannot walk
      // the poller off the host its sheet names, one Link header at a time --
      // scheme and port included, since a downgrade to plain http is still a
      // different door than the one the sheet was pointed at.
      if (!target || target.origin !== origin) {
        throw new Error(
          explain("This feed's next page is not on the host this sheet names.", {
            Received: `${show(named)}, from the Link header of page ${number}`,
            Expected: `a next-page url on ${origin}`,
            Source: from,
            Fix: "point the sheet at the host that pages, or take its page_by out",
          }),
        );
      }
      return target.href;
    }
  }
};

/** The columns a body answered with, and the JSON type each carries: the keys
 * of the objects in an array, or of the one object, in name order. A body that
 * is not JSON, or is JSON of some other shape, has none. A key that is null
 * everywhere is "null", which is not a type to be retyped from. */
const shapeOf = (text: string): Record<string, string> | null => {
  let parsed: unknown;
  try {
    parsed = JSON.parse(text);
  } catch {
    return null;
  }
  const rows = Array.isArray(parsed) ? parsed : [parsed];
  const objects = rows.filter((row): row is Record<string, unknown> =>
    typeof row === "object" && row !== null && !Array.isArray(row)
  );
  if (!objects.length) return null;
  const shape: Record<string, string> = {};
  for (const row of objects) {
    for (const [key, value] of Object.entries(row)) {
      const type = value === null ? "null" : Array.isArray(value) ? "array" : typeof value;
      if (shape[key] === undefined || shape[key] === "null") shape[key] = type;
    }
  }
  return Object.fromEntries(Object.keys(shape).sort().map((key) => [key, shape[key]]));
};

/** What one run's columns are beside the run before's, or null when nothing
 * is: names added, names dropped, and names whose type changed. */
const shapeChange = (
  before: Record<string, string>,
  after: Record<string, string>,
): { added: string[]; dropped: string[]; retyped: string[] } | null => {
  // Sorted, because a shape read back out of jsonb has its keys in
  // Postgres's order, not the one it was written in.
  const added = Object.keys(after).filter((key) => !(key in before)).sort();
  const dropped = Object.keys(before).filter((key) => !(key in after)).sort();
  const retyped = Object.keys(before).filter((key) =>
    key in after && before[key] !== after[key] && before[key] !== "null" && after[key] !== "null"
  ).sort();
  return added.length || dropped.length || retyped.length ? { added, dropped, retyped } : null;
};

/** Which earlier runs one good run supersedes: the value at `key` on every row
 * of the body, sorted and deduplicated. The body is the array itself -- what a
 * paged poll concatenated, and what a one-page feed answers -- or the array at
 * `rows_path` in the envelope around it. A row holding nothing at `key` is
 * refused by its position rather than skipped: a run that quietly dropped half
 * its keys supersedes half of what it should, and the sheet keeps two rows for
 * the one record. The rows are bounded by BODY_CAP, which is what the whole
 * body had to fit inside before it reached here. */
const rowKeys = (storing: Storing, body: string): string[] => {
  let parsed: unknown;
  try {
    parsed = JSON.parse(body);
  } catch (err) {
    throw new Error(
      explain("An upsert feed answers JSON rows.", {
        Received: `${body.length} characters the JSON parser refused: ${reason(err)}`,
        Expected: "an array of rows, or an envelope holding one at rows_path",
        Source: "the body this poll answered with",
        Fix: "point the sheet at an endpoint that answers JSON rows, or set the mode back to append",
      }),
    );
  }
  const rows = Array.isArray(parsed) ? parsed : storing.rowsPath ? atNames(parsed, storing.rowsPath) : undefined;
  if (!Array.isArray(rows)) {
    throw new Error(
      explain("An upsert feed answers an array of rows.", {
        Received: storing.rowsPath ? `${storing.rowsPath} holds ${show(rows)}` : show(parsed),
        Expected: "a JSON array of rows, or an envelope naming one in rows_path",
        Source: "the body this poll answered with",
        Fix: "name the field the rows sit in as rows_path, or set the mode back to append",
      }),
    );
  }
  const keys = new Set<string>();
  for (const [i, row] of rows.entries()) {
    const at = atNames(row, storing.key);
    if (typeof at !== "string" && typeof at !== "number") {
      throw new Error(
        explain("A row of this upsert feed holds no key.", {
          Received: `row ${i + 1} of ${rows.length} holds ${show(at)} at ${storing.key}`,
          Expected: `text or a number at ${storing.key} on every row`,
          Source: "the body this poll answered with",
          Fix: "point key at the field every row of this feed is identified by",
        }),
      );
    }
    // JSON has no integer past 2^53: `JSON.parse` already rounded this one
    // before this function saw it, so two distinct ids can arrive equal, and
    // trusting the rounded value would silently fold two records into one --
    // the opposite of what upsert promises. `Number.isSafeInteger` is the
    // whole check: it is false exactly where a round trip through JSON may
    // have moved the value.
    if (typeof at === "number" && !Number.isSafeInteger(at)) {
      throw new Error(
        explain("A row of this upsert feed holds a key past safe precision.", {
          Received: `row ${i + 1} of ${rows.length} holds ${at} at ${storing.key}, already rounded by JSON parsing`,
          Expected: `an integer within ±${Number.MAX_SAFE_INTEGER} at ${storing.key}, or that field sent as a string`,
          Source: "the body this poll answered with",
          Fix: "ask the source to send this field as a JSON string, and point key at it the same",
        }),
      );
    }
    keys.add(String(at));
  }
  // Sorted, so two runs holding the same records hold the same list however
  // the feed ordered them.
  return [...keys].sort();
};

// Every write to this log trims behind itself, the failures included: a feed
// that only ever fails used to grow until the first success trimmed it.
const netRow = async (
  sheet_id: string,
  method: Method,
  body: string,
  meta: Record<string, unknown>,
  storing: Storing | null,
  now: number,
): Promise<void> => {
  const status = Number(meta.status);
  const good = status >= 200 && status < 300;
  // Only a good run supersedes anything, and `storing` is null on every row
  // that is the log's rather than the feed's: a retry and a caught refusal
  // append whatever the sheet says, because a feed that emptied its sheet on
  // one bad poll is the whole of what replace must never do.
  const keys = storing?.mode === "upsert" && good ? rowKeys(storing, body) : null;
  const wrote = keys ? { ...meta, keys } : meta;
  let inserted = false;
  await sql.begin(async (tx: Sql) => {
    // A body this sheet already holds is not appended again. The digest of a
    // good run's body rides `meta.sig`, the slot a delivery's signature takes,
    // so the index that refuses a replayed delivery refuses the repeat; the row
    // it matches moves to now, the way a 304 moves the row before it, and says
    // it came again. A failure row carries no digest and is never a repeat.
    const [stored] = await tx`
      insert into net (sheet_id, method, body, meta) values (${sheet_id}, ${method}, ${body}, ${sql.json(wrote)})
      on conflict (sheet_id, (meta->>'sig')) do nothing returning net_id
    `;
    inserted = !!stored;
    const [moved] = stored ? [stored] : await tx`
      update net set created_at = now(), meta = ${sql.json({ ...wrote, repeated: true })}
      where sheet_id = ${sheet_id} and meta->>'sig' = ${String(meta.sig)}
      returning net_id
    `;
    if (!good || meta.shape_change || !storing || storing.mode === "append") return;
    // The row this run is, whether it was inserted or was the repeat that moved
    // to now. Nothing else can have happened: the insert is refused only by the
    // digest index, and the row it matched is the one the update just took.
    if (!moved) {
      throw new Error(
        explain("This run neither landed nor matched a row already here.", {
          Received: `no row for sig ${show(meta.sig)}`,
          Expected: "one row, inserted or moved, before earlier runs are superseded",
          Source: `net rows for ${sheet_id}`,
          Fix: "nothing supersedes anything until this is understood; the next poll appends again",
        }),
      );
    }
    if (storing.mode === "replace") {
      // The sheet holds the newest good run alone. The failure rows stay: they
      // are the log saying why a poll answered nothing, and taking them would
      // take the evidence along with the data POLL_OK never counted.
      await tx`
        delete from net n where n.sheet_id = ${sheet_id} and n.net_id <> ${moved.net_id} and ${POLL_OK()}
      `;
      return;
    }
    // The runs this one supersedes are the ones that answered for a record it
    // answered for again. A run holding none of them -- a failure row, a run
    // from before the key was named -- is untouched: the run log stays the
    // unit, and the key says which of them this one replaces. A run that
    // answered no rows names no record and so supersedes nothing; asking
    // Postgres `?| '{}'` would be the same answer at the cost of a round trip.
    if (keys?.length) {
      await tx`
        delete from net n
        where n.sheet_id = ${sheet_id} and n.net_id <> ${moved.net_id}
          and (case when jsonb_typeof(n.meta->'keys') = 'array' then n.meta->'keys' end) ?| ${keys}
      `;
    }
  });
  await trimNet(sheet_id);
  // A body that landed is a change to the feed. A failure row is the log's
  // and not the feed's: a receiver told about every failed poll would hear
  // one a minute about nothing arriving.
  if (good) touch(sheet_id.split(":")[1]);
  // A repeat moved a row this sheet already held, so nothing new arrived.
  if (good && inserted) upstreamChanged(sheet_id, now);
};

/** One feed, polled now: the request the sheet describes, the row it writes and
 * the due time it earns. The tick below walks the due sheets over it and
 * POST /library/:id/run hands it the one sheet a person asked for, so running
 * on the timer and running on demand are the same code and cannot drift. */
export const pollNetSheet = async (
  sheet_id: string,
  doc_id: string,
  fetcher = safeFetch,
  now = Date.now(),
  since?: string,
): Promise<void> => {
  // Where this sheet was due before the poll, so a paused one can be put back
  // exactly as it was: a paused feed is looked at on every tick, and a feed
  // started again is due when it always was rather than an hour from now.
  const wasDue = netDue.get(sheet_id);
  netDue.set(sheet_id, now + 3600_000);
  // The only set here that can introduce a key: every later one is this same
  // sheet, and Map.set on a key it holds keeps its position.
  bound(netDue, RATE_LIMIT_KEYS_MAX);
  // Declared out here so the catch can name the request it failed on. The
  // body is the sheet's own text and not what its templates resolve to: the
  // failure row is built from these four, and a token must not reach the log.
  let url = `sheet ${sheet_id}`;
  let headers: Record<string, string> = {};
  let method: Method = "GET";
  let body: string | undefined;
  // The watermark this feed had already reached, out here for the same
  // reason: it rides every row this poll writes, the failures among them.
  // The newest row is where this feed's state lives, and a failed poll that
  // dropped the watermark asked the feed for all of history on the next one
  // -- the single thing the cursor exists to prevent. The validators do not
  // travel with it: a 304 moves the row the validator came with, and a
  // failure row does not hold that body.
  // `interval` rides it too, for GET /status: a poll that throws before its
  // schedule is read keeps the hour the due map just assumed.
  // `shape` rides it as well, so a failed poll does not hide a change of columns
  // between the good runs on either side of it.
  const carried: { cursor?: string; interval: number; shape?: Record<string, string> } = { interval: 3600 };
  try {
    // The last row is where this feed's state lives: the validators the last
    // good body carried, the watermark it was fetched at, and how many
    // failures have happened in a row since. It lives in `net.meta` rather
    // than in the automerge document because that document is what sync hands
    // every viewer and what the user edits -- a poller writing to it every
    // tick would fight those edits and mint a change for every open browser.
    //
    // Read before anything about the config can throw. A method the sheet
    // spells DELETE, a url that will not parse and a document that will not
    // load all land in the catch below, and a failure row written without the
    // watermark in hand is a feed asked for all of history on the next poll.
    // By created_at first: a repeat moves an older row to now and keeps its net_id.
    const [prev]: {
      net_id: string;
      meta: {
        etag?: string;
        last_modified?: string;
        cursor?: string;
        attempt?: number;
        shape?: Record<string, string> | null;
      };
    }[] = await sql`
      select net_id, meta from net where sheet_id = ${sheet_id} and meta->>'scheme' is null
      order by created_at desc, net_id desc limit 1
    `;
    const was = prev?.meta ?? {};
    if (was.cursor) carried.cursor = String(was.cursor);
    if (was.shape) carried.shape = was.shape;
    const config = (await automerge.find<{ data: [NetHttp] }>(doc_id as AnyDocumentId)).doc()?.data?.[0];
    if (!config) throw new Error("The document has no config in data[0].");
    // Obeyed before anything else the document says: nothing is fetched and
    // nothing is written down. The due time goes back to what it was rather
    // than forward, so a feed started again is due when it always was and a
    // paused one is looked at on every tick instead of once an hour.
    if (config.paused) {
      if (wasDue === undefined) netDue.delete(sheet_id);
      else netDue.set(sheet_id, wasDue);
      return;
    }
    const next = nextDue(sheet_id, config, now);
    netDue.set(sheet_id, next.due);
    carried.interval = next.interval;
    if (!config.url) return;
    url = config.url;
    headers = parseNetHeaders(config.headers);
    ({ method, body } = netRequest(config));
    const pointed = new URL(url);
    const host = pointed.hostname;
    // The identity a `link` page must stay on: scheme and host together, so
    // a next page cannot downgrade to plain http on the same host either.
    // `host` alone still keys the per-host request gap below, which cares
    // about the wire and not the scheme.
    const origin = pointed.origin;
    const holdoff = hostDue.get(host) ?? 0;
    // Waiting out what another sheet on this host was told. Nothing ran, so
    // there is nothing to log.
    if (holdoff > now) {
      netDue.set(sheet_id, holdoff);
      return;
    }
    // Resolved into a separate object. `headers` is what a failure row is
    // built from, so a resolved token cannot reach the log even if curlFor
    // one day prints more than the keys. The conditional headers are ours and
    // not the sheet's, for that rule in reverse: the repro line's job is to
    // fetch the body by hand, and a conditional request answers 304.
    // A backfill asks from a watermark the validators were not taken at, so a
    // 304 to it would answer a question nobody asked.
    const sending = {
      ...await resolveSecrets(sheet_id, headers),
      ...(since === undefined && was.etag ? { "If-None-Match": was.etag } : {}),
      ...(since === undefined && was.last_modified ? { "If-Modified-Since": was.last_modified } : {}),
    };
    const from = since ?? (was.cursor ? String(was.cursor) : "");
    // The body is templated where a header already was, and resolved into a
    // second object for the same reason. `{{cursor}}` is the watermark the
    // cursor parameter would have carried; the first poll has none, and asks
    // for everything the way an unset parameter does.
    const sendingBody = body === undefined ? undefined : (await resolveSecrets(sheet_id, {
      body: body.replaceAll("{{cursor}}", from),
    }))
      .body;
    // The watermark is when the last good poll started, not when it finished:
    // a row created while that request was in flight is asked for twice
    // rather than missed once. It rides every good run, so a sheet that
    // gains a cursor later resumes from its last poll instead of re-reading
    // history it has already logged.
    if (config.cursor) {
      if (!/^[A-Za-z0-9_.-]{1,64}$/.test(config.cursor)) {
        throw new Error(
          explain("This sheet's cursor is not the name of a query parameter.", {
            Received: show(config.cursor),
            Expected: "letters, digits, dot, dash or underscore, at most 64 of them",
            Source: "the cursor field on this net-http sheet",
            Fix: "name the parameter this feed takes a since-value in, such as `since` or `updated_after`",
          }),
        );
      }
      if (from) url = withParam(url, config.cursor, from);
    }
    // How this feed hands out its pages, and where page one is: a page number
    // and an offset ride the first request, a cursor and a Link header only
    // arrive with an answer. A sheet with no `page_by` makes the one request
    // it always made, and `url` is what it always was.
    const paging = pageConfig(config);
    // What this run does to the runs before it, and where in the answer its
    // rows sit. Read here, beside the paging, so a sheet whose mode or key
    // cannot be followed is a failure row before a request goes out rather
    // than a good run that supersedes the wrong thing.
    const storing = storeConfig(config);
    // `pageStart` and `nextPage` overwrite `paging.param` on every request a
    // paged mode sends, page one included. Naming it the same as `cursor`
    // does not fail to parse -- both are lone parameter names -- so the two
    // features would silently fight instead: the since-value `cursor` wrote
    // onto the url a moment ago is gone before the request goes out, and
    // every poll re-reads the feed from its start.
    if (paging && config.cursor && paging.param === config.cursor) {
      throw new Error(
        explain("page_param is the same query parameter as this sheet's own cursor.", {
          Received: `both page_param and cursor name ${show(paging.param)}`,
          Expected: "two different parameter names -- paging overwrites this one on every request",
          Source: "the page_param and cursor fields on this net-http sheet",
          Fix: "name page_param something else, such as `page` or `after`",
        }),
      );
    }
    // Page one: a `page` feed counts from one and an `offset` feed from zero,
    // each in the parameter the sheet names. A `cursor` feed is asked for
    // nothing on its first request -- it has no cursor until an answer
    // carries one -- and a `link` feed is asked exactly as the sheet writes it.
    if (paging?.by === "page") url = withParam(url, paging.param, "1");
    if (paging?.by === "offset") url = withParam(url, paging.param, "0");
    const started = Date.now();
    // A string instead of a response is a failure off the wire: a timeout, a
    // reset. Everything safeFetch refuses on its own arrives as an
    // HTTPException instead, because a private address or a redirect loop
    // answers a retry exactly as it answered this one.
    const request = (target: string) =>
      fetcher(target, sending, method, sendingBody).catch((err) => {
        if (err instanceof HTTPException) throw err;
        return reason(err);
      });
    // A 5xx and a 429 are the host saying "later". A 404, a 401, an SSRF
    // refusal are a "no", and retrying a "no" is noise on top of the failure
    // row that already answered it. Said on page one or on page five, it is
    // one answer about the whole poll: the pages already read are dropped and
    // the retry starts at page one again, because a feed that ran out of
    // patience halfway has no place to resume from.
    const later = async (answer: Response | string, at: string): Promise<void> => {
      const answered = typeof answer === "string" ? null : answer;
      const detail = typeof answer === "string" ? answer : new TextDecoder().decode(await readBody(answer));
      const after = answered?.headers.get("retry-after") ?? null;
      // The wait is the host's and not this sheet's, so it holds every sheet
      // pointed there. It is a floor and not a schedule: this sheet takes the
      // later of it and its own backoff, which is what the host asked for.
      if (after !== null) holdHost(host, now + retryAfterMs(after, now));
      const attempt = Number(was.attempt ?? 0) + 1;
      // Read back out of jsonb, so it is guarded like every other read out of
      // jsonb: a count that is not a whole number lands as NaN in the next
      // due time, and a sheet due at NaN is due on every tick forever.
      if (!Number.isInteger(attempt) || attempt < 1) {
        throw new Error(
          explain("This feed's last run recorded a failure count that cannot be read.", {
            Received: `attempt: ${JSON.stringify(was.attempt)}`,
            Expected: "a whole number of failures in a row, or nothing at all",
            Source: `meta on the newest row of ${sheet_id}`,
            Fix: "delete that row; the next poll starts the count again",
          }),
        );
      }
      if (attempt >= RETRY_MAX) {
        throw new Error(
          explain(`This feed has failed ${attempt} polls in a row, which is the retry bound.`, {
            Received: `${attempt} failures, the last of them: ${detail.slice(0, 200)}`,
            Expected: `a 2xx within ${RETRY_MAX} attempts`,
            Source: at,
            Fix: "fix the feed or the sheet; the next scheduled poll starts the count again",
          }),
        );
      }
      const wait = Math.max(hostDue.get(host) ?? 0, now + RETRY_BACKOFF_MS * 2 ** (attempt - 1));
      netDue.set(sheet_id, wait);
      // `at` is the page this answer actually came from, page one or a
      // later one: a reader who pastes the failure row's repro must reach
      // the request that failed, not always the first one this poll sent.
      await netRow(
        sheet_id,
        method,
        JSON.stringify({
          ...fetchFailure(at, headers, answered, detail, method, body),
          attempt,
          retry_at: new Date(wait).toISOString(),
        }),
        { status: answered?.status ?? 0, ms: Date.now() - started, bytes: detail.length, attempt, ...carried },
        null,
        now,
      );
    };
    const res = await request(url);
    // Asked once; the next sheet on this host in the same cycle steps over it.
    // The pages after this one go out back to back: the gap is between
    // cycles, and one poll is one reader walking one feed to its end.
    holdHost(host, now + HOST_GAP_MS);
    if (typeof res === "string" || res.status === 429 || res.status >= 500) {
      await later(res, url);
      return;
    }
    const kept = {
      etag: validator(res.headers.get("etag")) ?? was.etag ?? null,
      last_modified: validator(res.headers.get("last-modified")) ?? was.last_modified ?? null,
      // Now after a backfill too: asking from `since` fetched everything up to now.
      cursor: new Date(now).toISOString(),
    };
    if (res.status === 304) {
      // A 304 is a healthy poll that appended nothing: the feed answered, and
      // what it answered is that the row already here is still current.
      // POLL_OK and library:freshness both grade meta->>'status' between 200
      // and 299, so the run is recorded as the 200 it semantically is and
      // `not_modified` keeps the status that came off the wire -- otherwise a
      // daily file polled hourly reads as a dead feed. Moving that row's
      // created_at rather than appending an empty one is what a quiet alert
      // tick does: liveness reads max(created_at), and 23 blank rows a day
      // would push the feed's own data out past NET_KEEP.
      if (since !== undefined || !prev || !(was.etag || was.last_modified)) {
        throw new Error(
          explain("This feed answered 304 to a request that carried no validator.", {
            Received: "HTTP 304 Not Modified",
            Expected: "a 2xx, because this poll sent no If-None-Match and no If-Modified-Since",
            Source: url,
            Fix: "the host is answering a conditional request nobody made; point the sheet elsewhere",
          }),
        );
      }
      await sql`
        update net
        set created_at = now(),
            meta = ${
        sql.json({
          ...prev.meta,
          ...kept,
          interval: carried.interval,
          status: 200,
          not_modified: true,
          ms: Date.now() - started,
          bytes: 0,
        })
      }
        where net_id = ${prev.net_id}
      `;
      return;
    }
    const raw = await readBody(res);
    // A body over the cap is a failure row naming both numbers. A truncated
    // success is a parse error further downstream, blamed on the data.
    if (res.ok && raw.byteLength > BODY_CAP) {
      throw new Error(
        explain("This feed's response is too large to store.", {
          Received: `${res.headers.get("content-length") ?? `at least ${raw.byteLength}`} bytes`,
          Limit: `${BODY_CAP} bytes per response`,
          Source: url,
          Fix: "point the sheet at a paged or filtered endpoint, or give it a cursor",
        }),
      );
    }
    // What the body means, off the type the answer declares: a CSV, a TSV, an
    // NDJSON or a gzip arrives as the JSON array it holds, so the pages, the
    // digest, the shape and every reader downstream see exactly what a JSON
    // feed hands them. A body that did not answer 2xx is never parsed -- an
    // error page is not this feed's data -- and is logged as the text it is.
    const text = res.ok
      ? await readFeedBody(raw, res.headers.get("content-type") ?? "", url, storing.rowsPath)
      : new TextDecoder().decode(raw);
    // The pages after the first, and what the run stores: every page answers
    // an array, and the arrays concatenated are one body, so shapeOf, the
    // digest, the cap and everything downstream see exactly what a one-page
    // feed hands them. The validators and the `{{cursor}}` watermark rode the
    // first request alone -- they are about the feed, not about a page of it.
    // A sheet with no `page_by` runs none of this and stores what arrived.
    let payload = text;
    // What the caps spend: what `text` holds, not the wire bytes `raw`
    // carried. They are two numbers for every parsed body -- a gzip page's
    // wire bytes bound nothing, and a CSV re-serialized as JSON repeats every
    // column name on every row -- and the stored body is this one.
    let bytes = res.ok ? new TextEncoder().encode(text).byteLength : raw.byteLength;
    // The host said "later" on a page: `later` has written the row and this
    // sheet is done until its backoff.
    let retrying = false;
    if (paging && res.ok) {
      const first = pageRows(paging, storing.rowsPath, text, 1, url);
      const rows = [...first.rows];
      let target = nextPage(paging, url, origin, res, first, rows.length, 1);
      for (let number = 2; target !== null; number++) {
        if (number > PAGE_MAX) {
          throw new Error(
            explain(`This feed asked for page ${number}, and one poll reads ${PAGE_MAX}.`, {
              Received: `${PAGE_MAX} pages holding ${rows.length} rows, and still a next page`,
              Expected: `a feed that runs out of pages within ${PAGE_MAX} of them`,
              Source: url,
              Fix: "give the sheet a cursor so each poll asks for less, or point it at a filtered endpoint",
            }),
          );
        }
        // The page this poll is on, which is what the catch below builds its
        // failure row from: a reader who pastes the row's curl must reach the
        // request that broke, the way `later` is handed the page it answered.
        url = target;
        const answer = await request(target);
        if (typeof answer === "string" || answer.status === 429 || answer.status >= 500) {
          await later(answer, target);
          retrying = true;
          break;
        }
        if (!answer.ok) {
          throw new Error(
            explain(`This feed answered ${answer.status} on page ${number}.`, {
              Received: `HTTP ${answer.status}${answer.statusText ? " " + answer.statusText : ""}`,
              Expected: "a 2xx on every page a feed names, or no next page at all",
              Source: target,
              Fix: "page one answered, so the sheet is right and the feed is not; ask whoever runs it",
            }),
          );
        }
        const chunk = await readBody(answer);
        // Decompressed (or parsed) before it is counted: a gzip page's wire
        // bytes are not what lands in `rows`, and summing those instead of
        // this would let a paged gzip feed's pages decompress to any amount
        // between them without the cap below ever seeing it.
        const pageText = await readFeedBody(chunk, answer.headers.get("content-type") ?? "", target, storing.rowsPath);
        bytes += new TextEncoder().encode(pageText).byteLength;
        // Checked as it grows. A feed that never says "last" otherwise costs
        // every page it has before one number past the cap refuses the lot.
        if (bytes > BODY_CAP) {
          throw new Error(
            explain("This feed's pages are too large to store.", {
              Received: `at least ${bytes} bytes over ${number} pages`,
              Limit: `${BODY_CAP} bytes per run`,
              Source: url,
              Fix: "give the sheet a cursor so each poll asks for less, or point it at a filtered endpoint",
            }),
          );
        }
        const page = pageRows(paging, storing.rowsPath, pageText, number, target);
        // Pushed one at a time: a spread of a hundred thousand rows is an
        // argument list, and an argument list has a length the runtime caps.
        for (const row of page.rows) rows.push(row);
        target = nextPage(paging, target, origin, answer, page, rows.length, number);
      }
      // Nothing of what those pages held is kept: the retry starts at page one.
      if (retrying) return;
      payload = JSON.stringify(rows);
    } else if (res.ok && storing.rowsPath) {
      // The same field, on the feed that answers in one request. Read only on the
      // paged path, a sheet that named its rows and had no `page_by` stored the
      // whole envelope under a green run and the setting did nothing.
      payload = JSON.stringify(namedRows(text, storing.rowsPath, url));
      bytes = new TextEncoder().encode(payload).byteLength;
    }
    // Errors become log rows too: the user who typed the URL must see them, and
    // must be able to run the same request by hand.
    const logged = res.ok ? payload : JSON.stringify(fetchFailure(url, headers, res, text, method, body));
    // The columns this run answered with, beside it, and against the run
    // before: a dropped column read as a sheet of blanks and graded healthy.
    // The rows still land -- they are what arrived -- and POLL_OK grades the
    // run as failed on `shape_change`, so freshness and the status alarm hear
    // it the way they hear every other failure, once: the run after compares
    // against this one. A body that is not rows has no shape; going from rows
    // to none dropped every column, and from none to rows is compared to
    // nothing, since nothing was known.
    const shape = res.ok ? shapeOf(payload) : undefined;
    const change = res.ok && was.shape ? shapeChange(was.shape, shape ?? {}) : null;
    // The run's idempotency key: what arrived, so the same answer twice is
    // one row however many polls asked.
    const sig = res.ok ? await digest(payload) : undefined;
    // The run beside the payload: whether a feed is slow, or 200-ing an error
    // page, is a question about the poll and not about the body it returned.
    // The validators ride the good rows only, so the next poll asks its
    // question about the body this sheet actually holds; the watermark is
    // carried onto this one, because where the feed had been read to is true
    // whether or not this poll answered.
    await netRow(
      sheet_id,
      method,
      logged,
      {
        status: res.status,
        ms: Date.now() - started,
        // What the run read off the wire, every page of it, which is what the
        // cap refused a byte past and what a slow feed is measured by.
        bytes,
        ...(res.ok
          ? { ...kept, interval: carried.interval, sig, shape, ...(change ? { shape_change: change } : {}) }
          : carried),
      },
      storing,
      now,
    );
  } catch (err) {
    const message = reason(err);
    console.error(`net-http poll ${sheet_id}:`, message);
    const failure = fetchFailure(url, headers, null, message, method, body);
    // No attempt count: giving up, a malformed Retry-After and a sheet that
    // cannot be read all land here, and the next scheduled poll starts over.
    await netRow(sheet_id, method, JSON.stringify(failure), { status: 0, ms: 0, bytes: 0, ...carried }, null, now)
      .catch((dbErr: unknown) => console.error(`net-http poll ${sheet_id}: could not record the error:`, dbErr));
  }
};

export const pollNetOnce = async (fetcher = safeFetch, now = Date.now()): Promise<void> => {
  // Oldest run first, which the stable sort below keeps between equal due times: feeds held back on one host all share its holdoff.
  const sheets = await sql`
    select sheet_id, doc_id from sheet s where type = 'net-http'
    order by (select max(created_at) from net n where n.sheet_id = s.sheet_id) nulls first
  `;
  // The longest overdue first, or slow sheets at the front of the table spend every cycle's budget.
  sheets.sort((a: { sheet_id: string }, b: { sheet_id: string }) =>
    (netDue.get(a.sheet_id) ?? 0) - (netDue.get(b.sheet_id) ?? 0)
  );
  const cycleStart = Date.now();
  for (const { sheet_id, doc_id } of sheets) {
    if ((netDue.get(sheet_id) ?? 0) > now) continue;
    // A cycle that has spent its budget stops starting sheets rather than
    // running long. Nothing here has moved this sheet's due time yet, so the
    // next tick takes it.
    if (Date.now() - cycleStart > POLL_CYCLE_MS) break;
    await pollNetSheet(sheet_id, doc_id, fetcher, now);
  }
};

// --- outbound webhooks
//
// Change flowed in and never out. A sheet's owner names a url, and a change to
// the sheet is posted there: a document change, heard as the save the repo's
// storage makes of it, whoever made it and by whichever door; and a row
// landing on a net sheet, which is that sheet's change. Signed the way an
// inbound delivery is verified, with the same secret GET /library/:id/hook
// answers, so a receiver that can verify one direction can verify the other.
// Changes are gathered and flushed on a timer, one delivery per hook per flush,
// because a keystroke over the socket is a change and a receiver wants the
// sheet, not the keystrokes. A hook that fails WEBHOOK_FAILS_MAX times in a row
// is left out until its owner sets it again: the outcome is on the row.
//
// Nothing is posted anywhere that did not ask for it: a url is registered by
// answering a signed ping 2xx, which is also where a url inside our own network
// is refused by name rather than at delivery time as a bare status. Every
// delivery spends the sheet's own budget, so a sheet cannot be a cannon.
export const WEBHOOKS_PER_SHEET_MAX = 10;
export const WEBHOOK_FAILS_MAX = 10;
const WEBHOOK_FLUSH_MS = 5_000;
// Deliveries in flight at once during a flush, so one flush is bounded by
// (hooks / this) times safeFetch's own timeout rather than by their sum.
const WEBHOOK_PARALLEL = 20;
// Hooks one flush delivers to, and then the rest of the last one's document.
// The documents past it are announced again and the next flush takes them, so
// a burst is late rather than a flush that runs for hours while every later
// one waits behind it.
const WEBHOOK_FLUSH_MAX = 1_000;

// Documents changed since the last flush. Bounded like every map that grows
// with traffic; a change dropped here is one the next change re-announces.
const touched = new Set<string>();
const touch = (doc_id: string): void => {
  touched.add(doc_id);
  while (touched.size > RATE_LIMIT_KEYS_MAX) touched.delete(touched.values().next().value!);
};
// Documents the repo is loading from disk. The first save after a load is the
// load itself: the handle goes from empty to the stored document, the storage
// has no heads on record for it since the process started, and so it saves --
// which would announce every sheet on the service as changed after a restart.
const loading = new Set<string>();
// Heard through the storage's metrics rather than the repo's own document and
// change events, because the save is what the repo debounces per document:
// one touch per burst, where the change event is one per keystroke. A small
// document saves as a compaction and a large one incrementally.
automerge.on("doc-metrics", (event) => {
  if (event.type === "doc-loaded") loading.add(event.documentId);
  else if (event.type === "doc-saved" || event.type === "doc-compacted") {
    if (!loading.delete(event.documentId)) touch(event.documentId);
  }
});

/** One signed POST to a hook: its status, 0 for a receiver that did not answer,
 * the way the poller records one. A refusal of the url itself -- inside our
 * own network, not http -- is thrown, so registration can say it by name. */
const deliverWebhook = async (
  hook: { webhook_id: string; sheet_id: string; url: string; failures: number },
  event: "change" | "ping",
  fetcher: typeof safeFetch,
  now: number,
): Promise<number> => {
  const body = JSON.stringify({ sheet_id: hook.sheet_id, event, at: new Date(now).toISOString() });
  const target = new URL(hook.url);
  // Scrapsheets' own key, and never a provider's: a sheet verified by Stripe
  // holds Stripe's secret, which is nobody's to sign with. Registration
  // refuses such a sheet, so this is the belt to that brace.
  const { name, keys } = await hookKeys(hook.sheet_id);
  if (name !== "hook") return 0;
  const headers = {
    "Content-Type": "application/json",
    "scrapsheets-signature": await hookSign(keys[0].value, target.pathname + target.search, body),
  };
  return await fetcher(hook.url, headers, "POST", body).then((res) => res.status).catch((err) => {
    if (err instanceof HTTPException) throw err;
    console.error(`webhook ${hook.sheet_id} -> ${hook.url}:`, reason(err));
    return 0;
  });
};

export const flushWebhooks = async (fetcher = safeFetch, now = Date.now()): Promise<void> => {
  if (!touched.size) return;
  const doc_ids = [...touched];
  const hooks: { webhook_id: string; sheet_id: string; url: string; failures: number; doc_id: string }[] = await sql`
    select w.webhook_id, w.sheet_id, w.url, w.failures, s.doc_id from webhook w inner join sheet s using (sheet_id)
    where s.doc_id = any(${doc_ids}) and w.failures < ${WEBHOOK_FAILS_MAX}
    order by array_position(${doc_ids}::text[], s.doc_id), w.webhook_id
  `;
  // Cleared only once the query answered, so a database that blinked loses
  // nothing; and announced again when the flush could not take them all. The
  // cut falls between documents, or the next flush posts one's hooks again. The
  // document announced first goes first, so one that keeps changing starves none.
  for (const doc_id of doc_ids) touched.delete(doc_id);
  let end = WEBHOOK_FLUSH_MAX;
  while (end < hooks.length && hooks[end].doc_id === hooks[end - 1].doc_id) end++;
  const batch = hooks.slice(0, end), rest = hooks.slice(end);
  if (rest.length) {
    console.error(`webhooks: a flush takes ${WEBHOOK_FLUSH_MAX} hooks, its bound; ${rest.length} wait for the next`);
    for (const { doc_id } of rest) touch(doc_id);
  }
  // Charged by the sheet before anything is posted: one over its budget is announced again whole, so its change is
  // late rather than lost and no hook hears it twice.
  const paid = [...Map.groupBy(batch, (hook) => hook.sheet_id)].flatMap(([sheet_id, mine]) => {
    try {
      spend(sheet_id, "webhooks", mine.length, 0, "change the sheet less often");
      return mine;
    } catch (err) {
      if (!(err instanceof HTTPException && err.status === 429)) throw err;
      touch(mine[0].doc_id);
      return [];
    }
  });
  for (let i = 0; i < paid.length; i += WEBHOOK_PARALLEL) {
    // Each hook on its own: one sheet whose keys cannot be read, or one row
    // the database refuses, must not silence every hook after it.
    await Promise.all(
      paid.slice(i, i + WEBHOOK_PARALLEL).map(async (hook) => {
        // A refusal of the url at delivery time -- a host that now resolves
        // inside our network -- is a failure on the row like any other.
        const status = await deliverWebhook(hook, "change", fetcher, now).catch((err) => {
          console.error(`webhook ${hook.sheet_id} -> ${hook.url}:`, reason(err));
          return 0;
        });
        const ok = status >= 200 && status < 300;
        await sql`
        update webhook set delivered_at = now(), status = ${status}, failures = ${ok ? 0 : hook.failures + 1}
        where webhook_id = ${hook.webhook_id}
      `.catch((err: unknown) => console.error(`webhook ${hook.sheet_id}: could not record the outcome:`, reason(err)));
      }),
    );
  }
};

let flushing = false;
export const webhookTimer = setInterval(() => {
  if (flushing) return;
  flushing = true;
  flushWebhooks()
    .catch((err) => console.error("webhooks:", err))
    .finally(() => flushing = false);
}, WEBHOOK_FLUSH_MS);

// --- alerts
//
// An alert sheet is a query plus a destination. It fires when the query returns
// a row, which means the condition is the query's own where clause and there is
// no second expression language to learn -- or, by `when`, when that answer
// gained or lost a row since the run before. Every evaluation lands in `net`, so
// the alert's own history is a sheet you can query -- and a quiet alert is
// distinguishable from a dead one, which it is not when only changes are kept.

const alertDue = new Map<string, number>();

// The net-* sheets each `upstream` alert read on its last good run, and that
// run's clock. Held in memory like the due map beside it, so a restart forgets
// both and every alert runs on the first tick, which fills this again.
const alertReads = new Map<string, { reads: Set<string>; ran: number }>();

/** A net-* sheet stored a new row: every `upstream` alert that read it is due
 * now, or a minute after its last run, whichever is later. A due time already
 * sooner stays. */
const upstreamChanged = (sheet_id: string, now: number): void => {
  for (const [alert_id, { reads, ran }] of alertReads) {
    const due = alertDue.get(alert_id);
    // No due entry is an alert the next tick runs anyway.
    if (due === undefined || !reads.has(sheet_id)) continue;
    alertDue.set(alert_id, Math.min(due, Math.max(now, ran + INTERVAL_MIN_S * 1000)));
  }
};

// How many matched rows an alert keeps, and so the most it can diff against the
// run before. Past this the rows are still counted and still sent, but the run
// says it could not tell you which of them are new.
const ALERT_ROWS = 200;

// What a run is asked. `rows` is what an alert asked before there was a `when`,
// so a document without one still means what it did. `added` and `removed` are
// the two halves of the diff below, judged against the run before.
const ALERT_WHEN = ["rows", "added", "removed"] as const;
type When = typeof ALERT_WHEN[number];

// What a run says when the alert asked to be folded into the daily summary
// instead of mailed on its own. The summary is a convenience over runs that are
// already recorded, so a digest that fails to send loses nothing but the email.
const HELD = "held for the daily digest";
const DIGEST_EVERY_MS = 24 * 60 * 60 * 1000;

// Only what the alert decided, never the rows themselves: the digest is what
// tells one firing from the next without keeping the data twice.
const digest = async (value: unknown) =>
  Array.from(
    new Uint8Array(await crypto.subtle.digest("SHA-256", new TextEncoder().encode(JSON.stringify(value)))),
  ).slice(0, 8).map((b) => b.toString(16).padStart(2, "0")).join("");

// What the run amounts to, in one clause. Both destinations lead with it, so
// an email subject and a Slack line cannot come to disagree about one run.
const alertHeadline = (rows: Row[], diff: { added: Row[]; removed: number } | null): string => {
  const plural = (n: number, word: string) => `${n} ${word}${n === 1 ? "" : "s"}`;
  // What changed is the news; the whole matching set is the context underneath.
  return diff
    ? `${plural(diff.added.length, "new row")}, ${plural(diff.removed, "gone")}, ${plural(rows.length, "row")} in all`
    : plural(rows.length, "row");
};

const sendAlertEmail = async (
  to: string,
  sheet_id: string,
  name: string,
  rows: Row[],
  diff: { added: Row[]; removed: number } | null,
): Promise<string> => {
  const key = Deno.env.get(`RESEND_API_KEY`);
  if (!key) return "no RESEND_API_KEY, so nothing was sent";
  const headline = alertHeadline(rows, diff);
  const res = await fetch("https://api.resend.com/emails", {
    method: "POST",
    signal: AbortSignal.timeout(10_000),
    headers: { Authorization: `Bearer ${key}`, "Content-Type": "application/json" },
    body: JSON.stringify({
      to,
      from: "hello@sheets.scrap.land",
      subject: `${name || sheet_id}: ${headline}`,
      text: [
        `${name || sheet_id}: ${headline}.`,
        ...(diff?.added.length
          ? [``, `New since the last run:`, ...diff.added.slice(0, 20).map((row) => JSON.stringify(row))]
          : []),
        ``,
        `Matching now:`,
        ...rows.slice(0, 20).map((row) => JSON.stringify(row)),
        ...(rows.length > 20 ? [`... and ${rows.length - 20} more`] : []),
        ``,
        `https://sheets.scrap.land/${sheet_id}`,
      ].join("\n"),
    }),
  }).catch(reason);
  if (typeof res === "string") {
    console.error(`alert ${sheet_id}: the post to api.resend.com failed:`, res);
    return `the post to api.resend.com failed: ${res}`;
  }
  if (res.ok) return "sent";
  const detail = await res.text().catch(reason);
  console.error(`alert ${sheet_id}: resend refused the message:`, res.status, detail);
  return `resend refused it with ${res.status}: ${detail.slice(0, 200)}`;
};

// A destination that is a url is posted to rather than mailed. Slack, Discord
// and Teams each read a shape they document and ignore the rest, so those three
// get that shape and every other url gets the alert itself.
const alertUrl = (to: string) => /^https?:\/\//i.test(to);

/** Posts the alert to its url. Nothing here throws: an SSRF refusal, a url that
 * will not parse and a 500 all come back as the delivery line, so a refused post
 * is recorded and sent again next interval exactly as a refused email is. The
 * line names the host and never the url, because a webhook url is a credential
 * and the run log is read by everyone the sheet is shared with. */
const sendAlertUrl = async (
  fetcher: typeof safeFetch,
  to: string,
  sheet_id: string,
  name: string,
  rows: Row[],
  diff: { added: Row[]; removed: number } | null,
): Promise<string> => {
  // Parsed before the try, and its own refusal: new URL()'s TypeError quotes the
  // whole input, and the input is the credential every line below is careful not
  // to name.
  let u: URL;
  try {
    u = new URL(to);
  } catch {
    return explain(`That alert's destination will not parse as a url.`, {
      Expected: "an https:// url, such as a Slack or Discord incoming webhook",
      Received: `${to.length} characters that are not a url`,
      Source: `data[0].to on ${sheet_id}`,
      Fix: "paste the webhook url again, port and all",
    });
  }
  const host = u.hostname;
  try {
    const line = `${name || sheet_id}: ${alertHeadline(rows, diff)}. https://sheets.scrap.land/${sheet_id}`;
    const body = host === "hooks.slack.com"
      ? { text: line }
      : host === "discord.com" && u.pathname.startsWith("/api/webhooks")
      ? { content: line }
      // A Teams Incoming Webhook reads a MessageCard and nothing else. A Power
      // Automate Workflows url (logic.azure.com) is on the branch below: its
      // body schema is whatever the customer's own flow declares, so there is
      // no one shape to send it.
      : host === "webhook.office.com" || host.endsWith(".webhook.office.com")
      ? { "@type": "MessageCard", "@context": "https://schema.org/extensions", text: line }
      // At most ALERT_ROWS rows. The run log keeps fewer when they pass BODY_CAP, and marks that run truncated.
      : { sheet: sheet_id, name, rows: rows.slice(0, ALERT_ROWS) };
    const res = await fetcher(to, { "Content-Type": "application/json" }, "POST", JSON.stringify(body));
    if (res.ok) return "sent";
    // Through readBody, the way a failing poll's body is read: a destination
    // answering 500 with an endless one otherwise decides how much of this
    // server's memory one refused delivery costs, on a 15s tick, per alert.
    const detail = new TextDecoder().decode(await readBody(res)).slice(0, 200);
    console.error(`alert ${sheet_id}: ${host} refused the post:`, res.status, detail);
    return `${host} refused it with ${res.status}: ${detail}`;
  } catch (err) {
    // fetch quotes the whole url it was handed in the message it throws, so the
    // url is taken back out of it: the host is the most this line may name,
    // whichever way the post failed.
    const message = reason(err).replaceAll(to, host).replaceAll(u.href, host);
    console.error(`alert ${sheet_id}: the post to ${host} failed:`, message);
    return `the post to ${host} failed: ${message.slice(0, 400)}`;
  }
};

/** Delivers unless the account has spent its day's worth already. Counted off
 * the run log rather than kept in memory, so a restart forgets nothing, and
 * across every alert the account owns, so splitting a cannon into many sheets
 * buys it nothing. A url costs what an email does, or swapping the address for a
 * webhook rebuilds the cannon. The refusal is the run's own delivery line. */
const sendWithinQuota = async (created_by: string, deliver: () => Promise<string>): Promise<string> => {
  const [{ n }] = await sql`
    select count(*)::int as n from net n inner join sheet s using (sheet_id)
    where s.type = 'alert' and s.created_by = ${created_by}
      and n.method = 'ALERT' and n.created_at > now() - interval '1 day'
      and (case when n.body is json then n.body::jsonb end)->>'delivery' = 'sent'
  `;
  if (n >= USER_ALERTS_PER_DAY)
    return `this account's quota of ${USER_ALERTS_PER_DAY} alert deliveries a day is spent (${n} sent), so nothing was sent`;
  return await deliver();
};

/** One alert, run now: the query, the verdict, the delivery and the row it
 * lands. The tick below walks the due alerts over it and POST /library/:id/run
 * hands it the one alert a person asked for. */
export const pollAlertSheet = async (
  alert: { sheet_id: string; doc_id: string; name: string; created_by: string },
  send = sendAlertEmail,
  now = Date.now(),
  fetcher = safeFetch,
): Promise<void> => {
  const { sheet_id, doc_id, name, created_by } = alert;
  // Where this alert was due before the run, so a paused one goes back exactly
  // as it was: the same bargain a paused feed gets.
  const wasDue = alertDue.get(sheet_id);
  alertDue.set(sheet_id, now + 3600_000);
  let record: Record<string, unknown>;
  // Recorded beside the run so the status check can grade liveness in SQL,
  // instead of opening an automerge document per alert. A run whose document
  // would not open keeps the hour the due map just assumed.
  let interval = 3600;
  // The row a repeated unchanged tick updates instead of duplicating: set only
  // when the previous run was itself unchanged, so the run that last said
  // something different is never overwritten.
  let quiet: string | null = null;
  const started = Date.now();
  try {
    const config = (await automerge.find<{ data: [Alert] }>(doc_id as AnyDocumentId)).doc()?.data?.[0];
    if (!config) throw new Error("The document has no config in data[0].");
    // The same switch a feed has, obeyed the same way: no query, no delivery,
    // no run row, and the due time left where the tick before it put it.
    if (config.paused) {
      if (wasDue === undefined) alertDue.delete(sheet_id);
      else alertDue.set(sheet_id, wasDue);
      return;
    }
    // A webhook delivery can land while this run's query reads, and the query
    // may miss it. So the reads stay held through the run, on this run's clock,
    // and that delivery makes the alert due a minute on.
    const held = alertReads.get(sheet_id);
    if (held) alertReads.set(sheet_id, { reads: held.reads, ran: now });
    const next = nextDue(sheet_id, config, now);
    interval = next.interval;
    alertDue.set(sheet_id, next.due);
    if (config.upstream !== undefined && typeof config.upstream !== "boolean") {
      throw new Error(explain(`The upstream switch on ${sheet_id} is not true or false.`, {
        Received: show(config.upstream),
        Expected: "true, false, or no upstream at all",
        Source: "data[0].upstream on the alert document",
        Fix: "tick or clear the box in the alert's settings",
      }));
    }
    const when: When = config.when ?? "rows";
    if (!(ALERT_WHEN as readonly string[]).includes(when)) {
      throw new Error(explain(`The when on ${sheet_id} is not a condition an alert knows.`, {
        Received: show(config.when),
        Expected: `one of ${ALERT_WHEN.join(", ")}, or no when at all for rows`,
        Source: "data[0].when on the alert document",
        Fix: "pick one in the alert's settings",
      }));
    }
    // The snooze is read against the run's own clock, which is what makes one
    // in the past over rather than something somebody has to clear. Refused by
    // name rather than treated as no snooze: a cell nobody can read is an alert
    // that would go on sending while its owner believes it silenced.
    const until = config.snoozed_until ?? "";
    if (until !== "" && !(/^\d{4}-\d{2}-\d{2}([T ]|$)/.test(until) && Number.isFinite(Date.parse(until)))) {
      throw new Error(explain(`The snooze on ${sheet_id} is not a timestamp.`, {
        Received: show(config.snoozed_until),
        Expected: "an ISO timestamp such as 2026-01-31T09:00:00Z, or no snooze at all",
        Source: "data[0].snoozed_until on the alert document",
        Fix: "press snooze a day on the alert, or clear the cell",
      }));
    }
    const snoozed = until !== "" && Date.parse(until) > now;
    const to = config.to ?? "";
    // A digest is one email a day gathering many alerts, and there is nothing
    // to post: refused by name, rather than held for a summary that will never
    // carry it. The url itself stays out of the message -- it is a credential,
    // and this line reaches the error log.
    if (config.digest && alertUrl(to)) {
      throw new Error(explain(`The alert on ${sheet_id} is held for the daily digest and sent to a url.`, {
        Received: "a url, with the digest box ticked",
        Expected: "an email address, because a digest is one email a day",
        Source: "data[0].to and data[0].digest on the alert document",
        Fix: "clear the digest box, or send this alert to an email address",
      }));
    }
    const code = config.code?.trim() ?? "";
    // A profile's rows carry the milliseconds each stage took, which is a
    // different answer every run, so an alert watching one never settles
    // and mails every interval. Refused by name rather than fingerprinted.
    if (profileRef(code) !== undefined) {
      throw new Error(explain(`The alert on ${sheet_id} watches a profile, and a profile is never the same twice.`, {
        Received: show(code),
        Expected: "a select, whose rows the alert can compare run to run",
        Source: "data[0].code on the alert document",
        Fix: "drop the explain and watch the query itself",
      }));
    }
    // Run as the owner would, through the same authenticated path, so an
    // alert can never read a sheet its owner cannot.
    const ownerAnswer = async (sqlCode: string): Promise<Row[]> => {
      const res = await app.request(`/query`, {
        method: "POST",
        headers: new Headers({
          Authorization: `Bearer ${await createJwt(created_by)}`,
          "Content-Type": "application/json",
          [SHEET_TEXT]: sheet_id,
        }),
        body: JSON.stringify({ lang: "sql", code: sqlCode, args: [] }),
      });
      const text = await res.text();
      if (res.status === 503) throw new HTTPException(503, { message: text });
      if (!res.ok) throw new Error(`the query failed with ${res.status}: ${text.slice(0, 400)}`);
      return (JSON.parse(text) as { data: Row[] }).data;
    };
    const rows: Row[] = code ? (await ownerAnswer(code)).slice(1) : [];
    // The feeds behind the rows: the refs, and the refs of every query sheet
    // they name. After the query, so each document opened here is one the
    // owner's own query has just opened.
    if (!config.upstream) alertReads.delete(sheet_id);
    else {
      const reads = new Set<string>();
      const walked = new Set<string>();
      const walk = async (raw: string, path: string[]): Promise<void> => {
        // A body can name a feed, so the walk reads the expanded text.
        const expanded = await expandSnippets(raw, async (id: string) => {
          // A query source holds no rows of its own: its answer does, run as the owner like the alert itself.
          const data = id.startsWith("query:")
            ? await ownerAnswer(`select * from @${id}`)
            : docData(await automerge.find<{ data: Sheet["data"] }>(id.split(":")[1] as AnyDocumentId), id);
          return { docs: { [id]: toRecords(data as never) }, colsOf: { [id]: Object.values(data[0] as Row<Col>) } };
        });
        // A query source is a ref of the alert too: its own code is walked for feeds.
        for (
          const id of [...expanded.used.filter((id: string) => id.startsWith("query:")), ...scanRefs(expanded.code).ids]
        ) {
          checkRefPath(path, id);
          if (id.startsWith("net-")) reads.add(id);
          if (!id.startsWith("query:") || walked.has(id)) continue;
          walked.add(id);
          const hand = await automerge.find<{ data: Sheet["data"] }>(id.split(":")[1] as AnyDocumentId);
          const head = (docData(hand, id)[0] ?? {}) as Record<string, unknown>;
          if (typeof head.code !== "string") {
            throw new Error(explain(`The query ${id}, which this alert reads, holds no code to follow.`, {
              Received: show(head.code),
              Expected: "the query's SQL as text",
              Source: `data[0].code on ${id}, reached from ${sheet_id}`,
              Fix: "write the query's SQL, or clear the upstream box on this alert",
            }));
          }
          await walk(head.code, [...path, id]);
        }
      };
      await walk(code, []);
      alertReads.set(sheet_id, { reads, ran: now });
      bound(alertReads, RATE_LIMIT_KEYS_MAX);
    }
    const fingerprint = await digest(rows);
    const [last]: { net_id: string; body: string }[] = await sql`
      select net_id, body from net where sheet_id = ${sheet_id} order by net_id desc limit 1
    `;
    const before = last
      ? JSON.parse(last.body) as {
        fingerprint?: string;
        matched?: Row[];
        truncated?: boolean;
        status?: string;
        delivery?: string;
        to?: string;
      }
      : null;
    // Same answer as last time means the same alert, and sending it again
    // every interval is how people learn to filter alerts into a folder they
    // never open. The run is still recorded: a healthy quiet alert and a
    // poller that died both write nothing otherwise, and nothing outside this
    // log can tell them apart. The row carries the same fingerprint, matched
    // and truncated the next run reads back, so the de-dupe and the diff both
    // keep working off "the last row" as they did.
    // ...unless the last run never got through. A send that failed and is
    // then de-duped away is an alert one Resend outage silences for good, so
    // the same rows are sent again rather than counted as already delivered.
    // A run with no destination is not stuck: retrying sends nothing, and
    // recording that every interval would page on a sheet nobody finished.
    // A snoozed run counts as stuck for the same reason a refused one does:
    // the answer it decided on reached nobody, so the run after it is not
    // de-duped away as the same answer somebody has already read.
    quiet = before?.status === "unchanged" && last ? last.net_id : null;
    const stuck = before?.status === "firing" && !!before?.to &&
      before?.delivery !== "sent" && before?.delivery !== HELD;
    const unchanged = before?.fingerprint === fingerprint && !stuck;
    // The diff is over the rows the last run kept, so it is only honest when
    // neither run had more rows than it keeps. Say so rather than guess.
    // A log row holds no more than any other body, and 4 KB of it is for the rest of the record.
    let room = BODY_CAP - 4096;
    const matched = rows.slice(0, ALERT_ROWS).filter((row) =>
      (room -= new TextEncoder().encode(JSON.stringify(row)).length + 1) >= 0
    );
    const truncated = matched.length < rows.length;
    if (truncated && when !== "rows") {
      throw new Error(
        explain(
          `This run matched more than the ${ALERT_ROWS} rows or 1 MB an alert keeps, so it cannot tell which are ${when}.`,
          {
            Received: `${rows.length} rows, of which the first ${matched.length} fit`,
            Expected: `at most ${ALERT_ROWS} rows and 1 MB on this run and the run before`,
            Source: `when = ${when} on ${sheet_id}`,
            Fix: "narrow the query, or fire on rows",
          },
        ),
      );
    }
    // An error run kept no rows, so a diff against it would call every row new.
    const comparable = !truncated && before !== null && before.status !== "error" && !before.truncated;
    const gone = new Set((before?.matched ?? []).map((row) => JSON.stringify(row)));
    const here = new Set(rows.map((row) => JSON.stringify(row)));
    const diff = comparable
      ? {
        added: rows.filter((row) => !gone.has(JSON.stringify(row))),
        removed: [...gone].filter((row) => !here.has(row)).length,
      }
      : null;
    // The verdict, per condition. `status` is the verdict and `delivery` is
    // what was done about it, so no reader of either has to know `when`.
    // The change conditions re-fire on `stuck`: the run they would diff
    // against is the failed firing, which already holds the rows it never
    // delivered, so the diff alone would lose the retry. `rows` does not:
    // a firing that failed and has since gone empty has nothing to resend.
    const hit = {
      rows: rows.length > 0,
      added: stuck || !!diff?.added.length,
      removed: stuck || !!diff?.removed,
    }[when];
    // Why a miss missed, for the delivery line below: `rows` misses by being
    // empty, and the other two conditions miss either against a real diff or
    // against nothing to diff against at all.
    const missed = when === "rows"
      ? "cleared"
      : diff
      ? `no rows ${when} since the run before`
      : "nothing to compare with";
    // Where the destination decides how it is reached, once, so the quota
    // above it counts a post and an email the same.
    const deliver = () =>
      alertUrl(to) ? sendAlertUrl(fetcher, to, sheet_id, name, rows, diff) : send(to, sheet_id, name, rows, diff);
    record = {
      status: !code ? "idle" : unchanged ? "unchanged" : hit ? "firing" : "clear",
      when,
      rows: rows.length,
      fingerprint,
      // The host and not the url. A webhook url is a credential -- its path
      // is the whole of the authorization, which is why KEY_SHAPES knows a
      // Slack one by sight -- and this row is read by everyone the sheet is
      // shared with, viewers included, through GET /sheet, every export and
      // the MCP read. sendAlertUrl already rewrites the url out of every
      // failure it reports for that reason; writing it here in full undid
      // that. The document still holds the real value, for whoever may edit
      // it. Parsed without throwing: a TypeError from `new URL` quotes the
      // whole input, and the catch below writes that message to this log.
      to: alertUrl(to) ? URL.parse(to)?.hostname ?? "a url this server could not read" : to,
      truncated,
      matched,
      added: diff ? diff.added.length : null,
      removed: diff ? diff.removed : null,
      ...(diff ? {} : {
        diff_skipped: truncated
          ? `this run matched more than ${ALERT_ROWS} rows or 1 MB`
          : before === null
          ? "this is the first run, so there is nothing to compare it with"
          : before.status === "error"
          ? "the run before failed, so there is nothing to compare it with"
          : `the run before matched more than ${ALERT_ROWS} rows or 1 MB`,
      }),
      delivery: !code
        ? "no query to run, so nothing was sent"
        : unchanged
        ? "the same answer as the run before, so nothing was sent"
        : !hit
        ? `${missed}, so nothing was sent`
        // Ahead of both doors below: an alert with nowhere to send was never
        // going to send regardless of the snooze, so the row must still name
        // that, or an owner who forgot a destination reads as one who chose
        // to silence it.
        : !to
        ? "no destination, so nothing was sent"
        // Above the digest, because a held run is a run the digest still
        // mails: a snoozed one is delivered to nobody by either door.
        : snoozed
        ? "snoozed"
        : config.digest
        ? HELD
        : await sendWithinQuota(created_by, deliver),
    };
  } catch (err) {
    // The server was too busy for the query, which says nothing about the alert: a row would be the run that the next
    // one compares itself with. The next tick takes it.
    if (err instanceof HTTPException && err.status === 503) {
      alertDue.set(sheet_id, now);
      throw err;
    }
    // A failing alert waits for its own schedule, however often its feeds change.
    alertReads.delete(sheet_id);
    const message = reason(err);
    console.error(`alert ${sheet_id}:`, message);
    record = { status: "error", rows: 0, fingerprint: await digest(message), error: message };
  }
  // A tick that says what the tick before it said moves that row's timestamp
  // rather than adding another. Liveness reads max(created_at) and the
  // de-dupe reads the last row, so both still work -- and a minute-interval
  // alert stops writing 1440 rows a day, which would push the run the daily
  // digest still has to find out past NET_KEEP in under 17 hours.
  const repeat = record.status === "unchanged" && quiet;
  await (repeat
    ? sql`
      update net set created_at = now(), meta = ${sql.json({ ms: Date.now() - started, interval })}
      where net_id = ${quiet}
    `
    : sql`
      insert into net (sheet_id, method, body, meta)
      values (${sheet_id}, 'ALERT', ${JSON.stringify(record)}, ${sql.json({ ms: Date.now() - started, interval })})
    `).catch((dbErr: unknown) => console.error(`alert ${sheet_id}: could not record the run:`, dbErr));
  if (!repeat) await trimNet(sheet_id);
};

export const pollAlertOnce = async (
  send = sendAlertEmail,
  now = Date.now(),
  fetcher = safeFetch,
): Promise<void> => {
  const sheets = await sql`select sheet_id, doc_id, name, created_by from sheet where type = 'alert'`;
  sheets.sort((a: { sheet_id: string }, b: { sheet_id: string }) =>
    (alertDue.get(a.sheet_id) ?? 0) - (alertDue.get(b.sheet_id) ?? 0)
  );
  const cycleStart = Date.now();
  for (const alert of sheets) {
    if ((alertDue.get(alert.sheet_id) ?? 0) > now) continue;
    // Spent the way the feed half spends its own: nothing here has moved this
    // alert's due time yet, so the next tick takes it.
    if (Date.now() - cycleStart > ALERT_CYCLE_MS) break;
    await pollAlertSheet(alert, send, now, fetcher).catch((err) => {
      if (!(err instanceof HTTPException && err.status === 503)) throw err;
      console.error(`alert ${alert.sheet_id} waits for the next tick:`, reason(err));
    });
  }
};

/** One cycle of the timer: the feeds, then the alerts that read them. The only
 * edge between two sheets that run on a timer is net-http to alert -- a query,
 * a chart and a dashboard compute when they are read, and a feed reads a url
 * and never an @ref -- so running the two halves in this order is the whole of
 * the dependency order there is to run in. Two intervals of their own put an
 * alert a cycle behind the rows it asks about. Nothing here throws, which is
 * what lets the tick below hand it to `finally` alone: an unhandled rejection
 * off a timer takes the whole server down, and a cycle that could not read the
 * sheet table is a line in the log and the next tick. */
export const pollOnce = async (
  fetcher = safeFetch,
  send = sendAlertEmail,
  now = Date.now(),
): Promise<void> => {
  // Each half is awaited and reported on its own: a feed half that threw has
  // left its alerts due, and skipping them would hold every alert on the
  // server behind one fault in the half before.
  await pollNetOnce(fetcher, now).catch((err) => console.error("net-http poll:", err));
  await pollAlertOnce(send, now, fetcher).catch((err) => console.error("alert poll:", err));
};

let polling = false;
export const pollTimer = setInterval(() => {
  // A tick that finds the cycle before it still running does nothing rather
  // than starting a second one over the same due sheets.
  if (polling) return;
  polling = true;
  pollOnce().finally(() => polling = false);
}, 15_000);

const sendDigestEmail = async (
  to: string,
  runs: { sheet_id: string; name: string; body: string }[],
): Promise<string> => {
  const key = Deno.env.get(`RESEND_API_KEY`);
  if (!key) return "no RESEND_API_KEY, so nothing was sent";
  const line = ({ sheet_id, name, body }: { sheet_id: string; name: string; body: string }) => {
    const run = JSON.parse(body) as { status: string; rows: number; added: number | null; removed: number | null };
    const moved = run.added === null ? "" : ` (+${run.added} -${run.removed})`;
    return `${run.status.padEnd(7)} ${String(run.rows).padStart(5)} rows${moved}  ${name || sheet_id}`;
  };
  const res = await fetch("https://api.resend.com/emails", {
    method: "POST",
    signal: AbortSignal.timeout(10_000),
    headers: { Authorization: `Bearer ${key}`, "Content-Type": "application/json" },
    body: JSON.stringify({
      to,
      from: "hello@sheets.scrap.land",
      subject: `Your alert digest: ${runs.length} change${runs.length === 1 ? "" : "s"}`,
      text: [...runs.map(line), ``, `https://sheets.scrap.land/`].join("\n"),
    }),
  }).catch(reason);
  if (typeof res === "string") {
    console.error(`alert digest for ${to}: the post to api.resend.com failed:`, res);
    return `the post to api.resend.com failed: ${res}`;
  }
  if (res.ok) return "sent";
  const detail = await res.text().catch(reason);
  console.error(`alert digest for ${to}: resend refused the message:`, res.status, detail);
  return `resend refused it with ${res.status}: ${detail.slice(0, 200)}`;
};

// One email per account per day, holding every held run since the last one. The
// watermark moves whether or not the send worked: the runs are all still on
// their own sheets, and retrying a summary forever is worse than missing one.
export const sendDigestOnce = async (send = sendDigestEmail, now = Date.now()): Promise<void> => {
  const users = await sql`
    select u.usr_id, u.email, u.digest_at from usr u
    where exists (select 1 from sheet s where s.created_by = u.usr_id and s.type = 'alert')
  `;
  for (const { usr_id, email, digest_at } of users) {
    const since = digest_at ? new Date(digest_at) : new Date(0);
    if (digest_at && now - since.getTime() < DIGEST_EVERY_MS) continue;
    const runs = await sql`
      select s.sheet_id, s.name, n.body
      from net n inner join sheet s using (sheet_id)
      where s.created_by = ${usr_id} and n.method = 'ALERT' and n.created_at > ${since}
      order by n.created_at
    `;
    const held = runs.filter((run: { body: string }) => {
      try {
        return (JSON.parse(run.body) as { delivery?: string }).delivery === HELD;
      } catch {
        return false;
      }
    });
    if (!held.length) continue;
    await send(email, held as { sheet_id: string; name: string; body: string }[]);
    await sql`update usr set digest_at = ${new Date(now)} where usr_id = ${usr_id}`;
  }
};

setInterval(() => sendDigestOnce().catch((err) => console.error("alert digest:", err)), 900_000);

// CORS proxy for external data sources (unauthenticated, rate-limited)
app.get("/proxy", async (c) => {
  const url = c.req.query("url");
  if (!url) return c.json({ error: "Missing url parameter" }, 400);

  if (!rateLimit(`proxy:${callerIp(c)}`))
    return c.json({ error: "Rate limit exceeded" }, 429);

  try {
    const res = await safeFetch(url);
    const contentType = res.headers.get("content-type") || "application/octet-stream";
    const raw = await readBody(res);
    const body = new TextDecoder().decode(raw);
    if (!res.ok) return c.json(fetchFailure(url, {}, res, body), 502);
    if (raw.byteLength > BODY_CAP) {
      bad(502, "That response is too large to pass on.", {
        Received: `at least ${raw.byteLength} bytes`,
        Expected: `at most ${BODY_CAP} bytes`,
        Source: url,
        Fix: "ask the host for fewer rows",
      });
    }
    return c.text(body, res.status as 200, {
      "Content-Type": contentType,
      "X-Proxy-Status": String(res.status),
      // The type is the origin's, so a page opened here would otherwise run its script as this host.
      "Content-Security-Policy": "sandbox",
      "X-Content-Type-Options": "nosniff",
    });
  } catch (err) {
    if (err instanceof HTTPException) return c.json(fetchFailure(url, {}, null, err.message), err.status);
    return c.json(fetchFailure(url, {}, null, `Fetch failed: ${reason(err)}`), 502);
  }
});

// --- authenticated routes
//
// Two ways in. A person carries a JWT and reaches everything their account can.
// A script carries a key for one sheet, minted by POST /library/:id/secret under
// the name `api` or `api-read`: it is stored encrypted beside every other sheet
// secret, it names its own sheet, and it opens that sheet and nothing else. A
// key that carried the minter's whole authority is the thing this exists to
// prevent, and `api-read` is the same key with the writes taken away -- which
// is what an agent handed a key to read one sheet should be holding.
const API_KEY_HEADER = "scrapsheets-key";
const API_KEY_NAME = "api";
const API_KEY_READ_NAME = "api-read";
/** The two names a key is minted under, in the one place both are spelled. */
const API_KEY_NAMES = [API_KEY_NAME, API_KEY_READ_NAME];

/** A key for one sheet: the sheet id, a dot, then 32 random bytes. The sheet id
 * rides along so verifying reads that sheet's own key rows rather than
 * decrypting the whole table looking for a match. */
const apiKeyFor = (sheet_id: string): string => `${sheet_id}.${hex(crypto.getRandomValues(new Uint8Array(32)))}`;

// crypto.subtle.verify does the comparison, so no key equality is written by
// hand: HMAC both under one fixed message and let WebCrypto compare the digests.
const API_KEY_PROBE = new TextEncoder().encode(API_KEY_NAME);
const sameKey = async (presented: string, stored: string): Promise<boolean> =>
  await crypto.subtle.verify(
    "HMAC",
    await hmacKey(stored),
    await hookMac(presented, API_KEY_PROBE) as Uint8Array<ArrayBuffer>,
    API_KEY_PROBE,
  );

/** Who a presented key is and what it may do, or a 401 that is not a key
 * oracle: it never prints a key, a digest, or how close the one it received
 * was. */
const apiKeyScope = async (
  presented: string,
): Promise<{ usr_id: string; sheet_id: string; scope: "read" | "write" }> => {
  const cut = presented.lastIndexOf(".");
  const sheet_id = cut < 0 ? "" : presented.slice(0, cut);
  const refuse = () =>
    new HTTPException(401, {
      message: explain(`That ${API_KEY_HEADER} is not a key this server issued.`, {
        Received: `a key naming ${sheet_id ? sheet_id : "no sheet at all"}`,
        Expected: `the key POST /library/:id/secret answered with for that sheet`,
        Source: `the ${API_KEY_HEADER} request header`,
        Fix: `mint one with POST /library/<sheet_id>/secret {"name":"${API_KEY_NAME}"}; it is shown once, so a lost ` +
          `key is replaced rather than recovered`,
      }),
    });
  // Current and previous, the same rotation rule every other secret reads by --
  // for both names, since SECRET_KEEP is trimmed within one name.
  const rows = sheet_id
    ? await sql`
      select name, value_encrypted from secret
      where sheet_id = ${sheet_id} and name in ${sql(API_KEY_NAMES)}
      order by created_at desc, secret_id desc
      limit ${SECRET_KEEP * API_KEY_NAMES.length}
    `
    : [];
  for (const row of rows) {
    const name = String(row.name);
    if (!await sameKey(presented, await decrypt(`${name} key`, String(row.value_encrypted)))) continue;
    // The identity a key borrows is the sheet's creator: the key stands for one
    // sheet, and the path check below is what bounds it, not the account.
    const [owner] = await sql`select created_by from sheet where sheet_id = ${sheet_id}`;
    if (!owner?.created_by) throw refuse();
    return { usr_id: String(owner.created_by), sheet_id, scope: name === API_KEY_READ_NAME ? "read" : "write" };
  }
  throw refuse();
};

/** A read-only key cannot write, asked wherever the verb actually is: the path
 * check below for POST /sheet/:id, and the MCP tool whose verb is its own name
 * rather than the method it arrived under. */
const assertKeyWrites = (c: Context, attempted: string): void => {
  if (c.get("key_scope") !== "read") return;
  bad(403, `This key reads ${c.get("key_sheet")} and writes nothing.`, {
    Received: attempted,
    Expected: `a read: GET /sheet/<id>, GET /openapi/<id>, or a reading tool over POST /mcp/<id>`,
    Source: `the ${API_KEY_HEADER} request header, minted under the name ${API_KEY_READ_NAME}`,
    Fix: `mint a key on the same sheet under the name ${API_KEY_NAME} and send that one instead`,
  });
};

const jwtAuth = jwt({ secret: JWT_SECRET, alg: JWT_ALG });

app.use("*", async (c, next) => {
  const presented = c.req.header(API_KEY_HEADER);
  // No key header and the request takes exactly the path it always did.
  if (!presented) return await jwtAuth(c, next);
  const { usr_id, sheet_id, scope } = await apiKeyScope(presented);
  // A colon may arrive percent-encoded.
  const path = decodePath(c.req.path);
  // The scope is checked on the path, before routing, so no handler has to
  // remember to ask -- and a key that reached POST /library/:id/secret could
  // mint itself a key for a sheet it was never given.
  if (![`/sheet/${sheet_id}`, `/openapi/${sheet_id}`, `/mcp/${sheet_id}`].includes(path)) {
    bad(403, `This key opens ${sheet_id} and nothing else.`, {
      Received: `${c.req.method} ${path}`,
      Expected: `GET or POST /sheet/${sheet_id}, GET /openapi/${sheet_id}, or POST /mcp/${sheet_id}`,
      Source: `the ${API_KEY_HEADER} request header, which names the one sheet it is for`,
      Fix: "mint a key on that sheet too, or call this route with the Authorization header of an account that " +
        "can reach it",
    });
  }
  c.set("usr_id", usr_id);
  c.set("via", "key");
  c.set("key_sheet", sheet_id);
  c.set("key_scope", scope);
  // The write half of the sheet route. The MCP endpoint is one verb in the path
  // and many in the body, so its writing tool asks the same question itself.
  if (path === `/sheet/${sheet_id}` && c.req.method === "POST") assertKeyWrites(c, `POST ${path}`);
  await next();
});

// The one place a token becomes an identity, and so the one place a token that
// carries none is refused. A share link is a real token this server minted, but
// it claims a sheet and no `sub`: verifyWsAuth reads that claim on the sync
// socket, and no HTTP route reads it at all. Every route past here interpolates
// usr_id into SQL, so an identity-less one arrived at postgres.js as
// UNDEFINED_VALUE -- a 500, a row in the operator's log and a point off the 5xx
// grade, for a caller using the credential we handed them. The guard lives here
// rather than beside each of those queries because there is one way in and six
// places to forget, and because the honest answer is about the token and not
// about the sheet it was pointed at.
app.use("*", async (c, next) => {
  const usr_id = c.get("jwtPayload")?.sub ?? c.get("usr_id");
  if (!usr_id) {
    const share = c.get("jwtPayload")?.share;
    bad(403, "That token opens the sync socket and nothing else.", {
      Received: share ? `a share link to ${share}, which names a sheet and no account` : "a token with no sub claim",
      Expected: "the token POST /login answered with",
      Source: "the Authorization header",
      Fix: share
        ? "open the link in the app, which reads it over the sync socket, or sign in and call this route with " +
          "that account's token"
        : "sign in again with POST /login",
    });
  }
  c.set("usr_id", usr_id);
  // The same bucket the address has, keyed on the account: a flood from many
  // addresses is one account's, and it is the account that pays.
  if (!rateLimit(usr_id, accountBuckets)) {
    bad(429, `This account has spent its quota of requests for now.`, {
      Expected: `a burst of at most ${RATE_LIMIT_MAX_TOKENS}, refilling at ${RATE_LIMIT_REFILL_RATE} per second`,
      Received: "one request past that, counted across every address this account sends from",
      Source: "the account this token names",
      Fix: "wait a second and send it again",
    });
  }
  await next();
});

// The routes whose :id names a sheet and whose success is worth a row. Matched
// on the route pattern after routing, so a new route is audited by adding its
// pattern here and nowhere else. A refusal is kept out by its status: the
// throw is caught and answered before this middleware sees it, so the status
// check below is what refuses a refusal, not the throw. POST /net/:id is not
// here and cannot be: it is registered before the auth middlewares, so this
// runs for GET /net/:id alone, and a delivery is its own row on net anyway.
// A pre-flight writes its own row, before it sends.
const AUDITED = new Set([
  "/sheet/:id",
  "/export/:id",
  "/net/:id",
  "/sell/:id",
  "/library/:id",
  "/library/:id/share",
  "/library/:id/public",
  "/library/:id/link",
  "/library/:id/secret",
  "/library/:id/hook",
  "/library/:id/webhook",
  "/library/:id/run",
  "/codex/:id",
  "/codex/:id/preview",
  "/codex-db/:id",
]);
app.use("*", async (c, next) => {
  await next();
  const route = c.req.routePath.replace(/\{.*\}$/, "");
  if (!AUDITED.has(route) || c.res.status >= 300) return;
  // The row is keyed by the sheet, the way sheet_usr is, or its owner never
  // sees it. Three routes spell their :id another way: the export's carries the
  // format, the codex route's is the bare doc_id, and /net/:id takes either.
  const raw = c.req.param("id") ?? "";
  const sheet_id = route === "/export/:id"
    ? raw.slice(0, raw.lastIndexOf("."))
    : route === "/codex-db/:id"
    ? `codex-db:${raw}`
    : route === "/net/:id" && !raw.includes(":")
    ? String((await sql`select sheet_id from sheet where doc_id = ${raw}`)[0]?.sheet_id ?? raw)
    : raw;
  // Not caught: an audit log that drops a row on a database hiccup is not an
  // audit log, so the request it was about fails with it, the way the sync
  // socket closes and the MCP call answers 500 for the same reason.
  await record(sheet_id, c.get("usr_id"), `${c.req.method} ${route}`, c.get("via") ?? "jwt", { status: c.res.status });
});

app.post("/buy/:id", async (c) => {
  const sell_id = c.req.param("id");
  const usr_id = c.get("usr_id");
  const [sheet] = await sql`select * from sheet where sell_id = ${sell_id} and sell_price >= 0`;
  if (!sheet) {
    bad(404, `No shop listing with that sell_id.`, {
      Expected: `a live listing with sell_id ${sell_id}`,
      Received: "no row",
      Source: "the sheet table, where a listing is a row with a sell_id",
      Fix: "the listing may have been taken down; re-read GET /shop",
    });
  }
  if (!sheet.sell_type) {
    bad(400, `That listing does not say what it sells.`, {
      Expected: `a sell_type on listing ${sell_id}`,
      Received: "null",
      Source: "the sheet row behind this listing",
      Fix: "only templates and live sheets can be sold; the seller must re-list it",
    });
  }
  const dollars = Number(sheet.sell_price);
  if (!Number.isFinite(dollars)) {
    bad(400, `That listing has no price this server can charge.`, {
      Expected: "sell_price, a number of dollars",
      Received: show(sheet.sell_price),
      Source: `sheet ${sheet.sheet_id}`,
      Fix: "re-list the sheet with a numeric price",
    });
  }
  if (dollars === 0) {
    const sheet_id = await sql.begin((tx: Sql) =>
      fulfillPurchase(tx, {
        usr_id,
        sell_id,
        amount: 0,
        stripe_session_id: null,
        stripe_payment_intent_id: null,
      })
    );
    invalidateSync(sheet_id.split(":")[1]);
    return c.json({ data: sheet_id }, 201);
  }
  const cents = Math.round(dollars * 100);
  if (cents < 1) {
    bad(400, `That price is smaller than a cent.`, {
      Expected: "a sell_price of at least $0.01, or 0 to give it away",
      Received: String(sheet.sell_price),
      Source: `sheet ${sheet.sheet_id}`,
      Fix: "re-list at a whole-cent price or 0",
    });
  }
  const key = Deno.env.get("STRIPE_SECRET_KEY");
  if (!key) {
    bad(500, `This server cannot take a payment.`, {
      Expected: "STRIPE_SECRET_KEY, a Stripe secret key starting with sk_",
      Received: "nothing",
      Source: "the process environment",
      Fix: "set STRIPE_SECRET_KEY in the environment and restart",
    });
  }
  await assertSheetsQuota(usr_id);
  const stripe = new Stripe(key);
  const [usr] = await sql`select email, stripe_customer_id from usr where usr_id = ${usr_id}`;
  if (!usr) {
    bad(401, `This token names an account that no longer exists.`, {
      Expected: `a usr row for usr_id ${usr_id}`,
      Received: "no row",
      Source: "the usr table",
      Fix: "sign in again",
    });
  }
  let { stripe_customer_id } = usr;
  if (!stripe_customer_id) {
    const customer = await stripeCall("create a customer", () =>
      stripe.customers.create({
        email: usr.email || undefined,
        metadata: { usr_id: String(usr_id) },
      }));
    await sql`
      update usr set stripe_customer_id = ${customer.id}
      where usr_id = ${usr_id} and stripe_customer_id is null
    `;
    const [again] = await sql`select stripe_customer_id from usr where usr_id = ${usr_id}`;
    stripe_customer_id = again.stripe_customer_id;
    if (!stripe_customer_id) {
      bad(500, `The Stripe customer was created and not written down.`, {
        Expected: "usr.stripe_customer_id to be set after creating a Stripe customer",
        Received: `null for usr_id ${usr_id}`,
        Source: "the usr row this purchase updated",
        Fix: "retry the purchase",
      });
    }
  }
  const session = await stripeCall("create a Checkout Session", () =>
    stripe.checkout.sessions.create({
      mode: "payment",
      payment_method_types: ["card"],
      customer: stripe_customer_id,
      line_items: [{
        quantity: 1,
        price_data: {
          currency: "usd",
          unit_amount: cents,
          product_data: { name: sheet.name || "Scrapsheet" },
        },
      }],
      metadata: { usr_id: String(usr_id), sell_id },
      success_url: "https://sheets.scrap.land/",
      cancel_url: "https://sheets.scrap.land/",
    }));
  if (!session.url) {
    bad(502, `Stripe made a session with nowhere to send you.`, {
      Expected: "a Checkout Session url",
      Received: `none, for session ${session.id}`,
      Source: "the Stripe Checkout Session",
      Fix: "retry the purchase",
    });
  }
  return c.json({ data: { checkout_url: session.url } }, 200);
});

// What lets a listing be sold. Recorded on the listing and shown in the shop,
// so a buyer knows what they may do with it and a report has something to be
// about. "own" is work the seller made; the rest are the licenses public data
// arrives under.
export const LICENSES = ["own", "public-domain", "cc0", "cc-by", "cc-by-sa", "odbl"] as const;

// The shapes a credential is recognized by, and the name each one is refused
// under. Anchored on the issuer's own prefix rather than on "long and random",
// because an id column is long and random too and a refusal here has no
// override: the publish simply does not happen.
const KEY_SHAPES: [string, RegExp][] = [
  ["a Stripe secret key", /(?:sk|rk)_(?:live|test)_[A-Za-z0-9]{8,}/],
  ["an AWS access key id", /AKIA[0-9A-Z]{16}/],
  ["a GitHub token", /gh[pousr]_[A-Za-z0-9]{20,}|github_pat_[A-Za-z0-9_]{20,}/],
  ["a Slack token", /xox[abprs]-[A-Za-z0-9-]{10,}/],
  ["a Google API key", /AIza[A-Za-z0-9_-]{35}/],
  ["a private key", /-----BEGIN [A-Z ]*PRIVATE KEY-----/],
  // The header segment is bounded and the payload is not. A JWT header is a few
  // dozen characters; leaving it open made the scan quadratic in one cell's
  // bytes, because every `eyJ` in it walked the rest of the cell looking for a
  // dot that a cell of nothing but `eyJ` never has -- 48 KB cost 1.4 seconds of
  // blocked event loop, a megabyte cost minutes.
  ["a signed token", /eyJ[A-Za-z0-9_-]{8,512}\.eyJ[A-Za-z0-9_-]{8,}\./],
  // An incoming-webhook url is a bearer credential: whoever holds it posts to
  // the channel. It is also the one credential this app tells you to paste into
  // a cell, since an alert's destination is a cell.
  ["a Slack webhook url", /https:\/\/hooks\.slack\.com\/services\/\S+/],
  ["a Discord webhook url", /https:\/\/discord(?:app)?\.com\/api\/webhooks\/\S+/],
  // Every label sendAlertUrl's own `.webhook.office.com` arm delivers to: a
  // shape this scan calls safe and that door posts to is a credential out.
  ["a Teams webhook url", /https:\/\/(?:[A-Za-z0-9-]+\.)*webhook\.office\.com\/webhookb2\/\S+/],
];

// The issuer's own checksum over a card number, doubling every second digit
// from the right. It is what separates a card from an order id of the same
// length, and it is a checksum and not a secret: nothing here is compared
// against anything, so there is nothing to leak by computing it in place.
const luhn = (digits: string): boolean => {
  let sum = 0;
  for (let i = 0; i < digits.length; i++) {
    const d = Number(digits[digits.length - 1 - i]);
    const doubled = d * 2;
    sum += i % 2 ? (doubled > 9 ? doubled - 9 : doubled) : d;
  }
  return sum % 10 === 0;
};

// The shapes a person is recognizable from, and the name each one is refused
// under. Refused at the same two doors a credential is, with one difference:
// a publisher who meant it says so with `personal: true`, because a mailing
// list is a sheet somebody publishes on purpose and a key never is.
//
// Anchored on the punctuation a person writes rather than on "looks like
// data": a bare run of ten digits is an order id at least as often as it is a
// phone number, and a sheet of order ids that cannot be published without a
// claim about personal data is a claim nobody reads. The card is the one shape
// a spelling cannot settle, so it carries its own checksum.
const PII_SHAPES: [string, RegExp, ((matched: string) => boolean)?][] = [
  ["an email address", /[A-Za-z0-9._%+-]{1,64}@[A-Za-z0-9-]{1,63}(?:\.[A-Za-z0-9-]{1,63}){0,4}\.[A-Za-z]{2,24}/],
  // E.164 first, then the way North America writes one: an area code that
  // cannot start with 0 or 1, and a separator at both breaks.
  ["a phone number", /\+[1-9][0-9]{7,14}|(?:\+?1[ .-])?\(?[2-9][0-9]{2}\)?[ .-][0-9]{3}[ .-][0-9]{4}/],
  ["a US social security number", /[0-9]{3}-[0-9]{2}-[0-9]{4}/],
  // Every candidate run in the cell and not the first: a cell holding an order
  // id beside a card would otherwise be settled by the order id. The walk is
  // bounded by KEY_SCAN_BYTES below -- every step eats thirteen digits of a
  // cell whose bytes are already counted and refused past.
  //
  // The run is matched whole and checked once, which is a known miss: a card
  // padded with a junk digit at either end reads as one longer run and fails.
  // Checking every trimmed substring instead catches the padding and was
  // measured -- over 200,000 random runs of this length it called one in three
  // a card, against one in ten for the single check, because ten Luhn attempts
  // per run are ten chances to land on a multiple of ten. The miss is the
  // cheaper of the two: a sheet of order ids nobody can publish without
  // claiming personal data is a claim nobody reads.
  ["a payment card number", /[0-9](?:[ -]?[0-9]){12,18}/g, (matched) => luhn(matched.replace(/[^0-9]/g, ""))],
];

// What a scan will read. A sheet's rows are capped where this server writes
// them -- an import, an append -- and not at all where a browser syncs them in.
// Cells alone bound nothing: one synced cell may hold a megabyte, and the scan
// costs the bytes it reads, so both are counted and either one refuses.
//
// The byte cap is the scan's own cost and not the document's. The signed-token
// shape walks up to its header bound from every `eyJ`, so a cell of near-misses
// costs the bytes times that bound however the shape is written -- bounding the
// payload too changes nothing, measured. 4 MB of `eyJ` was 2.5 seconds of
// blocked event loop on one authenticated publish, on an isolate that is
// serving every other request and both poll ticks; 256 KB is a sixth of a
// second. The 413 already says to publish a smaller answer out of the sheet.
const KEY_SCAN_CELLS = 500_000;
const KEY_SCAN_BYTES = 256_000;

/** Whether the publisher has said this sheet is meant to hold personal data.
 * Absent is no claim; anything that is not a boolean is refused rather than
 * read for its truthiness, so a sheet does not go out on the word "no". An
 * explicit `null` is not absence -- `??` would have read it as one and
 * silently believed "no" the one way `POST /library/:id/public`'s own
 * `isPublic` check never would. */
const claimsPersonal = (body: Record<string, unknown>): boolean => {
  const personal = "personal" in body ? body.personal : false;
  if (typeof personal !== "boolean") {
    bad(400, `A sheet either holds personal data on purpose or it does not.`, {
      Expected: "true or false",
      Received: show(personal),
      Source: `the "personal" field of the request body`,
      Fix: `send {"personal": true} to publish a sheet that is meant to hold personal data`,
    });
  }
  return personal;
};

// Publishing a sheet hands its whole document to strangers, which is where a
// key pasted into a cell stops being the author's own business. A key a request
// needs lives in the `secret` table and reaches a document only as a
// {{secret:name}} reference, so a literal one in a cell is always the accident.
//
// Both lists in the one pass, under the one pair of bounds: a second read of
// the same cells costs the same seconds and can disagree about which cell the
// refusal is about. A credential has no override -- the publish simply does not
// happen. Personal data has one, `personal`, because unlike a key it is
// sometimes the point of the sheet.
const assertNoKeys = async (sheet_id: string, personal: boolean): Promise<void> => {
  // A computed sheet has no document and a codex sheet's doc_id names none;
  // neither holds a cell of its own to leak. Named here rather than caught off
  // a rejected find: a document that will not load is a scan that did not run,
  // and it used to take the same silent exit as a sheet with nothing to scan --
  // so a publish nobody could check went out anyway, which is the one answer
  // this function exists to refuse to guess.
  const [type, doc_id] = sheet_id.split(":");
  if (type.startsWith("codex-")) return;
  if ([FRESHNESS_SHEET, LINEAGE_SHEET, AUDIT_SHEET, ERROR_SHEET, REPORT_SHEET].includes(sheet_id)) return;
  const unscannable = (): never =>
    bad(404, `Sheet ${sheet_id} cannot be published: its document did not arrive.`, {
      Expected: "the automerge document behind this sheet, so it can be checked for credentials",
      Received: "none",
      Source: `doc_id ${doc_id}`,
      Fix: "keep the sheet's tab open so the document can be pushed to this server, then publish again",
    });
  const data = await automerge
    .find<{ data: unknown }>(doc_id as AnyDocumentId)
    .then((hand) => numbered(hand.doc()?.data))
    .catch(unscannable);
  if (!Array.isArray(data)) return unscannable();
  const cols = Object.values((data[0] ?? {}) as Row<Col>);
  let cells = 0;
  let bytes = 0;
  for (const [row, values] of data.entries()) {
    for (const [key, value] of Object.entries((values ?? {}) as Row)) {
      // The value's text rather than only a string cell: a json cell holds an
      // object, and a feed's settings hold the headers it sends.
      const text = typeof value === "string" ? value : (JSON.stringify(value) ?? "");
      cells++;
      bytes += text.length;
      if (cells > KEY_SCAN_CELLS || bytes > KEY_SCAN_BYTES) {
        bad(413, `Sheet ${sheet_id} is too large to check before publishing.`, {
          Expected: `at most ${KEY_SCAN_CELLS} cells holding at most ${KEY_SCAN_BYTES} bytes`,
          Received: `cell ${cells}, holding ${bytes} bytes with it, and more`,
          Source: `the automerge document behind ${sheet_id}`,
          Fix: "query a smaller answer out of the sheet and publish that instead",
        });
      }
      const [credential] = KEY_SHAPES.find(([, look]) => look.test(text)) ?? [];
      // Skipped outright once the publisher has claimed the sheet holds personal
      // data, and once a credential is already refusing this cell: the claim is
      // the answer, and the cheapest scan is the one that does not run.
      const [person] = credential || personal ? [] : PII_SHAPES.find(([, look, confirm]) => {
        if (!confirm) return look.test(text);
        // A /g regex carries its position between calls, so the next cell would
        // start reading where this one stopped.
        look.lastIndex = 0;
        for (let found = look.exec(text); found; found = look.exec(text))
          if (confirm(found[0])) return true;
        return false;
      }) ?? [];
      if (!credential && !person) continue;
      const col = cols.find((col) => col && String(col.key) === key);
      // Where it is, never what it is, and never how much of it matched. Whoever
      // publishes reads this, and is not always whoever pasted the value.
      const place = row ? `column ${col?.name ?? key}, row ${row}` : `the sheet's settings, under ${key}`;
      if (credential) {
        bad(400, `Sheet ${sheet_id} cannot be published: it holds ${credential}.`, {
          Expected: "no credential in a sheet anybody can read",
          Received: `${credential} in ${place}`,
          Source: `the automerge document behind ${sheet_id}`,
          Fix: `clear that cell, then publish again; a key a request needs is stored with ` +
            `POST /library/${sheet_id}/secret and written into a header as {{secret:name}}`,
        });
      }
      bad(400, `Sheet ${sheet_id} cannot be published: it holds ${person}.`, {
        Expected: "no personal data in a sheet anybody can read, or a publisher who says it belongs there",
        Received: `${person} in ${place}`,
        Source: `the automerge document behind ${sheet_id}`,
        Fix: `clear that cell, or send "personal": true with this request to publish it anyway`,
      });
    }
  }
};

app.post("/sell/:id", async (c) => {
  const body = await jsonBody(c);
  const { price, license } = body;
  if (price === undefined) {
    bad(400, `A listing needs a price.`, {
      Expected: `a "price" field in the body`,
      Received: show(body),
      Source: "the request body",
      Fix: `post {"price": 0} to list it for free`,
    });
  }
  if (price !== null && (typeof price !== "number" || !Number.isFinite(price) || price < 0)) {
    bad(400, `A listing's price is a number of dollars, zero or more.`, {
      Expected: "a number, such as 0 or 19.99, or null to take the listing down",
      Received: show(price),
      Source: `the "price" field of the request body`,
      Fix: `post {"price": 0} to list it for free`,
    });
  }
  if (price !== null && !LICENSES.includes(license as typeof LICENSES[number])) {
    bad(400, `A listing says what lets it be sold.`, {
      Expected: `a "license" of ${LICENSES.join(", ")}`,
      Received: show(license),
      Source: `the "license" field of the request body`,
      Fix: `post {"price": 0, "license": "own"} for work that is yours; name the source's license otherwise`,
    });
  }
  // An alert holds someone's email address and sends mail on a timer. Selling
  // copies would hand a stranger a thing that emails the seller.
  if (c.req.param("id").startsWith("alert:")) {
    bad(400, `An alert cannot be listed for sale.`, {
      Received: c.req.param("id"),
      Cause: "an alert carries a destination address and sends mail on its own, so a copy would mail its author",
      Fix: "sell the query the alert watches instead, and let the buyer point their own alert at it",
    });
  }
  // Ownership first, the way POST /library/:id/public asks it. The update below
  // is the resale check and not an access check, so the scan used to run for
  // anybody holding an id: its refusal names the credential a private document
  // holds, which column and which row.
  await assertSheetOwner(c, c.req.param("id"));
  // A listing is read by strangers the way a public sheet is. A null price
  // takes the listing down, and taking something down publishes nothing.
  if (price !== null) await assertNoKeys(c.req.param("id"), claimsPersonal(body));
  const updated = await sql`
    update sheet set sell_price = ${price}${price === null ? sql`` : sql`, license = ${license as string}`}
    where true
      and sheet_id = ${c.req.param("id")}
      and created_by = ${c.get("usr_id")}
      and buy_price is null
    returning sheet_id
  `;
  if (!updated.length) {
    bad(400, `A purchased sheet cannot be resold.`, {
      Expected: "a sheet you created",
      Received: `${c.req.param("id")}, which was bought, or is not yours`,
      Source: "the sheet row this update looked for",
      Fix: "sell a sheet of your own, or fork this one and sell the fork",
    });
  }
  return c.json(null, 200);
});

// --- shop moderation
//
// A report is a row on the reports sheet, one per account per listing -- the
// unique index on (sheet_id, meta->>'sig') that refuses a replayed delivery
// refuses a second report the same way. A review closes the reports on a
// listing; a takedown pulls the listing too. The seller pulls their own with
// POST /sell/:id {"price": null}, so nothing here is for them.

const REPORT_REASON_CAP = 1_000;
const REVIEWS = ["keep", "takedown"] as const;

/** The sheet behind a sell_id and whether it is in the shop now, or a 404. A
 * review reaches a listing the seller has already pulled: the reports on it
 * are still open, and the operator is the only one who closes them. */
const listing = async (sell_id: string): Promise<{ sheet_id: string; created_by: string; live: boolean }> => {
  const [row] = await sql`
    select sheet_id, created_by::text, sell_price is not null as live from sheet where sell_id = ${sell_id}
  `;
  if (!row) {
    bad(404, `No sheet has the listing id ${sell_id}.`, {
      Expected: "the sell_id of a listing GET /shop shows",
      Received: sell_id,
      Source: "the sheet table, for a row with that sell_id",
      Fix: "read the sell_id off GET /shop",
    });
  }
  return row;
};

app.post("/shop/:sell_id/report", async (c) => {
  const sell_id = c.req.param("sell_id");
  const usr_id = c.get("usr_id");
  const { reason: complaint } = await jsonBody(c);
  if (typeof complaint !== "string" || !complaint.trim() || complaint.length > REPORT_REASON_CAP) {
    bad(400, `A report says what is wrong.`, {
      Expected: `a "reason" of 1 to ${REPORT_REASON_CAP} characters`,
      Received: typeof complaint === "string" ? `${complaint.length} characters` : show(complaint),
      Source: `the "reason" field of the request body`,
      Fix: `post {"reason": "this is the census bureau's table, resold"}`,
    });
  }
  const listed = await listing(sell_id);
  if (!listed.live) {
    bad(404, `No listing ${sell_id} is in the shop.`, {
      Expected: "a listing GET /shop shows",
      Received: `${listed.sheet_id}, which is not for sale`,
      Source: "sheet.sell_price, which is null",
      Fix: "a listing that was taken down has nothing left to report",
    });
  }
  if (listed.created_by === String(usr_id)) {
    bad(400, `That listing is yours.`, {
      Received: `a report on ${listed.sheet_id}, which you listed`,
      Expected: "a report on somebody else's listing",
      Source: "sheet.created_by, against your account",
      Fix: `take it down yourself with POST /sell/${listed.sheet_id} and {"price": null}`,
    });
  }
  const [stored] = await sql`
    insert into net ${
    sql({
      sheet_id: REPORT_SHEET,
      method: "REPORT",
      body: complaint,
      meta: sql.json({ sell_id, usr_id, sig: `${sell_id}:${usr_id}`, status: "open" }),
    })
  } on conflict (sheet_id, (meta->>'sig')) do nothing returning net_id`;
  if (!stored) {
    bad(409, `You have already reported ${sell_id}.`, {
      Received: "a second report from this account on this listing",
      Expected: "one report per account per listing",
      Source: `the reports sheet, ${REPORT_SHEET}`,
      Fix: `read your report with GET /sheet/${REPORT_SHEET}; the operator reviews it from there`,
    });
  }
  // Not trimmed: a moderation record is a sheet that must keep everything, and
  // a queue that forgets its oldest open report grades better for overflowing.
  return c.json(null, 200);
});

app.post("/shop/:sell_id/review", async (c) => {
  const sell_id = c.req.param("sell_id");
  const usr_id = c.get("usr_id");
  if (!(await isOperator(usr_id))) {
    bad(403, `A review is the operator's to make.`, {
      Received: "an account that does not read the error log",
      Expected: "the account OPERATOR_EMAIL names",
      Source: `membership of ${ERROR_SHEET}`,
      Fix: `report the listing instead, with POST /shop/${sell_id}/report`,
    });
  }
  const { action } = await jsonBody(c);
  if (!REVIEWS.includes(action as typeof REVIEWS[number])) {
    bad(400, `A review keeps a listing or takes it down.`, {
      Expected: `an "action" of ${REVIEWS.join(" or ")}`,
      Received: show(action),
      Source: `the "action" field of the request body`,
      Fix: `post {"action": "takedown"} to pull the listing, or {"action": "keep"} to close the reports on it`,
    });
  }
  const listed = await listing(sell_id);
  if (action === "takedown" && !listed.live) {
    bad(404, `Listing ${sell_id} is already down.`, {
      Expected: "a listing GET /shop shows",
      Received: `${listed.sheet_id}, which is not for sale`,
      Source: "sheet.sell_price, which is null",
      Fix: `close the reports on it with {"action": "keep"}; there is nothing left to pull`,
    });
  }
  if (action === "takedown") await sql`update sheet set sell_price = null where sell_id = ${sell_id}`;
  await sql`
    update net set meta = meta || ${sql.json({ status: "closed", review: action, reviewed_by: usr_id })}
    where sheet_id = ${REPORT_SHEET} and meta->>'sell_id' = ${sell_id} and meta->>'status' = 'open'
  `;
  return c.json(null, 200);
});

// --- freshness
//
// GET /status grades the feeds in aggregate -- "every net-http poll returned
// 2xx", "every net-http sheet was polled in the past two hours" -- and names
// none of them, so the alarm says something is rotten without saying what. A
// dashboard over `net` cannot answer it either: `net` is not a sheet, and every
// @net-http:x ref reads one feed's rows, so there is nothing to group by.
//
// It is a sheet rather than a route, so it pages, exports and can be selected
// from a query sheet through the paths every other sheet already uses. It has
// no automerge document and no sheet row, so it answers before the lookup and
// before the membership check in sheet(): the join to sheet_usr below is the
// access rule.
const FRESHNESS_SHEET = "library:freshness";

const freshness = async (c: Context, { limit, offset }: Record<string, string>): Promise<Page> => {
  const answer = await cselect({
    cols: null,
    // `paused` and `next_run` are declared here and filled in below. One lives
    // in the sheet's own document and the other in the poller's due map, so
    // neither is a column this query can compute -- and declaring them rather
    // than appending them afterwards leaves the page's column list cselect's
    // own, typed off the statement the way every other column is.
    select: sql`select f.*, null::boolean as paused, null::text as next_run`,
    // The whole query is the from clause because cselect counts with
    // `select count(*) ${from} ${where}` and reuses neither the order nor a
    // group by -- so a grouped query written any other way pages against a
    // count that is not its own.
    from: sql`from (
      select s.sheet_id, s.name, s.type,
             last.created_at as last_run,
             ok.created_at as last_ok,
             -- Rows since the last good one. For an alert this counts rows and
             -- not runs, because a repeated quiet tick moves the previous row's
             -- created_at rather than adding another -- which is the same thing
             -- for this question, since a quiet run is not a failure.
             -- Compared on the same key the laterals order by. On created_at
             -- alone, a good run and a bad one sharing a timestamp left
             -- last_ok equal to last_run and the count at zero, so the sheet
             -- this read exists to surface reported itself healthy.
             (select count(*) from net n
               where n.sheet_id = s.sheet_id
                 and (${RUN_OF()})
                 and (n.created_at, n.net_id)
                     > (coalesce(ok.created_at, '-infinity'::timestamp), coalesce(ok.net_id, -1)))
               as failures_since_ok,
             last.meta::text as last_meta
      from sheet s
      inner join sheet_usr su using (sheet_id)
      -- Left, both of them. A sheet that has never run at all is exactly the
      -- failure this read is for, and an inner join drops it.
      left join lateral (
        select n.created_at, n.meta from net n
        where n.sheet_id = s.sheet_id and (${RUN_OF()})
        order by n.created_at desc, n.net_id desc limit 1
      ) last on true
      left join lateral (
        select n.created_at, n.net_id from net n
        where n.sheet_id = s.sheet_id
          and (${RUN_OF()})
          -- The same predicates GET /status grades on, read from the same
          -- place, so the two cannot drift into disagreeing about what a good
          -- run is. They already had.
          and (${RUN_OK()})
        order by n.created_at desc, n.net_id desc limit 1
      ) ok on true
      -- Every type whose runs are recorded here: a net-http sheet's polls, a
      -- net-hook sheet's deliveries, an alert's ticks, a codex sheet's
      -- connections. Deliberately not "sheets that have rows in net", because a
      -- webhook nobody has delivered to is the failure this read is for -- the
      -- same argument the two left joins above carry.
      --
      -- A codex sheet is in, and its "never run" is not a false alarm: a
      -- connection has no poller, so the only moment anybody learns whether the
      -- far database still answers is when somebody opens the sheet, and a
      -- connection nobody has ever opened is a connection nobody has ever
      -- verified. That is the fact, and the read states it.
      --
      -- A net-socket sheet is in only once it has a run, which is the one
      -- exception to the paragraph above, and POST /library/:id/socket says
      -- why: only a browser can witness that socket, so the column means "last
      -- seen open by a browser" and a sheet nobody has watched is absent rather
      -- than "never run" forever.
      where su.usr_id = ${c.get("usr_id")}
        and (
          s.type in ('net-http', 'net-hook', 'alert')
          or s.type like 'codex-%'
          or (s.type = 'net-socket'
              and exists (select 1 from net n2 where n2.sheet_id = s.sheet_id and n2.method = 'SOCKET'))
        )
    ) f`,
    where: [],
    // Stalest first, because that is the question. A sheet that has never run
    // sorts above one that ran a month ago, and sheet_id breaks the ties.
    order: sql`order by f.last_run asc nulls first, f.sheet_id`,
    limit,
    offset,
  });
  const [, ...rows] = answer.data as unknown as Record<string, unknown>[];
  for (const row of rows) {
    const sheet_id = String(row.sheet_id);
    // When the poller takes this sheet next. A sheet the map has not reached
    // yet -- a server that has just booted, a sheet made since the last tick --
    // is null and not a guess at a time nobody has decided. The other types
    // here have no timer at all: a webhook is pushed to, a socket is watched by
    // a browser, and a codex connection is opened by whoever reads it.
    const due = row.type === "net-http"
      ? netDue.get(sheet_id)
      : row.type === "alert"
      ? alertDue.get(sheet_id)
      : undefined;
    // Not-a-number as well as absent: both pollers clamp what they store to
    // INTERVAL_MAX_S, but this read must not trust that forever -- a due time
    // Date cannot express would otherwise throw here and take every other
    // sheet's row down with it, not just this one's.
    row.next_run = due === undefined || !Number.isFinite(due) ? null : new Date(due).toISOString();
    // Only the two types that carry the switch. A document that will not answer
    // is null here rather than "running": naming the sheet is this read's job,
    // where GET /status reads the same null the other way.
    row.paused = row.type === "net-http" || row.type === "alert"
      ? await pauseSwitch(sheet_id, Date.now() + PAUSE_LOOKUP_MS)
      : null;
  }
  return answer;
};

app.get("/library/freshness", async (c) => page(c)(await freshness(c, c.req.query())));

// What feeds a sheet. The refs are already written down -- in the query's own
// code, the alert's, and the chart's source -- and scanRefs is the scanner the
// engine itself loads them with, so the graph cannot disagree with what a run
// actually reads.
//
// The code is read from the live document and never from sheet.row_0, which is
// frozen at claim: a query edited since would list the refs it was born with
// and nothing about the ones it reads today.
//
// A sheet rather than a route, for the reasons FRESHNESS_SHEET is one, and it
// answers whole rather than paged the way a dashboard's tiles do: what it holds
// is the account's own sheets and their refs, and the sheets are quota'd.
const LINEAGE_SHEET = "library:lineage";

// A `select *` reads every column of everything the statement names, so every
// one of them is a column a rename breaks. A star a `(` sits before is the
// `count(*)` that names nothing, and a star behind a name and a dot is `t.*`,
// which no multiplication is written as.
const SELECT_STAR = /\bselect\s+(?:distinct\s+)?\*|[\p{L}_][\p{L}\p{N}_]*\s*\.\s*\*/iu;

// The column names a ref's own document spells, or null wherever they cannot be
// read: a sheet outside this caller's library, a type whose data[0] holds
// settings rather than a column row, a document that will not load, a document
// holding no column row at all, and a column row naming something that is not a
// name. A guess in any of those is a row saying a rename is safe when nothing
// looked -- and an empty list is a guess here, because it is also the honest
// answer for a ref this statement happens to name no column of.
const readColumns = async (
  s: { type: string; doc_id: string } | undefined,
): Promise<string[] | null> => {
  if (s?.type !== "table") return null;
  try {
    const data = await automerge
      .find<{ data: Sheet["data"] }>(s.doc_id as AnyDocumentId)
      .then((hand) => hand.doc()?.data);
    if (!Array.isArray(data) || typeof data[0] !== "object" || data[0] === null) return null;
    const names = Object.values(data[0] as Row<Col>).map((col) => col?.name);
    return names.every((name): name is string => typeof name === "string") ? names : null;
  } catch {
    return null;
  }
};

const lineage = async (c: Context): Promise<Page> => {
  const mine: { sheet_id: string; name: string; type: string; doc_id: string }[] = await sql`
    select s.sheet_id, s.name, s.type, s.doc_id
    from sheet s inner join sheet_usr su using (sheet_id)
    where su.usr_id = ${c.get("usr_id")}
    order by s.sheet_id
    limit ${USER_SHEETS_MAX + 1}
  `;
  // One document is loaded per traced sheet, so the loop below is the cost and
  // the account's own sheet quota is what bounds it. A library past the cap is
  // one shared into rather than one claimed, and this read says so rather than
  // answering a graph with sheets quietly missing from it.
  if (mine.length > USER_SHEETS_MAX) {
    bad(413, `Your library is past what one trace can read.`, {
      Received: `more than ${USER_SHEETS_MAX} sheets you hold a role on`,
      Limit: `${USER_SHEETS_MAX} sheets, the quota an account's own sheets are capped at`,
      Source: "sheet_usr, counted for this account",
      Fix: "the cap is the operator's to raise; until then read one sheet's refs with `describe @<sheet id>`",
    });
  }
  // A ref names a sheet by id, and an id is a fact the reader's own document
  // already holds. The name is not, and neither are its columns: both are read
  // out of the sheets this caller has a role on, and are null for a ref
  // pointing anywhere else.
  const byId = new Map(mine.map((s) => [s.sheet_id, s]));
  // A ref's columns are its document's own column row, which only a table sheet
  // holds: a query's columns are whatever running it answers and lineage never
  // runs one, a chart's are its query's, and a feed's rows come out of the net
  // log rather than the document. null is "could not be read" whatever the
  // reason, and the map is the call's own, so a sheet ten queries name is
  // opened once and only sheets already in `mine` are opened at all.
  const columns = new Map<string, string[] | null>();
  const columnsOf = async (id: string): Promise<string[] | null> => {
    const known = columns.get(id);
    if (known !== undefined) return known;
    const read = await readColumns(byId.get(id));
    columns.set(id, read);
    return read;
  };
  const rows: Row[] = [];
  for (const s of mine) {
    // The three types whose rows come from somewhere else. A table holds its
    // own cells, a feed holds what it fetched, and neither depends on a sheet.
    if (!["query", "alert", "chart"].includes(s.type)) continue;
    const edge = (depends_on: string | null, name: string, cols: string | null, table?: string) => ({
      sheet_id: s.sheet_id,
      name,
      type: s.type,
      depends_on,
      depends_on_name: depends_on === null ? null : table ?? byId.get(depends_on)?.name ?? null,
      depends_on_type: depends_on === null ? null : depends_on.split(":")[0],
      columns: cols,
    });
    let code: string;
    let snippetIds: string[];
    try {
      const data = await automerge
        .find<{ data: Sheet["data"] }>(s.doc_id as AnyDocumentId)
        .then((hand) => hand.doc()?.data);
      if (!Array.isArray(data)) throw new Error("its document arrived holding no rows");
      const head = (data[0] ?? {}) as Record<string, unknown>;
      // A chart names one sheet in its settings rather than in a query, and
      // chartSql is where those settings become the query it runs.
      if (s.type !== "chart" && typeof head.code !== "string")
        throw new Error(`its data[0].code is ${show(head.code)}`);
      // A body's refs are this sheet's dependencies. Only a table the caller holds
      // is read, so lineage never opens a document outside the library.
      const expanded = await expandSnippets(
        s.type === "chart" ? chartSql(head as unknown as Chart) : head.code as string,
        async (id: string) => {
          const hold = byId.get(id);
          if (hold?.type !== "table" && hold?.type !== "query") {
            throw new Error(explain(`The snippet source @${id} is not a table or query you hold a role on.`, {
              Expected: "a table or query sheet in your library",
              Received: `@${id}`,
              Source: `using @${id} in ${s.sheet_id}`,
              Fix: "ask for a role on the sheet, or point using at one you hold",
            }));
          }
          // REVIEW: Lineage runs a query source to read its bodies. Alternative: refuse a query source. It drops the edge and the bodies' refs for such a sheet.
          const rows = hold.type === "query" ? (await sheet(c, id, {}, [s.sheet_id, id])).data : await automerge
            .find<{ data: Sheet["data"] }>(hold.doc_id as AnyDocumentId)
            .then((hand) => hand.doc()?.data);
          if (!Array.isArray(rows)) throw new Error(`the snippet source @${id} arrived holding no rows`);
          return { docs: { [id]: toRecords(rows as never) }, colsOf: { [id]: Object.values(rows[0] as Row<Col>) } };
        },
      );
      code = expanded.code;
      snippetIds = expanded.used;
    } catch (err) {
      // A scan that could not run is not a scan that passed. The row stays, so
      // a sheet whose document is gone is in the graph as a sheet nobody can
      // trace rather than as a sheet that depends on nothing.
      rows.push(edge(null, `${s.name} -- its refs could not be read: ${reason(err)}`, null));
      continue;
    }
    // Deduped: a query joining one sheet to itself is one edge, and the same
    // ref written twice is the same dependency.
    // A codex table ref is an edge to its codex sheet named by the table, one per
    // table whatever its filters. Its columns are the far database's, never read here.
    const scanned = [...new Set(scanRefs(code).ids)];
    const tables = new Map<string, { sheet_id: string; table: string }>();
    for (const id of scanned) {
      const ref = codexRef(id);
      if (ref) tables.set(`${ref.sheet_id}/${ref.table}`, ref);
    }
    const ids = scanned.filter((id) => !codexRef(id));
    // Which columns of the ref this edge is about, in one of the three honest
    // states. A star reads every column of everything the statement names,
    // which is knowable off the statement alone and so outranks a ref whose own
    // columns could not be read -- and opens no document either. Otherwise a
    // name the statement mentions is claimed by the one ref that holds it, and
    // by neither where two do: which of two joined sheets an unqualified name
    // came out of is scope, and scope is not something a regex can see.
    const star = SELECT_STAR.test(code);
    const claimed = new Map<string, string[]>();
    // A statement this pass could not read the names of -- past namesIn's own
    // MAX_NAMES, the one refusal it raises -- is not a sheet whose refs could
    // not be read: its ids stay in the graph, each with an honest "?", rather
    // than one oversized query failing the whole account's lineage read.
    let overflowed = false;
    if (!star) {
      // A ref nothing could read holds no name here, so an unreadable sibling
      // neither claims a name nor takes one off the ref that does. Its own edge
      // is the "?" below, whatever this counts.
      const holders = new Map<string, Set<string>>();
      for (const id of ids.filter((id) => !snippetIds.includes(id)))
        for (const name of (await columnsOf(id)) ?? []) holders.set(name, (holders.get(name) ?? new Set()).add(id));
      try {
        for (const name of namesIn(code)) {
          const on = holders.get(name);
          if (on?.size !== 1) continue;
          const [id] = on;
          claimed.set(id, [...(claimed.get(id) ?? []), name]);
        }
      } catch {
        overflowed = true;
      }
    }
    if (!ids.length && !tables.size && !snippetIds.length) rows.push(edge(null, s.name, null));
    for (const ref of tables.values()) rows.push(edge(ref.sheet_id, s.name, star ? "*" : "?", ref.table));
    for (const id of new Set([...snippetIds, ...ids])) {
      rows.push(edge(
        id,
        s.name,
        snippetIds.includes(id)
          ? "expr, name"
          : star
          ? "*"
          : overflowed || (await columnsOf(id)) === null
          ? "?"
          : (claimed.get(id) ?? []).sort().join(", "),
      ));
    }
    // Nothing caps the refs one sheet's code holds: it is text a browser syncs
    // in, and the quota above bounds the documents read rather than the edges
    // they name. The answer is a sheet, so it stops where a sheet stops.
    if (rows.length > MAX_QUERY_ROWS) {
      bad(413, `Your sheets name more refs than one sheet can hold.`, {
        Received: `${rows.length} refs, counted through ${s.sheet_id}`,
        Limit: `${MAX_QUERY_ROWS} rows per sheet, which is also the most rows a query reads`,
        Source: "the @refs in the code of every query, alert and chart you hold a role on",
        Fix: "split the sheet whose code names the most refs, or read one sheet's refs with `describe @<sheet id>`",
      });
    }
  }
  return {
    data: [
      arrayify(
        ["sheet_id", "name", "type", "depends_on", "depends_on_name", "depends_on_type", "columns"]
          .map((name) => ({ name, type: "text" as Type, key: name })),
      ),
      ...rows,
    ],
    count: rows.length,
    offset: 0,
  };
};

app.get("/library/lineage", async (c) => page(c)(await lineage(c)));

app.get("/library", async (c) => {
  const { limit, offset, ...qs } = c.req.query();
  return page(c)(
    await cselect({
      cols: null,
      select: sql`select s.created_at, s.type, s.doc_id, s.name, s.tags, s.sell_price`,
      from: sql`
        from sheet_usr su 
        inner join sheet s using (sheet_id) 
      `,
      where: [
        sql`su.usr_id = ${c.get("usr_id")}`,
        qs.sheet_id && sql`sheet_id = ${qs.sheet_id}`,
        qs.doc_id && sql`doc_id = ${qs.doc_id}`,
        qs.type && sql`type = ${qs.type}`,
      ],
      // Without an order the heap decides, so paging the library repeats and
      // skips rows; sheet_id breaks ties between sheets created in the same tick.
      order: sql`order by s.created_at desc, s.sheet_id`,
      limit,
      offset,
    }),
  );
});

app.put("/library/:id", async (c) => {
  const sheet_id = c.req.param("id");
  const usr_id = c.get("usr_id");
  const body = await jsonBody(c);
  const { name = "", tags = [] } = body;
  if (typeof name !== "string") {
    bad(400, `A sheet's name is text.`, {
      Expected: "a string",
      Received: show(name),
      Source: `the "name" field of the request body`,
      Fix: 'send {"name": "weekly p&l"}',
    });
  }
  if (!Array.isArray(tags) || tags.some((tag) => typeof tag !== "string")) {
    bad(400, `A sheet's tags are a list of words.`, {
      Expected: "a list of strings",
      Received: show(tags),
      Source: `the "tags" field of the request body`,
      Fix: 'send {"tags": ["finance", "weekly"]}',
    });
  }

  // Check if the user already has access to this sheet
  const [existingAccess] = await sql`
    select s.sheet_id, s.created_by
    from sheet_usr su
    inner join sheet s using (sheet_id)
    where su.sheet_id = ${sheet_id} and su.usr_id = ${usr_id}
  `;

  if (existingAccess) {
    // User has access - update name/tags if they own it
    // Compare as strings to handle bigint/string type variations from DB
    if (String(existingAccess.created_by) === String(usr_id)) {
      await sql`
        update sheet
        set ${sql({ name: body.name ?? "", tags: body.tags ?? [] }, "name", "tags")}
        where sheet_id = ${sheet_id}
      `;
    }
    return c.json(null, 200);
  }

  const [type, doc_id, extra] = sheet_id.split(":");
  if (!type || !doc_id || extra !== undefined) {
    bad(400, `That is not a sheet id.`, {
      Expected: "type:doc_id, e.g. table:abc123",
      Received: show(sheet_id),
      Source: "the :id in this path",
      Fix: "pass the full id, type prefix included",
    });
  }

  // By document and not by sheet id: a claim under another type is of the same document, and the grant below is "owner".
  const [existingSheet] = await sql`select sheet_id from sheet where doc_id = ${doc_id}`;

  if (existingSheet) {
    bad(403, `That document is already claimed as a sheet.`, {
      Expected: `a document no sheet holds, or a share on ${sheet_id} for usr ${usr_id}`,
      Received: "a sheet that holds it, and no share under that id",
      Source: "sheet.doc_id and sheet_usr",
      Fix: "ask an owner to share it with you",
    });
  }

  // Verify the automerge document exists. The doc may live only on the caller's
  // client, so grant sync access for the fetch window.
  grantSync(usr_id, doc_id);
  let arriving = false;
  try {
    const row_0 = await automerge
      .find<{ data: Table }>(doc_id as AnyDocumentId)
      .then((hand) => numbered(hand.doc()?.data?.[0] ?? {}) as Table[0])
      .catch(() => {
        arriving = true;
        bad(404, `The document behind that sheet never arrived.`, {
          Expected: `automerge document ${doc_id} to be reachable`,
          Received: "none",
          Source: "the sync server, which reads it from your client during the claim",
          Fix: "keep the tab open and retry, so the document can be pushed",
        });
      });

    await assertSheetsQuota(usr_id);
    const sheet = {
      name,
      tags,
      type,
      doc_id,
      row_0,
      created_by: usr_id,
    };

    await sql`
      with s as (
        insert into sheet ${sql(sheet, "type", "doc_id", "name", "tags", "created_by", "row_0")}
        returning sheet_id, created_by
      )
      insert into sheet_usr (sheet_id, usr_id, role) select sheet_id, created_by, 'owner' from s
    `.catch((err: { code?: string; constraint_name?: string }) => {
      if (err.code === "23505") {
        bad(409, `That document was claimed while this claim ran.`, {
          Expected: "a document no sheet holds",
          Received: "a sheet that took it during this request",
          Source: "the unique keys on sheet",
          Fix: "send the claim again: it answers 200 if the sheet is yours",
        });
      }
      if (err.code !== "23514" || err.constraint_name !== "sheet_type_check") throw err;
      bad(400, `That is not a type of sheet.`, {
        Expected: "a type that the check on sheet.type takes, e.g. table",
        Received: show(type),
        Source: "the :id in this path, against schema/db.sql",
        Fix: `claim it as table:${doc_id}, or under the type its document holds`,
      });
    });
    // Claimed, sheet_usr answers for every account. An account whose own claim
    // of this document got a 404 still holds a grant, which would make it
    // "owner" of this account's sheet for the rest of its 30 seconds.
    for (const key of pendingSync.keys()) if (key.endsWith(`/${doc_id}`)) pendingSync.delete(key);
  } finally {
    // A 404 keeps the grant for its 30 seconds: the client's push lands in that
    // window, and the retry finds the document.
    if (!arriving) {
      pendingSync.delete(`${usr_id}/${doc_id}`);
      invalidateSync(doc_id);
    }
  }

  return c.json(null, 201);
});

// --- sharing

const ROLES: Role[] = ["owner", "editor", "viewer"];

// The member list holds email addresses, so only a member reads it. A purchase
// or sheet.public opens the rows, never the list of who holds them.
app.get("/library/:id/share", async (c) => {
  const sheet_id = c.req.param("id");
  const [sheet] = await sql`
    select s.public from sheet s inner join sheet_usr su using (sheet_id)
    where su.sheet_id = ${sheet_id} and su.usr_id = ${c.get("usr_id")}
  `;
  if (!sheet) {
    bad(403, `Only a member of ${sheet_id} reads who its members are.`, {
      Received: "no share on this sheet for this account",
      Expected: "a share on this sheet, in any role",
      Source: "sheet_usr, for this account and this sheet; a purchase or sheet.public opens the rows alone",
      Fix: `ask an owner to run POST /library/${sheet_id}/share with your email`,
    });
  }
  const rows = await sql`
    select u.email, su.role, su.created_at
    from sheet_usr su inner join usr u using (usr_id)
    where su.sheet_id = ${sheet_id}
    order by su.role, u.email
  `;
  return c.json({ data: { members: rows, public: sheet.public } });
});

app.post("/library/:id/share", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetOwner(c, sheet_id);
  // A missing or malformed body is a 400 naming what arrived. Unguarded, the
  // json() throw became an unexplained 500, and cost a row in the error log
  // for a request the caller could have fixed from the message.
  const { email, role } = await jsonBody(c);
  if (typeof email !== "string" || !email.includes("@")) {
    bad(400, `A share needs somebody to share with.`, {
      Expected: "an email address",
      Received: show(email),
      Source: `the "email" field of the request body`,
      Fix: `post {"email": "them@example.com", "role": "viewer"}`,
    });
  }
  if (!ROLES.includes(role as Role)) {
    bad(400, `That is not a role a share can grant.`, {
      Expected: ROLES.join(", "),
      Received: show(role),
      Source: `the "role" field of the request body`,
      Fix: `pick one of ${ROLES.join(", ")}`,
    });
  }

  const [target] = await sql`select usr_id from usr where email = ${email}`;
  if (!target) {
    bad(404, `Nobody here goes by that address.`, {
      Expected: `a usr with email ${email}`,
      Received: "no row",
      Source: "the usr table",
      Fix: "they need to sign up before the sheet can be shared with them",
    });
  }

  await sql`
    insert into sheet_usr (sheet_id, usr_id, role) values (${sheet_id}, ${target.usr_id}, ${role})
    on conflict (sheet_id, usr_id) do update set role = excluded.role
  `;
  invalidateSync(sheet_id.split(":")[1]);
  return c.json(null, 201);
});

app.delete("/library/:id/share", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetOwner(c, sheet_id);
  const { email } = await jsonBody(c);
  // Unvalidated, a missing email reached the delete and came back as the 404
  // "undefined is not a non-owner member of this sheet" -- a sentence about the
  // sheet for a mistake in the request.
  if (typeof email !== "string" || !email.includes("@")) {
    bad(400, `A removal needs somebody to remove.`, {
      Expected: "an email address",
      Received: show(email),
      Source: `the "email" field of the request body`,
      Fix: `post {"email": "them@example.com"}`,
    });
  }
  const [removed] = await sql`
    delete from sheet_usr
    where sheet_id = ${sheet_id}
      and usr_id = (select usr_id from usr where email = ${email})
      and role <> 'owner'
    returning usr_id
  `;
  if (!removed) {
    bad(404, `There was nothing to remove.`, {
      Expected: `${email} to be an editor or viewer of this sheet`,
      Received: "no such row",
      Source: "sheet_usr membership; an owner cannot be removed this way",
      Fix: "check the address, or read the members with GET /library/:id/share",
    });
  }
  invalidateSync(sheet_id.split(":")[1]);
  return c.json(null, 200);
});

// Public toggles the anonymous read path; both go through syncRole.
app.post("/library/:id/public", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetOwner(c, sheet_id);
  const body = await jsonBody(c);
  const { public: isPublic } = body;
  if (typeof isPublic !== "boolean") {
    bad(400, `A sheet is either public or it is not.`, {
      Expected: "true or false",
      Received: show(isPublic),
      Source: `the "public" field of the request body`,
      Fix: `post {"public": true} or {"public": false}`,
    });
  }
  if (isPublic) await assertNoKeys(sheet_id, claimsPersonal(body));
  await sql`update sheet set public = ${isPublic} where sheet_id = ${sheet_id}`;
  invalidateSync(sheet_id.split(":")[1]);
  return c.json({ data: { public: isPublic } });
});

// What a browser saw of a net-socket sheet's connection.
//
// Nothing server-side ever opens that socket, so a tab with the sheet open is
// the only witness there is. `library:freshness` grades what lands here, which
// is why the row carries `meta.status`: a poll, a codex connection and a socket
// report are graded by one predicate rather than by three spellings of it.
//
// Two states, because only two can be told honestly. A close is not reported --
// changeId() closes this socket on every navigation, so a close is a fact about
// which sheet you are looking at rather than about the feed.
//
// Nothing rides along beside the status. The one thing a page could add -- which
// url failed -- is already on the sheet, and it is unbounded text the page did
// not choose, so a field for it is a field the page overflows by accident.
const SOCKET_STATES: Record<string, number> = { connected: 200, error: 502 };

app.post("/library/:id/socket", async (c) => {
  const sheet_id = c.req.param("id");
  // Owner or editor, read the way the sync socket reads it, and read before
  // anything is written. A viewer holding a share link watches the same socket
  // and must not write its health; and a stranger holding a doc_id must not
  // write failures into somebody else's freshness, which is why GET /codex/:id
  // checks access before its clock starts too.
  const role = await syncRole({ usr_id: c.get("usr_id") ?? null, share: null }, sheet_id.split(":")[1] ?? "");
  if (role !== "owner" && role !== "editor") {
    bad(403, `You do not have write access to ${sheet_id}.`, {
      Received: role ? `your role on this sheet is ${role}` : "you have no role on this sheet",
      Expected: "role owner or editor",
      Source: "sheet_usr.role, the same read the sync socket makes",
      Fix: `ask an owner to run POST /library/${sheet_id}/share with your email and role editor`,
    });
  }
  // syncRole answers on doc_id alone, so a role on table:abc passes the check
  // above for net-socket:abc, and a second colon leaves the tail out of it
  // entirely. The row this insert names has to exist or the foreign key refuses
  // it as an unexplained 500 -- and the budget below would be keyed on an id the
  // caller minted, which is how one editor evicts every other sheet's budget.
  const [target] = await sql`select type from sheet where sheet_id = ${sheet_id}`;
  if (!target || target.type !== "net-socket") {
    bad(404, `No net-socket sheet answers to ${sheet_id}.`, {
      Received: target ? `a ${target.type} sheet` : "no sheet with that id",
      Expected: "an existing sheet of type net-socket",
      Source: "the sheet table",
      Fix: "post to /library/net-socket:<doc_id>/socket, with the id the sheet itself carries",
    });
  }
  // Parsed, not destructured. `.catch` covers a body that is not JSON; a body
  // that is JSON `null` parses fine and then throws on the destructuring, which
  // is a 500 anyone can send.
  const body = await jsonBody(c);
  const status = (body as { status?: unknown } | null)?.status;
  // hasOwn, not `in`. `in` walks the prototype, so "__proto__", "toString" and
  // every other Object.prototype key answered 200 and wrote a run whose
  // meta.status was an object -- which POLL_OK grades as a failure forever, on a
  // socket that never failed.
  if (typeof status !== "string" || !Object.hasOwn(SOCKET_STATES, status)) {
    bad(400, `That is not something a socket can be.`, {
      Received: show(status),
      Expected: Object.keys(SOCKET_STATES).join(" or "),
      Source: "the status field of the request body",
      Fix: 'post {"status": "connected"} when it opens and {"status": "error"} when it fails',
    });
  }
  // The same budget a webhook sender spends, keyed on the same sheet: a page
  // stuck in a reconnect ladder is a sender that will not stop, and one bucket
  // with one refill and one broom is the whole answer to that. Taken after the
  // 403 and the 404, so a budget is keyed on a sheet that exists.
  spend(sheet_id, "reports", 1, 0, "report only when the connection changes state");
  try {
    await sql`
      insert into net (sheet_id, method, body, meta)
      values (${sheet_id}, 'SOCKET', ${status}, ${sql.json({ status: SOCKET_STATES[status] })})
    `;
  } catch (err) {
    // Our failure, not the reporter's, so it is not the reporter's to pay.
    const bucket = hookBucket(sheet_id);
    bucket.rows = Math.min(HOOK_ROWS_PER_WINDOW, bucket.rows + 1);
    throw err;
  }
  await trimNet(sheet_id);
  return c.json({ data: { status } });
});

// A view-only link is a JWT scoped to one sheet. The sync socket already accepts
// ?auth=<jwt>, so this needs no new read path.
//
// A bearer credential that travels in a URL may not be immortal, so the owner
// picks how long it lives, bounded rather than free. An empty body is the
// page's own call and must keep minting the unlocked 30-day link it always did.
const LINK_DAYS_MAX = 365;
// A password a person types and reads out over the phone, not a key file.
const LINK_PASSWORD_MAX = 128;

app.post("/library/:id/link", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetOwner(c, sheet_id);
  const { days, password } = await jsonBody(c);
  if (days !== undefined && (typeof days !== "number" || !(days > 0) || days > LINK_DAYS_MAX)) {
    bad(400, `That is not a usable lifetime for a link to ${sheet_id}.`, {
      Received: show(days),
      Expected: `a number above 0 and at most ${LINK_DAYS_MAX}`,
      Source: "the days field of the request body",
      Fix: "send days as a JSON number, or leave it out for a link that lives 30 days",
    });
  }
  if (password !== undefined && (typeof password !== "string" || !password || password.length > LINK_PASSWORD_MAX)) {
    bad(400, `That is not a usable password for a link to ${sheet_id}.`, {
      // The value only reaches the message when it is not a string, so a real
      // password can never be printed back.
      Received: typeof password !== "string" ? JSON.stringify(password) : `${password.length} characters`,
      Expected: `a non-empty string of at most ${LINK_PASSWORD_MAX} characters`,
      Source: "the password field of the request body",
      Fix: "send the password as a JSON string, or leave it out for a link anyone holding the url can open",
    });
  }
  const token = await sign(
    {
      share: sheet_id,
      // The password is never stored and never travels. What rides the token is
      // an HMAC of it under TOKEN_SECRET, which the reader's password has to
      // reproduce -- keyed by a server secret, so holding the link buys nobody
      // an offline guess at the password.
      ...(password === undefined ? {} : { lock: hex(await hookMac(TOKEN_SECRET, linkMessage(sheet_id, password))) }),
      exp: Math.floor(Date.now() / 1000 + 60 * 60 * 24 * (days ?? 30)),
    },
    JWT_SECRET,
    JWT_ALG,
  );
  return c.json({ data: { token } });
});

/** The role this account holds on a sheet, or a 403 naming what it needs. */
const assertSheetEditor = async (c: Context, sheet_id: string, verb: string): Promise<void> => {
  const role = await syncRole(
    { usr_id: c.get("usr_id") ?? null, share: null },
    sheet_id.split(":").slice(1).join(":"),
  );
  if (role !== "owner" && role !== "editor") {
    bad(403, `You cannot ${verb} ${sheet_id}.`, {
      Received: role ? `${role} access` : "no access",
      Expected: "owner or editor access",
      Source: "sheet_usr, for this account and this sheet",
      Fix: `ask an owner to run POST /library/${sheet_id}/share with your email and role editor`,
    });
  }
};

// --- pre-flight
//
// The first thing a new feed did was wait for the poller to fail. This is the
// poller's own request, once, now: the same safeFetch, the same secret
// resolution, the same body cap -- and nothing written but the audit row. The
// answer is the preview, so the sheet is saved knowing what it will get.
//
// One request, whatever the sheet's `page_by` says: the question a pre-flight
// answers is whether this url, these headers and this body come back with
// something, and walking a feed to its hundredth page to answer it is a
// person waiting on a poll they asked to see now.
const PREFLIGHT_BODY_CHARS = 2_000;

app.post("/library/:id/preflight", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetEditor(c, sheet_id, "test the request of");
  const { url, headers, method: askedMethod, body: askedBody } = await jsonBody(c);
  if (typeof url !== "string" || !URL.canParse(url)) {
    bad(400, `A pre-flight needs the url the sheet would fetch.`, {
      Expected: '{"url": "https://example.com/feed.json", "headers": "X-Api-Key: {{secret:weather}}"}',
      Received: show(url),
      Source: `the "url" field of the request body`,
      Fix: "put the url in the sheet's url field, then test it",
    });
  }
  if (headers !== undefined && typeof headers !== "string") {
    bad(400, `A pre-flight's headers are the sheet's header text.`, {
      Expected: "a string, one Name: value per line",
      Received: show(headers),
      Source: `the "headers" field of the request body`,
      Fix: "send the headers box as it is",
    });
  }
  // What the poller would send, refused here by name where the poller would
  // have written a failure row an hour from now.
  const parsed = parseNetHeaders(headers ?? "");
  const { method, body } = netRequest({ method: askedMethod, body: askedBody });
  const cannotBuild = (err: unknown): never => {
    if (err instanceof HTTPException) throw err;
    bad(400, `A header or the body of this request cannot be built.`, {
      Received: reason(err),
      Expected: "every {{secret:name}} in the headers and body stored on this sheet",
      Source: "the headers and body boxes, against this sheet's secrets",
      Fix: `store the secret with POST /library/${sheet_id}/secret, or take the reference out`,
    });
  };
  const sending = await resolveSecrets(sheet_id, parsed).catch(cannotBuild);
  // A pre-flight has no last good poll, so `{{cursor}}` is what a first poll's
  // is: nothing.
  const sendingBody = body === undefined
    ? undefined
    : (await resolveSecrets(sheet_id, { body: body.replaceAll("{{cursor}}", "") }).catch(cannotBuild)).body;
  const host = new URL(url).hostname;
  // Before the request and not in AUDITED: a host that redirects into our own
  // network is refused after the sheet's secrets have already left.
  await record(sheet_id, c.get("usr_id"), "POST /library/:id/preflight", c.get("via") ?? "jwt");
  const started = Date.now();
  const res = await safeFetch(url, sending, method, sendingBody).catch((err) => {
    if (err instanceof HTTPException) throw err;
    return reason(err);
  });
  // One request to the host, spaced like the poller's.
  holdHost(host, Date.now() + HOST_GAP_MS);
  if (typeof res === "string") return c.json({ data: fetchFailure(url, parsed, null, res, method, body) });
  const bytes = await readBody(res);
  return c.json({
    data: {
      status: res.status,
      ms: Date.now() - started,
      bytes: bytes.byteLength,
      content_type: res.headers.get("content-type") ?? "",
      body: new TextDecoder().decode(bytes).slice(0, PREFLIGHT_BODY_CHARS),
    },
  });
});

// --- run now
//
// Pre-flight above makes the request and stores no run. This runs the sheet's
// own poll -- the secrets, the paging, the cursor, the retry and the row it
// lands -- through the very function the 15-second tick calls, so what comes
// back is the run and not a preview of one. Those two functions set the sheet's
// due entry off its own interval as their first act, so the tick a second later
// steps over what a person has just run without anything here clearing it.
app.post("/library/:id/run", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetEditor(c, sheet_id, "run");
  const [sheet] = await sql`
    select sheet_id, type, doc_id, name, created_by from sheet where sheet_id = ${sheet_id}
  `;
  if (!sheet) {
    bad(404, `There is no sheet ${sheet_id}.`, {
      Expected: "a sheet this account can open",
      Received: show(sheet_id),
      Source: "the sheet table",
      Fix: "check the id, then run it again",
    });
  }
  if (sheet.type !== "net-http" && sheet.type !== "alert") {
    bad(400, `A ${sheet.type} sheet has no poll to run.`, {
      Received: `${sheet_id}, which is a ${sheet.type} sheet`,
      Expected: "a net-http sheet or an alert sheet",
      Source: "sheet.type, for this sheet",
      Fix: "run the feed or the alert that reads this sheet instead",
    });
  }
  const { cursor } = await jsonBody(c);
  // Date.parse takes "1" as the year 2001 and reads a time with no zone in this
  // server's local time, so the shape comes first. It also rolls a day past its
  // month's end into the next month (Feb 30 is March 2), so the date must come
  // back out of it as it went in.
  const stamped = typeof cursor === "string" &&
    /^\d{4}-\d{2}-\d{2}(?:T\d{2}:\d{2}(?::\d{2}(?:\.\d{1,9})?)?(?:Z|[+-]\d{2}:\d{2}))?$/.test(cursor) &&
    Number.isFinite(Date.parse(cursor)) &&
    new Date(Date.parse(cursor.slice(0, 10))).toISOString().startsWith(cursor.slice(0, 10));
  if (cursor !== undefined && !stamped) {
    bad(400, "That cursor is not a timestamp.", {
      Received: show(cursor),
      Expected: "an ISO 8601 date, or a date and time with Z or an offset, such as 2024-01-31T00:00:00Z",
      Source: `the "cursor" field of the request body`,
      Fix: "send the moment the rerun should ask the feed from, or leave cursor out",
    });
  }
  const since = stamped ? cursor : undefined;
  if (since !== undefined && sheet.type === "alert") {
    bad(400, "An alert sheet has no watermark to rerun from.", {
      Received: `a cursor for ${sheet_id}, which is an alert sheet`,
      Expected: "a cursor on a net-http sheet only",
      Source: `the "cursor" field of the request body`,
      Fix: "leave cursor out to run the alert now",
    });
  }
  const config = (await automerge.find<{ data: [NetHttp | Alert] }>(sheet.doc_id as AnyDocumentId))
    .doc()?.data?.[0];
  if (!config) {
    bad(400, `Sheet ${sheet_id} has no settings to run.`, {
      Expected: "a document whose data[0] holds this sheet's settings",
      Received: show(config),
      Source: `the automerge document behind ${sheet_id}`,
      Fix: "open the sheet and fill its settings in, then run it",
    });
  }
  if (config.paused) {
    bad(409, `Sheet ${sheet_id} is paused.`, {
      Received: "a sheet whose own document says paused",
      Expected: "a sheet the poller is allowed to run",
      Source: `data[0].paused on the document behind ${sheet_id}`,
      Fix: "clear the paused box on the sheet, then run it",
    });
  }
  // storeConfig reads nothing but the literal "replace" as replace, and a mode it
  // refuses is the poll's own failure row, the same as on a run with no cursor.
  if (since !== undefined && "mode" in config && config.mode === "replace") {
    bad(409, "A replace feed cannot rerun from a cursor.", {
      Received: `a cursor for ${sheet_id}, whose mode is replace`,
      Expected: "a net-http sheet whose mode is append or upsert, because a replace run deletes every earlier good row",
      Source: `the "cursor" field of the request body, and data[0].mode on the document behind ${sheet_id}`,
      Fix: "set the mode to append or upsert, then run it from the cursor",
    });
  }
  if (
    since !== undefined && !("cursor" in config && config.cursor) &&
    !("body" in config && config.body?.includes("{{cursor}}"))
  ) {
    bad(409, "This feed has nowhere to send a cursor.", {
      Received: `a cursor for ${sheet_id}, which has no cursor parameter and no {{cursor}} in its body`,
      Expected: "a net-http sheet whose cursor field names a query parameter, or whose body says {{cursor}}",
      Source: `the "cursor" field of the request body, and data[0] on the document behind ${sheet_id}`,
      Fix: "name the parameter this feed takes a since-value in, then run it from the cursor",
    });
  }
  // After every refusal above, so a refused run spends nothing, and before the
  // poll, because the poll is the thing that costs.
  spend(sheet_id, "runs", 1, 0, "let the sheet's own interval run it");
  // Postgres's clock and not this process's: every row this run can land is
  // stamped `now()` by the far server, and a few milliseconds of skew between
  // the two machines would otherwise read a row that was written as one that
  // was not. Carried out and back as a number of seconds, never as a timestamp
  // parameter: `net.created_at` carries no timezone, and a bound timestamp
  // makes the trip through the driver's own local-time conversion -- the
  // watermark came back hours off the rows it was taken beside. `extract(epoch
  // from ...)` reads both sides under the one convention, so whatever the
  // session's timezone is, the two are the same clock.
  const [{ started }] = await sql`select extract(epoch from now()::timestamp)::float8 as started`;
  if (sheet.type === "net-http") await pollNetSheet(sheet_id, sheet.doc_id, safeFetch, Date.now(), since);
  else await pollAlertSheet(sheet);
  // Whatever this run stamped: a row it appended, or -- where a 304 or a
  // repeated body or a quiet alert tick moves the row it matched rather than
  // adding another -- the row it moved. Asked of the rows rather than compared
  // against the newest one before, because a repeat moves whichever row carried
  // that body and that is not always the newest.
  const [row] = await sql`
    select net_id, created_at, method, body, meta from net
    where sheet_id = ${sheet_id} and extract(epoch from created_at) >= ${started}
    order by created_at desc, net_id desc limit 1
  `;
  // Nothing stamped is a run that recorded nothing, which is a feed with no
  // url, an alert with no query, or a host this server is still waiting out.
  if (!row) {
    bad(409, `Running ${sheet_id} now recorded nothing.`, {
      Received: "a run that wrote no row",
      Expected: "a feed with a url, or an alert with a query, on a host this server is not already waiting on",
      Source: `data[0] on the document behind ${sheet_id}, and the request gap this feed's host asked for`,
      Fix: "fill the url or the query in, or wait the gap out, then run it again",
    });
  }
  return c.json({ data: row });
});

app.post("/library/:id/webhook", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetEditor(c, sheet_id, "send changes from");
  const { name } = await hookKeys(sheet_id);
  if (name !== "hook") {
    bad(400, `Sheet ${sheet_id} is signed by ${name.slice("hook:".length)}, so it cannot sign what it sends.`, {
      Received: `a sheet holding a ${name} secret`,
      Expected: "a sheet on scrapsheets' own signing scheme",
      Source: "the secret table",
      Fix: `delete the ${name} secret with DELETE /library/${sheet_id}/secret, or send changes from another sheet`,
    });
  }
  const { url } = await jsonBody(c);
  const target = typeof url === "string" ? URL.parse(url) : null;
  if (!target || !["http:", "https:"].includes(target.protocol)) {
    bad(400, `A webhook is an http or https url.`, {
      Expected: '{"url": "https://example.com/hook"}',
      Received: show(url),
      Source: `the "url" field of the request body`,
      Fix: "send the url the changes should be posted to",
    });
  }
  const [{ n }] = await sql`select count(*)::int as n from webhook where sheet_id = ${sheet_id}`;
  const [existing] = await sql`select true from webhook where sheet_id = ${sheet_id} and url = ${target.href}`;
  if (!existing && n >= WEBHOOKS_PER_SHEET_MAX) {
    bad(413, `Sheet ${sheet_id} sends its changes to as many urls as it may.`, {
      Received: `${n} webhooks on this sheet`,
      Limit: `${WEBHOOKS_PER_SHEET_MAX} per sheet`,
      Source: "the webhook table, for this sheet",
      Fix: `remove one with DELETE /library/${sheet_id}/webhook and {"url": "..."}`,
    });
  }
  // The receiver answers a signed ping before anything is sent to it: a url
  // that did not ask is not posted to, and a url inside our own network is
  // refused here by name. Setting a url again is the owner saying try again,
  // and it answers the ping again.
  const answered = await deliverWebhook(
    { webhook_id: "", sheet_id, url: target.href, failures: 0 },
    "ping",
    safeFetch,
    Date.now(),
  );
  if (answered < 200 || answered >= 300) {
    bad(400, `${target.host} did not take the ping.`, {
      Received: answered ? `a ${answered}` : "no answer",
      Expected: "a 2xx to a signed POST carrying event: ping",
      Source: "the url in the request body, asked once before it is registered",
      Fix: "make the receiver answer 2xx to a POST it can verify, then set the url again",
    });
  }
  await sql`
    insert into webhook (sheet_id, url) values (${sheet_id}, ${target.href})
    on conflict (sheet_id, url) do update set failures = 0
  `;
  return c.json(null, 201);
});

app.get("/library/:id/webhook", async (c) => {
  const sheet_id = c.req.param("id");
  // A hook url is often a credential -- a Slack or Zapier url is the whole
  // key -- so who may set them is who may read them.
  await assertSheetEditor(c, sheet_id, "read where the changes from");
  return page(c)(
    await cselect({
      cols: null,
      select: sql`select url, created_at, delivered_at, status, failures`,
      from: sql`from webhook`,
      where: [sql`sheet_id = ${sheet_id}`],
      order: sql`order by webhook_id`,
      limit: String(WEBHOOKS_PER_SHEET_MAX),
      offset: "0",
    }),
  );
});

app.delete("/library/:id/webhook", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetEditor(c, sheet_id, "stop the changes from");
  const { url } = await jsonBody(c);
  const gone = await sql`delete from webhook where sheet_id = ${sheet_id} and url = ${String(url)} returning url`;
  if (!gone.length) {
    bad(404, `Sheet ${sheet_id} does not send its changes to that url.`, {
      Received: show(url),
      Expected: `a url GET /library/${sheet_id}/webhook lists`,
      Source: "the webhook table, for this sheet",
      Fix: "read the list and send one of its urls, exactly as listed",
    });
  }
  return c.json(null, 200);
});

// The signing secret for one net sheet, plus a shell line that sends a signed
// delivery. Owner-only: the secret is what stands between the sheet and anyone
// who learns its id, so it may not travel with the document the way a share
// link does.
app.get("/library/:id/hook", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetOwner(c, sheet_id);
  // One secret, both directions: a net sheet's deliveries are verified with
  // it, and any sheet's outbound webhooks are signed with it, so a sheet that
  // sends its changes somewhere hands it out too.
  const [target] = await sql`
    select type, exists (select true from webhook w where w.sheet_id = s.sheet_id) as sends
    from sheet s where sheet_id = ${sheet_id}
  `;
  const net = !!target && String(target.type).startsWith("net-");
  if (!target || (!net && !target.sends)) {
    bad(400, `Sheet ${sheet_id} has nothing to sign.`, {
      Received: target ? `a ${target.type} sheet that sends its changes nowhere` : "no sheet row",
      Expected: "a net-hook, net-http or net-socket sheet, or a sheet with a webhook",
      Source: "sheet.type, and the webhook table",
      Fix: `ask for the hook of a net sheet, or name a url with POST /library/${sheet_id}/webhook first`,
    });
  }
  // The current key, which is the newest stored one if this sheet has any and
  // the derived one otherwise. A sheet configured for a provider has no line to
  // print: the secret is the provider's, and we never had it to give back.
  const { name, keys } = await hookKeys(sheet_id);
  if (name !== "hook") {
    bad(400, `Sheet ${sheet_id} is signed by ${name.slice("hook:".length)}, not by scrapsheets.`, {
      Received: `a sheet holding a ${name} secret`,
      Expected: "a sheet on scrapsheets' own signing scheme",
      Source: "the secret table",
      Fix: `read the endpoint secret from ${name.slice("hook:".length)}, or delete the ${name} secret with ` +
        `DELETE /library/${sheet_id}/secret`,
    });
  }
  const secret = keys[0].value;
  // Escaped the way curlFor escapes a url: a secret is pasted by hand, and one
  // apostrophe in it otherwise ends the quoting, so the documented line runs
  // and quietly signs the wrong thing.
  const quoted = secret.replace(/'/g, "'\\''");
  const path = `/net/${sheet_id}`;
  const url = `${new URL(c.req.url).origin}${path}`;
  // A long-lived secret may not sit in a shared cache.
  c.header("Cache-Control", "no-store");
  // The delivery line is a net sheet's; a table sheet's secret verifies what
  // it sends, which the readme's polite-scraper section describes.
  return c.json({
    data: {
      secret,
      ...(net
        ? {
          url,
          // The path is signed alongside the body, so a query string makes a
          // second delivery instead of a replay. That is why $path is a
          // variable here: a sender that varies it has to sign what it varied.
          repro: [
            `body='{"hello":"world"}'`,
            `path='${path}'`,
            `t=$(date +%s)`,
            `sig=$(printf '%s\\n%s\\n%s' "$t" "$path" "$body" | openssl dgst -sha256 -hmac '${quoted}' -r | cut -d' ' -f1)`,
            `curl -X POST '${new URL(c.req.url).origin}'"$path" -H 'Content-Type: application/json' \\`,
            `  -H "scrapsheets-signature: t=$t,v2=$sig" -d "$body"`,
          ].join("\n"),
        }
        : {}),
    },
  });
});

// --- secrets
//
// A sheet's own secrets. Owner-only to write, and there is no read: a value
// that can be read back is a value a share link can eventually be pointed at,
// and these never enter the automerge document, which is what sync hands a
// viewer. Writing one IS rotating it -- the newest is current, the one before
// it still verifies, and everything older is trimmed behind the write.
const SECRET_NAME = /^[a-z0-9][a-z0-9:_-]{0,63}$/;
const SECRET_VALUE_CAP = 4096;
// Bounded, because this is an owner-writable store and nothing else trims it
// across names -- SECRET_KEEP trims within one.
const SECRET_NAMES_MAX = 32;

app.post("/library/:id/secret", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetOwner(c, sheet_id);
  // A missing or malformed body is a 400 naming what arrived. Unguarded, the
  // json() throw became an unexplained 500, and cost a row in the error log
  // for a request the caller could have fixed from the message.
  const { name, value } = await jsonBody(c);
  if (typeof name !== "string" || !SECRET_NAME.test(name)) {
    bad(400, `That is not a usable secret name on ${sheet_id}.`, {
      Received: show(name),
      Expected: "1 to 64 characters of a-z, 0-9, colon, underscore or hyphen, starting with a letter or digit",
      Source: "the name field of the request body",
      Fix: `name it for what it is: hook for this sheet's own signing secret, or one of ${
        Object.keys(HOOK_HEADERS).filter((k) => k !== "hook").join(", ")
      } to have that provider verify deliveries instead`,
    });
  }
  // `api` and `api-read` are this sheet's own API keys, and nothing else in
  // that space is a name the middleware knows. An unknown one is refused where
  // it is typed, the same way an unknown hook scheme is: written happily and
  // then useless is worse.
  if (API_KEY_NAMES.some((key) => name.startsWith(`${key}:`))) {
    bad(400, `${JSON.stringify(name)} is not a key name this server knows.`, {
      Received: name,
      Expected: API_KEY_NAMES.join(" or "),
      Source: "the name field of the request body",
      Fix: `use one of those, or a name that does not start with ${API_KEY_NAMES.map((k) => `${k}:`).join(" or ")}`,
    });
  }
  // The server mints an API key rather than taking one: a key the owner chose is
  // a key the owner reused somewhere else, and there is no way to check that
  // from here. Writing one is rotating it, like every other secret on the sheet.
  const minted = API_KEY_NAMES.includes(name) ? apiKeyFor(sheet_id) : null;
  if (minted && value !== undefined) {
    bad(400, `An ${name} key is minted here, not supplied.`, {
      Received: `a value field alongside name ${name}`,
      Expected: `just {"name":"${name}"}; the key comes back in the answer, once`,
      Source: "the value field of the request body",
      Fix: "drop the value field, and store what this route answers with",
    });
  }
  // fetch refuses a header value that holds a line break or a NUL by quoting all of it, and the failure row keeps that.
  const broken = typeof value === "string" && /[\0\r\n]/.test(value);
  if (!minted && (typeof value !== "string" || !value || value.length > SECRET_VALUE_CAP || broken)) {
    bad(400, `That is not a usable secret value on ${sheet_id}.`, {
      Received: typeof value !== "string"
        ? `a ${typeof value}`
        : broken
        ? "a value holding a line break or NUL"
        : `${value.length} characters`,
      Expected: `a non-empty string of at most ${SECRET_VALUE_CAP} characters on one line`,
      Source: "the value field of the request body",
      Fix: "send the secret as a JSON string; a key file belongs in a codex connection, not here",
    });
  }
  // `hook` and `hook:*` are the names verifyDelivery reads, so a name in that
  // space that no verifier knows would be written happily here and then fail
  // every delivery to this sheet. Refused where it is typed instead.
  const scheme = name === "hook" || name.startsWith("hook:");
  if (scheme && !HOOK_HEADERS[name]) {
    bad(400, `${JSON.stringify(name)} is not a signing scheme this server knows.`, {
      Received: name,
      Expected: Object.keys(HOOK_HEADERS).join(", "),
      Source: "the name field of the request body",
      Fix: "use one of those, or a name that does not start with hook",
    });
  }
  const [{ names }] = await sql`
    select count(distinct name)::int as names from secret where sheet_id = ${sheet_id} and name <> ${name}
  `;
  if (names >= SECRET_NAMES_MAX) {
    bad(409, `Sheet ${sheet_id} holds as many secrets as it may.`, {
      Received: `${names} names already, and a request to add ${name}`,
      Expected: `at most ${SECRET_NAMES_MAX} distinct names per sheet`,
      Source: "the secret table",
      Fix: `delete one you no longer need with DELETE /library/${sheet_id}/secret`,
    });
  }
  // At most one signing scheme per sheet. With two, which verifier runs would
  // have to be decided by the headers the sender chose to send, which is the
  // one thing that must never pick the check -- so the **insert** asks, rather
  // than a select before it: two concurrent writes of different schemes both
  // pass a check and both land, and the sheet then refuses every delivery.
  //
  // The name cap above is a plain check because losing that race costs one name
  // over the limit; losing this one costs the sheet.
  const value_encrypted = await encrypt(minted ?? (value as string));
  // The check and the insert are one transaction behind a lock on the sheet
  // row, because `insert ... where not exists` is only atomic against another
  // statement on the same connection. Two isolates each hold their own, so
  // under read committed both saw no clashing row and both landed -- and a
  // sheet with two schemes refuses every delivery, since verifyDelivery will
  // not guess which one was meant. The lock is what serializes them; the row
  // exists already, because assertSheetOwner just read it.
  const clash = await sql.begin(async (tx: typeof sql) => {
    await tx`select 1 from sheet where sheet_id = ${sheet_id} for update`;
    const taken = scheme
      ? await tx`
        select distinct name from secret
        where sheet_id = ${sheet_id} and (name = 'hook' or name like 'hook:%') and name <> ${name}
      `
      : [];
    if (taken.length) return taken as unknown as { name: string }[];
    await tx`
      insert into secret (sheet_id, name, value_encrypted) values (${sheet_id}, ${name}, ${value_encrypted})
    `;
    return null;
  });
  if (clash) {
    bad(409, `Sheet ${sheet_id} already has a signing scheme.`, {
      Received: `a request to add ${name} beside ${clash.map((r: { name: string }) => r.name).sort().join(", ")}`,
      Expected: "at most one of " + Object.keys(HOOK_HEADERS).join(", ") + " per sheet",
      Source: "the secret table",
      Fix: `delete the other one first with DELETE /library/${sheet_id}/secret`,
    });
  }
  // Keep current and previous. A third is a secret nobody meant to leave
  // working, and the rollover has to end somewhere visible.
  await sql`
    delete from secret
    where sheet_id = ${sheet_id} and name = ${name}
      and secret_id not in (
        select secret_id from secret
        where sheet_id = ${sheet_id} and name = ${name}
        order by created_at desc, secret_id desc limit ${SECRET_KEEP}
      )
  `;
  if (!minted) return c.json(null, 201);
  // Once, here, and never again: GET answers names and timestamps, and the
  // value is sealed under DSN_ENCRYPTION_KEY behind a comparison that only ever
  // answers yes or no. A long-lived key may not sit in a shared cache either.
  const url = `${new URL(c.req.url).origin}/sheet/${sheet_id}`;
  c.header("Cache-Control", "no-store");
  return c.json({
    data: {
      url,
      key: minted,
      // A key and a sheet id are hex and base58, so neither can close the
      // quoting the way a hand-pasted provider secret can.
      repro: [
        `curl '${url}' -H '${API_KEY_HEADER}: ${minted}'`,
        `# the columns a row carries, and their types:`,
        `curl '${new URL(c.req.url).origin}/openapi/${sheet_id}' -H '${API_KEY_HEADER}: ${minted}'`,
        // A read-only key is never shown a write it would be refused for.
        ...(name === API_KEY_READ_NAME ? [] : [
          `curl -X POST '${url}' -H '${API_KEY_HEADER}: ${minted}' \\`,
          `  -H 'Content-Type: application/json' -d '{"rows":[{"column":"value"}]}'`,
        ]),
      ].join("\n"),
    },
  }, 201);
});

app.get("/library/:id/secret", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetOwner(c, sheet_id);
  // Names and timestamps, never values. `previous_at` is what says a rollover
  // is still open, and `meta.secret_at` on this sheet's deliveries is what says
  // whether anyone is still using the older one.
  const rows = await sql`
    select name,
           max(created_at) as created_at,
           (array_agg(created_at order by created_at desc, secret_id desc))[2] as previous_at
    from secret where sheet_id = ${sheet_id}
    group by name order by name
  `;
  c.header("Cache-Control", "no-store");
  return c.json({ data: { secrets: rows } });
});

app.delete("/library/:id/secret", async (c) => {
  const sheet_id = c.req.param("id");
  await assertSheetOwner(c, sheet_id);
  const { name } = await jsonBody(c);
  const removed = typeof name === "string"
    ? await sql`delete from secret where sheet_id = ${sheet_id} and name = ${name} returning secret_id`
    : [];
  if (!removed.length) {
    bad(404, `Sheet ${sheet_id} holds no secret named ${JSON.stringify(name)}.`, {
      Received: show(name),
      Expected: "a name GET /library/" + sheet_id + "/secret lists",
      Source: "the secret table",
      Fix: "read the names back first; a value is never readable, but a name always is",
    });
  }
  return c.json(null, 200);
});

// --- import
//
// A CSV becomes a table in two steps, so the guess is seen before it is kept:
// POST /import/preview reads the file and answers the columns with the type
// each was inferred to carry and the first rows, and POST /import/csv reads
// the same file again with the types the user settled on and makes the sheet.
// Both go through readImport, so what the preview shows is what the import
// stores. The page remembers the settled types by header, so the next file
// with the same header opens already corrected.
const IMPORT_PREVIEW_ROWS = 5;

// A column with more distinct tokens than this is prose or a list of names, not
// a set of choices.
const MULTI_GUESS_MAX = 12;

/** The types a caller settled on, keyed by column name, off `?types=`. */
const importTypes = (raw: string | undefined): Record<string, string> => {
  if (raw === undefined || raw === "") return {};
  let types: unknown;
  try {
    types = JSON.parse(raw);
  } catch (err) {
    bad(400, `The types to import with are not JSON.`, {
      Received: show(raw.slice(0, 80)),
      Expected: '{"column name": "num", ...}',
      Source: "the types query parameter",
      Fix: `send an object keyed by column name; the parser said: ${reason(err)}`,
    });
  }
  if (typeof types !== "object" || types === null || Array.isArray(types)) {
    bad(400, `The types to import with are not an object.`, {
      Received: show(types),
      Expected: '{"column name": "num", ...}',
      Source: "the types query parameter",
      Fix: "send an object keyed by column name",
    });
  }
  for (const [name, type] of Object.entries(types)) {
    if (
      !CANONICAL_TYPES.includes(type as string) &&
      !(typeof type === "string" && (MONEY_SHAPE.test(type) || (multiOptions(type) && knownType(type))))
    ) {
      bad(400, `"${name}" cannot be imported as ${show(type)}.`, {
        Received: show(type),
        Expected: `one of ${
          CANONICAL_TYPES.join(", ")
        }, or money: and three capital letters, e.g. money:EUR, or multi: and options with none twice, e.g. multi:red,green`,
        Source: `the types query parameter, for column "${name}"`,
        Fix: "pick a type from that list, the money family or the multi family",
      });
    }
  }
  return types as Record<string, string>;
};

/** The text of a delimited file as the sheet it means: the columns with a type
 * each, and the rows coerced to those types and keyed by `col.key`. The
 * delimiter is the whole of what a TSV and a CSV disagree about, and `source`
 * is what every refusal names the line in -- an uploaded file for the importer,
 * a url for a feed -- because both doors read their rows through this one
 * parser. Every refusal names the line, because that is what the person who can
 * fix it is looking at. */
const parseDelimited = (
  fileText: string,
  types: Record<string, string>,
  delimiter: string,
  source: string,
): { cols: Col[]; rows: Row[] } => {
  if (!fileText.trim()) {
    bad(400, `There is nothing in that file.`, {
      Expected: "a header row, and a row under it for each record",
      Received: `${fileText.length} characters of whitespace`,
      Source: source,
      Fix: "send at least a header row",
    });
  }

  // Each row keeps the line it started on and its raw text, because a rejection
  // has to point at the line in the file the user is looking at.
  const parseCSV = (text: string): { fields: string[]; line: number; raw: string }[] => {
    const rows: { fields: string[]; line: number; raw: string }[] = [];
    let currentRow: string[] = [];
    let currentField = "";
    let inQuotes = false;
    let start = 0;
    let line = 1; // where the scanner is
    let rowLine = 1; // where the row being built started

    const push = (end: number) => {
      currentRow.push(currentField);
      rows.push({ fields: currentRow, line: rowLine, raw: text.slice(start, end) });
      currentRow = [];
      currentField = "";
    };

    for (let i = 0; i < text.length; i++) {
      const char = text[i];
      const nextChar = text[i + 1];

      if (inQuotes) {
        if (char === '"' && nextChar === '"') {
          currentField += '"';
          i++; // Skip next quote
        } else if (char === '"')
          inQuotes = false;
        else {
          if (char === "\n") line++;
          currentField += char;
        }
      } else {
        // A quote opens a field only at its start: `6" bolt` is text.
        if (char === '"' && !currentField.trim()) {
          inQuotes = true;
          currentField = "";
        } else if (char === delimiter) {
          currentRow.push(currentField);
          currentField = "";
        } else if (char === "\n" || (char === "\r" && nextChar !== "\r")) {
          // A doubled return, as Windows text mode writes, ends the row once.
          push(i);
          if (char === "\r" && nextChar === "\n") i++;
          start = i + 1;
          rowLine = ++line;
        } else if (char !== "\r") {
          currentField += char;
        }
      }
    }

    if (inQuotes) {
      bad(400, `Line ${rowLine} of that file opens a quote and never closes it.`, {
        Received: show(text.slice(start, start + 200)),
        Expected: 'a closing " before the file ends',
        Source: `line ${rowLine} of ${source}`,
        Fix: 'quote the whole field and double each " inside it',
      });
    }

    // Don't forget the last field/row
    if (currentField || currentRow.length > 0) push(text.length);

    return rows;
  };

  const parsed = parseCSV(fileText);
  if (parsed.length < 1) {
    bad(400, `Nothing in that file parsed as a row.`, {
      Expected: "at least a header row",
      Received: `${parsed.length} parsed rows from ${fileText.length} characters`,
      Source: source,
      Fix: "check the delimiter and the line endings",
    });
  }

  const [headerRow, ...dataRows] = parsed;

  // A short or long row is the single most common broken CSV, and coercing it
  // loses data silently. Name the line, the counts, and the column it stops at.
  const ragged = dataRows.find((row) => row.fields.length !== headerRow.fields.length);
  if (ragged) {
    const at = Math.min(ragged.fields.length, headerRow.fields.length);
    bad(400, `Line ${ragged.line} of that file does not match its header.`, {
      Expected: `${headerRow.fields.length} fields: ${headerRow.fields.join(", ")}`,
      Received: `${ragged.fields.length} fields: ${ragged.raw.slice(0, 200)}`,
      Column: ragged.fields.length < headerRow.fields.length
        ? `nothing for "${headerRow.fields[at]}"`
        : `an extra field after "${headerRow.fields[at - 1]}"`,
      Source: `line ${ragged.line} of ${source}`,
      Fix: "quote the field that holds the delimiter, or fill in the missing column",
    });
  }

  // Every non-blank value must parse, not four in five. At 80% the other fifth
  // became NaN or false silently, which is data loss dressed up as inference.
  const inferType = (values: string[]): string => {
    const filled = values.filter((val) => val.trim());
    if (!filled.length) return "text";
    // A zero-padded value is a code, such as the zip 02134, and a number would drop its zeros.
    if (filled.every((val) => !isNaN(Number(val)) && !/^\s*[-+]?0\d/.test(val))) return "num";
    if (filled.every((val) => ["true", "false", "t", "f", "1", "0", "yes", "no"].includes(val.toLowerCase())))
      return "bool";
    // Options in first-seen order. A comma inside an option cannot occur: the
    // split is on commas. A pick twice in one cell would be refused on import.
    const cells = filled.map((val) => multiOptions(`multi:${val}`)!);
    const options = [...new Set(cells.flat())];
    if (
      options.length > 0 && options.length <= MULTI_GUESS_MAX && cells.some((picks) => picks.length > 1) &&
      cells.every((picks) => new Set(picks).size === picks.length)
    ) { return `multi:${options.join(",")}`; }
    return "text";
  };

  // Two columns of one name have no name-keyed row, and every read is
  // name-keyed -- so a file imported with a duplicate header would land as a
  // sheet nothing can read back, refused by a message about the sheet rather
  // than about the file. Refuse it here, where the header that has to change is
  // in front of the person who can change it.
  const headers = headerRow.fields.map((name, i) => name.trim() || `Column ${i + 1}`);
  const twice = headers.filter((name, i) => headers.indexOf(name) !== i);
  if (twice.length) {
    bad(400, `That file's header names a column more than once.`, {
      Received: `${[...new Set(twice)].map((name) => JSON.stringify(name)).join(", ")} appears more than once`,
      Expected: `one column per name: ${headers.join(", ")}`,
      Source: `line ${headerRow.line} of ${source}`,
      Fix: "rename one of them in the file, because a row is keyed by column name",
    });
  }

  for (const name of Object.keys(types)) {
    if (!headers.includes(name)) {
      bad(400, `The types name a column the file does not have.`, {
        Received: `"${name}"`,
        Expected: `one of ${headers.join(", ")}`,
        Source: "the types query parameter, against the file's header",
        Fix: "name a column from the header, exactly as spelled",
      });
    }
  }
  // The type the caller settled on, or the guess. Every non-blank value must
  // parse under it: a settled type the values do not fit is refused on the
  // line that does not, not stored as NaN.
  const cols: Col[] = headers.map((name, i) => ({
    name,
    type: (Object.hasOwn(types, name) ? types[name] : inferType(dataRows.map((row) => row.fields[i] || ""))) as Type,
    key: String(i),
  }));
  const rows: Row[] = dataRows.map(({ fields, line }) => {
    const obj: Row = {};
    cols.forEach((col, i) => {
      const val = fields[i] ?? "";
      const refuse = (what: string) =>
        bad(400, `Line ${line} of that file does not fit the type of "${col.name}".`, {
          Received: `${show(val)} in "${col.name}"`,
          Expected: `${what}, because "${col.name}" is imported as ${col.type}`,
          Source: `line ${line} of ${source}`,
          Fix: `fix the value in the file, or import "${col.name}" as text`,
        });
      // A blank is no value and stays one, except in text, where it is one.
      // checkColumnTypes() in src/sql.mjs is the one place a blank becomes a
      // null; an importer that disagrees with it makes the stored document
      // and the query answer two different questions about one file.
      if (col.type === "text") obj[col.key] = val;
      else if (!val.trim()) obj[col.key] = null;
      else if (multiOptions(col.type)) {
        // The cell is its picks, split the way the page splits a typed cell;
        // checkColumnTypes() refuses a pick outside the options.
        const cell: Row = { [col.name]: multiOptions(`multi:${val}`) };
        try {
          checkColumnTypes(source, [col], [cell]);
        } catch {
          refuse(`picks from ${multiOptions(col.type)!.join(", ")}, each once`);
        }
        obj[col.key] = cell[col.name];
      } else if (numericType(String(col.type))) {
        // checkColumnTypes() is the one place a cell becomes its column's type.
        // For a known numeric type and a non-blank cell, its one refusal is the
        // value's, so the catch answers that refusal with the file's line.
        const cell: Row = { [col.name]: val };
        try {
          checkColumnTypes(source, [col], [cell]);
        } catch {
          refuse(col.type === "duration" ? "a number of seconds, h:mm or h:mm:ss" : "a number");
        }
        obj[col.key] = cell[col.name];
      } else if (col.type === "bool") {
        const word = val.toLowerCase();
        if (!["true", "false", "t", "f", "1", "0", "yes", "no"].includes(word)) refuse("true or false");
        obj[col.key] = ["true", "t", "1", "yes"].includes(word);
      } else { obj[col.key] = val; }
    });
    return obj;
  });
  return { cols, rows };
};

/** The uploaded file as the sheet it would make: the name off the file, and
 * the columns and rows parseDelimited reads out of its text. */
const readImport = async (
  c: Context,
  types: Record<string, string>,
): Promise<{ name: string; cols: Col[]; rows: Row[] }> => {
  const contentType = c.req.header("content-type") || "";

  let csvText: string;
  let sheetName = "Imported CSV";

  if (contentType.includes("multipart/form-data")) {
    const formData = await c.req.formData().catch((err) =>
      bad(400, `That upload is not a multipart body.`, {
        Expected: 'multipart/form-data with a boundary, carrying a field named "file"',
        Received: reason(err),
        Source: "the request body, against its Content-Type",
        Fix: "send the CSV as -F file=@data.csv, or post the raw text with Content-Type: text/csv",
      })
    );
    const file = formData.get("file");
    if (!(file instanceof File)) {
      bad(400, `That upload carries no file.`, {
        Expected: `a multipart field named "file" holding a file`,
        Received: file === null
          ? `fields: ${[...formData.keys()].join(", ") || "(none)"}`
          : `a text field ${show(file)}`,
        Source: "the multipart request body",
        Fix: "send the CSV as -F file=@data.csv, or post the raw text with Content-Type: text/csv",
      });
    }
    csvText = await file.text();
    sheetName = file.name.replace(/\.csv$/i, "") || sheetName;
  } else {
    // Raw CSV text in body
    csvText = await c.req.text();
  }

  const sheet = parseDelimited(csvText, types, ",", "the uploaded file");
  // The row quota belongs to the sheet, so it is asked by the one door that
  // makes one: a feed reading the same parser lands its rows in a net row,
  // which BODY_CAP bounds and no sheet holds.
  assertRoom("the imported sheet", 0, sheet.rows.length);
  return { name: sheetName, ...sheet };
};

app.post("/import/preview", async (c) => {
  const { name, cols, rows } = await readImport(c, importTypes(c.req.query("types")));
  return c.json({ data: { name, cols, rows: rows.slice(0, IMPORT_PREVIEW_ROWS), count: rows.length } });
});

app.post("/import/csv", async (c) => {
  const usr_id = c.get("usr_id");
  const { name: sheetName, cols, rows } = await readImport(c, importTypes(c.req.query("types")));
  // Create automerge document
  const colsRow: Row<Col> = {};
  cols.forEach((col, i) => {
    colsRow[i] = col;
  });

  const tableData: Table = [colsRow, ...rows];
  await assertSheetsQuota(usr_id);
  const handle = automerge.create<{ type: string; data: Table }>();
  handle.change((doc) => {
    doc.type = "table";
    doc.data = tableData;
  });

  const doc_id = handle.documentId;

  // Create sheet record in database
  const sheet = {
    name: sheetName,
    tags: ["imported"],
    type: "table",
    doc_id,
    row_0: colsRow,
    created_by: usr_id,
  };

  const [created] = await sql`
    with s as (
      insert into sheet ${sql(sheet, "type", "doc_id", "name", "tags", "created_by", "row_0")}
      returning sheet_id, created_by
    )
    insert into sheet_usr (sheet_id, usr_id, role) select sheet_id, created_by, 'owner' from s
    returning sheet_id
  `;

  return c.json({ sheet_id: created.sheet_id, rows: rows.length, cols: cols.length }, 201);
});

// One export route, five renderings. Every format goes through sheet(), so it
// inherits assertSheetAccess and the query/net recursion rather than repeating it.

const csvCell = (val: unknown): string => {
  const str = val === null || val === undefined ? "" : String(val);
  return /[",\n\r]/.test(str) ? '"' + str.replace(/"/g, '""') + '"' : str;
};

// RFC 5545: escape the reserved characters, then fold so no line exceeds 75
// octets. Folding counts bytes but must cut on codepoints: splitting a UTF-8
// sequence in half turns an emoji into two replacement characters.
const icsLine = (name: string, val: string): string => {
  const line = `${name}:${val.replace(/\\/g, "\\\\").replace(/\r\n?|\n/g, "\\n").replace(/([;,])/g, "\\$1")}`;
  const parts: string[] = [];
  let part = "", used = 0;
  for (const ch of line) {
    const size = new TextEncoder().encode(ch).byteLength;
    // A continuation line spends one of its 75 octets on the leading space.
    if (used + size > (parts.length ? 74 : 75)) {
      parts.push(part);
      part = "";
      used = 0;
    }
    part += ch;
    used += size;
  }
  parts.push(part);
  return parts.join("\r\n ");
};

// When a stored date happened, in epoch milliseconds, or NaN. A date-only value
// is read at UTC midnight: an all-day event must not shift by a timezone, and
// neither must an all-day cell in a spreadsheet. A full date-time with no zone
// of its own -- what a browser's datetime-local input writes -- gets the same
// treatment for the same reason: Date.parse reads a bare "yyyy-mm-ddThh:mm:ss"
// as the *server's* local time, so a stored instant with no zone would answer
// one time in dev and another once deployed. Anything already carrying a zone
// (a trailing Z, or a +/-offset) is untouched.
const DATE_ONLY = /^\d{4}-\d{2}-\d{2}$/;
const DATETIME_NO_ZONE = /^\d{4}-\d{2}-\d{2}[T ]\d{2}:\d{2}(:\d{2}(\.\d+)?)?$/;
const dateMs = (val: string): number =>
  Date.parse(
    DATE_ONLY.test(val) ? `${val}T00:00:00Z` : DATETIME_NO_ZONE.test(val) ? `${val}Z` : val,
  );

const icsStamp = (val: string): string => {
  const ms = dateMs(val);
  if (Number.isNaN(ms)) return "";
  const iso = new Date(ms).toISOString().replace(/[-:]/g, "").replace(/\.\d+/, "");
  return DATE_ONLY.test(val) ? `;VALUE=DATE:${iso.slice(0, 8)}` : `:${iso}`;
};

const DATE_TYPES = ["date", "timestamp", "create"];

// Records keyed by column name. This is the shape of every read -- sheet()
// projects a table sheet through it, and the name-keyed exports re-label
// through it -- so the refusal below is the one place a name that cannot key a
// row is caught. Two columns of one name collapse into one, which is a wrong
// answer rather than a missing one; a query already collapses them silently in
// toRecords, so refusing here is the loud version of a bug that exists either
// way. An unnamed column is a name, so two of them collide like any other pair.
const named = (sheet_id: string, cols: Col[], rows: Row[]): Record<string, unknown>[] => {
  const seen = cols.map((col) => col.name).filter((name, i, all) => all.indexOf(name) !== i);
  if (seen.length) {
    bad(400, `Sheet ${sheet_id} has two columns with the same name.`, {
      // Quoted, because the commonest pair is two columns nobody has named
      // yet, and `  appears more than once` names nothing.
      Received: `${[...new Set(seen)].map((name) => JSON.stringify(name)).join(", ")} appears more than once`,
      Expected: "one column per name, since a row is keyed by name",
      Source: "the column row of the sheet, or the select list of its query",
      Fix: "rename one of them in the sheet, or alias one in the query, e.g. select a, b as b2",
    });
  }
  return rows.map((row) => Object.fromEntries(cols.map((col) => [col.name, row[col.key] ?? null])));
};

// The workbook half of the exports. Everything below is what the community
// edition can write: values, a number format per column and a width per column.
// Cell styles -- a bold header, a fill, a border -- are SheetJS Pro only, so the
// header is a row of text like any other row.

// The format each column type opens with, so a spreadsheet shows what the sheet
// showed. Every other type opens as General, which is what a number with no
// format means. A percentage cell holds a decimal (0.25 is 25%), the way
// formatNumber in src/Main.elm reads one, and "0.00%" is the format that says
// so. A duration is a fraction of a day in the file format, as a date is, and
// the brackets keep the hours counting past 24.
//
// A bps cell holds the fraction too (0.0125 is 125 bp). A number format
// multiplies only through a percent sign, and it draws each one ("0.00%%"
// reads "125.00%%"), so a bps opens as the percent it equals. A ratio keeps its
// digits as General and writes ":1" after them; SheetJS's own formatter drops
// that literal after General, and Excel draws it.
const XLSX_FORMATS: Record<string, string> = {
  usd: "$#,##0.00",
  percentage: "0.00%",
  ratio: 'General":1"',
  bps: "0.00%",
  duration: "[h]:mm:ss",
  date: "yyyy-mm-dd",
  timestamp: "yyyy-mm-dd hh:mm:ss",
};

// There is no date type in the xlsx file format: a date is a number wearing a
// date format, counted in days from 1899-12-30, which puts 1970-01-01 at 25569.
// Computed here rather than handed to SheetJS as a Date, because SheetJS turns
// a Date into that number through the server's own timezone and an all-day cell
// then opens on the day before wherever the clock is behind UTC.
const XLSX_EPOCH_DAYS = 25569;
const XLSX_DAY_MS = 86400000;

// Excel refuses these characters in a sheet name and refuses one past 31
// characters, so the sheet id is cut and stripped rather than handed over to be
// rejected. A sheet id is `type:doc_id`, so this always leaves a name.
const XLSX_NAME_BAD = /[\\/?*[\]:]/g;
const XLSX_NAME_MAX = 31;

// A column opens as wide as its widest value, in characters. Bounded because
// one synced cell may hold a megabyte, and a column that wide is a column
// nobody can see past.
const XLSX_WIDTH_MAX = 60;

// Excel's own hard limit on the length of one cell's text, and XLSX.write
// throws past it rather than cutting. Refused by name rather than cut, the way
// named() refuses a sheet it cannot key a row by: a workbook that silently
// drops the tail of a cell is a wrong answer, and .csv and .json carry the
// whole value. Where it is and how long it is, never what it is -- whoever
// exports is not always whoever pasted it.
const XLSX_CELL_MAX = 32767;
const assertXlsxCell = (sheet_id: string, where: string, len: number) => {
  if (len > XLSX_CELL_MAX) {
    bad(400, `Sheet ${sheet_id} has a value too long for a workbook cell.`, {
      Received: `${where} holds ${len} characters`,
      Expected: `at most ${XLSX_CELL_MAX}, which is the limit the file format has`,
      Source: "the sheet as it is stored",
      Fix: "export .csv or .json, which carry the whole value, or shorten that cell",
    });
  }
};

// One cell, typed by its column so a spreadsheet can sum it. `text` is the
// value as the width and the length guard already read it. A value the column
// cannot hold -- a word in a num column, a date that does not parse -- is
// written as the text it is rather than coerced into a wrong number or dropped:
// the sheet holds it, and an export that loses it is worse than one that shows
// it.
//
// A negative duration is one such value: the file format has no negative day,
// so a fraction below zero under [h]:mm:ss opens blank in Excel and in
// SheetJS's own formatter alike. Text is what the sheet actually holds, so it
// goes out as its seconds rather than as a cell nothing can read.
const xlsxCell = (type: string, val: unknown, text: string): XLSX.CellObject => {
  const z = XLSX_FORMATS[type] ??
    (MONEY_SHAPE.test(type)
      ? `"${type.slice(6)} "#,##0${
        (MINOR_UNITS[type.slice(6)] ?? 2) ? "." + "0".repeat(MINOR_UNITS[type.slice(6)] ?? 2) : ""
      }`
      : undefined);
  if (numericType(type) && typeof val === "number" && Number.isFinite(val)) {
    if (type === "duration") return val < 0 ? { t: "s", v: text } : { t: "n", v: (val * 1000) / XLSX_DAY_MS, z };
    return z === undefined ? { t: "n", v: val } : { t: "n", v: val, z };
  }
  if (type === "bool" && typeof val === "boolean") return { t: "b", v: val };
  if (type === "date" || type === "timestamp") {
    const ms = dateMs(text);
    if (!Number.isNaN(ms)) return { t: "n", v: ms / XLSX_DAY_MS + XLSX_EPOCH_DAYS, z };
  }
  return { t: "s", v: text };
};

// The parquet half of the exports. A parquet column holds one type where a
// workbook cell is typed one at a time, so the type is decided once per column
// off canonicalType -- the same read .xlsx makes, so a `pct` column is a number
// here too. A number format has no home in the file format: `decimals` and
// `format` are how a reader was shown the column, not what it holds.
const PARQUET_TYPES: Record<string, "INT64" | "BOOLEAN" | "TIMESTAMP" | "JSON" | undefined> = {
  int: "INT64",
  bool: "BOOLEAN",
  date: "TIMESTAMP",
  timestamp: "TIMESTAMP",
  json: "JSON",
};

/** One column, typed once. `values` are the cells as named() keyed them, so a
 * blank is already null and stays one -- parquet has a null of its own. */
const parquetColumn = (type: string, values: unknown[]) => {
  const want = PARQUET_TYPES[type] ??
    (numericType(type) ? "DOUBLE" as const : "STRING" as const);
  const data: unknown[] = [];
  for (const val of values) {
    if (val === null || val === undefined) {
      data.push(null);
      continue;
    }
    const held: unknown = want === "INT64"
      ? (typeof val === "number" && Number.isSafeInteger(val) ? BigInt(val) : undefined)
      : want === "DOUBLE"
      ? (typeof val === "number" && Number.isFinite(val) ? val : undefined)
      : want === "BOOLEAN"
      ? (typeof val === "boolean" ? val : undefined)
      : want === "TIMESTAMP"
      // Epoch millis off the one spelling .xlsx and .ics already read, so a
      // date-only cell and a zoneless timestamp are both UTC.
      ? (Number.isNaN(dateMs(String(val))) ? undefined : BigInt(dateMs(String(val))))
      : want === "JSON"
      ? val
      : String(val);
    // One value the column's own type cannot hold and the whole column is the
    // text each value is: nothing is coerced into a wrong number and no row is
    // dropped, the way xlsxCell falls back a cell at a time.
    if (held === undefined) {
      return {
        type: "STRING" as const,
        data: values.map((v) => (v === null || v === undefined ? null : String(v))),
      };
    }
    data.push(held);
  }
  return { type: want, data };
};

const EXPORTS: Record<
  string,
  { mime: string; render: (id: string, cols: Col[], rows: Row[]) => string | Uint8Array<ArrayBuffer> }
> = {
  csv: {
    mime: "text/csv; charset=utf-8",
    render: (_id, cols, rows) =>
      [
        cols.map((col) => csvCell(col.name)).join(","),
        ...rows.map((row) => cols.map((col) => csvCell(row[col.key])).join(",")),
      ].join("\n"),
  },
  json: {
    mime: "application/json; charset=utf-8",
    render: (id, cols, rows) => JSON.stringify(named(id, cols, rows), null, 2),
  },
  ndjson: {
    mime: "application/x-ndjson; charset=utf-8",
    render: (id, cols, rows) => named(id, cols, rows).map((row) => JSON.stringify(row)).join("\n"),
  },
  md: {
    mime: "text/markdown; charset=utf-8",
    render: (_id, cols, rows) => {
      const cell = (val: unknown) =>
        (val === null || val === undefined ? "" : String(val)).replace(/\|/g, "\\|").replace(/\r\n?|\n/g, "<br>");
      return [
        `| ${cols.map((col) => cell(col.name)).join(" | ")} |`,
        `| ${cols.map(() => "---").join(" | ")} |`,
        ...rows.map((row) => `| ${cols.map((col) => cell(row[col.key])).join(" | ")} |`),
      ].join("\n");
    },
  },
  ics: {
    mime: "text/calendar; charset=utf-8",
    render: (id, cols, rows) => {
      const when = cols.find((col) => DATE_TYPES.includes(String(col.type)));
      if (!when) {
        bad(400, `Sheet ${id} has no date column to build a calendar from.`, {
          Received: cols.map((col) => `${col.name} (${JSON.stringify(col.type)})`).join(", ") || "(no columns)",
          Expected: `one column typed ${DATE_TYPES.join(", ")}`,
          Source: "the column row of the sheet",
          Fix: "set a column's type to date, then export .ics again",
        });
      }
      const title = cols.find((col) => col.key !== when.key && String(col.type) === "text") ?? when;
      const stamp = new Date().toISOString().replace(/[-:]/g, "").replace(/\.\d+/, "");
      const events = rows.flatMap((row, i) => {
        const at = icsStamp(String(row[when.key] ?? ""));
        if (!at) return [];
        return [
          "BEGIN:VEVENT",
          icsLine("UID", `${id}-${i}@sheets.scrap.land`),
          `DTSTAMP:${stamp}`,
          `DTSTART${at}`,
          icsLine("SUMMARY", String(row[title.key] ?? `${id} row ${i + 1}`)),
          icsLine(
            "DESCRIPTION",
            cols.filter((col) => col.key !== when.key && col.key !== title.key)
              .map((col) => `${col.name}: ${row[col.key] ?? ""}`).join("\n"),
          ),
          "END:VEVENT",
        ];
      });
      return [
        "BEGIN:VCALENDAR",
        "VERSION:2.0",
        "PRODID:-//Scrapsheets//EN",
        "CALSCALE:GREGORIAN",
        ...events,
        "END:VCALENDAR",
      ].join("\r\n");
    },
  },
  xlsx: {
    mime: "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet",
    render: (id, cols, rows) => {
      const ws: XLSX.WorkSheet = {};
      const types = cols.map((col) => canonicalType(String(col.type)));
      // col.name is the document's own spelling and, like every cell, untyped
      // in memory: a sync peer can write null, a number, anything into
      // data[0]. Read through String() here, the way csvCell already treats
      // it, rather than trusting it to already be text.
      const names = cols.map((col, c) => {
        const name = String(col.name ?? "");
        assertXlsxCell(id, `the name of column ${c + 1}`, name.length);
        return name;
      });
      // The header row is the first row, and its name is the floor on the width.
      const widths = names.map((name) => name.length);
      cols.forEach((_col, c) => {
        ws[XLSX.utils.encode_cell({ r: 0, c })] = { t: "s", v: names[c] };
      });
      rows.forEach((row, r) => {
        cols.forEach((col, c) => {
          const val = row[col.key];
          // A blank cell is an absent cell: the file format has no null, and a
          // written empty string is a value a spreadsheet counts.
          if (val === null || val === undefined) return;
          // Measured off the value the sheet holds, not off the number a date
          // becomes: 46174 is not how wide "2026-06-01" opens.
          const text = String(val);
          assertXlsxCell(id, `column ${names[c]}, row ${r + 1}`, text.length);
          widths[c] = Math.max(widths[c], text.length);
          ws[XLSX.utils.encode_cell({ r: r + 1, c })] = xlsxCell(types[c], val, text);
        });
      });
      // A sheet with no columns is a workbook with one empty sheet, the way it
      // is an empty file in every other format.
      ws["!ref"] = XLSX.utils.encode_range({
        s: { r: 0, c: 0 },
        e: { r: rows.length, c: Math.max(0, cols.length - 1) },
      });
      ws["!cols"] = widths.map((wch) => ({ wch: Math.min(wch, XLSX_WIDTH_MAX) }));
      const wb = XLSX.utils.book_new();
      XLSX.utils.book_append_sheet(wb, ws, id.replace(XLSX_NAME_BAD, "").slice(0, XLSX_NAME_MAX));
      const file: ArrayBuffer = XLSX.write(wb, { type: "array", bookType: "xlsx" });
      return new Uint8Array(file);
    },
  },
  parquet: {
    // Not registered with IANA. This is the spelling Arrow writes and reads.
    mime: "application/vnd.apache.parquet",
    render: (id, cols, rows) => {
      // Built off named(), so a sheet with two columns of one name is refused
      // here exactly as .csv refuses it: a parquet file keyed by name would
      // answer one of the two.
      const byName = named(id, cols, rows);
      return new Uint8Array(parquetWriteBuffer({
        columnData: cols.map((col) => {
          const name = String(col.name);
          return { name, ...parquetColumn(canonicalType(String(col.type)), byName.map((row) => row[name])) };
        }),
      }));
    },
  },
};

const exportRows = async (
  c: Context,
  sheet_id: string,
  qs: Record<string, string>,
): Promise<{ cols: Col[]; rows: Row[] }> => {
  // sheet() paginates net and query sheets at 50 rows; an export wants the whole sheet.
  const { data } = await sheet(c, sheet_id, { limit: "100000", ...qs });
  const [colsRow, ...rows] = data;
  if (!colsRow) {
    bad(400, `That sheet has no columns to export.`, {
      Expected: `sheet ${sheet_id} to have a column row`,
      Received: "a document with no rows at all",
      Source: "data[0] of the automerge document",
      Fix: "add a column before exporting",
    });
  }
  return { cols: Object.values(colsRow) as Col[], rows };
};

app.get(`/export/:id{.+\\.(${Object.keys(EXPORTS).join("|")})}`, async (c) => {
  const raw = c.req.param("id");
  const format = raw.slice(raw.lastIndexOf(".") + 1);
  const sheet_id = raw.slice(0, raw.lastIndexOf("."));
  const { cols, rows } = await exportRows(c, sheet_id, c.req.query());
  const { mime, render } = EXPORTS[format];
  return new Response(render(sheet_id, cols, rows), {
    headers: {
      "Content-Type": mime,
      "Content-Disposition": `attachment; filename="${sheet_id.replace(/[^a-zA-Z0-9-_]/g, "_")}.${format}"`,
    },
  });
});

// The zip is built whole in memory, so this is sized to the server, far under
// the 4 GB past which a zip needs the zip64 records zipMembers refuses.
const WORKSPACE_BYTES_MAX = 64 * 1024 * 1024;

// Every sheet the caller owns, as one stored (method 0) zip. A table is its
// .csv export; any other sheet is its document's data[0], the settings, never
// the run log. Member names are a type from the sheet table's check constraint
// and a doc_id. A claim holds only a doc_id automerge finds, and automerge
// refuses any id that is not its own base58, so no member name holds text a
// person chose.
app.get("/library.zip", async (c) => {
  const usr_id = c.get("usr_id");
  // The two computed net-hook sheets have a row and no document. The library:*
  // computed sheets have no row: the sheet table's type check admits no "library".
  const mine: {
    sheet_id: string;
    type: string;
    doc_id: string;
    name: string;
    tags: string[];
    license: string | null;
  }[] = await sql`
      select s.sheet_id, s.type, s.doc_id, s.name, s.tags, s.license
      from sheet s inner join sheet_usr su using (sheet_id)
      where su.usr_id = ${usr_id} and su.role = 'owner' and s.type not like 'codex-%'
        and s.sheet_id not in ${sql([ERROR_SHEET, REPORT_SHEET])}
      order by s.sheet_id
      limit ${USER_SHEETS_MAX + 1}
    `;
  if (mine.length > USER_SHEETS_MAX) {
    bad(413, `Your library is past what one download can hold.`, {
      Received: `more than ${USER_SHEETS_MAX} sheets you own`,
      Limit: `${USER_SHEETS_MAX} sheets, the quota an account's own sheets are capped at`,
      Source: "sheet_usr, counted for this account's owner rows",
      Fix: "export sheets one at a time with GET /export/<sheet id>.csv",
    });
  }
  const utf8 = new TextEncoder();
  const files: Uint8Array[] = [];
  const directory: Uint8Array[] = [];
  let offset = 0;
  let directoryBytes = 0;
  const add = (name: string, bytes: Uint8Array) => {
    const path = utf8.encode(name);
    const total = offset + 30 + path.length + bytes.length + directoryBytes + 46 + path.length + 22;
    if (total > WORKSPACE_BYTES_MAX) {
      bad(413, `Your library is past what one download can hold.`, {
        Received: `${total} bytes once ${name} is added`,
        Limit: `${WORKSPACE_BYTES_MAX} bytes per zip`,
        Source: `the sheets you own, added in sheet id order`,
        Fix: "export the largest tables one at a time with GET /export/<sheet id>.csv",
      });
    }
    const crc = crc32(bytes);
    const local = new Uint8Array(30 + path.length);
    const central = new Uint8Array(46 + path.length);
    const localView = new DataView(local.buffer);
    const centralView = new DataView(central.buffer);
    localView.setUint32(0, ZIP_LOCAL, true);
    centralView.setUint32(0, ZIP_ENTRY, true);
    // Version 1.0, the one that reads a stored member. DOS date 1980-01-01, the
    // format's epoch: a zero date is not a date, and some readers refuse it.
    for (const [view, base] of [[localView, 4], [centralView, 6]] as const) {
      view.setUint16(base, 10, true);
      view.setUint16(base + 8, 0x21, true);
      view.setUint32(base + 10, crc, true);
      view.setUint32(base + 14, bytes.length, true);
      view.setUint32(base + 18, bytes.length, true);
      view.setUint16(base + 22, path.length, true);
    }
    centralView.setUint16(4, 10, true);
    centralView.setUint32(42, offset, true);
    local.set(path, 30);
    central.set(path, 46);
    files.push(local, bytes);
    directory.push(central);
    offset += local.length + bytes.length;
    directoryBytes += central.length;
  };
  const manifest: Record<string, unknown>[] = [];
  for (const s of mine) {
    const entry: Record<string, unknown> = {
      sheet_id: s.sheet_id,
      name: s.name,
      type: s.type,
      tags: s.tags,
      license: s.license,
    };
    if (s.type === "table") {
      const { cols, rows } = await exportRows(c, s.sheet_id, {});
      add(`table/${s.doc_id}.csv`, utf8.encode(EXPORTS.csv.render(s.sheet_id, cols, rows) as string));
      entry.columns = cols.map((col) => ({ name: col.name, type: col.type }));
    } else {
      const hand = await automerge.find<{ data: Sheet["data"] }>(s.doc_id as AnyDocumentId).catch(() =>
        bad(404, `Sheet ${s.sheet_id} has a row but no document.`, {
          Expected: "an automerge document",
          Received: "none",
          Source: `doc_id ${s.doc_id}, read for GET /library.zip`,
          Fix:
            `the document is missing or unreadable; re-create the sheet, or claim it again with PUT /library/${s.sheet_id}`,
        })
      );
      // null where the document holds no settings row, as a net-hook's may not.
      add(`${s.type}/${s.doc_id}.json`, utf8.encode(JSON.stringify(docData(hand, s.sheet_id)[0] ?? null, null, 2)));
    }
    manifest.push(entry);
  }
  add("manifest.json", utf8.encode(JSON.stringify(manifest, null, 2)));
  const end = new Uint8Array(22);
  const tail = new DataView(end.buffer);
  tail.setUint32(0, ZIP_EOCD, true);
  tail.setUint16(8, directory.length, true);
  tail.setUint16(10, directory.length, true);
  tail.setUint32(12, directoryBytes, true);
  tail.setUint32(16, offset, true);
  const zip = new Uint8Array(offset + directoryBytes + end.length);
  let cursor = 0;
  for (const part of [...files, ...directory, end]) {
    zip.set(part, cursor);
    cursor += part.length;
  }
  for (const s of mine)
    await record(s.sheet_id, usr_id, "export", c.get("via") ?? "jwt", { route: "GET /library.zip" });
  return new Response(zip, {
    headers: {
      "Content-Type": "application/zip",
      "Content-Disposition": `attachment; filename="library.zip"`,
    },
  });
});

// The one stable JSON read: every sheet type, access and pagination inherited from sheet().
app.get("/sheet/:id", async (c) => page(c)(await sheet(c, c.req.param("id"), c.req.query())));

// At most one batch, because the whole batch is checked before the document is
// touched and the check holds every row in memory.
export const APPEND_ROWS_MAX = 1000;

// The write half of that read. Rows arrive keyed by column **name** -- the
// header a CSV would carry, and the shape checkColumnTypes reads -- and are
// stored keyed by column key, which is what the document holds.
app.post("/sheet/:id", async (c) => {
  const sheet_id = c.req.param("id");
  const [type, doc_id] = sheet_id.split(":");
  // Only a table sheet owns rows. A query, chart or dashboard computes its rows
  // from somewhere else, and a net sheet's arrive signed over POST /net/:id --
  // appending to either would be writing into an answer, not into a sheet.
  if (type !== "table") {
    bad(400, `Sheet ${sheet_id} has no rows of its own to append to.`, {
      Received: `a ${type} sheet`,
      Expected: "a table sheet",
      Source: "the type prefix of the sheet id",
      Fix: type?.startsWith("net-")
        ? `send a signed delivery to POST /net/${sheet_id} instead`
        : "append to the table this sheet reads from instead",
    });
  }
  // Owner or editor, read the way sync reads it, so the two paths cannot
  // disagree about who may write: a viewer holding a share link, and anyone at
  // all on a public sheet, can read this sheet and must not append to it.
  const role = await syncRole({ usr_id: c.get("usr_id") ?? null, share: null }, doc_id);
  if (role !== "owner" && role !== "editor") {
    bad(403, `You do not have write access to ${sheet_id}.`, {
      Received: role ? `your role on this sheet is ${role}` : "you have no role on this sheet",
      Expected: "role owner or editor",
      Source: "sheet_usr.role, the same read the sync socket makes",
      Fix: `ask an owner to run POST /library/${sheet_id}/share with your email and role editor`,
    });
  }
  const { rows } = await jsonBody(c);
  if (!Array.isArray(rows) || !rows.length) {
    bad(400, `That is not a batch of rows to append to ${sheet_id}.`, {
      Received: Array.isArray(rows) ? "an empty rows array" : `a ${typeof rows} rows field`,
      Expected: `{"rows":[{...}]}, each row an object keyed by column name`,
      Source: "the rows field of the request body",
      Fix: `read the shape this sheet takes from GET /openapi/${sheet_id}`,
    });
  }
  if (rows.length > APPEND_ROWS_MAX) {
    bad(413, `That is more rows than one append may carry.`, {
      Received: `${rows.length} rows`,
      Expected: `at most ${APPEND_ROWS_MAX} rows per request`,
      Source: "the rows field of the request body",
      Fix: `send it in batches of ${APPEND_ROWS_MAX}, or import the whole file with POST /import/csv`,
    });
  }
  const hand = await automerge.find<{ type: string; data: Table }>(doc_id as AnyDocumentId).catch(() => {
    bad(404, `Sheet ${sheet_id} has a row but no document.`, {
      Expected: "an automerge document",
      Received: "none",
      Source: `doc_id ${doc_id}`,
      Fix:
        `the document is missing or unreadable; re-create the sheet, or claim it again with PUT /library/${sheet_id}`,
    });
  });
  const [colsRow] = docData(hand, sheet_id);
  const cols = Object.values(colsRow ?? {}) as Col[];
  if (!cols.length) {
    bad(400, `Sheet ${sheet_id} has no columns to append under.`, {
      Received: "a document whose first row names no columns",
      Expected: "a column row, which is data[0] of the document",
      Source: "the automerge document",
      Fix: "add a column in the sheet first, then append",
    });
  }
  const names = cols.map((col) => col.name);
  // A short or long row is the commonest broken batch, and filling one in loses
  // data silently, exactly as it does in a CSV. Name both counts, the field it
  // stops at, and the row as sent.
  const multis = new Set(cols.filter((col) => multiOptions(col.type)).map((col) => col.name));
  for (const [i, row] of rows.entries()) {
    if (!row || typeof row !== "object" || Array.isArray(row)) {
      bad(400, `Row ${i + 1} of the request is not an object.`, {
        Received: Array.isArray(row) ? `an array: ${JSON.stringify(row).slice(0, 200)}` : `${JSON.stringify(row)}`,
        Expected: `an object keyed by column name: ${names.join(", ")}`,
        Source: `rows[${i}] of the request body`,
        Fix: "key each row by the column names, not by position",
      });
    }
    const keys = Object.keys(row);
    const missing = names.filter((name) => !Object.hasOwn(row, name));
    const extra = keys.filter((key) => !names.includes(key));
    if (missing.length || extra.length) {
      bad(400, `Row ${i + 1} of the request does not match the sheet's columns.`, {
        Expected: `${names.length} fields: ${names.join(", ")}`,
        Received: `${keys.length} fields: ${JSON.stringify(row).slice(0, 200)}`,
        Column: missing.length ? `nothing for "${missing[0]}"` : `an extra field "${extra[0]}"`,
        Source: `rows[${i}] of the request body`,
        Fix: missing.length
          ? `send every column, with null for the ones you have no value for`
          : `drop "${extra[0]}", or add a column of that name to the sheet`,
      });
    }
    for (const name of names) {
      const val = (row as Row)[name];
      if (val === null || ["string", "number", "boolean"].includes(typeof val)) continue;
      if (Array.isArray(val) && multis.has(name)) continue;
      bad(400, `Row ${i + 1}, column "${name}" holds a value no cell can hold.`, {
        Received: `a ${Array.isArray(val) ? "array" : typeof val}: ${JSON.stringify(val ?? null).slice(0, 200)}`,
        Expected: "a string, a number, a boolean, or null",
        Source: `rows[${i}]["${name}"] of the request body`,
        Fix: "send it as a string; a json column holds the JSON text, the way the net read casts jsonb to text",
      });
    }
  }
  // The declared types are checked by the same function every table sheet is
  // checked by as it loads into a query, so a value this route lets through can
  // never be one a query then refuses. Its row numbers are the request's, since
  // nothing has landed yet.
  try {
    checkColumnTypes(sheet_id, cols, rows as Row[]);
    if (cols.some((col) => col.check !== undefined)) {
      // The rows as they will stand, keyed by name; the request's rows are the touched ones.
      const [, ...old] = docData(hand, sheet_id) as Row[];
      const stand = old.map((row) => Object.fromEntries(cols.map((col) => [col.name, row[col.key]])));
      checkConstraints(sheet_id, cols, [...stand, ...rows as Row[]], rows.map((_, i) => old.length + i));
    }
  } catch (err) {
    throw new HTTPException(400, { message: reason(err) });
  }
  // All or nothing. Every row is checked above and the append is one change,
  // because automerge cannot roll a change back: a batch half-written under a
  // 201 is the silent failure this endpoint exists without.
  // After every check and before the write: a refused batch spends nothing,
  // and the batch is all-or-nothing, so what it spends is what lands. One
  // append is one unit whatever it carries, the way one delivery is: a budget
  // of sixty rows a minute against batches of a thousand refused every batch
  // and promised a retry the bucket could never keep. The bytes bound the
  // volume.
  assertRoom(sheet_id, hand.doc().data.length - 1, rows.length);
  spend(
    sheet_id,
    "appends",
    1,
    new TextEncoder().encode(JSON.stringify(rows)).byteLength,
    "send fewer, larger batches",
  );
  hand.change((doc) => {
    for (const row of rows as Row[])
      doc.data.push(Object.fromEntries(cols.map((col) => [col.key, row[col.name]])) as Row);
  });
  return c.json({ data: { appended: rows.length, rows: hand.doc().data.length - 1 } }, 201);
});

// A column type, as JSON Schema says it. Read off COLUMN_TYPES rather than
// written again here, so a type the engine accepts cannot be missing from the
// spec that documents it. A structured type (an array, a tuple, an object) has
// no scalar spelling, so the lookup below falls back to "anything" rather than
// to a lie.
type JsonShape = { type: string; format?: string };
// The cast is what src/sql.mjs checks when it loads: every entry is a type that
// states a shape, or an alias of one that does. A second check here would be a
// second place to be wrong about the same table.
const JSON_TYPES: Record<string, JsonShape> = Object.fromEntries(
  Object.keys(COLUMN_TYPES as Record<string, unknown>).map((
    type,
  ) => [type, (COLUMN_TYPES as Record<string, { json?: JsonShape }>)[canonicalType(type)].json as JsonShape]),
);

// The spec for one sheet, derived from its own columns at request time and
// never stored, so it cannot drift from the schema it describes. It documents
// the two routes a key opens and the header the key is presented in -- which is
// the whole point: a key with nothing to point at is a key nobody can use.
// What both halves of a sheet's API answer past its budget. Generated beside
// the schema so a client that reads the document learns the limit from it.
const TOO_MANY = {
  "429": {
    description: `Past this sheet's budget of ${HOOK_ROWS_PER_WINDOW} reads or appends per ${HOOK_WINDOW_S} ` +
      `seconds, or ${HOOK_BYTES_PER_WINDOW} bytes appended, shared with its webhook deliveries. The body names ` +
      "the limit, the window and when to retry.",
  },
};

app.get("/openapi/:id", async (c) => {
  const sheet_id = c.req.param("id");
  // sheet() is the access check and the column row in one read. One row,
  // because the spec is about the shape and not about the rows.
  const [colsRow] = (await sheet(c, sheet_id, { limit: "1" })).data;
  const cols = Object.values(colsRow ?? {}) as Col[];
  const url = `/sheet/${sheet_id}`;
  const row = {
    type: "object",
    additionalProperties: false,
    required: cols.map((col) => col.name),
    properties: Object.fromEntries(
      cols.map((col) => {
        const picks = multiOptions(col.type);
        return [
          col.name,
          picks
            ? { type: "array", items: { type: "string", enum: picks } }
            : JSON_TYPES[String(col.type)] ?? (MONEY_SHAPE.test(String(col.type)) ? { type: "number" } : {}),
        ];
      }),
    ),
  };
  return c.json({
    openapi: "3.1.0",
    info: { title: sheet_id, version: "1" },
    servers: [{ url: new URL(c.req.url).origin }],
    security: [{ sheetKey: [] }],
    components: {
      securitySchemes: { sheetKey: { type: "apiKey", in: "header", name: API_KEY_HEADER } },
      schemas: { Row: row },
    },
    paths: {
      [url]: {
        get: {
          summary: `Read ${sheet_id}`,
          parameters: ["limit", "offset"].map((name) => ({ name, in: "query", schema: { type: "integer" } })),
          responses: {
            ...TOO_MANY,
            "200": {
              // The same Row the write takes. One schema for both halves is the
              // whole point: the read used to key a table sheet's rows by
              // column key while the write took them by name, so a generated
              // client had a type for what it sent and none for what came back.
              description: "The column row, then the data rows, each keyed by column name.",
              content: {
                "application/json": {
                  schema: {
                    type: "object",
                    properties: {
                      data: {
                        type: "array",
                        // data[0] is the column row and is not a Row; every
                        // element after it is the same Row the write takes.
                        prefixItems: [{ type: "object", description: "the columns, by position" }],
                        items: { $ref: "#/components/schemas/Row" },
                      },
                    },
                  },
                },
              },
            },
          },
        },
        // Only a table sheet has a write. A query or chart computes its rows, so
        // a spec that offered a POST would be documenting a 400.
        ...(sheet_id.startsWith("table:")
          ? {
            post: {
              summary: `Append rows to ${sheet_id}`,
              requestBody: {
                required: true,
                content: {
                  "application/json": {
                    schema: {
                      type: "object",
                      required: ["rows"],
                      properties: {
                        rows: { type: "array", maxItems: APPEND_ROWS_MAX, items: { $ref: "#/components/schemas/Row" } },
                      },
                    },
                  },
                },
              },
              responses: {
                ...TOO_MANY,
                "201": {
                  description: "Every row was appended, or none was.",
                  content: {
                    "application/json": {
                      schema: {
                        type: "object",
                        properties: {
                          data: {
                            type: "object",
                            properties: { appended: { type: "integer" }, rows: { type: "integer" } },
                          },
                        },
                      },
                    },
                  },
                },
              },
            },
          }
          : {}),
      },
    },
  });
});

app.get("/net/:id", async (c) => {
  const id = c.req.param("id");
  const sheet_id = id.includes(":")
    ? id
    : await sql`select sheet_id from sheet where doc_id = ${id}`.then(([s]: [{ sheet_id: string }?]) => s?.sheet_id);
  if (!sheet_id) {
    bad(404, `No net sheet answers to that.`, {
      Expected: "a net sheet id or doc_id",
      Received: show(id),
      Source: "the sheet table",
      Fix: "pass the full id, e.g. net-hook:abc123",
    });
  }
  return page(c)(await sheet(c, sheet_id, c.req.query()));
});

app.post("/query", async (c) => {
  // A session sends what its account typed, or what pollAlertOnce read in an alert. An API key can be in other hands.
  const text = c.get("via") || c.get("key_sheet") ? undefined : c.req.header(SHEET_TEXT) ?? TYPED;
  return page(c)(await querify(c, await jsonBody(c) as unknown as Query, [], undefined, text));
});

// --- codex (external databases)

// One row of `net` per connection attempt. A codex sheet has no poller and no
// delivery, so opening it is the only moment anybody learns whether the far
// database still answers -- which is what library:freshness reads back, and
// what tells a rotated credential from a quiet afternoon. `net` is where a run
// already lives: trimNet bounds it, RUN_OF/RUN_OK grade it, and the freshness
// laterals needed one arm rather than a second log with its own retention,
// index and read.
//
// `status` is the shape a poll writes, because POLL_OK grades both: a status
// this code invents rather than reads off a wire, but the same field, so the
// two are not graded by two spellings of one rule.
//
// Written after the answer is known, never in front of it, and its own failure
// is swallowed the way trimNet's is: a log that cannot be written must not fail
// the read it is about. The failure message is stored as raised -- it names the
// host or the parse error, which is what the sheet's own members need in order
// to fix it, and neither the DSN nor its password reaches it.
//
// `rolled_over` is which credential answered: false is the current one, true is
// the one before it, which means the current one is dead and somebody has to
// save a new one before the next rotation retires the one holding this sheet
// up. It rides the run row rather than a log line because the sheet's own
// members read this sheet, and they are the ones who can fix it; POLL_OK grades
// the run failed for the same reason, so freshness and GET /status say so too.
const codexRun = async (sheet_id: string, started: number, status: number, body: string, rolled_over: boolean) => {
  await sql`
    insert into net (sheet_id, method, body, meta)
    values (${sheet_id}, 'CODEX', ${body}, ${sql.json({ status, ms: Date.now() - started, rolled_over })})
  `.catch((err: unknown) => console.error(`codex run ${sheet_id}:`, err));
  await trimNet(sheet_id);
};

// Current and previous, tried in that order, the way a sheet secret is. Two is
// what a rollover needs and one more than that is a credential nobody meant to
// leave working.
export const DSN_KEEP = 2;

// A preview is what a person reads to pick a table: a screen or two of rows. A
// read past that belongs to a query over the far database, which somebody else
// pays for. The page shares the number, because a ref refuses at it on both hosts.
export { CODEX_PREVIEW_MAX };

// A filter narrows a preview to the rows a person means to read, so the far
// server does the cutting. Five, AND-ed, is a screen of conditions.
export const CODEX_FILTERS_MAX = 5;

// Each op is a fixed fragment. The column is an identifier and the value a bound
// parameter, so nothing the caller sent becomes statement text.
type Far = typeof sql;
const CODEX_OPS: Record<string, (far: Far, col: unknown, value: string) => unknown> = {
  eq: (far, col, v) => far`${col} = ${v}`,
  neq: (far, col, v) => far`${col} <> ${v}`,
  lt: (far, col, v) => far`${col} < ${v}`,
  lte: (far, col, v) => far`${col} <= ${v}`,
  gt: (far, col, v) => far`${col} > ${v}`,
  gte: (far, col, v) => far`${col} >= ${v}`,
  like: (far, col, v) => far`${col} like ${v}`,
  ilike: (far, col, v) => far`${col} ilike ${v}`,
  isnull: (far, col) => far`${col} is null`,
  notnull: (far, col) => far`${col} is not null`,
};

// TODO: You write to the database you connected, sync it incrementally, and connect more engines.
// 1. Decide first the masking model: a write grant per connection, off by default, with row and column masking.
// 2. Incremental sync by a watermark column. CDC or logical replication after that.
// 3. More engines, one at a time, each with its own driver and `cannotConnect()` mapping: MySQL, SQLite, SQL Server,
//    DuckDB, BigQuery, Snowflake, Redshift, ClickHouse, MongoDB, Athena. Decide the first.
// 4. SSH tunnel and TLS options.
/** Did this credential fail to get in, as opposed to the far server answering
 * about the statement it was sent?
 *
 * postgres.js raises a PostgresError only for an answer from the server, so
 * anything else -- no such host, refused, timed out, a DSN the driver decodes
 * and refuses -- is the connection itself. The three SQLSTATE classes are the
 * server's own ways of saying the credential is not in: 28 invalid
 * authorization, 08 connection exception, 3D no such database.
 *
 * The distinction is the whole guard on the rollover: a statement a live
 * connection refused (no such table, not allowed to read it) means the current
 * credential works and the query is wrong, and running that query again under
 * the previous credential would answer from a connection nobody rotated to. */
export const cannotConnect = (err: unknown): boolean =>
  !(err instanceof pg.PostgresError) || /^(08|28|3D)/.test(String((err as { code?: string }).code ?? ""));

/** The shape of the far database's public schema, and nothing in it: one row
 * per table, its columns in table order. */
const codexTables = async (far: typeof sql) =>
  await far`
    select
      table_name as name,
      '[[{"name":"name","type":"text","key":"column_name"},{"name":"type","type":"text","key":"data_type"},{"name":"key","type":"int","key":"ordinal_position"}]]'::jsonb
        || jsonb_agg(jsonb_build_object(
          'column_name', c.column_name, 'data_type', c.data_type, 'ordinal_position', c.ordinal_position
        ) order by c.ordinal_position) as columns
    from information_schema.tables t
    inner join information_schema.columns c using (table_catalog,table_schema,table_name)
    where table_schema = 'public'
    group by table_name, table_type
  `;

// postgres: is a "non-special" scheme to the URL parser, so its host is opaque
// text: "127.1", "0x7f.1" and "2130706433" are three more spellings of
// 127.0.0.1 that the kernel dialer resolves identically and that compare
// unequal to every one of them as strings. http: shares the same host parser
// but is special, and a special scheme's host is IPv4/IPv6-canonicalized -- so
// reparsing the same text as an http: host is what folds every spelling down
// to one, using the parser the platform ships rather than one hand-rolled
// here. A host the reparse refuses is null, and a DSN whose host will not
// parse is refused by name: a fallback to the text as postgres: parsed it was a
// check that could not run passing as one that did. An IPv4-mapped IPv6 host
// comes back as ::ffff:7f00:1 -- the parser's spelling of [::ffff:127.0.0.1]
// -- and is folded to the IPv4 it maps, the way ipBlocked folds it, because
// the dialer opens it as that IPv4 and the guard below compares hosts.
const canonicalHost = (hostname: string, port: string): string | null => {
  const host = URL.parse(`http://${hostname}:${port || "80"}/`)?.hostname.replace(/^\[|\]$/g, "");
  if (!host) return null;
  const mapped = host.match(/^::ffff:([0-9a-f]{1,4}):([0-9a-f]{1,4})$/i);
  if (!mapped) return host;
  const [hi, lo] = [parseInt(mapped[1], 16), parseInt(mapped[2], 16)];
  return [hi >> 8, hi & 255, lo >> 8, lo & 255].join(".");
};

/** Refuses a stored DSN that is not one this server may open, before it is
 * opened. Every refusal is about the credential itself and not about reaching
 * anything, so none is a rollover: an unreadable or self-aimed DSN sitting
 * quietly behind a working older one is how a sheet ends up held up by a
 * credential nobody remembers writing. No refusal quotes the string: a DSN
 * carries its password, and the viewer reading the refusal may not be the
 * owner who wrote it.
 *
 * The host is checked the way safeFetch checks a url's, by literal address and
 * by every address its name resolves to, on a server whose own database is
 * somewhere else. A server whose own database is on TCP loopback is a
 * developer's machine -- this suite's, or a laptop -- and its network is the
 * developer's own; there the only refusal is this server's own database.
 * Production on pc reaches its database on a unix socket (`postgres:///db`
 * with PGHOST), which names no host, so every DSN there gets the full check. */
const checkCodexDsn = async (dsn: string, sheet_id: string): Promise<void> => {
  const appDbUrl = Deno.env.get("DATABASE_URL") ?? "postgresql://postgres@127.0.0.1:5434/postgres";
  const app_ = URL.parse(appDbUrl);
  if (!app_)
    throw new Error(`Expected DATABASE_URL to parse as a url, received ${appDbUrl.length} characters that did not.`);
  const ext = URL.parse(dsn);
  const source = `the dsn stored for ${sheet_id}`;
  if (!ext) {
    bad(400, `That connection string will not parse.`, {
      Expected: "a postgres DSN",
      Received: `${dsn.length} characters the URL parser refused`,
      Source: source,
      Fix: "re-save it as postgresql://user:password@host:port/database",
    });
  }
  const blockedHosts = ["localhost", "127.0.0.1", "0.0.0.0", "::1"];
  const appHostCanon = app_.hostname === "" ? "" : canonicalHost(app_.hostname, app_.port);
  const extHostCanon = canonicalHost(ext.hostname, ext.port);
  if (appHostCanon === null) {
    throw new Error(
      `Expected DATABASE_URL to name a host, or none for a unix socket, received ${show(app_.hostname)}.`,
    );
  }
  // A comma is a host list to postgres.js, and the guard below checks one host.
  if (!extHostCanon || extHostCanon.includes(",")) {
    bad(400, `That connection string's host will not parse.`, {
      Expected: "one hostname or IP address",
      Received: show(ext.hostname),
      Source: source,
      Fix: "re-save it as postgresql://user:password@host:port/database",
    });
  }
  const appHost = blockedHosts.includes(appHostCanon) ? "127.0.0.1" : appHostCanon;
  const extHost = blockedHosts.includes(extHostCanon) ? "127.0.0.1" : extHostCanon;
  if (extHost === appHost && (ext.port || "5432") === (app_.port || "5432")) {
    bad(403, `A codex cannot point at this server's own database.`, {
      Expected: "a host other than this server's own",
      Received: `${extHost}:${ext.port || "5432"}`,
      Source: source,
      Fix: "point it at an external database",
    });
  }
  // postgres.js reads its own host list out of the text after the first "@",
  // which is not always the host new URL reads. pg() opens nothing until a
  // statement runs, and what it throws can quote the whole string.
  const dialled: string[] = (() => {
    try {
      return pg(dsn).options.host;
    } catch {
      return [];
    }
  })();
  if (dialled.length !== 1 || dialled[0] !== ext.hostname) {
    bad(400, `The driver does not read one host out of that connection string.`, {
      Expected:
        "one hostname or IPv4 address, with any % @ # , ? / in the password percent-encoded, and no target_session_attrs the driver does not take",
      Received: `${show(ext.hostname)} to a URL reader, and ${
        dialled.length ? "something else" : "nothing"
      } to the driver`,
      Source: source,
      Fix: "re-save it as postgresql://user:password@host:port/database",
    });
  }
  // The canonical spelling, not ext.hostname: postgres: hosts stay raw, and
  // ipBlocked does not read 2130706433 as the 127.0.0.1 the dialer opens.
  if (!ipBlocked(appHost)) await assertPublicHost(extHostCanon, "connection string", source);
};

/** The one connection this server opens into somebody else's database, for
 * GET /codex/:id and its preview alike: read only, bounded by a statement
 * timeout, closed however it ends, tried newest credential first, and one
 * codexRun row per call whatever it comes to. `read` runs inside the session. */
const codexConnect = async <T>(sheet_id: string, read: (far: typeof sql) => Promise<T>): Promise<T> => {
  const doc_id = sheet_id.slice(sheet_id.indexOf(":") + 1);
  const started = Date.now();
  // Which of the stored credentials this read reached for, so the refusal below
  // can say how many were tried without naming one of them.
  let tried = 0;
  try {
    // Newest first, and at most the two a rollover needs. A credential is
    // rotated by writing another one, so the newest is the current one and
    // the one before it is what a sheet keeps reading through while the
    // far end is still catching up -- the same rule, and the same two
    // rows, that a sheet secret is verified by.
    const creds = await sql`
      select dsn from db where sheet_id = ${sheet_id}
      order by created_at desc, db_id desc limit ${DSN_KEEP}
    `;
    if (!creds.length) {
      bad(400, `That codex sheet is not connected to anything.`, {
        Expected: `a stored dsn for ${sheet_id}`,
        Received: "no row",
        Source: "the db table",
        Fix: `save a connection string with POST /codex-db/${doc_id} first`,
      });
    }
    // Bounded by the limit above: at most DSN_KEEP attempts, and the last
    // one's failure is the one the catch below reports.
    // Why the credential before the one that answered could not connect,
    // which is the body of a rolled-over run: the sheet's members read
    // this row, and the reason is theirs to act on before the next
    // rotation retires the credential holding the read up.
    let skipped = "";
    for (const cred of creds) {
      tried++;
      const dsn = await decrypt("connection string", String(cred.dsn));
      await checkCodexDsn(dsn, sheet_id);
      const far = pg(dsn, {
        onnotice: (msg: { severity?: string }) => msg.severity !== "DEBUG" && console.log(msg),
        connect_timeout: 5,
        idle_timeout: 10,
      });
      try {
        // postgres.js connects on the first statement, so the session setup is
        // what is caught, and not `read`: cannotConnect reads anything that is
        // not the far server's own answer as a credential that did not get in,
        // and a bug in `read` is not that.
        const opened = await (async () => {
          await far`SET statement_timeout = '10s'`;
          await far`SET SESSION CHARACTERISTICS AS TRANSACTION READ ONLY`;
          return true;
        })().catch((err: unknown) => {
          // The credential did not get in and there is an older one to try.
          // Anything else -- a statement the far server answered about, or
          // the last credential there is -- is this read's failure.
          if (tried >= creds.length || !cannotConnect(err)) throw err;
          skipped = reason(err);
          return false;
        });
        if (!opened) continue;
        const answer = await read(far);
        await codexRun(sheet_id, started, 200, skipped, tried > 1);
        return answer;
      } finally {
        await far.end();
      }
    }
    // The loop returns on the first credential that answers and rethrows on
    // the last one that does not, so reaching here is this server's bug and
    // not the far database's.
    return bad(500, `The connection behind ${sheet_id} was neither opened nor refused.`, {
      Received: `${tried} of ${creds.length} stored credentials tried, and no answer either way`,
      Expected: "an answer or a refusal from each credential in turn",
      Source: "the credential loop in codexConnect()",
      Fix: "report this with the sheet id; nothing the caller sent can cause it",
    });
  } catch (err) {
    await codexRun(sheet_id, started, err instanceof HTTPException ? err.status : 502, reason(err), false);
    if (err instanceof HTTPException) throw err;
    // The far database did not answer: no such host, refused, wrong password,
    // no such database, or a DSN postgres.js decodes and refuses where new URL
    // did not. Ours to name and not ours to fix, which is a 502 and not a 500.
    // codexRun's own comment establishes the message names the host or the
    // parse and never the password.
    return bad(502, `The database behind ${sheet_id} did not answer.`, {
      Received: reason(err),
      Expected: "a reachable postgres server that takes the stored credentials",
      // The count and never the credentials: a reader of this sheet is told
      // that the rollover was spent, not what was in it.
      Source: tried
        ? `the ${tried} stored credential${tried === 1 ? "" : "s"} for ${sheet_id}, newest first`
        : `the connection behind ${sheet_id}`,
      Fix: `check the host, the credentials and the network, then save the dsn again with POST /codex-db/${doc_id}`,
    });
  }
};

app.get("/codex/:id", async (c) => {
  if (!rateLimit(`codex:${c.get("usr_id")}`)) {
    bad(429, `Too many codex queries from this account.`, {
      Expected: `a burst of at most ${RATE_LIMIT_MAX_TOKENS}, refilling at ${RATE_LIMIT_REFILL_RATE} per second`,
      Received: "one query past that",
      Source: `the codex budget for usr ${c.get("usr_id")}`,
      Fix: "wait a second and ask again",
    });
  }
  const sheet_id = c.req.param("id");
  const [type] = sheet_id.split(":");
  // Before codexConnect starts its clock, because a caller with no share on
  // this sheet is not a connection that failed: logging their refusal would let
  // anyone holding a doc_id write failures into somebody else's freshness.
  await assertSheetAccess(c, sheet_id);
  switch (type) {
    case "codex-db": {
      const rows = await codexConnect(sheet_id, codexTables);
      const cols = rows.columns.map((col: { name: string }) => ({
        name: col.name,
        type: "text",
        key: col.name,
      })); // TODO: A connected database's columns read with their own types, not all as text.
      return c.json({ data: [cols, ...rows] }, 200);
    }
    case "codex-scrapsheets": {
      await codexRun(sheet_id, Date.now(), 200, "", false);
      return c.json(
        {
          data: [
            [
              { name: "name", type: "text", key: "name" },
              { name: "columns", type: "table", key: "columns" },
            ],
            {
              name: "shop",
              columns: [
                [
                  { name: "name", type: "text", key: 0 },
                  { name: "type", type: "text", key: 1 },
                  { name: "key", type: "int", key: 2 },
                ],
                ["created_at", "text", 0],
                ["sell_id", "text", 1],
                ["sell_type", "text", 2],
                ["sell_price", "text", 3],
                ["name", "text", 4],
              ],
            },
            {
              name: "library",
              columns: [
                [
                  { name: "name", type: "text", key: 0 },
                  { name: "type", type: "text", key: 1 },
                  { name: "key", type: "int", key: 2 },
                ],
                ["s.created_at", "text", 0],
                ["s.type", "text", 1],
                ["s.doc_id", "text", 2],
                ["s.name", "text", 3],
                ["s.tags", "text", 4],
                ["s.sell_price", "text", 5],
              ],
            },
          ],
        },
        200,
      );
    }
    default:
      bad(400, `That is not a codex this server can open.`, {
        Expected: "codex-db",
        Received: show(type),
        Source: `the type prefix on sheet id ${sheet_id}`,
        Fix: "fix the type prefix on the id",
      });
  }
});

type CodexFilter = { column: string; op: string; value: string };

/** `<column>.<op>.<value>` strings to filters, split on the first two dots. The
 * preview route's `where` parameters and a codex ref's `?` part are both read here. */
const codexFilters = (wheres: string[]): CodexFilter[] => {
  const filters: CodexFilter[] = [];
  if (wheres.length > CODEX_FILTERS_MAX) {
    bad(400, `That is too many filters for a preview.`, {
      Received: `${wheres.length} where parameters`,
      Expected: `at most ${CODEX_FILTERS_MAX} where filters`,
      Source: "the where query parameters",
      Fix: `keep the ${CODEX_FILTERS_MAX} that narrow the rows most, or read the table through a query`,
    });
  }
  for (const where of wheres) {
    const first = where.indexOf(".");
    const rest = first < 0 ? "" : where.slice(first + 1);
    const second = rest.indexOf(".");
    const column = first < 0 ? "" : where.slice(0, first);
    const op = second < 0 ? rest : rest.slice(0, second);
    const value = second < 0 ? undefined : rest.slice(second + 1);
    const bare = op === "isnull" || op === "notnull";
    if (!column || !op || (!bare && value === undefined)) {
      bad(400, `That filter is not a column, an op and a value.`, {
        Received: show(where),
        Expected: "<column>.<op>.<value>, or <column>.isnull and <column>.notnull",
        Source: "a where query parameter",
        Fix: "send e.g. where=status.eq.paid",
      });
    }
    if (!Object.hasOwn(CODEX_OPS, op)) {
      bad(400, `That filter op is not one this server knows.`, {
        Received: show(op),
        Expected: `one of ${Object.keys(CODEX_OPS).join(", ")}`,
        Source: `the op in where=${show(where)}`,
        Fix: "send one of those ops, spelled exactly",
      });
    }
    if (bare && value) {
      bad(400, `That filter op takes no value.`, {
        Received: show(value),
        Expected: `${column}.${op} with nothing after it`,
        Source: `the value in where=${show(where)}`,
        Fix: `send where=${column}.${op}`,
      });
    }
    filters.push({ column, op, value: value ?? "" });
  }
  return filters;
};

/** One far table's rows, named from codexTables(): membership of that list is
 * the injection guard, and the driver's identifier escaping names the table and
 * each column on top of it. Asks for `limit` rows and no more. */
const codexRead = async (
  sheet_id: string,
  table: string,
  filters: CodexFilter[],
  limit: number,
): Promise<{ columns: string[]; rows: Record<string, unknown>[] }> => {
  const { tables, columns, rows, unknown, refused } = await codexConnect(sheet_id, async (far) => {
    const tables = await codexTables(far);
    const columns: string[] | undefined = tables.find((row: { name: string }) => row.name === table)?.columns
      .slice(1).map((col: { column_name: string }) => col.column_name);
    // postgres.js reads a dot inside an identifier as a schema qualifier, so a
    // name holding one would name another relation. Refused below, never read.
    const plain = columns && ![table, ...columns].some((name) => name.includes("."));
    const names = tables.map((row: { name: string }) => row.name);
    const unknown = columns && filters.find((f) => !columns.includes(f.column));
    if (!plain || unknown)
      return { tables: names, columns, rows: null, unknown, refused: undefined as string | undefined };
    const where = filters.length
      ? far`where ${
        filters.map((f) => CODEX_OPS[f.op](far, far(f.column), f.value)).reduce((a, b) => far`${a} and ${b}`)
      }`
      : far``;
    try {
      const rows = await far`select ${far(columns)} from public.${far(table)} ${where} limit ${limit}`;
      return { tables: names, columns, rows, unknown, refused: undefined as string | undefined };
    } catch (err) {
      // The far server answered about the statement: a value its column's type
      // will not read (class 22), or an op that type lacks (42883 undefined
      // function, 42804 datatype mismatch, 42846 cannot coerce). Caught here, the
      // connection still counts as a good run. The rest of class 42 (42501
      // permission denied, 42P01 table gone) is the database's fault, not the
      // filter's, and stays a failed run.
      if (
        filters.length && err instanceof pg.PostgresError &&
        /^(22...|42883|42804|42846)$/.test(String((err as { code?: string }).code))
      ) {
        return { tables: names, columns, rows: null, unknown, refused: reason(err) };
      }
      throw err;
    }
  });
  if (!columns) {
    // Postgres cuts an identifier at 63 bytes, so a longer name is no table's,
    // and nearest() is an edit distance: its cost grows with the name's length.
    const hit = table.length > 63 ? undefined : nearest(table, tables);
    bad(400, `That table is not in the database behind ${sheet_id}.`, {
      Received: show(table),
      Expected: tables.length
        ? `one of its public tables, spelled exactly: ${tables.slice(0, NAMES_MAX).map(show).join(", ")}${
          tables.length > NAMES_MAX ? `, and ${tables.length - NAMES_MAX} more` : ""
        }`
        : "a public table, and the database holds none",
      "Did you mean": hit === undefined ? undefined : show(hit),
      Source: `the table query parameter, against GET /codex/${sheet_id}`,
      Fix: hit === undefined ? `send one name GET /codex/${sheet_id} lists` : `send ?table=${encodeURIComponent(hit)}`,
    });
  }
  if (unknown) {
    const hit = unknown.column.length > 63 ? undefined : nearest(unknown.column, columns);
    bad(400, `That filter names a column the table does not have.`, {
      Received: show(unknown.column),
      Expected: `one of the columns of ${table}, spelled exactly: ${columns.slice(0, NAMES_MAX).map(show).join(", ")}${
        columns.length > NAMES_MAX ? `, and ${columns.length - NAMES_MAX} more` : ""
      }`,
      "Did you mean": hit === undefined ? undefined : show(hit),
      Source: `the column in a where query parameter, against GET /codex/${sheet_id}`,
      Fix: hit === undefined ? `send one column GET /codex/${sheet_id} lists` : `spell the column ${show(hit)}`,
    });
  }
  if (refused) {
    bad(400, `The database cannot apply that filter to that column.`, {
      Received: filters.map((f) => show(`${f.column}.${f.op}.${f.value}`)).join(", "),
      Expected: "a value the column's type reads, with an op that type has",
      Source: `the where query parameters, as the database behind ${sheet_id} answered: ${show(refused)}`,
      Fix: "send a value of the column's type, or like and ilike on a text column only",
    });
  }
  if (!rows) {
    bad(400, `That table cannot be previewed by name.`, {
      Received: [table, ...columns].filter((name) => name.includes(".")).slice(0, NAMES_MAX).map(show).join(", "),
      Expected: "a table and column names that hold no dot",
      Source: `the public schema of the database behind ${sheet_id}`,
      Fix: "preview a view over it whose names hold no dot",
    });
  }
  return { columns, rows };
};

// The first rows of one far table, named from the list GET /codex/:id answers.
// Membership in that list is the injection guard, and the driver's own
// identifier escaping names the table and each column on top of it.
app.get("/codex/:id/preview", async (c) => {
  if (!rateLimit(`codex:${c.get("usr_id")}`)) {
    bad(429, `Too many codex queries from this account.`, {
      Expected: `a burst of at most ${RATE_LIMIT_MAX_TOKENS}, refilling at ${RATE_LIMIT_REFILL_RATE} per second`,
      Received: "one query past that",
      Source: `the codex budget for usr ${c.get("usr_id")}`,
      Fix: "wait a second and ask again",
    });
  }
  const sheet_id = c.req.param("id");
  const [type] = sheet_id.split(":");
  await assertSheetAccess(c, sheet_id);
  if (type !== "codex-db") {
    bad(400, `Only a connected database has rows to preview.`, {
      Expected: "codex-db",
      Received: show(type),
      Source: `the type prefix on sheet id ${sheet_id}`,
      Fix: `read GET /codex/${sheet_id} for what this codex holds`,
    });
  }
  const table = c.req.query("table");
  if (!table) {
    bad(400, `Name the table to preview.`, {
      Received: show(table),
      Expected: `?table= and one name GET /codex/${sheet_id} lists`,
      Source: "the table query parameter",
      Fix: `read GET /codex/${sheet_id} and send one of its names, spelled exactly`,
    });
  }
  const asked = c.req.query("limit");
  const limit = asked === undefined ? CODEX_PREVIEW_MAX : /^[0-9]+$/.test(asked) ? Number(asked) : NaN;
  if (!Number.isSafeInteger(limit) || limit < 1 || limit > CODEX_PREVIEW_MAX) {
    bad(400, `That limit is not a preview.`, {
      Received: show(asked),
      Expected: `a whole number from 1 to ${CODEX_PREVIEW_MAX}`,
      Source: "the limit query parameter",
      Fix: `send ?limit=${CODEX_PREVIEW_MAX}, or leave it out`,
    });
  }
  const wheres = c.req.queries("where") ?? [];
  if (wheres.length) await assertSheetEditor(c, sheet_id, "filter the rows of");
  const { columns, rows } = await codexRead(sheet_id, table, codexFilters(wheres), limit);
  // Typed text, as GET /codex/:id types its columns: typing a far column is its own item.
  const cols = columns.map((name) => ({ name, type: "text", key: name }));
  return c.json({ data: [cols, ...rows] }, 200);
});

app.post("/codex-db/:id", async (c) => {
  const sheet_id = `codex-db:${c.req.param("id")}`;
  await assertSheetEditor(c, sheet_id, "set the connection behind");
  const { dsn } = await jsonBody(c);
  if (typeof dsn !== "string" || !dsn) {
    bad(400, `A connection is a DSN string.`, {
      Expected: '{"dsn": "postgresql://user:password@host:5432/database"}',
      Received: show(dsn),
      Source: `the "dsn" field of the request body`,
      Fix: "send the connection string under dsn",
    });
  }
  // Writing a connection IS rotating it: the row lands beside the one before it
  // rather than over it, so a sheet reading through the old credential keeps
  // reading while the new one is still being granted at the far end.
  await sql`insert into db (sheet_id, dsn) values (${sheet_id}, ${await encrypt(dsn)})`;
  // Current and previous, and nothing older. A third is a credential nobody
  // meant to leave working, and the rollover has to end somewhere visible.
  await sql`
    delete from db
    where sheet_id = ${sheet_id}
      and db_id not in (
        select db_id from db where sheet_id = ${sheet_id}
        order by created_at desc, db_id desc limit ${DSN_KEEP}
      )
  `;
  return c.json(null, 200);
});

app.get("/portal/:id", async (c) => {
  const [sheet_] = await sql`
    select s_.*
    from sheet_usr su
    inner join sheet s using (sheet_id)
    inner join sheet s_ on s_.sell_id = s.buy_id
    where true
      and su.usr_id = ${c.get("usr_id")} 
      and su.sheet_id = ${"portal:" + c.req.param("id")}
  `;
  if (!sheet_) {
    bad(404, `You have not bought that portal.`, {
      Expected: `a purchased portal for usr ${c.get("usr_id")}`,
      Received: `none for portal:${c.req.param("id")}`,
      Source: "your sheet_usr rows joined to the seller's listing",
      Fix: "buy it with POST /buy/:sell_id first",
    });
  }
  return page(c)(await sheet(c, sheet_.sheet_id, c.req.query()));
});

// --- mcp
// Hand-rolled Model Context Protocol server (JSON-RPC 2.0 over POST, no
// streaming). :id is the default sheet scope; tools may override via sheet_id.
// Reachable with a JWT or with one sheet's `scrapsheets-key`, which is what
// makes an agent something you hand a key rather than an account.

type McpTool = {
  description: string;
  inputSchema: Record<string, unknown>;
  handler: (c: Context, args: Record<string, unknown>) => Promise<unknown>;
};

/** The uri every resource this server answers is named by. */
const MCP_RESOURCE = "sheet://";

/** A resource and a prompt are about the whole sheet, the way an export is:
 * sheet() pages a net or a query sheet, and one that stopped at the first page
 * would answer a wrong csv and describe a wrong row count rather than a short
 * one. `GET /export/:id.csv` passes this same limit, and the two are the same
 * number on purpose. */
const MCP_WHOLE_SHEET = { limit: "100000" };

/** The one prompt, listed and fetched from one place so its name and its
 * description cannot drift between the two. */
const MCP_PROMPT = {
  name: "describe_sheet",
  description: "Summarise a sheet from its columns, their types and how much of each is filled.",
  arguments: [{ name: "sheet_id", description: "type:doc_id; defaults to the sheet in the URL", required: false }],
};

/** The sheet a call names. A key opens one sheet, and an argument is not a way
 * around the path check the middleware already made: naming another one is
 * refused here rather than answered with the sheet creator's authority. */
const mcpSheetId = (c: Context, args: Record<string, unknown>): string => {
  const sheet_id = typeof args.sheet_id === "string" ? args.sheet_id : c.req.param("id") ?? "";
  const key_sheet = c.get("key_sheet");
  if (key_sheet && sheet_id !== key_sheet) {
    bad(403, `This key opens ${key_sheet} and nothing else.`, {
      Received: sheet_id || "no sheet at all",
      Expected: key_sheet,
      Source: `the ${API_KEY_HEADER} request header, which names the one sheet it is for`,
      Fix: `name ${key_sheet}, or call this with the Authorization header of an account that can reach the other`,
    });
  }
  return sheet_id;
};

/** The sheets a caller may name: their library under a token, and the one sheet
 * a key opens under a key. list_sheets and resources/list are the same list. */
const mcpSheets = async (c: Context): Promise<
  { sheet_id: string; type: string; doc_id: string; name: string | null; tags: string[] | null; created_at: Date }[]
> => {
  const key_sheet = c.get("key_sheet");
  return await sql`
    select s.sheet_id, s.type, s.doc_id, s.name, s.tags, s.created_at
    from sheet_usr su
    inner join sheet s using (sheet_id)
    where su.usr_id = ${c.get("usr_id")}
      ${key_sheet ? sql`and s.sheet_id = ${key_sheet}` : sql``}
    order by s.created_at
  `;
};

const mcpTools: Record<string, McpTool> = {
  read_sheet: {
    description: "Read a sheet's columns and rows.",
    inputSchema: {
      type: "object",
      properties: {
        sheet_id: { type: "string", description: "type:doc_id; defaults to the sheet in the URL" },
        limit: { type: "integer" },
        offset: { type: "integer" },
      },
    },
    handler: async (c, args) => {
      const qs: Record<string, string> = {};
      if (args.limit !== undefined) qs.limit = String(args.limit);
      if (args.offset !== undefined) qs.offset = String(args.offset);
      const { data, count, offset } = await sheet(c, mcpSheetId(c, args), qs);
      const [cols, ...rows] = data;
      return { cols: Object.values(cols), rows, count, offset };
    },
  },
  query_sheet: {
    description: "Run SQL (AlaSQL dialect; reference sheets as @type:doc_id).",
    inputSchema: {
      type: "object",
      required: ["code"],
      properties: {
        code: { type: "string" },
      },
    },
    handler: async (c, args) => {
      if (typeof args.code !== "string") {
        bad(400, `query_sheet has nothing to run.`, {
          Expected: `a "code" string`,
          Received: show(args.code),
          Source: "the tool call's arguments",
          Fix: `pass {"code": "select 1"}`,
        });
      }
      // A ref is not a way around the one sheet a key opens either. Refused on
      // the text, before the load, where the answer would be the creator's.
      assertKeyRefs(c, scanRefs(args.code).ids);
      const { data, count } = await querify(c, { lang: "sql", code: args.code, args: [] });
      const [cols, ...rows] = data;
      return { cols: Object.values(cols), rows, count };
    },
  },
  list_sheets: {
    description: "List the sheets in the caller's library.",
    inputSchema: { type: "object", properties: {} },
    handler: async (c) => ({ sheets: [...await mcpSheets(c)] }),
  },
  write_cells: {
    description:
      "Write cells in a table sheet you own or edit. row is a 0-based data-row index; row equal to the current row count appends one new row.",
    inputSchema: {
      type: "object",
      required: ["cells"],
      properties: {
        sheet_id: { type: "string", description: "type:doc_id; defaults to the sheet in the URL" },
        cells: {
          type: "array",
          items: {
            type: "object",
            required: ["row", "col", "value"],
            properties: {
              row: { type: "integer", minimum: 0 },
              col: { type: "string", description: "column name, as read_sheet lists it" },
              value: {
                description: `must match the column type: number for ${
                  [...(NUMERIC_TYPES as string[]), "money:EUR and the other codes"].join("/")
                }, boolean for bool, string otherwise`,
              },
            },
          },
        },
      },
    },
    handler: async (c, args) => {
      assertKeyWrites(c, "the write_cells tool");
      const sheet_id = mcpSheetId(c, args);
      const [type, doc_id] = sheet_id.split(":");
      if (type !== "table") {
        bad(400, `Only a table sheet has cells to write.`, {
          Expected: "a table sheet",
          Received: sheet_id,
          Source: "the type prefix on that sheet id",
          Fix: "point write_cells at a table: sheet, or edit the query behind a computed one",
        });
      }
      await assertSheetEditor(c, sheet_id, "write cells in");
      if (!Array.isArray(args.cells) || !args.cells.length) {
        bad(400, `write_cells has nothing to write.`, {
          Expected: `a non-empty "cells" array`,
          Received: show(args.cells ?? null),
          Source: "the tool call's arguments",
          Fix: `pass {"cells": [{"row": 0, "col": "name", "value": "x"}]}`,
        });
      }
      const hand = await automerge.find<{ type: string; data: Table }>(doc_id as AnyDocumentId).catch(() => {
        bad(404, `Sheet ${sheet_id} has a row but no document.`, {
          Expected: "an automerge document",
          Received: "none",
          Source: `doc_id ${doc_id}`,
          Fix: "list the sheets you can reach with the list_sheets tool",
        });
      });
      const doc = hand.doc();
      if (!doc?.data) {
        bad(500, `That document holds no rows at all.`, {
          Expected: `a data array on sheet ${sheet_id}`,
          Received: "nothing",
          Source: `the automerge document ${doc_id}`,
          Fix: "re-create the sheet; the document is corrupt",
        });
      }
      const [colsRow, ...rows] = doc.data;
      if (!colsRow) {
        bad(500, `That document has rows under no columns.`, {
          Expected: `a column row at data[0] of sheet ${sheet_id}`,
          Received: "nothing",
          Source: `the automerge document ${doc_id}`,
          Fix: "add a column before writing cells",
        });
      }
      const cols = Object.values(colsRow);
      // Called for its refusal alone: a name two columns hold addresses no cell.
      named(sheet_id, cols, []);
      const names = cols.map((x) => x.name);
      // Validate every cell before mutating anything: no partial writes.
      const writes: { rowIndex: number; key: string | number; value: unknown }[] = [];
      for (const [i, cell] of args.cells.entries()) {
        if (!cell || typeof cell !== "object" || Array.isArray(cell)) {
          bad(400, `That is not a cell.`, {
            Expected: `an object: {"row": 0, "col": "name", "value": "x"}`,
            Received: show(cell),
            Source: `cells[${i}] of this tool call`,
            Fix: "send each cell as an object with row, col and value",
          });
        }
        const { row, col, value } = cell as { row: unknown; col: unknown; value: unknown };
        const target = cols.find((x) => x.name === col);
        if (!target) {
          // nearest() in src/sql.mjs is an edit distance: it costs col.length times the length of each name, and
          // it blocks every other request while it runs. 256 caps col's share of that cost. A longer col gets no
          // suggestion.
          const hit = typeof col === "string" && col.length <= 256 ? nearest(col, names) : undefined;
          bad(400, `That sheet has no column of that name.`, {
            Received: show(col),
            Expected: names.length
              ? `one of its column names, spelled exactly: ${names.slice(0, NAMES_MAX).map(show).join(", ")}${
                names.length > NAMES_MAX ? `, and ${names.length - NAMES_MAX} more` : ""
              }`
              : "a column name, and this sheet has no columns",
            "Did you mean": hit === undefined ? undefined : show(hit),
            Source: `cells[${i}] of this tool call`,
            Fix: "send a name exactly as the read_sheet tool lists it under cols",
          });
        }
        if (typeof row !== "number" || !Number.isInteger(row) || row < 0 || row > rows.length) {
          bad(400, `That row is outside the sheet.`, {
            Expected:
              `a whole number from 0 to ${rows.length}, since the sheet has ${rows.length} rows and row ${rows.length} appends one`,
            Received: show(row),
            Source: `cells[${i}] of this tool call`,
            Fix: "read the sheet first, then write within its row count",
          });
        }
        if (typeof target.type !== "string") {
          bad(400, `That column does not hold a scalar.`, {
            Expected: "a column of a scalar type",
            Received: `column ${target.name}, which has a structured type`,
            Source: `cells[${i}] of this tool call`,
            Fix: "write_cells only writes scalar columns; edit a structured column in the page",
          });
        }
        const t = target.type;
        const picks = multiOptions(t);
        const mismatched = picks
          ? !Array.isArray(value) && value !== null
          : numericType(t)
          ? typeof value !== "number" || (t === "int" && !Number.isInteger(value))
          : t === "bool"
          ? typeof value !== "boolean"
          : t === "json"
          ? value === undefined
          : typeof value !== "string";
        if (mismatched) {
          bad(400, `That value does not match the column it is written to.`, {
            Expected: `${t}, which column ${target.name} declares`,
            Received: show(value),
            Source: `cells[${i}] of this tool call, row ${row}`,
            Fix: `send a ${t}, or change the column's type first`,
          });
        }
        if (picks) {
          try {
            checkColumnTypes(sheet_id, [target], [{ [target.name]: value }]);
          } catch (err) {
            throw new HTTPException(400, { message: reason(err) });
          }
        }
        writes.push({ rowIndex: row, key: target.key, value });
      }
      if (cols.some((col) => col.check !== undefined)) {
        // The rows as they will stand, keyed by name; the rows a write names are the touched ones.
        const stand = rows.map((r) => Object.fromEntries(cols.map((col) => [col.name, (r as Row)[col.key]])));
        if (writes.some((w) => w.rowIndex === rows.length)) stand.push({});
        for (const w of writes) stand[w.rowIndex][cols.find((col) => col.key === w.key)!.name] = w.value;
        try {
          checkConstraints(sheet_id, cols, stand, [...new Set(writes.map((w) => w.rowIndex))]);
        } catch (err) {
          throw new HTTPException(400, { message: reason(err) });
        }
      }
      const appends = writes.some((w) => w.rowIndex === rows.length);
      if (appends) assertRoom(sheet_id, rows.length, 1);
      spend(
        sheet_id,
        "writes",
        1,
        new TextEncoder().encode(JSON.stringify(args.cells)).byteLength,
        "send more cells per call, and fewer calls",
      );
      hand.change((doc) => {
        if (appends) doc.data.push({});
        for (const { rowIndex, key, value } of writes) doc.data[rowIndex + 1][key] = value;
      });
      return { written: writes.length, rows: rows.length + (appends ? 1 : 0) };
    },
  },
};

app.post("/mcp/:id", async (c) => {
  const msg: {
    jsonrpc?: string;
    id?: unknown;
    method?: string;
    params?: { name?: string; arguments?: Record<string, unknown>; protocolVersion?: string; uri?: unknown };
  } = await c.req.json().catch(() => {
    bad(400, `That is not a request this endpoint can read.`, {
      Expected: "a JSON body",
      Received: "something that would not parse",
      Source: "the request body",
      Fix: "post JSON-RPC 2.0 with Content-Type: application/json",
    });
  });
  if (msg?.jsonrpc !== "2.0") {
    bad(400, `That is not JSON-RPC 2.0.`, {
      Expected: `"2.0"`,
      Received: show(msg?.jsonrpc),
      Source: `the "jsonrpc" field of the request body`,
      Fix: `send {"jsonrpc": "2.0", "id": 1, "method": "tools/list"}`,
    });
  }
  if (msg.id === undefined) return c.body(null, 202);
  const rpc = (result: unknown) => c.json({ jsonrpc: "2.0", id: msg.id, result });
  const rpcErr = (code: number, message: string) => c.json({ jsonrpc: "2.0", id: msg.id, error: { code, message } });
  switch (msg.method) {
    case "initialize":
      return rpc({
        protocolVersion: ["2025-06-18", "2025-03-26"].includes(msg.params?.protocolVersion ?? "")
          ? msg.params?.protocolVersion
          : "2025-06-18",
        capabilities: { tools: {}, resources: {}, prompts: {} },
        serverInfo: { name: "scrapsheets", version: "0" },
      });
    case "ping":
      return rpc({});
    case "tools/list":
      return rpc({
        tools: Object.entries(mcpTools).map(([name, tool]) => ({
          name,
          description: tool.description,
          inputSchema: tool.inputSchema,
        })),
      });
    case "tools/call": {
      const tool = mcpTools[msg.params?.name ?? ""];
      if (!tool)
        return rpcErr(-32602, `Unknown tool: ${msg.params?.name}. Available: ${Object.keys(mcpTools).join(", ")}`);
      c.set("via", "mcp");
      const takesSheet = "sheet_id" in (tool.inputSchema.properties as object);
      let out: unknown;
      try {
        // Such a tool opens no sheet of its own, and its call is recorded on the one in the url.
        if (!takesSheet) await assertSheetAccess(c, c.req.param("id"));
        out = await tool.handler(c, msg.params?.arguments ?? {});
      } catch (err) {
        if (!(err instanceof HTTPException)) console.error(`mcp tools/call ${msg.params?.name}:`, err);
        return rpc({
          content: [{ type: "text", text: err instanceof HTTPException ? err.message : String(err) }],
          isError: true,
        });
      }
      // Outside the try: a tool that ran is not an error because its row did
      // not land, and a row that cannot land is a 500 like everywhere else.
      // On the sheet the call named, which is the one its owner watches.
      const target = takesSheet ? mcpSheetId(c, msg.params?.arguments ?? {}) : c.req.param("id");
      await record(target, c.get("usr_id"), `mcp ${msg.params?.name}`, "mcp");
      return rpc({ content: [{ type: "text", text: JSON.stringify(out) }], structuredContent: out, isError: false });
    }
    // One resource per sheet the caller may list, and reading one is the csv
    // export of it: same access, same pagination, same renderer, same budget.
    // sheet.name is nullable, so a sheet nobody has named is listed under its
    // id, which is what the library strip shows for one too.
    case "resources/list":
      return rpc({
        resources: (await mcpSheets(c)).map((s) => ({
          uri: `${MCP_RESOURCE}${s.sheet_id}`,
          name: String(s.name ?? s.sheet_id),
          description: `The ${s.type} sheet ${s.sheet_id}, as CSV.`,
          mimeType: "text/csv",
        })),
      });
    case "resources/read": {
      const uri = msg.params?.uri;
      // The only refusal here that is not a bad(): a uri this server does not
      // name is a protocol mistake and has no route to blame.
      if (typeof uri !== "string" || !uri.startsWith(MCP_RESOURCE) || !uri.slice(MCP_RESOURCE.length)) {
        return rpcErr(
          -32002,
          explain(`That is not a resource this server holds.`, {
            Received: show(uri),
            Expected: `${MCP_RESOURCE}<sheet id>, the way resources/list spells them`,
            Source: `the "uri" field of the request params`,
            Fix: "call resources/list and read one of the uris it answers with",
          }),
        );
      }
      c.set("via", "mcp");
      const sheet_id = mcpSheetId(c, { sheet_id: uri.slice(MCP_RESOURCE.length) });
      const { data } = await sheet(c, sheet_id, MCP_WHOLE_SHEET);
      const [colsRow, ...rows] = data;
      if (!colsRow) {
        bad(400, `That sheet has no columns to read.`, {
          Expected: `sheet ${sheet_id} to have a column row`,
          Received: "a document with no rows at all",
          Source: "data[0] of the automerge document",
          Fix: "add a column to the sheet, then read the resource again",
        });
      }
      await record(sheet_id, c.get("usr_id"), `mcp ${msg.method}`, "mcp");
      return rpc({
        contents: [{
          uri,
          mimeType: "text/csv",
          // EXPORTS is typed for the formats that answer bytes; csv is a text
          // renderer and always has been.
          text: EXPORTS.csv.render(sheet_id, Object.values(colsRow) as Col[], rows) as string,
        }],
      });
    }
    case "prompts/list":
      return rpc({ prompts: [MCP_PROMPT] });
    case "prompts/get": {
      if (msg.params?.name !== MCP_PROMPT.name)
        return rpcErr(-32602, `Unknown prompt: ${msg.params?.name}. Available: ${MCP_PROMPT.name}`);
      c.set("via", "mcp");
      const sheet_id = mcpSheetId(c, msg.params?.arguments ?? {});
      const { data } = await sheet(c, sheet_id, MCP_WHOLE_SHEET);
      const [colsRow, ...rows] = data;
      const cols = Object.values(colsRow ?? {}) as Col[];
      const byName = named(sheet_id, cols, rows);
      // describeRows is what `describe @ref` answers with, so the prompt and
      // the statement cannot describe one sheet two ways -- a document with no
      // column row lands there too and is refused by name rather than described
      // as empty. Its refusal is an explain() block already: re-wrapping it
      // would replace a message about the sheet with one about the request.
      const described = ((): Record<string, unknown>[] => {
        try {
          return describeRows(sheet_id, cols, byName);
        } catch (err) {
          throw new HTTPException(400, { message: reason(err) });
        }
      })();
      // A prompt is a read of the sheet like any other door into it, and a read
      // that left no row is a read its owner never sees.
      await record(sheet_id, c.get("usr_id"), `mcp ${msg.method}`, "mcp");
      return rpc({
        description: MCP_PROMPT.description,
        messages: [{
          role: "user",
          content: {
            type: "text",
            text: [
              `Sheet ${sheet_id} holds ${rows.length} rows in these columns:`,
              ...described.map((col) => `- ${String(col.column)} (${String(col.type)}), ${String(col.nulls)} blank`),
              "",
              "Summarise what this sheet holds and what it is for, in a short paragraph.",
            ].join("\n"),
          },
        }],
      });
    }
    default:
      return rpcErr(-32601, `Method not found: ${msg.method}`);
  }
});
app.all("/mcp/:id", (c) => c.body(null, 405, { Allow: "POST" }));

if (import.meta.main) {
  let grading = false;
  const regrade = () => {
    if (grading) return;
    grading = true;
    const at = Date.now();
    status().then((grades) => keepGrades(grades, at), (err) => console.error("status:", err)).finally(() =>
      grading = false
    );
  };
  regrade();
  setInterval(regrade, GRADE_MS);
}

// On SIGTERM deno serve stops listening and then waits for the event loop, which the timers here never let empty, so
// systemd killed it 90 s later. Every loaded document is saved first: a change reaches storage up to 100 ms late.
if (import.meta.main) {
  Deno.addSignalListener("SIGTERM", () => {
    setTimeout(() => {
      console.error(
        "Expected the documents to be saved within 3 s of SIGTERM, received no answer from storage. " +
          "Source: automerge.flush(). Fix: check the disk that holds data/automerge.",
      );
      Deno.exit(1);
    }, 3_000);
    const loaded = Object.values(automerge.handles).filter((hand) => hand.isReady()).map((hand) => hand.documentId);
    Promise.all([automerge.flush(loaded), errorLogged()]).then(() => Deno.exit(0), (err) => {
      console.error("SIGTERM: the documents were not saved:", err);
      Deno.exit(1);
    });
  });
}

export default app;
