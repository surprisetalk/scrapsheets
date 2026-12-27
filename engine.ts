// The process that runs queries. main.ts starts it with no permission and no environment, and gives it this text as its
// program. It reads frames, 4 bytes of length and then node:v8's structured clone: first the two libraries, and then one
// query after another. It writes one frame for each query, and ends when its input does.
import { deserialize, serialize } from "node:v8";
import { Script } from "node:vm";
import { Buffer } from "node:buffer";

type Rows = Record<string, unknown>[];
export type Plan = {
  sql: string;
  windows: { fn: string; alias: string; args: string[] }[];
  qualify: string | null;
  limit: number | null;
  offset: number;
};
type Result = { columns: { columnid: string }[]; data: Rows };
export type Libraries = { alasql: string; sql: string; cache?: Uint8Array };
export type Ask = { plan: Plan; docs: Record<string, Rows>; loaded: number; profiled: boolean };
export type Answer = { result: Result; stages: Record<string, unknown>[] } | {
  failed: "engine" | "windows";
  why: string;
};

const input = Deno.stdin.readable.getReader();
let held = new Uint8Array(0);
const take = async (size: number) => {
  const chunks = [held];
  let have = held.length;
  while (have < size) {
    const { value, done } = await input.read();
    if (done) Deno.exit(0);
    chunks.push(value);
    have += value.length;
  }
  const all = new Uint8Array(have);
  let at = 0;
  for (const chunk of chunks) {
    all.set(chunk, at);
    at += chunk.length;
  }
  held = all.slice(size);
  return all.subarray(0, size);
};
const receive = async () => {
  const head = await take(4);
  return deserialize(await take(new DataView(head.buffer, head.byteOffset).getUint32(0)));
};
const send = (answer: Answer | Uint8Array) => {
  const body = serialize(answer), head = new Uint8Array(4);
  new DataView(head.buffer).setUint32(0, body.length);
  for (const part of [head, body]) for (let at = 0; at < part.length;) at += Deno.stdout.writeSync(part.subarray(at));
};

const { alasql, sql, cache }: Libraries = await receive();
const { applyWindows, explain, nearest, register, timed } = await import(
  URL.createObjectURL(new Blob([sql], { type: "text/javascript" }))
);
// V8 spends 0.15 s to compile AlaSQL, and caches a script but not a module.
const script = new Script(alasql, { cachedData: cache && Buffer.from(cache) });
const ala = script.runInThisContext();
ala.options.modifier = "RECORDSET";
register(ala);
if (!cache) {
  // The first engine warms up, sends what V8 compiled, and never sees a query.
  ala("select a, count(*) as n from ? where a > 0 group by a order by a", [[{ a: 1 }]]);
  send(new Uint8Array(script.createCachedData()));
  Deno.exit(0);
}

// The page resolves @sheet refs the same way (src/index.html), so both engines run byte-identical SQL.
ala.from.SHEET = (id: string, _opts: unknown, cb: unknown, idx: unknown, query: { params: Ask["docs"][] }) => {
  const [docs] = query.params, rows = docs[id];
  if (!rows) {
    const hit = nearest(id, Object.keys(docs));
    throw new Error(explain(`I could not load the sheet "@${id}".`, {
      "Did you mean": hit ? `@${hit}` : undefined,
      Loaded: hit ? undefined : Object.keys(docs).join(", ") || "(no @sheet is referenced)",
      Source: "the @sheet refs in this query",
      Fix: hit ? `write @${hit} instead` : "reference the sheet as @type:doc_id so it loads before the query runs",
    }));
  }
  return typeof cb === "function" ? cb(rows, idx, query) : rows;
};

const count = (r: Result) => r.data.length;
const why = (err: unknown) => err instanceof Error ? err.message : String(err);
const answer = async ({ plan, docs, loaded, profiled }: Ask): Promise<Answer> => {
  const stages = profiled ? [] : undefined;
  let at: "engine" | "windows" = "engine";
  try {
    let result: Result = await timed(stages, at, loaded, () => ala(plan.sql, [docs]), count);
    if (plan.windows.length) {
      at = "windows";
      const run = (q: string, params: unknown[]) => (ala(q, params) as Result).data;
      result = await timed(stages, at, count(result), () => applyWindows(result, plan, run), count);
    }
    return { result, stages: stages ?? [] };
  } catch (err) {
    return { failed: at, why: why(err) };
  }
};

for (;;) {
  const reply = await answer(await receive());
  try {
    send(reply);
  } catch (err) {
    // A cell that cannot be copied, such as a function.
    send({ failed: "engine", why: why(err) });
  }
}
