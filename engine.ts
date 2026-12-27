// Runs one query. main.ts starts this file with no permission and ends it after its one answer, so what a query leaves
// behind dies with it.
import ala from "alasql";
import { applyWindows, explain, nearest, register, timed } from "./src/sql.mjs";

type Rows = Record<string, unknown>[];
export type Plan = {
  sql: string;
  windows: { fn: string; alias: string; args: string[] }[];
  qualify: string | null;
  limit: number | null;
  offset: number;
};
type Result = { columns: { columnid: string }[]; data: Rows };
export type Ask = { plan: Plan; docs: Record<string, Rows>; loaded: number; profiled: boolean };
export type Answer = { result: Result; stages: Record<string, unknown>[] } | {
  failed: "engine" | "windows";
  why: string;
};

ala.options.modifier = "RECORDSET";
register(ala);

// The page resolves @sheet refs the same way (src/index.html), so both engines run byte-identical SQL.
ala.from.SHEET = (id: unknown, _opts: unknown, cb: unknown, idx: unknown, query: unknown) => {
  const [docs] = (query as { params: Ask["docs"][] }).params, rows = docs[id as string];
  if (!rows) {
    const hit = nearest(String(id), Object.keys(docs));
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
    return { failed: at, why: err instanceof Error ? err.message : String(err) };
  }
};

const port = self as unknown as { onmessage: (e: MessageEvent<Ask>) => void; postMessage: (a: Answer) => void };
port.onmessage = async ({ data }) => {
  const reply = await answer(data);
  // The answer is copied next, so the rows it came from go first.
  for (const id in data.docs) delete data.docs[id];
  try {
    port.postMessage(reply);
  } catch (err) {
    // A cell that cannot be copied, such as a function.
    port.postMessage({ failed: "engine", why: err instanceof Error ? err.message : String(err) });
  }
};
