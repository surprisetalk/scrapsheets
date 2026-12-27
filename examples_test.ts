// Every bundled example, run through both engines.
//
// The server and the page both run `src/alasql.mjs`, which `deno task vendor`
// builds from `npm:alasql`. The bundle must answer as the package does. They are two separate engine
// instances, and `src/sql.mjs` is the one module that teaches both of them the
// same UDFs and the same rewrite passes. The promise the project makes is that
// a query means the same thing in either place, so this replays every bundled
// sheet through both and compares the answers row for row.
//
// What this does not cover is the glue in
// `src/index.html` — `runSql`, the ports, the render — which is why the pass
// order below is kept deliberately identical to the one that file documents.
import { assert, assertEquals, assertThrows } from "@std/assert";
import server from "alasql";
import page from "./src/alasql.mjs";
import { DATASETS, EXAMPLES } from "./src/examples.mjs";
import { sheets } from "./src/page.mjs";
import {
  AGGREGATES,
  applyWindows,
  chartSql,
  checkColumnTypes,
  checkResultColumns,
  cohortSql,
  describeRef,
  describeRows,
  KMEANS_DIMS,
  kmeansSql,
  knownType,
  MAX_EXTREMES,
  MAX_JOIN_ROWS,
  namesIn,
  NUMERIC_TYPES,
  planQuery,
  register,
  rewriteExtremes,
  rewriteUnpivot,
  rfmSql,
  scanRefs,
  selectTypes,
  toRecords,
} from "./src/sql.mjs";

type Row = Record<string, unknown>;
type Engine = {
  (sql: string, params?: unknown[]): { columns: { columnid: string }[]; data: Row[] };
  options: { modifier: string };
  from: Record<string, unknown>;
  fn: Record<string, (...args: unknown[]) => unknown>;
};

// Both engines are set up the way their own host sets them up: RECORDSET so the
// column list comes back beside the rows, then register(), then a SHEET
// from-function reading the request-scoped params.
const engines: [string, Engine][] = [["server", server as Engine], ["page", page as Engine]];
for (const [, engine] of engines) {
  engine.options.modifier = "RECORDSET";
  register(engine);
}

// Installed per replay rather than once at import: page_test.ts builds its own
// SHEET over the same vendored engine, and whichever module happened to load
// last would otherwise win.
const serveSheets = (engine: Engine) => {
  engine.from.SHEET = (id: string, _opts: unknown, cb: unknown, idx: unknown, query: unknown) => {
    const rows = ((query as { params?: Record<string, Row[]>[] })?.params?.[0] ?? {})[id];
    if (!rows) throw new Error(`I could not load the sheet "@${id}".`);
    return cb ? (cb as (r: Row[], i: unknown, q: unknown) => Row[])(rows, idx, query) : rows;
  };
};

const cols = (id: string) =>
  Object.values(
    (DATASETS as { doc_id: string; doc: { data: Row[] } }[]).find((d) => `table:${d.doc_id}` === id)!.doc.data[0],
  );

// The same order both engines run: refs, cells, pivot, unpivot, windows, then
// the result-column check. Anything that diverges here is a bug in one of them.
const replay = (engine: Engine) => {
  serveSheets(engine);
  const loaded: Record<string, Row[]> = {};
  for (const { doc_id, doc } of DATASETS as { doc_id: string; doc: { data: Row[] } }[]) {
    const [cols_, ...rows] = doc.data;
    const id = `table:${doc_id}`;
    loaded[id] = rows.map((row) =>
      Object.fromEntries((Object.values(cols_) as { name: string; key: string }[]).map((c) => [c.name, row[c.key]]))
    );
    // Every bundled column declares a type the engine knows, checked before the
    // pass below refuses one for the same reason.
    for (const c of Object.values(cols_) as { name: string; type: string }[]) {
      assert(
        knownType(c.type),
        `${id}.${c.name} declares the type "${c.type}", which COLUMN_TYPES in src/sql.mjs does not list`,
      );
    }
    checkColumnTypes(id, Object.values(cols_), loaded[id]);
    // checkColumnTypes is the one coercion there is, so this is what it
    // promises: a numeric column holds numbers and nulls, never a blank that
    // sums as a zero and never a string that concatenates.
    for (const c of Object.values(cols_) as { name: string; type: string }[]) {
      if (!NUMERIC_TYPES.includes(c.type)) continue;
      for (const row of loaded[id]) {
        const v = row[c.name];
        assert(
          v === null || typeof v === "number",
          `${id}.${c.name} is ${c.type} but still holds ${JSON.stringify(v)} after the load`,
        );
      }
    }
  }

  const byId = EXAMPLES as unknown as Record<string, { doc: { type: string; data: [{ code: string }] } }>;
  const ran = new Set<string>();
  const run = (id: string, depth = 0): Row[] => {
    if (loaded[id]) return loaded[id];
    assert(depth <= 8, `${id}: @query refs nest deeper than 8`);
    const ex = byId[id];
    assert(ex, `${id} is referenced but not bundled`);
    assertEquals(ex.doc.type, "query", `${id} is referenced as a query`);
    const { code } = ex.doc.data[0];
    for (const ref of code.match(/@query:[A-Za-z0-9_-]+/g) ?? []) run(ref.slice(1), depth + 1);

    const described = describeRef(code);
    let rows: Row[];
    if (described) rows = describeRows(described, cols(described), loaded[described]) as Row[];
    else {
      const { sql, ids, cells } = scanRefs(code);
      const colsOf = Object.fromEntries(
        Object.entries(loaded).map(([ref, rows_]) => [ref, Object.keys(rows_[0] ?? {}).map((name) => ({ name }))]),
      );
      // The passes in the one order both hosts run them, guards included: a
      // demo that trips MAX_JOIN_ROWS is a demo to rewrite as two sheets.
      const plan = planQuery(sql, cells, loaded, colsOf);
      let out = engine(plan.sql, [loaded]);
      if (plan.windows.length)
        out = applyWindows(out, plan, (q: string, params: unknown[]) => engine(q, params).data);
      rows = out.data;
      // A window column that came back empty means the pass silently missed it.
      // A lifted one is dropped from the result, so it has nothing to say.
      for (const w of plan.windows as { alias: string }[]) {
        if (w.alias.startsWith("__")) continue;
        assert(
          rows.some((r) => r[w.alias] !== null && r[w.alias] !== undefined),
          `${id}: the window column "${w.alias}" is empty in every row`,
        );
      }
      // AlaSQL answers a column name it does not have with undefined in every
      // row, so a typo in a bundled example reads as a sheet full of blanks
      // rather than as an error. This is the pass that says so.
      checkResultColumns(
        out.columns,
        rows,
        Object.values(loaded).flatMap((rows_) => Object.keys(rows_[0] ?? {})),
        code,
      );
      // A result column's type is a claim about its values, and both engines
      // make the same claim off the same text. A wrong entry in SELECT_TYPES
      // reads as a num column full of strings, here rather than in a chart.
      // Typed against the sheets this query names, which is the map the server
      // builds -- flattening all of them instead types a `district` column by
      // whichever of the two sheets holding one loaded last.
      const typeOf: Record<string, string> = {};
      const ambiguous = new Set<string>();
      for (const ref of ids) {
        if (ref.startsWith("table:")) {
          for (const c of cols(ref) as { name: string; type: string }[]) {
            if (typeOf[c.name] && typeOf[c.name] !== c.type) ambiguous.add(c.name);
            typeOf[c.name] = c.type;
          }
        }
      }
      for (const [name, type] of Object.entries(selectTypes(code, typeOf) as Record<string, string>)) {
        // us-states.region is an enum and fema-regions.region is an int, and
        // query:state-crosswalk joins both: a map keyed by name alone cannot
        // tell them apart, and neither can the server's. Naming which sheet a
        // qualified column belongs to needs the from clause, which is a bigger
        // change than this one; until then an ambiguous name has no promise to
        // check.
        if (ambiguous.has(name)) continue;
        for (const row of rows) {
          const v = row[name];
          if (v === null || v === undefined) continue;
          const want = NUMERIC_TYPES.includes(type) ? "number" : type === "text" ? "string" : typeof v;
          assertEquals(typeof v, want, `${id}: "${name}" is typed ${type} but holds ${JSON.stringify(v)}`);
        }
      }
    }
    assert(rows.length > 0, `${id} returned no rows`);
    ran.add(id);
    loaded[id] = rows;
    return rows;
  };

  for (const [id, ex] of Object.entries(byId)) if (ex.doc.type === "query") run(id);

  // Every chart reads a sheet that exists and plots columns it has, and every
  // dashboard tile names a sheet somebody bundled. A chart that only fails when
  // it is opened is a broken storefront too.
  for (const [id, ex] of Object.entries(byId)) {
    const doc = ex.doc.data[0] as unknown as {
      source: string;
      kind: string | undefined;
      x: string;
      y: string;
      y2: string | undefined;
      series: string | undefined;
      annotations: { at: string; label: string }[] | undefined;
      tiles: string[];
    };
    if (ex.doc.type === "chart") {
      const source = run(doc.source.slice(1));
      // The series column and the second y are read from the same sheet the
      // axes are, so they are checked with them; a chart that plots one thing
      // names neither.
      for (const axis of [doc.x, doc.y, ...(doc.series ? [doc.series] : []), ...(doc.y2 ? [doc.y2] : [])])
        assert(Object.hasOwn(source[0], axis), `${id} plots "${axis}", which ${doc.source} does not have`);
      // A mark is placed by parseDay in src/Main.elm and drawn nowhere at all
      // when it does not read as one, so a bundled chart with an undated mark is
      // a feature that silently does nothing.
      for (const mark of doc.annotations ?? []) {
        assert(/^\d{4}-\d{2}-\d{2}/.test(mark.at), `${id} marks "${mark.at}", which is not a day`);
        assert(mark.label !== "", `${id} draws a mark on ${mark.at} with no label`);
        const days = source.map((row) => String(row[doc.x]).slice(0, 10)).sort();
        assert(
          days[0] <= mark.at && mark.at <= days.at(-1)!,
          `${id} marks ${mark.at}, off its own axis of ${days[0]} to ${days.at(-1)}`,
        );
      }
      // The same SQL both engines build for a chart, so the drawn chart and the
      // exported CSV cannot disagree.
      assert(chartSql(doc).includes(doc.y), `${id} should plot ${doc.y}`);
      // And the statement itself is run, in whichever engine this pass is: a
      // chart is the one sheet whose query nobody wrote, so the only place it
      // is read is here.
      const { sql, cells } = scanRefs(chartSql(doc));
      const colsOf = Object.fromEntries(
        Object.entries(loaded).map(([ref, rows_]) => [ref, Object.keys(rows_[0] ?? {}).map((name) => ({ name }))]),
      );
      const drawn = engine(planQuery(sql, cells, loaded, colsOf).sql, [loaded]).data as Row[];
      assert(drawn.length > 0, `${id} draws no points`);
      // A chart that splits its rows carries the series on every point it
      // draws: chartPoints in src/Main.elm groups on that column, and a blank
      // one is the unnamed series a chart with nothing to split by draws, in
      // among the named ones.
      if (doc.series) {
        assert(
          drawn.every((row) => row.series !== null && row.series !== undefined && row.series !== ""),
          `${id} should name a series on every point`,
        );
      }
      // And one point per label per series: chartPoints reads the distinct x
      // labels, so two rows for one pair land on each other -- a line that
      // doubles back, a bar drawn twice in the same place. The fix is a group by
      // in the source query, never here.
      const seen = new Set<string>();
      for (const row of drawn) {
        const at = JSON.stringify([row.series, row.x]);
        assert(!seen.has(at), `${id} draws two points at ${at}; group its source by the pair it plots`);
        seen.add(at);
      }
      // A box answers five numbers per x rather than a y, and chartBoxes in
      // src/Main.elm drops a row missing any of them -- so a box whose source
      // cannot be aggregated draws nothing rather than a short picture.
      if (doc.kind === "box") {
        for (const row of drawn) {
          for (const name of ["lo", "q1", "med", "q3", "hi"])
            assert(typeof row[name] === "number", `${id} answers ${name} = ${JSON.stringify(row[name])}, not a number`);
          assert(
            (row.lo as number) <= (row.q1 as number) && (row.q1 as number) <= (row.med as number) &&
              (row.med as number) <= (row.q3 as number) && (row.q3 as number) <= (row.hi as number),
            `${id} answers a box at ${JSON.stringify(row.x)} whose five numbers are out of order`,
          );
        }
      }
    }
    if (ex.doc.type === "dashboard") {
      for (const tile of doc.tiles) assert(byId[tile.slice(1)], `${id} names the missing tile ${tile}`);
    }
  }

  return { loaded, ran };
};

Deno.test("every bundled example runs, in both engines, with the same answer", () => {
  const results = engines.map(([name, engine]) => [name, replay(engine)] as const);
  const queries = Object.values(EXAMPLES as Record<string, { doc: { type: string } }>)
    .filter((ex) => ex.doc.type === "query").length;

  const [[, first], [, second]] = results;
  assertEquals(first.ran.size, queries, "every bundled query should have run");
  assertEquals(second.ran.size, queries, "every bundled query should have run in the page engine too");

  // The parity that matters: the same sheet, the same rows, in both engines.
  // A UDF registered in one and not the other, or a vendored bundle built from a
  // different alasql, shows up here rather than in somebody's browser.
  for (const id of first.ran) {
    assertEquals(
      JSON.stringify(second.loaded[id]),
      JSON.stringify(first.loaded[id]),
      `${id} answers differently in the page engine than on the server`,
    );
  }

  // A lookup by range answers one row only when no two ranges share a value.
  const apart = (id: string, group: string, low: string, high: string, least: unknown, most: unknown) => {
    const ranges = Map.groupBy(first.loaded[id], (row) => group && row[group]);
    for (const [name, rows] of ranges) {
      const spans = rows.map((row) => [row[low] ?? least, row[high] ?? most] as [string, string]);
      spans.sort((a, b) => a[0] < b[0] ? -1 : 1);
      for (const [i, [lo, hi]] of spans.entries()) {
        assert(lo <= hi, `${id} ${name}: ${lo} to ${hi} runs backwards`);
        assert(i === 0 || spans[i - 1][1] < lo, `${id} ${name}: ${spans[i - 1]} and ${[lo, hi]} overlap`);
      }
    }
  };
  apart("table:zip-ranges", "", "zip_low", "zip_high", "000", "999");
  apart("table:hazard-scales", "scale", "low", "high", -Infinity, Infinity);
  // The prefixes that sit inside another state's block.
  const stateOf = (zip: string) =>
    first.loaded["table:zip-ranges"].filter((r) => r.zip_low! <= zip && zip <= r.zip_high!).map((r) => r.state);
  assertEquals(
    ["201", "733", "055", "885", "008", "009", "398", "005", "569"].map(stateOf).flat(),
    ["VA", "TX", "MA", "TX", "VI", "PR", "GA", "NY", "DC"],
  );
  const states = first.loaded["query:state-crosswalk"].map((row) => row.code);
  assertEquals(states.length, new Set(states).size, "query:state-crosswalk answers one row per state");
});

Deno.test("a comment, a string or a quoted name never hides the refs after it, in both engines", () => {
  const loaded: Record<string, Row[]> = { "table:t": [{ x: 1 }], "table:a--b": [{ x: 1 }], "table:u": [{ x: 1 }] };
  const colsOf = Object.fromEntries(Object.keys(loaded).map((id) => [id, [{ name: "x" }]]));
  for (
    const [code, ids, want] of [
      ["select x -- don't\n from @table:t", ["table:t"], { x: 1 }],
      ["select x -- don't\r from @table:t", ["table:t"], { x: 1 }],
      ["select x /* it's\n \"one */ from @table:t", ["table:t"], { x: 1 }],
      ["select x from @table:t -- not @table:u", ["table:t"], { x: 1 }],
      ["select x /* not @table:u */ from @table:t", ["table:t"], { x: 1 }],
      [`select "it's" as a, x from @table:t`, ["table:t"], { a: "it's", x: 1 }],
      [`select "it's" as a, sum(x) over (order by x) as s from @table:t`, ["table:t"], { a: "it's", s: 1 }],
      [`select "\\" as a, x from @table:t`, ["table:t"], { a: "\\", x: 1 }],
      [`select 'it\\'s' as a, x from @table:t`, ["table:t"], { a: "it's", x: 1 }],
      ["select 'it''s @table:u' as a, x from @table:t", ["table:t"], { a: "it's @table:u", x: 1 }],
      [`select "@table:u" as a, x from @table:t`, ["table:t"], { a: "@table:u", x: 1 }],
      ["select x as `a--b` from @table:t", ["table:t"], { "a--b": 1 }],
      ["select '-- /* ' as a, x from @table:t", ["table:t"], { a: "-- /* ", x: 1 }],
      [`select 1 as [5"], x from @table:t`, ["table:t"], { '5"': 1, x: 1 }],
      ["select 1 as [a--b], x from @table:t", ["table:t"], { "a--b": 1, x: 1 }],
      ['select 1 as `5"`, x from @table:t', ["table:t"], { '5"': 1, x: 1 }],
      // An id may hold two dashes, and they start no comment.
      ["select a.x from @table:a--b a join @table:u u on u.x = a.x", ["table:a--b", "table:u"], { x: 1 }],
      // An array is code between brackets, so a string in it hides nothing after it.
      [`select ARRAY["it's", 'b]'] as a, x from @table:t`, ["table:t"], { a: ["it's", "b]"], x: 1 }],
      ["select ARRAY[@table:u.x] as a, x from @table:t", ["table:u", "table:t"], { a: [1], x: 1 }],
      ["select 5 - -1 as a, 6 / 2 * x as b from @table:t", ["table:t"], { a: 6, b: 3 }],
    ] as [string, string[], Row][]
  ) {
    const scanned = scanRefs(code);
    assertEquals(scanned.ids, ids, `the refs of ${code}`);
    for (const [name, engine] of engines) {
      serveSheets(engine);
      const plan = planQuery(scanned.sql, scanned.cells, loaded, colsOf);
      const out = applyWindows(engine(plan.sql, [loaded]), plan, (q: string, params: unknown[]) => engine(q, params));
      assertEquals(out.data, [want], `${name}: ${code}`);
    }
  }
  // A codex filter may hold the two dashes too.
  assertEquals(scanRefs("select x from @codex-db:k3/orders?sku.eq.A--1 where x > 0"), {
    sql: "select x from SHEET('codex-db:k3/orders?sku.eq.A--1') where x > 0",
    ids: ["codex-db:k3/orders?sku.eq.A--1"],
    cells: [],
  });
  // What the engine cannot read as a comment or a name is code, and its refs are named.
  for (const code of ["select x /* from @table:t", "select [x from @table:t", "select `x from @table:t"])
    assertEquals(scanRefs(code).ids, ["table:t"], code);
});

Deno.test("a query is one select of data, and no text in it reaches the engine as code", () => {
  const world = globalThis as unknown as { ran?: number };
  const run = "globalThis.ran=1";
  for (const [name, engine] of engines) {
    serveSheets(engine);
    const ask = (code: string) => engine(code, [[{ x: "a", o: { b: [{ c: 7 }] } }]]) as { data: Row[] };
    for (
      const code of [
        `select \`\`${run}\`\` as k`,
        `select (1)->constructor->constructor->\`call\`(1, '${run}')->\`call\`(1) as k`,
        "select x->toUpperCase() as k from ?",
        `select x from ? where x in ('"]+(${run})+["')`,
        `select x from ? where x in ('a', '"]+(${run})+["')`,
        `select {a:'"+(${run})+"'} as k`,
        `select x from ? order by "']+(${run})+['"`,
        `select [\\]+(${run})//] from ?`,
        `select x as [\\]+(${run})//] from ?`,
        `select cast(x as ["+(${run})+"]) as k from ?`,
        `create function f as \`\`function(){${run}}\`\``,
        "select new Date() as k",
        `select count(*) as k from ? group by [a\t(${run})]`,
        `select count(*) as k from ? group by rollup([a\t(${run})])`,
        `select count(*) as k from ? group by {a:'b\t(${run})\t'}`,
        // An aggregate is rewritten as the tree is read, and its call is read all the same.
        `select min(year([\\]+(${run})//])) as k from ?`,
        `select max(\`x"](1)+(${run})//\`(x)) as k from ?`,
        `select sum(abs(\`\`${run}\`\`)) as k from ?`,
        "select min(abs(x->toUpperCase())) as k from ?",
        "select x from ? group by x having max(len(x->toUpperCase())) > 0",
        "select extend(o, o) as k from ?",
        "select sum(len(x)), aggr(sum(len(x)) + 1) as k from ?",
        "select 1 as k; select 2 as k",
        "set @a = 1",
        "create table evil (a int)",
        "drop database alasql",
        "select x into evil from ?",
        "select * into json('evil') from ?",
        "select * from txt('deno.json')",
        "select * from json('deno.json')",
        "select * from 'deno.json'",
        "show tables",
        "source 'deno.json'",
        "with a as (select 1 as x) select x from a",
        `search ex(${run}) from ?`,
        "search return (x->toUpperCase() as k) from ?",
        `search / where(\`\`${run}\`\`) from ?`,
        "search / set(x = 2) from ?",
        "search / as @params return (x as k) from ?",
        "select x from ? where exists (search / as @leak return (x as k) from ?)",
      ]
    ) {
      let said: unknown;
      try {
        said = ask(code)?.data;
      } catch (err) {
        said = (err as Error).message;
      }
      assertEquals(world.ran, undefined, `${name} ran the text of: ${code}`);
      // The one spelling here that is only odd text answers no rows; every other is refused.
      if (code.includes(" in (")) assert(said instanceof Array || typeof said === "string", code);
      else assert(typeof said === "string", `${name} answered ${JSON.stringify(said)} to: ${code}`);
    }
    // A text may hold a tab, and a group by still reads it as text.
    for (const text of [`lower('a\t(${run})\t')`, `x + 'a\t(${run})\t'`, `replace(x, '\t', '')`]) {
      assertEquals(ask(`select count(*) as k from ? group by ${text}`).data, [{ k: 1 }], `${name}: ${text}`);
      assertEquals(world.ran, undefined, `${name} ran the text of: ${text}`);
    }
    assertEquals(ask(`select 'a\tb' as k from ?`).data, [{ k: "a\tb" }], name);
    // What one query named is gone before the next reads.
    assertEquals(ask("search / as @leak return (@leak->x as k) from ?").data, [{ k: "a" }], name);
    assertEquals(ask("select @leak as k").data, [{ k: undefined }], name);
    // A list of literals is one set, whatever is in it.
    for (const [list, kept] of [["1, null", [1]], ["-1, 'b'", [-1, "b"]], ["'\"]', 1", [1]]] as [string, unknown[]][]) {
      const rows = [[1, -1, "b", null].map((x) => ({ x }))];
      const got = (not: string) =>
        (engine(`select x from ? where x ${not} in (${list})`, rows) as { data: Row[] }).data.map(({ x }) => x);
      assertEquals([got(""), got("not")], [kept, [1, -1, "b"].filter((x) => !kept.includes(x))], `${name}: ${list}`);
    }
    const flags = [[true, false, null].map((x) => ({ x }))];
    const picked = (test: string) =>
      (engine(`select x from ? where ${test}`, flags) as { data: Row[] }).data.map(({ x }) => x);
    assertEquals([picked("x in (true, null)"), picked("x not in (true, null)")], [[true], [false]], name);
    assertEquals([picked("x in ()"), picked("x not in ()")], [[], [true, false, null]], name);
    assertThrows(
      () => planQuery("select x, 0 + row_number() over (order by x) as r from ?", [], {}, {}),
      Error,
      "window",
    );
    // An arrow reads what the data holds, and nothing the language put there.
    assertEquals(
      ask(
        "select o->b->0->c as c, o->('b')->length as n, o->constructor as k, x->0 as f, o->none->way as w, date(1)->toString as d from ?",
      )
        .data,
      [{ c: 7, n: 1, k: undefined, f: "a", w: undefined, d: undefined }],
      name,
    );
  }
});

Deno.test("every shop template runs in the page engine", () => {
  const { from, fn } = page as unknown as Record<"from" | "fn", Record<string, unknown>>;
  const had = [from.HTTP, fn.http];
  // Every key a template reads off a response answers one more of the same, a few levels down.
  const answer = (depth: number): unknown =>
    new Proxy({}, {
      get: (_, key) => typeof key === "string" && depth ? answer(depth - 1) : undefined,
      ownKeys: () => ["a"],
      getOwnPropertyDescriptor: () => ({
        value: depth ? answer(depth - 1) : "a",
        configurable: true,
        enumerable: true,
      }),
    });
  from.HTTP = () => answer(4);
  fn.http = () => ({ res: "text" });
  try {
    const codes = [...Deno.readTextFileSync("examples.sql").matchAll(/"code"\s*:\s*"((?:[^"\\]|\\[^])*)"/g)]
      .map(([, code]) => code.replaceAll("\n", "").replace(/\\(.)/g, (_, ch) => ch === "n" ? "\n" : ch));
    assert(codes.length >= 20, `examples.sql holds ${codes.length} templates`);
    for (const code of codes) {
      const { sql, cells } = scanRefs(code);
      assert(Array.isArray((page(planQuery(sql, cells, {}, {}).sql) as { data: unknown }).data), code);
    }
  } finally {
    [from.HTTP, fn.http] = had;
  }
});

Deno.test("series() is charged to the join it sits in, before the engine runs", () => {
  const long = "series('2000-01-01','2200-01-01')";
  const loaded: Record<string, Row[]> = { "table:t": Array.from({ length: 200 }, (_, x) => ({ x })) };
  const plan = (code: string) => {
    const { sql, cells } = scanRefs(code);
    return planQuery(sql, cells, loaded, { "table:t": [{ name: "x" }] });
  };
  const days = (Date.UTC(2200, 0, 1) - Date.UTC(2000, 0, 1)) / 86400000 + 1;
  const said = assertThrows(() => plan(`select count(*) as n from ${long} a, ${long} b`), Error).message;
  for (
    const part of [
      `${days ** 2} pairs to walk: ${long} (${days}) × ${long} (${days})`,
      `${MAX_JOIN_ROWS} pairs`,
      "the sheets and series() joined in this query",
      "Fix",
    ]
  ) { assert(said.includes(part), said); }
  // Ends the guard cannot read are charged as the longest series() there is.
  for (
    const spelled of [
      "series('2000-01-01','2200-01-01'||'')",
      "series('2000-01-01', now() || '')",
      'series("2000-01-01", "2200-01-01"||"")',
      "series('2000-01-01', date_add('day', 1 + 1, now()))",
      "series('2000-01-01', date_add('day', 1, date_trunc('month', now())))",
      "series('2000-01-01', date_add('day', 1, 'Jan 1, 2200'))",
      // AlaSQL's own function of that name, which takes other arguments.
      "series('2000-01-01', DATE_ADD('2000-01-01', 9000000000000, now()))",
      "[series](1, 6311433600000)",
      "`series`(1, 6311433600000)",
      "series /* ' */ (1, 6311433600000)",
    ]
  ) {
    const from = `${spelled} a, ${spelled} b`;
    for (const s of ["", `"it's" as s, `, ...(spelled.includes("'") ? [] : [`'\\' as s, `])]) {
      const code = `select ${s}count(*) as n from ${from}`;
      assert(assertThrows(() => plan(code), Error, "joins more rows").message.includes("(100000)"), code);
    }
  }
  assertThrows(() => plan(`select count(*) as n from @table:t t, ${long} a`), Error, "@table:t (200) × series(");
  plan("select count(*) as n from @table:t t, series('2026-01-01','2026-12-31') a");
  // The arms of a union each walk their own from clause, so they add. A quoted name is not the word.
  const decades =
    "select date from series('2010-01-01','2019-12-31') union all select date from series('2020-01-01','2029-12-31')";
  for (const [name, engine] of engines) {
    serveSheets(engine);
    assertEquals(engine(plan(decades).sql, [loaded]).data.length, 7305, `${name}: two calendars, one after the other`);
  }
  const wide = "select a.x from @table:t a, series('2000-01-01','2100-01-01') b";
  assertThrows(() => plan(`${wide} union all ${wide}`), Error, "joins more rows");
  // Every other set operator compares each pair, and an empty arm hides none of the rest.
  const years = "select date from series('2000-01-01','2010-01-01')", none = "series('2001-01-01','2000-01-01')";
  for (const op of ["union", "except", "intersect"])
    assertThrows(() => plan(`${years} ${op} ${years}`), Error, "joins more rows");
  assertThrows(
    () => plan(`select 1 as n from ${none} z union select 1 as n from ${long} a, ${long} b`),
    Error,
    "joins more",
  );
  assertThrows(
    () => engines[0][1](plan(`select count(*) as n from ${long} \`a/*\` union all select \`*/c\`, ${long} b`).sql),
    Error,
  );
  assertThrows(() => plan(`${decades} union all select a.date from ${long} a, ${long} b`), Error, "joins more rows");
  assertThrows(
    () => plan(`select count(*) as n from ${long} \`union select\`, ${long} b`),
    Error,
    "joins more rows",
  );
  for (const [name, engine] of engines)
    assertThrows(() => engine("select count(*) as n from range(1, 10) a"), Error, "range()", name);
  plan(`select count(*) as n from @table:t t, @table:t u, (select count(*) as k from ${long} a) m`);
  // A calendar up to today is charged the days it walks, however its ends spell today.
  for (
    const [from, to] of [
      ...["now()", "NOW ( )", "[now]()", "`now`()", "getdate()", "curdate()", "CURRENT_DATE", "current_timestamp"]
        .map((now) => ["'2026-01-01'", now]),
      ["'2026-01-01'", "date_trunc('month', now())"],
      ["date_trunc('YEAR', '2026-05-05')", "[date_add]('day', +7, now())"],
      ["date_add('month', -12, now())", "now()"],
      ['date_add("week", - 1.5, "2026-03-01")', "date_add('month', 1, '2026-01-31')"],
    ]
  ) {
    const code = `select count(*) as n from @table:t t, series(${from}, ${to}) a`;
    const walks = engines.map(([, engine]) => {
      serveSheets(engine);
      return engine(plan(code).sql, [loaded]).data[0].n as number;
    });
    assert(walks[0] > 0 && walks[0] % 200 === 0 && walks[0] === walks[1], `${code} walked ${walks}`);
    // The same series against itself until it is over the cap says what it was charged, which is what it walked.
    const many = Array.from({ length: 12 }, (_, i) => `series(${from}, ${to}) a${i}`).join(", ");
    const charged = Number(
      assertThrows(() => plan(`select count(*) as n from ${many}`), Error).message.match(/ \((\d+)\)/)![1],
    );
    assert(Math.abs(charged - walks[0] / 200) <= 1, `${code} walked ${walks[0] / 200} days, charged ${charged}`);
  }
  for (const end of ["now()", "date_add('year', 1, now())", "date_trunc('month', now())"]) {
    const said = assertThrows(
      () => plan(`select count(*) as n from @table:t t, series('1800-01-01', ${end}) a`),
      Error,
    );
    assert(said.message.includes("joins more rows") && !said.message.includes("(100000)"), said.message);
  }
  plan("select 'series(1, 2) a, series(1, 2) b' as s, x from @table:t where x = 'series(1, 2)'");
});

Deno.test("a window reads its rows in proportion to them, ties and running frames included", () => {
  const n = 2000;
  const { windows, ...plan } = planQuery(
    `select row_number() over (order by k) as a, dense_rank() over (order by x) as b, ntile(4) over (order by k) as c,
            sum(x) over (order by x) as d, avg(x) over (order by x) as e, count(x) over (order by x) as f,
            min(x) over (order by x) as g, max(x) over (order by x) as h, stddev(x) over (order by k) as i,
            max(x) over () as j
     from SHEET('table:t')`,
    [],
    {},
    {},
  );
  type Lifted = {
    hidden: { args: string[]; order: string[] };
    alias: string;
    args: string[];
    order: { expr: string }[];
  };
  for (const w of windows as Lifted[]) {
    let reads = 0;
    const source = Array.from({ length: n }, (_, x) => ({ x, k: 1 }) as Record<string, number>);
    const data = source.map((row) => {
      const cell = (expr: string) => ({ get: () => (reads++, row[expr]), enumerable: true, configurable: true });
      return Object.defineProperties({}, {
        ...Object.fromEntries(w.args.map((expr, i) => [w.hidden.args[i], cell(expr)])),
        ...Object.fromEntries(w.order.map(({ expr }, i) => [w.hidden.order[i], cell(expr)])),
      }) as Row;
    });
    applyWindows({ columns: [], data }, { ...plan, windows: [w] }, () => []);
    assert(reads < 100 * n, `${w.alias} read ${reads} cells over ${n} rows`);
    const last = { a: n, b: n, c: 4, d: n * (n - 1) / 2, e: (n - 1) / 2, f: n, g: 0, h: n - 1, j: n - 1 }[w.alias];
    if (last !== undefined) assertEquals(data[n - 1][w.alias], last, w.alias);
    if (["d", "e", "i"].includes(w.alias)) {
      const dates = source.map(() =>
        Object.fromEntries([...w.hidden.args, ...w.hidden.order].map((key) => [key, "2026-01-01T00:00:00.000Z"]))
      ) as Row[];
      assertThrows(
        () => applyWindows({ columns: [], data: dates }, { ...plan, windows: [w] }, () => []),
        Error,
        "date('1970-01-01')",
        w.alias,
      );
    }
  }
});

Deno.test("a chart plots a column AlaSQL will not parse bare, in both engines", () => {
  // `total`, `store` and `class` are keywords, and no bundled chart names one,
  // so the brackets chartSql puts round every column it splices are checked
  // here rather than by the replay above -- in both engines, because a chart is
  // drawn from the page's statement and exported from the server's.
  const loaded: Record<string, Row[]> = {
    "table:keyword-chart": [{ total: "a", class: 2, store: 5 }, { total: "b", class: 4, store: 6 }],
  };
  const colsOf = { "table:keyword-chart": ["total", "class", "store"].map((name) => ({ name })) };
  type Settings = { source: string; kind: string; x: string; y: string; series?: string };
  const drawn = (doc: Settings) => {
    const { sql, cells } = scanRefs(chartSql(doc));
    return engines.map(([, engine]) => {
      serveSheets(engine);
      return JSON.stringify(engine(planQuery(sql, cells, loaded, colsOf).sql, [loaded]).data as Row[]);
    });
  };
  for (
    const [doc, expected] of [
      [
        { source: "@table:keyword-chart", kind: "line", x: "total", y: "class", series: "store" },
        `[{"x":"a","y":2,"series":5},{"x":"b","y":4,"series":6}]`,
      ],
      // The box branch is the other shape: it splices the same two names into
      // aggregates, a blank filter and a group by, where every other kind
      // splices them into the select list alone.
      [
        { source: "@table:keyword-chart", kind: "box", x: "total", y: "class" },
        `[{"x":"a","lo":2,"q1":2,"med":2,"q3":2,"hi":2},{"x":"b","lo":4,"q1":4,"med":4,"q3":4,"hi":4}]`,
      ],
    ] as [Settings, string][]
  ) {
    const [onServer, inPage] = drawn(doc);
    assertEquals(onServer, expected, `a ${doc.kind} chart over a keyword column draws the wrong rows`);
    assertEquals(inPage, onServer, `a ${doc.kind} chart over a keyword column draws differently in the page engine`);
  }
});

Deno.test("a cohort table answers what the bundled one was written by hand to answer", () => {
  // `cohortSql` runs once, when the palette makes the sheet, so this is the only
  // place its statement is read. What is compared is the rows and never the
  // text: the whitespace in a generated statement is a promise to nobody.
  const dataset = (DATASETS as { doc_id: string; doc: { data: Row[] } }[]).find((d) => d.doc_id === "orders")!;
  const [cols_, ...rows] = dataset.doc.data;
  const orders = rows.map((row) =>
    Object.fromEntries((Object.values(cols_) as { name: string; key: string }[]).map((c) => [c.name, row[c.key]]))
  );
  checkColumnTypes("table:orders", Object.values(cols_), orders);
  const loaded: Record<string, Row[]> = { "table:orders": orders };
  const colsOf = { "table:orders": Object.keys(orders[0]).map((name) => ({ name })) };
  const answer = (engine: Engine, code: string) => {
    serveSheets(engine);
    const { sql, cells } = scanRefs(code);
    return engine(planQuery(sql, cells, loaded, colsOf).sql, [loaded]).data as Row[];
  };
  const byHand =
    (EXAMPLES as unknown as Record<string, { doc: { data: { code: string }[] } }>)["query:cohort-retention"]
      .doc.data[0].code;
  const written = cohortSql({
    source: "@table:orders",
    date: "ordered_on",
    key: "customer_id",
    value: "revenue",
    grain: "month",
  });
  for (const [name, engine] of engines) {
    const want = answer(engine, byHand);
    const got = answer(engine, written);
    // The two name their counts differently -- the bundled one says `customers`
    // where a generalised table says `active` -- so the columns they share are
    // the cohort, the period and the money, and those are compared row for row.
    const shared = Object.keys(want[0]).filter((col) => Object.hasOwn(got[0], col));
    assertEquals([...shared].sort(), ["cohort", "month_no", "revenue"], `${name}: the two share other columns now`);
    assertEquals(
      got.map((row) => shared.map((col) => row[col])),
      want.map((row) => shared.map((col) => row[col])),
      `${name}: the written cohort table answers different rows from the bundled one`,
    );
  }
});

Deno.test("a cohort table groups by a column AlaSQL will not parse bare, in both engines", () => {
  // Every name a cohort table splices goes through the same `chartIdent` a
  // chart's axes do, and it splices them into a join, a group by and two
  // aggregates -- more places than any chart does.
  const loaded: Record<string, Row[]> = {
    "table:keyword-cohort": [
      { store: "a", class: "2024-01-03", total: 5 },
      { store: "a", class: "2024-02-03", total: 7 },
      { store: "b", class: "2024-02-05", total: 9 },
    ],
  };
  const colsOf = { "table:keyword-cohort": ["store", "class", "total"].map((name) => ({ name })) };
  const drawn = (code: string) =>
    engines.map(([, engine]) => {
      serveSheets(engine);
      const { sql, cells } = scanRefs(code);
      return JSON.stringify(engine(planQuery(sql, cells, loaded, colsOf).sql, [loaded]).data as Row[]);
    });
  const settings = { source: "@table:keyword-cohort", date: "class", key: "store", grain: "month" };
  for (
    const [code, expected] of [
      [
        cohortSql({ ...settings, value: "total" }),
        `[{"cohort":"2024-01","month_no":0,"active":1,"total":5,"total_per_active":5},` +
        `{"cohort":"2024-01","month_no":1,"active":1,"total":7,"total_per_active":7},` +
        `{"cohort":"2024-02","month_no":0,"active":1,"total":9,"total_per_active":9}]`,
      ],
      // No value column is the count-only table: the keys that came back, and
      // nothing about what they were worth.
      [
        cohortSql(settings),
        `[{"cohort":"2024-01","month_no":0,"active":1},{"cohort":"2024-01","month_no":1,"active":1},` +
        `{"cohort":"2024-02","month_no":0,"active":1}]`,
      ],
    ]
  ) {
    const [onServer, inPage] = drawn(code);
    assertEquals(onServer, expected, `a cohort table over a keyword column answers the wrong rows`);
    assertEquals(inPage, onServer, `a cohort table over a keyword column answers differently in the page engine`);
  }
});

Deno.test("a cohort table refuses every field it cannot build from, by name", () => {
  const ok = { source: "@table:orders", date: "ordered_on", key: "customer_id", value: "revenue", grain: "month" };
  for (
    const [settings, said] of [
      [{ ...ok, source: "@chart:spend" }, "A cohort table reads one table or query sheet."],
      [{ ...ok, grain: "monthly" }, "That is not a period to group a cohort by."],
      [{ ...ok, date: 7 }, "A cohort table's date column has to be a column name."],
      [{ ...ok, key: "" }, "A cohort table's key column has to be a column name."],
      [{ ...ok, value: 3 }, "A cohort table's value column has to be a column name."],
      // A column that shares a name with one this statement generates for
      // itself is refused on no engine -- both answer rows, and the rows are
      // wrong: a key named `cohort` joins against the truncated first date and
      // matches nothing, so the table is empty; one named `month_no` overwrites
      // the period number; and a value summed off the key or the date column is
      // text AlaSQL drops, so that field is missing from every row. None of
      // them reads as a mistake anywhere downstream.
      [{ ...ok, key: "cohort" }, "A cohort table's key column has to be a column it does not already name."],
      [{ ...ok, key: "month_no" }, "A cohort table's key column has to be a column it does not already name."],
      [{ ...ok, value: "customer_id" }, "A cohort table's value column has to be a column it does not already name."],
      [{ ...ok, value: "ordered_on" }, "A cohort table's value column has to be a column it does not already name."],
      [{ ...ok, value: "cohort" }, "A cohort table's value column has to be a column it does not already name."],
      [{ ...ok, value: "active" }, "A cohort table's value column has to be a column it does not already name."],
      [{ ...ok, value: "month_no" }, "A cohort table's value column has to be a column it does not already name."],
    ] as unknown as [Parameters<typeof cohortSql>[0], string][]
  ) {
    assertThrows(() => cohortSql(settings), Error, said);
  }
  // And the "did you mean" a near miss earns, since a grain is a word somebody
  // types rather than a column they pick.
  assertThrows(() => cohortSql({ ...ok, grain: "monthly" }), Error, "month");
});

// The first statement anything writes with `ntile`, so this is where the two
// engines are held to one answer for it.
Deno.test("a score table answers the same scores in both engines, the best bucket highest", () => {
  const dataset = (DATASETS as { doc_id: string; doc: { data: Row[] } }[]).find((d) => d.doc_id === "orders")!;
  const [cols_, ...rows] = dataset.doc.data;
  const orders = rows.map((row) =>
    Object.fromEntries((Object.values(cols_) as { name: string; key: string }[]).map((c) => [c.name, row[c.key]]))
  );
  checkColumnTypes("table:orders", Object.values(cols_), orders);
  const loaded: Record<string, Row[]> = { "table:orders": orders };
  const colsOf = { "table:orders": Object.keys(orders[0]).map((name) => ({ name })) };
  const code = rfmSql({
    source: "@table:orders",
    date: "ordered_on",
    key: "customer_id",
    value: "revenue",
    buckets: 5,
  });
  const [onServer, inPage] = engines.map(([, engine]) => {
    serveSheets(engine);
    const { sql, cells } = scanRefs(code);
    const plan = planQuery(sql, cells, loaded, colsOf);
    return applyWindows(engine(plan.sql, [loaded]), plan, (q: string, params: unknown[]) => engine(q, params).data)
      .data as Row[];
  });
  assertEquals(inPage, onServer, "a score table answers differently in the page engine");
  assertEquals(onServer.length, new Set(orders.map((o) => o.customer_id)).size, "one row per customer");
  for (const [score, measure] of [["r", "last_seen"], ["f", "orders"], ["m", "revenue"]]) {
    // Ties split by row order, and the rows come back by key.
    const ranked = [...onServer].sort((a, b) =>
      a[measure] === b[measure]
        ? (a.customer_id as number) - (b.customer_id as number)
        : (a[measure] as number) < (b[measure] as number)
        ? -1
        : 1
    );
    const scores = ranked.map((row) => row[score] as number);
    assertEquals([scores[0], scores.at(-1)], [1, 5], `${score} runs from the worst bucket to the best`);
    assert(
      scores.every((s, i) => i === 0 || s >= scores[i - 1]),
      `${score} never falls as ${measure} rises, got ${scores.join(",")}`,
    );
  }
});

Deno.test("a score table keys, dates and sums columns AlaSQL will not parse bare, in both engines", () => {
  const loaded: Record<string, Row[]> = {
    "table:keyword-rfm": [
      { store: "a", class: "2024-01-03", total: 5 },
      { store: "a", class: "2024-02-03", total: 7 },
      { store: "b", class: "2024-02-05", total: 9 },
      { store: "c", class: "2024-01-05", total: 1 },
    ],
  };
  const colsOf = { "table:keyword-rfm": ["store", "class", "total"].map((name) => ({ name })) };
  const code = rfmSql({ source: "@table:keyword-rfm", date: "class", key: "store", value: "total", buckets: 2 });
  const [onServer, inPage] = engines.map(([, engine]) => {
    serveSheets(engine);
    const { sql, cells } = scanRefs(code);
    const plan = planQuery(sql, cells, loaded, colsOf);
    return JSON.stringify(
      applyWindows(engine(plan.sql, [loaded]), plan, (q: string, params: unknown[]) => engine(q, params).data).data,
    );
  });
  // b and c tie on one order each, and row order -- by key -- puts b first.
  assertEquals(
    onServer,
    `[{"store":"a","last_seen":"2024-02-03","orders":2,"total":12,"r":1,"f":2,"m":2},` +
      `{"store":"b","last_seen":"2024-02-05","orders":1,"total":9,"r":2,"f":1,"m":1},` +
      `{"store":"c","last_seen":"2024-01-05","orders":1,"total":1,"r":1,"f":1,"m":1}]`,
    "a score table over keyword columns answers the wrong rows",
  );
  assertEquals(inPage, onServer, "a score table over keyword columns answers differently in the page engine");
});

Deno.test("a score table refuses every field it cannot build from, by name", () => {
  const ok = { source: "@table:orders", date: "ordered_on", key: "customer_id", value: "revenue", buckets: 5 };
  const taken = (what: string) => `A score table's ${what} has to be a column it does not already name.`;
  for (
    const [settings, said] of [
      [{ ...ok, source: "@chart:spend" }, "A score table reads one table or query sheet."],
      [{ ...ok, buckets: 1 }, "A score table's buckets have to be a whole number from 2 to"],
      [{ ...ok, buckets: 101 }, "A score table's buckets have to be a whole number from 2 to"],
      [{ ...ok, buckets: 2.5 }, "A score table's buckets have to be a whole number from 2 to"],
      [{ ...ok, buckets: "5" }, "A score table's buckets have to be a whole number from 2 to"],
      [{ ...ok, date: 7 }, "A score table's date column has to be a column name."],
      [{ ...ok, key: "" }, "A score table's key column has to be a column name."],
      [{ ...ok, value: "" }, "A score table's value column has to be a column name."],
      [{ ...ok, date: "last_seen" }, taken("date column")],
      [{ ...ok, key: "r" }, taken("key column")],
      [{ ...ok, key: "ordered_on" }, taken("key column")],
      [{ ...ok, value: "orders" }, taken("value column")],
      [{ ...ok, value: "m" }, taken("value column")],
      [{ ...ok, value: "customer_id" }, taken("value column")],
      [{ ...ok, value: "ordered_on" }, taken("value column")],
    ] as unknown as [Parameters<typeof rfmSql>[0], string][]
  ) {
    assertThrows(() => rfmSql(settings), Error, said);
  }
});

Deno.test("a segment table answers the bundled airport regions, the same in both engines", () => {
  const dataset = (DATASETS as { doc_id: string; doc: { data: Row[] } }[]).find((d) => d.doc_id === "airports")!;
  const [cols_, ...rows] = dataset.doc.data;
  const airports = rows.map((row) =>
    Object.fromEntries((Object.values(cols_) as { name: string; key: string }[]).map((c) => [c.name, row[c.key]]))
  );
  const loaded: Record<string, Row[]> = { "table:airports": airports };
  const colsOf = { "table:airports": Object.keys(airports[0]).map((name) => ({ name })) };
  const answer = (engine: Engine, code: string) => {
    serveSheets(engine);
    const { sql, cells } = scanRefs(code);
    return engine(planQuery(sql, cells, loaded, colsOf).sql, [loaded]).data as Row[];
  };
  const byHand = (EXAMPLES as unknown as Record<string, { doc: { data: { code: string }[] } }>)["query:airport-regions"]
    .doc.data[0].code;
  const written = kmeansSql({ source: "@table:airports", key: "iata", columns: ["lat", "lon"], k: 3 });
  const answers = engines.map(([name, engine]) => {
    const got = answer(engine, written);
    assertEquals(Object.keys(got[0]), ["iata", "lat", "lon", "segment"], `${name}: a segment table's columns`);
    const want = new Map(answer(engine, byHand).map((row) => [row.iata, row.region]));
    assertEquals(got.length, want.size, `${name}: one row per airport`);
    for (const row of got)
      assertEquals(row.segment, want.get(row.iata), `${name}: ${row.iata} lands in another segment`);
    return got;
  });
  assertEquals(answers[1], answers[0], "a segment table answers differently in the page engine");
});

Deno.test("a segment table over more rows than the square root of the join cap answers in both engines", () => {
  const n = Math.floor(Math.sqrt(MAX_JOIN_ROWS)) + 1;
  const points = Array.from({ length: n }, (_, i) => ({ id: `p${i}`, x: i % 100, y: Math.floor(i / 100) }));
  const loaded: Record<string, Row[]> = { "table:points": points };
  const colsOf = { "table:points": ["id", "x", "y"].map((name) => ({ name })) };
  const written = kmeansSql({ source: "@table:points", key: "id", columns: ["x", "y"], k: 3 });
  const answers = engines.map(([name, engine]) => {
    serveSheets(engine);
    const { sql, cells } = scanRefs(written);
    const got = engine(planQuery(sql, cells, loaded, colsOf).sql, [loaded]).data as Row[];
    assertEquals(got.length, n, `${name}: one row per point`);
    assertEquals(new Set(got.map((row) => row.segment)), new Set([1, 2, 3]), `${name}: three segments`);
    return got;
  });
  assertEquals(answers[1], answers[0], "a segment table answers differently in the page engine");
});

Deno.test("AGGREGATES names every aggregate either engine knows", () => {
  const grammar = [...Deno.readTextFileSync("src/alasql.mjs").matchAll(/aggregatorid===?"([A-Z_]+)"/g)]
    .map((m) => m[1].toLowerCase())
    // REDUCE is the route to alasql.aggr, which the loop below reads by name.
    .filter((name) => name !== "reduce");
  assert(grammar.includes("sum"), "the grammar scan found no aggregators; AlaSQL's bundle changed shape");
  const registered = engines.flatMap(([, engine]) =>
    Object.keys((engine as unknown as { aggr: Record<string, unknown> }).aggr).map((name) => name.toLowerCase())
  );
  for (const name of new Set([...grammar, ...registered]))
    assert((AGGREGATES as string[]).includes(name), `AGGREGATES in src/sql.mjs is missing "${name}"`);
});

Deno.test("a segment table refuses every field it cannot build from, by name", () => {
  const ok = { source: "@table:airports", key: "iata", columns: ["lat", "lon"], k: 3 };
  const taken = (what: string) => `A segment table's ${what} has to be a column it does not already name.`;
  const clusters = "A segment table's k has to be a whole number from 2 to";
  const width = "A segment table clusters on 1 to";
  for (
    const [settings, said] of [
      [{ ...ok, source: "@chart:spend" }, "A segment table reads one table or query sheet."],
      [{ ...ok, k: 1 }, clusters],
      [{ ...ok, k: 21 }, clusters],
      [{ ...ok, k: 2.5 }, clusters],
      [{ ...ok, k: "3" }, clusters],
      [{ ...ok, columns: [] }, width],
      [{ ...ok, columns: "lat" }, width],
      [{ ...ok, columns: Array.from({ length: KMEANS_DIMS + 1 }, (_, i) => `x${i}`) }, width],
      [{ ...ok, key: "" }, "A segment table's key column has to be a column name."],
      [{ ...ok, columns: ["lat", 7] }, "A segment table's clustered column has to be a column name."],
      [{ ...ok, key: "segment" }, taken("key column")],
      [{ ...ok, columns: ["lat", "segment"] }, taken("clustered column")],
      [{ ...ok, columns: ["lat", "iata"] }, taken("clustered column")],
      [{ ...ok, columns: ["lat", "lat"] }, taken("clustered column")],
    ] as unknown as [Parameters<typeof kmeansSql>[0], string][]
  ) {
    assertThrows(() => kmeansSql(settings), Error, said);
  }
});

// cohortSql and chartSql share the one chartIdent(), given "cohort table" or
// "chart" as the noun rather than each writing its own checker -- so a chart's
// own refusals, over every field chartIdent and chartSql itself can refuse,
// still say "chart" and never leak the other caller's noun.
Deno.test("a chart refuses every field it cannot build from, by name", () => {
  const ok = { source: "@table:orders", kind: "line", x: "ordered_on", y: "revenue" };
  for (
    const [settings, said] of [
      [{ ...ok, source: "@nope:spend" }, "A chart reads one table or query sheet."],
      [{ ...ok, kind: "pie" }, "That is not a kind of chart."],
      [{ ...ok, x: 7 }, "A chart's x column has to be a column name."],
      [{ ...ok, y: "" }, "A chart's y column has to be a column name."],
      [{ ...ok, y2: 3 }, "A chart's second y column has to be a column name."],
      [{ ...ok, series: 3 }, "A chart's series column has to be a column name."],
      [{ ...ok, kind: "box", series: "region" }, "A box chart is already the spread of its rows"],
      [{ ...ok, kind: "box", y2: "margin" }, "A box chart is already the spread of its rows"],
    ] as unknown as [Parameters<typeof chartSql>[0], string][]
  ) {
    assertThrows(() => chartSql(settings), Error, said);
  }
  assertThrows(() => chartSql({ ...ok, kind: "lin" }), Error, "line");
});

Deno.test("a bracketed select item types the way the bare one does", () => {
  // chartSql quotes every column it names and main.ts types a chart's result
  // columns by reading that same select list back as text, so a pass that sees
  // only an unquoted name costs every chart its types.
  const known = { total: "usd", n: "int" };
  for (
    const [plain, quoted] of [
      ["select total as x from @table:t", "select [total] as x from @table:t"],
      ["select sum(total) as x from @table:t", "select sum([total]) as x from @table:t"],
      ["select avg(n) as x from @table:t", "select avg([n]) as x from @table:t"],
      ["select total, n from @table:t", "select [total], [n] from @table:t"],
    ]
  ) {
    assertEquals(selectTypes(quoted, known), selectTypes(plain, known), `${quoted} types differently from ${plain}`);
  }
  // And a type is really read, rather than two empty answers agreeing.
  const typed = (code: string) => (selectTypes(code, known) as Record<string, string>).x;
  assertEquals(typed("select [total] as x from @table:t"), "usd");
  assertEquals(typed("select avg([n]) as x from @table:t"), "num");
});

Deno.test("an unpivot names its two new columns the way it names the wide ones", () => {
  // The clause's ident pattern admits a bracketed name, which may hold anything
  // but a `]` -- and both of these are spliced back out inside brackets.
  const columnsOf = { "table:wide": [{ name: "team" }, { name: "q1" }, { name: "q2" }] };
  const wide = (spec: string) => `select * from SHEET('table:wide') unpivot (${spec})`;
  assertThrows(
    () => rewriteUnpivot(wide("[a b] for q in (q1, q2)"), columnsOf),
    Error,
    "value column takes a column name",
  );
  assertThrows(
    () => rewriteUnpivot(wide("n for [q-1] in (q1, q2)"), columnsOf),
    Error,
    "name column takes a column name",
  );
  assert(rewriteUnpivot(wide("[n] for [q] in (q1, q2)"), columnsOf).includes("'q1' as [q]"));
});

Deno.test("a query reads the same dates whatever zone its host is in, in both engines", async () => {
  // The zone belongs to the process, and other test files run in this one, so a child changes it.
  const child = `
    import server from "alasql";
    import page from "./src/alasql.mjs";
    import { planQuery, register } from "./src/sql.mjs";
    const out = [];
    for (const engine of [server, page]) register(engine);
    for (const zone of ["UTC", "America/New_York", "Europe/Berlin"]) {
      Deno.env.set("TZ", zone);
      for (const engine of [server, page]) {
        const ask = (sql) => engine(planQuery(sql, [], {}, {}).sql)[0];
        const hour = ask("select now() as n, getdate() as g, current_timestamp as c, curdate() as d, current_date as e");
        out.push([
          zone,
          new Date(2026, 0, 1).getTimezoneOffset(),
          ...JSON.parse(Deno.args[0]).map((sql) => ask(sql).v),
          ...[hour.n, hour.g, hour.c].map((v) => Math.abs(Date.parse(v) - Date.now()) < 60000),
          ...[hour.d, hour.e].map((v) => Date.now() - Date.parse(v) < 86460000 && Date.now() >= Date.parse(v)),
        ]);
      }
    }
    console.log(JSON.stringify(out));`;
  const wants: [string, unknown][] = [
    ["date_trunc('day', '2026-08-16 00:30:00')", "2026-08-16T00:00:00.000Z"],
    ["date_trunc('day', '2026-08-16T23:30:00.5')", "2026-08-16T00:00:00.000Z"],
    // An offset keeps its instant, and so does a zone's name.
    ["date_trunc('hour', '2026-08-16T00:30:00+05:00')", "2026-08-15T19:00:00.000Z"],
    ["date_trunc('hour', '2026-08-16 00:30:00-0500')", "2026-08-16T05:00:00.000Z"],
    ["date_trunc('hour', 'Sun, 16 Aug 2026 10:00:00 GMT')", "2026-08-16T10:00:00.000Z"],
    ["date_trunc('hour', '2026-08-16 10:00:00 EST')", "2026-08-16T15:00:00.000Z"],
    ["date_trunc('hour', '1/2/2026 10:00 PM')", "2026-01-02T22:00:00.000Z"],
    ["date_trunc('hour', '8/16/2026 10:00 AM -0500')", "2026-08-16T15:00:00.000Z"],
    ["date_trunc('hour', '2026-08-16 10:00 PM+02:00')", "2026-08-16T20:00:00.000Z"],
    ["date_trunc('hour', '2026-08-16 10:00 -5')", "2026-08-16T15:00:00.000Z"],
    ["fiscal_year('2026-10-01T00:00:00', 10)", 2027],
    ["year('2026-01-01')", 2026],
    ["year('1/1/2026')", 2026],
    ["month('2026-01-01T00:00:00Z')", 1],
    ["day('2026-01-01')", 1],
    ["dayofmonth('2026-01-01 23:30')", 1],
    ["dayofweek('2026-01-01')", 4],
    ["weekday('2026-01-01')", 4],
    ["hour('2026-08-16T00:30:00+05:00')", 19],
    ["minute('2026-08-16T00:30:00+05:45')", 45],
    ["second('2026-08-16 00:30:07')", 7],
    ["year(null)", null],
    ["date('2026-01-01 00:30:00')", "2026-01-01T00:30:00.000Z"],
    ["date('20260102')", "2026-01-02T00:00:00.000Z"],
    ["Date('2026-01-01')", "2026-01-01T00:00:00.000Z"],
    // As text a date is its ISO spelling, and it still subtracts.
    ["date('2026-01-01') || ''", "2026-01-01T00:00:00.000Z"],
    ["cast(date('2026-01-01') as string)", "2026-01-01T00:00:00.000Z"],
    ["dateadd(day, 1, date('2026-01-01')) || ''", "2026-01-02T00:00:00.000Z"],
    ["date('2026-01-03') - date('2026-01-01')", 172800000],
    ["DATE_ADD('2026-01-01 00:30:00', 1000)", "2026-01-01T00:30:01.000Z"],
    ["subdate('2026-01-01 00:30:00', 1000)", "2026-01-01T00:29:59.000Z"],
    ["dateadd(month, 1, '2026-03-01 00:30:00')", "2026-04-01T00:30:00.000Z"],
    ["dateadd(day, 1, '2026-03-01 00:30:00')", "2026-03-02T00:30:00.000Z"],
    ["datediff(hour, '2026-01-01', '2026-01-01 05:00:00')", 5],
    ["datediff(second, '1950-01-01', '2026-01-01')", 2398377600],
    ["datediff(millisecond, '2026-01-01', '2026-02-01')", 2678400000],
    ["datediff(month, '2026-02-01', '2026-03-01')", 1],
    ["datediff(month, '2026-01-01', '2026-01-31')", 0],
    ["datediff(month, '2026-01-31', '2026-02-28')", 1],
    ["datediff(month, '2026-03-15', '2026-01-16')", -1],
    ["datediff(month, '2026-01-15 09:00:00', '2026-02-15 08:00:00')", 0],
    ["datediff(quarter, '2025-11-30', '2026-02-28')", 1],
    ["datediff(year, '2024-02-29', '2025-02-28')", 1],
    ["datediff(year, '2000-01-01', '2099-12-31')", 99],
    ["datediff(YEAR, '2026-01-01', '2025-01-02')", 0],
    ["datediff(year, '0001-01-01', '2026-01-01')", 2025],
    ["date_trunc('year', '0050-06-15')", "0050-01-01T00:00:00.000Z"],
    ["date_trunc('week', '0050-06-15')", "0050-06-13T00:00:00.000Z"],
    ["iso_week('0050-01-05')", 1],
    ["dateadd(month, 1, '0050-01-31')", "0050-02-28T00:00:00.000Z"],
    ["cast('2026-01-01' as date)", "26.01.01"],
    ["cast('2026-01-01' as datetime)", "2026.01.01 00:00:00.000"],
    ["hour(cast('2026-01-01 07:00:00' as datetime))", 7],
    // The guard dates a series() the way the engine does: 0 days here, and the engine answers none.
    ["(select count(*) from series('2026-01-02 00:30:00', '2026-01-02T00:00:00Z'))", 0],
  ];
  const run = await new Deno.Command(Deno.execPath(), {
    args: ["eval", "--cached-only", child, JSON.stringify(wants.map(([sql]) => `select ${sql} as v`))],
  }).output();
  assert(run.success, new TextDecoder().decode(run.stderr));
  const rows = JSON.parse(new TextDecoder().decode(run.stdout)) as unknown[][];
  assertEquals(rows.map((row) => row[1]), [0, 0, 300, 300, -60, -60], "each zone took effect");
  for (const [zone, , ...got] of rows) {
    const named = got.map((v, i) => [wants[i]?.[0] ?? `clock ${i - wants.length}`, v]);
    assertEquals(named, [...wants, ...[0, 1, 2, 3, 4].map((i) => [`clock ${i}`, true])], String(zone));
  }
});

Deno.test("a where over two sheets reads a column inside a call, brackets, a sign or a case, in both engines", () => {
  const rows = () => [[{ i: 1, x: 5 }, { i: 2, x: 7 }, { i: null, x: null }], [{ i: 1, y: 5 }, { i: 2, y: 9 }]];
  for (const [name, engine] of engines) {
    for (
      const [where, want] of [
        ["a.i = b.i", [[1, 1], [2, 2]]],
        ["a.i = (b.i)", [[1, 1], [2, 2]]],
        ["(a.i) = b.i", [[1, 1], [2, 2]]],
        ["a.i = abs(b.i)", [[1, 1], [2, 2]]],
        ["a.i = -(-b.i) and b.i = 1", [[1, 1]]],
        ["a.i = case when b.i = 1 then 2 else 1 end", [[1, 2], [2, 1]]],
        ["a.i = cast(b.i as int)", [[1, 1], [2, 2]]],
        ["a.i = 3 - (b.i)", [[1, 2], [2, 1]]],
        ["a.x > 0 = (b.y - 5 > 0)", [[1, 2], [2, 2]]],
        ["a.i = (select max(1))", [[1, 1], [1, 2]]],
        ["a.i = 2 and b.y = 9", [[2, 2]]],
      ] as [string, number[][]][]
    ) {
      const got = (engine(`select a.i, b.i as j from ? a, ? b where ${where}`, rows()) as { data: Row[] }).data;
      assertEquals(got.map(({ i, j }) => [i, j]), want, `${name}: ${where}`);
    }
  }
});

Deno.test("a join never pairs two blank keys, and reads any word as a key, in both engines", () => {
  const rows = () => [
    [{ i: 1, k: "constructor" }, { i: null, k: "x" }, { i: 3, k: null }],
    [{ i: 1, k: "constructor" }, { i: null, k: "x" }, { i: 4, k: null }],
  ];
  const both = [1, 1], left = [[null, null], [3, null]], right = [[null, null], [null, 4]];
  for (const [name, engine] of engines) {
    for (
      const [from, want] of [
        ["? a join ? b on a.i = b.i", [both]],
        ["? a join ? b on a.i = (b.i)", [both]],
        ["? a join ? b on b.k = lower(a.k)", [both, [null, null]]],
        ["? a join ? b on a.i = b.i and a.k = b.k", [both]],
        ["? a, ? b where a.k = b.k", [both, [null, null]]],
        ["? a left join ? b on a.i = b.i", [both, ...left]],
        ["? a right join ? b on a.i = b.i", [both, ...right]],
        ["? a outer join ? b on a.i = b.i", [both, ...left, ...right]],
        ["? a join ? b using i", [both]],
        ["? a join ? b using i, k", [both]],
        ["? a left join ? b using i, k", [both, ...left]],
      ] as [string, (number | null)[][]][]
    ) {
      const got = (engine(`select a.i as l, b.i as r from ${from}`, rows()) as { data: Row[] }).data;
      assertEquals(got.map(({ l, r }) => [l ?? null, r ?? null]), want, `${name}: ${from}`);
    }
    const at = (ms: number, i: number) => ({ i, t: `2026-01-01T00:00:00.${ms}Z` });
    const instants = [[at(100, 1), at(900, 2)], [at(100, 1), at(900, 2)]];
    for (const on of ["a.t = b.t", "date(a.t) = b.t"]) {
      const got = (engine(`select a.i, b.i as j from ? a join ? b on ${on}`, instants) as { data: Row[] }).data;
      assertEquals(got, [{ i: 1, j: 1 }, { i: 2, j: 2 }], `${name}: ${on}`);
    }
    // The where of a left join reads the row after the join, not before it.
    const lone = "select a.i from ? a left join ? b on a.i = b.j and b.v > 0 where b.j is null = true";
    assertEquals(engine(lone, [[{ i: 1 }, { i: 2 }], [{ j: 1, v: 7 }]]).data, [{ i: 2 }], name);
    // AlaSQL answers wrong rows to each of these, so it is refused.
    for (
      const from of [
        "? a semi join ? b on a.i = b.i",
        "? a anti join ? b on a.i = b.i",
        "? a join ? b on a.i = b.i right join ? c on c.i = b.i",
        "? a join ? b on a.i = b.i outer join ? c on c.i = b.i",
        "? a, ? b right join ? c on c.i = b.i",
      ]
    ) {
      const three = [...rows(), [{ i: 9 }]];
      assertThrows(() => engine(`select a.i from ${from}`, three), Error, "A query cannot hold", `${name}: ${from}`);
    }
    // Two dates are equal when they are one instant, wherever they are compared, and an invalid one equals nothing.
    const day = (i: number, d: string) => ({ i, k: 1, d, t: `${d}T00:00:00.000Z` });
    const days = () => [[day(1, "2026-01-01"), day(2, "2026-01-02")], [day(1, "2026-01-01"), day(3, "2026-01-03")]];
    for (
      const [from, want] of [
        ["? a join ? b on date(a.d) = date(b.d) and a.k = b.k", [1]],
        ["? a, ? b where date(a.d) = date(b.d)", [1]],
        ["? a, ? b where a.t = b.t", [1]],
        ["? a, ? b where a.t = '2026-01-01T00:00:00.000Z' and b.i = 3", [1]],
        ["? a, ? b where date(a.d) <> date(b.d) and b.i = 1", [2]],
        ["? a, ? b where date(a.d) = date('2026-01-02') and b.i = 1", [2]],
        ["? a, ? b where a.t in (date(b.d), date('2026-01-02')) and b.i = 1", [1, 2]],
        ["? a where a.t in (select t from ? b)", [1]],
        ["? a where a.t not in (select t from ? b)", [2]],
        ["? a where a.t in (select b.t from ? b where b.k = a.k)", [1]],
        ["? a, ? b where dateadd(year, 999999, a.d) = dateadd(year, 999999, b.d)", []],
        ["? a join ? b on dateadd(year, 999999, a.d) = dateadd(year, 999999, b.d)", []],
      ] as [string, number[]][]
    ) {
      const got = (engine(`select a.i from ${from}`, days()) as { data: Row[] }).data;
      assertEquals(got.map(({ i }) => i), want, `${name}: ${from}`);
    }
    for (
      const [code, want] of [
        ["select i from ? where date(d) < (select max(date(d)) from ?)", [1]],
        ["select i from ? where t >= (select min(date(d)) from ?)", [1, 2]],
        ["select i from ? where date(d) between (select min(date(d)) from ?) and date('2026-01-01')", [1]],
        ["select i from ? where date(d) = (select max(date(d)) from ?)", [2]],
        ["select i from ? where date(d) > any (select date(d) from ?)", [2]],
        ["select i from ? where date(d) <= all (select date(d) from ?)", [1]],
        ["select i from ? where date(d) = any (select date(d) from ?)", [1, 2]],
        ["select i from ? where i in (2, dateadd(year, 999999, d))", [2]],
        ["select i from ? where i in (1, case when i = 1 then null else 2 end)", [1, 2]],
        ["select case date(d) when date('2026-01-02') then 2 else 0 end as i from ?", [0, 2]],
        ["select i from ? where nullif(date(d), date('2026-01-02')) is null = true", [2]],
        ["select i from ? where date(d) = any (date('2026-01-02'), date('2026-01-09'))", [2]],
        ["select i from ? where date(d) >= '2026-01-02T00:00:00.000Z'", [2]],
        ["select i from ? order by date(d) desc, i", [2, 1]],
        ["select i from ? order by dateadd(year, 999999, d), i", [1, 2]],
        ["select z - date('2026-01-01') as i from (select max(date(d)) as z from ?)", [86400000]],
        ["select max(z) - min(z) as i from (select date(d) as z from ?)", [86400000]],
        ["select min(case when i = 2 then 5 else date(d) end) as i from ?", [5]],
        ["select min(case when i = 1 then 5 else date(d) end) as i from ?", [5]],
      ] as [string, number[]][]
    ) {
      const got = (engine(code, [days()[0], days()[0]]) as { data: Row[] }).data;
      assertEquals(got.map(({ i }) => i), want, `${name}: ${code}`);
    }
    for (const [op, want] of [["union", [1, 2, 3]], ["except", [2]], ["intersect", [1]]] as [string, number[]][]) {
      const got = engine(`select date(d) as d from ? ${op} select date(d) as d from ?`, days()) as { data: Row[] };
      const dates = got.data.map(({ d }) => new Date(d as Date).toISOString().slice(0, 10)).sort();
      assertEquals(dates, want.map((n) => `2026-01-0${n}`), `${name}: ${op}`);
    }
    // A date and a number make no date and no text, and a year with a sign does not sort.
    for (const call of ["date(d) + 1", "1 + date(d)", "dateadd(year, 9000, d)", "date_add('year', -3000, d)"])
      assertThrows(() => engine(`select ${call} from ?`, days()), Error, "Expected:", `${name}: ${call}`);
    // A column of whole instants in two spellings has one least and one greatest.
    const mixed = ["2026-01-05T10:00:00Z", "2026-01-06T10:00:00.250Z", "2026-01-07T10:00:00Z"].map((s) => ({ s }));
    assertEquals(
      engine("select min(s) as v, max(s) as w from ?", [mixed]).data,
      [{ v: "2026-01-05T10:00:00.000Z", w: "2026-01-07T10:00:00.000Z" }],
      name,
    );
    // The greatest of a value and a blank is the value, in any order.
    for (const pair of ["date(d), n", "n, date(d)"]) {
      for (const fn of ["greatest", "least", "max", "min"]) {
        assertEquals(
          engine(`select ${fn}(${pair}) as v from ?`, [[{ d: "2026-01-01", n: null }]]).data,
          [{ v: "2026-01-01T00:00:00.000Z" }],
          `${name}: ${fn}(${pair})`,
        );
      }
    }
    assertEquals(engine("select i from ? where date(d) > now() or now() - date(d) < 0", [days()[0]]).data, [], name);
    // Between a date and a number there is no order.
    for (const test of ["date(d) > 5", "5 < date(d)", "date(d) between 0 and 5", "date(d) <= i"])
      assertThrows(() => engine(`select i from ? where ${test}`, [days()[0]]), Error, "date(ms)", `${name}: ${test}`);
    // A date is no number, and says so. Its milliseconds are a subtraction.
    for (
      const sum of [
        "date(d) / 1000",
        "2 * date(d)",
        "date(d) % 7",
        "-date(d)",
        "abs(date(d))",
        "round(date(d))",
        "Number(date(d))",
        "cast(date(d) as int)",
        "cast(date(d) as float)",
      ]
    ) {
      assertThrows(
        () => engine(`select ${sum} as v from ?`, [days()[0]]),
        Error,
        "date('1970-01-01')",
        `${name}: ${sum}`,
      );
    }
    assertEquals(
      engine("select (date(d) - date('1970-01-01')) / 1000 as v from ? where i = 1", [days()[0]]).data,
      [{ v: Date.UTC(2026, 0, 1) / 1000 }],
      name,
    );
    // AlaSQL marks each row of a right join that it matched, and the mark is no column.
    const marked = "select * from ? a right join ? b on a.k = b.k";
    assertEquals(
      engine(marked, [[{ i: 1, k: 1 }, { i: 2, k: 1 }], [{ j: 5, k: 1 }, { j: 6, k: 7 }]]).data,
      [{ i: 1, k: 1, j: 5 }, { i: 2, k: 1, j: 5 }, { j: 6, k: 7 }],
      name,
    );
    // A chain of using reads the column from the last sheet that has a cell.
    const merged = "select a.i, c.m from ? a left join ? b using k left join ? c using k";
    assertEquals(engine(merged, [[{ i: 1, k: 1 }], [{ j: 6, k: 7 }], [{ m: 8, k: 1 }]]).data, [{ i: 1, m: 8 }], name);
    const across = "select a.i, b.m, c.n from ? a join ? b using k join ? c using j";
    const spread = [[{ i: 1, k: 1, j: 9 }], [{ m: 2, k: 1 }], [{ n: 3, j: 9 }]];
    assertEquals(engine(across, spread).data, [{ i: 1, m: 2, n: 3 }], name);
    // A row the first join did not match has no key for the second.
    const chained = "select a.i, c.v from ? a left join ? b on a.i = b.i left join ? c on c.i = b.z";
    const got = (engine(chained, [[{ i: 1 }], [{ i: 2, z: 5 }], [{ v: "no key" }]]) as { data: Row[] }).data;
    assertEquals(got.map(({ v }) => v), [undefined], name);
  }
});

Deno.test("the page engine still needs min_text(), and still has the UDFs", () => {
  // min() answers undefined for a text, which is what checkResultColumns looks for when it points at min_text().
  for (const [name, engine] of engines) {
    assertEquals(
      JSON.stringify(engine("select min(c) as m from ?", [[{ c: "b" }, { c: "a" }]]).data),
      "[{}]",
      `${name}: min() of a text answers undefined`,
    );
    const row = engine(
      `select median(x) m, mode(x) mo, levenshtein('kitten','sitting') l,
              date_trunc('month','2026-08-16T12:00:00Z') d, percentile(array(x), 0.5) p,
              fiscal_year('2026-10-01',10) fy, fiscal_period('2026-10-01',10) fp,
              round(haversine_km(51.47, -0.45, 40.64, -73.78)) km,
              geohash(57.64911, 10.40744, 11) g, width_bucket(5, 0, 30, 6) b,
              min_text(c) lo, max_text(c) hi
       from (select 1 as x, 'b' as c union all select 3, 'a' union all select 3, 'c')`,
    ).data[0];
    assertEquals(row, {
      m: 3,
      mo: 3,
      l: 3,
      d: "2026-08-01T00:00:00.000Z",
      p: 3,
      fy: 2027,
      fp: 1,
      // LHR to JFK from the two-decimal coordinates table:airports ships. The
      // exact airport reference points give 5555 km; the rounding costs about 14.
      km: 5541,
      g: "u4pruydqqvj",
      b: 2,
      lo: "a",
      hi: "c",
    }, `${name}: src/sql.mjs should be registered on this engine`);
    // json_extract reads what the JSON holds, never what JavaScript puts on every value.
    assertEquals(
      engine(
        `select json_extract('{"a":1}', 'constructor.name') a, json_extract('[1]', 'map') b,
                json_extract('{"a":1}', 'valueOf[0]') c, json_extract('{"xs":[10,{"y":20}]}', '$.xs[1].y') d,
                json_extract('{"a":{"constructor":3}}', 'a.constructor') e, json_extract('[[1,2],[3]]', '$[1]') f,
                json_extract('[1,2]', '$[1]') g, json_extract('[[1,2],[3]]', '$[0][1]') h`,
      ).data,
      [{ a: null, b: null, c: null, d: 20, e: 3, f: [3], g: 2, h: 2 }],
      name,
    );
    for (const call of ["datediff(dd, '2026-01-01', '2026-03-01')", "dateadd(mm, 1, '2026-03-01')"])
      assertThrows(() => engine(`select ${call} as v`), Error, "unit received string", `${name}: ${call}`);
    // A month, a quarter or a year later is the same day, or the last one the month has.
    const later = engine(
      `select date_add('month', 1, '2026-01-31T09:30:00Z') m, date_add('month', -1, '2024-03-31') b,
              date_add('quarter', 1, '2026-11-30') q, date_add('year', 1, '2028-02-29') y,
              date_add('month', 1, '2026-02-28') k`,
    ).data[0];
    assertEquals(later, {
      m: "2026-02-28T09:30:00.000Z",
      b: "2024-02-29T00:00:00.000Z",
      q: "2027-02-28T00:00:00.000Z",
      y: "2029-02-28T00:00:00.000Z",
      k: "2026-03-28T00:00:00.000Z",
    }, `${name}: date_add() runs past the end of a short month`);
    // Every weekday to every weekday, up to three weeks apart, against a walk of the days between.
    const day = (n: number) => new Date(Date.UTC(2026, 7, 10 + n));
    for (let from = 0; from < 7; from++) {
      for (let days = 0; days <= 21; days++) {
        const walked = Array.from({ length: days }, (_, i) => day(from + i).getUTCDay()).filter((d) => d % 6 !== 0);
        const [a, b] = [day(from).toISOString(), day(from + days).toISOString()];
        assertEquals(engine.fn.business_days(a, b), walked.length, `${name}: business_days from ${a} to ${b}`);
        assertEquals(engine.fn.business_days(b, a), -walked.length || 0, `${name}: business_days from ${b} to ${a}`);
      }
    }
  }
  // A logistic fit is an iteration with no closed form, and no bundled example
  // runs one, so the two engines are held to the same answer here instead: the
  // same ten points through each engine's own compiler, compared coefficient for
  // coefficient.
  const pass = [0, 0, 0, 1, 0, 1, 1, 1, 1, 1];
  const points = pass.map((p, i) => ({ hours: i + 1, pass: p }));
  const fits = engines.map(([, engine]) =>
    engine("select logit(array(pass), array(hours)) b, ols(array(pass), array(hours)) o from ?", [points]).data[0]
  );
  assertEquals(fits[0], fits[1], "the two engines fit different coefficients");
  // A seeded sampler earns its place only if the same call answers the same
  // number wherever it runs, so the three are compared draw for draw rather
  // than pinned to a literal neither engine promises.
  const draws = engines.map(([, engine]) =>
    engine(
      `select sample_uniform(7, 0, 10) u, sample_normal(7, 100, 15) n,
              sample_triangular(7, 800, 1150, 2000) t from ?`,
      [[{ x: 1 }]],
    ).data[0]
  );
  assertEquals(draws[0], draws[1], "the two engines draw different samples from the same seed");
  // Bounds this far apart overflow a double before the fraction is even
  // applied, and the refusal is shared code, so both engines must name the
  // same overflowed draw rather than one of them answering Infinity quietly.
  const overflows = engines.map(([, engine]) => {
    try {
      engine(`select sample_uniform(0, -1.0e308, 1.0e308) u from ?`, [[{ x: 1 }]]);
      return null;
    } catch (e) {
      return (e as Error).message;
    }
  });
  assert(overflows[0] && overflows[0].includes("a draw that fits in a finite number"), overflows[0] ?? "no error");
  assertEquals(overflows[0], overflows[1], "the two engines disagree about an overflowed draw");
  // Both hosts read a result column's type off SELECT_TYPES, so a fit's
  // coefficient array is json wherever it runs and a prediction is a number.
  assertEquals(
    selectTypes(
      `select ols(array(y), array(x)) as coefs, logit(array(y), array(x)) as odds,
              round(ols_predict(c, 1), 2) as fitted, logit_predict(c, 1) as chance,
              sample_uniform(s, 0, 1) as u, sample_normal(s, 0, 1) as n,
              sample_triangular(s, 0, 1, 2) as t from @table:t`,
      {},
    ),
    { coefs: "json", odds: "json", fitted: "num", chance: "num", u: "num", n: "num", t: "num" },
  );
  assertEquals(
    selectTypes(`select kmeans(3, array(x), array(y)) as c, kmeans_assign(c, x, y) as g from @table:t`, {}),
    { c: "json", g: "int" },
  );
  // A comment is not the item beside it.
  assertEquals(selectTypes("select @table:a--b.x + 1 as k, price as p from @table:t", { price: "usd" }), {
    p: "usd",
  });
  for (const note of ["-- it's the price", "/* (one */"]) {
    const code = `select price as p ${note}\n, count(*) as n from @table:t`;
    assertEquals(selectTypes(code, { price: "usd" }), { p: "usd", n: "int" }, code);
    assertEquals(namesIn(code), ["price"], code);
  }
  // Three blobs far apart, each point a fixed offset from its blob's middle.
  // The same call twice and the same call in each engine answer the same
  // centroids, and each centroid lands on a middle.
  const middles = [[0, 0], [40, 5], [10, 30]];
  const blobs = middles.flatMap(([mx, my], b) =>
    Array.from({ length: 15 }, (_, i) => ({ x: mx + ((i * 7 + b) % 5) - 2, y: my + ((i * 3 + b) % 5) - 2 }))
  );
  const clustered = engines.flatMap(([, engine]) =>
    [1, 2].map(() =>
      engine(
        `select p.x, p.y, kmeans_assign(m.c, p.x, p.y) g, m.c from ? p,
                (select kmeans(3, array(x), array(y)) c from ?) m`,
        [blobs, blobs],
      ).data
    )
  );
  for (const other of clustered.slice(1)) assertEquals(other, clustered[0], "one kmeans() call answered two ways");
  const centroids = clustered[0][0].c as number[][];
  assertEquals(centroids.length, 3);
  for (const [j, [mx, my]] of [...middles].sort((a, b) => a[0] - b[0]).entries()) {
    const [cx, cy] = centroids[j];
    assert(Math.abs(cx - mx) < 0.5 && Math.abs(cy - my) < 0.5, `centroid ${j + 1} at ${cx}, ${cy}, not ${mx}, ${my}`);
  }
  for (const [i, row] of clustered[0].entries())
    assertEquals(row.g, [1, 3, 2][Math.floor(i / 15)], `point ${i} landed in the wrong cluster`);
});

Deno.test("kmeans() and kmeans_assign() refuse what they cannot cluster", () => {
  const [, engine] = engines[0];
  const pts = [{ x: 1, y: 1 }, { x: 2, y: 2 }, { x: 9, y: 9 }];
  const refused: [string, unknown[], string][] = [
    ["select kmeans(1, array(x)) c from ?", [pts], "a whole number of clusters from 2 to 20"],
    ["select kmeans(21, array(x)) c from ?", [pts], "a whole number of clusters from 2 to 20"],
    ["select kmeans(2.5, array(x)) c from ?", [pts], "a whole number of clusters from 2 to 20"],
    ["select kmeans('two', array(x)) c from ?", [pts], "a finite number"],
    ["select kmeans(2) c from ?", [pts], "at least one column to cluster on"],
    [`select kmeans(2, ${"array(x), ".repeat(13)}array(x)) c from ?`, [pts], "at most 12 columns"],
    ["select kmeans(2, array(x), x) c from ?", [pts], "an array of numbers"],
    ["select kmeans(2, array(x), array(z)) c from ?", [[{ x: 1, z: 1 }, { x: 2, z: null }]], "only finite numbers"],
    ["select kmeans(2, ?, ?) c from ?", [[1, 2], [1], pts], "every array the same length"],
    ["select kmeans(2, ?) c from ?", [Array.from({ length: 5001 }, (_, i) => i), pts], "at most 5000 points"],
    ["select kmeans(3, array(x)) c from ?", [[{ x: 1 }, { x: 1 }, { x: 2 }]], "at least 3 distinct points"],
    ["select kmeans(2, ?, ?) c from ?", [[-1e300, 1e300], [0, 0], pts], "squared distances fit in a finite number"],
    ["select kmeans_assign(1, x) g from ?", [pts], "a non-empty array of at most 20 centroids"],
    ["select kmeans_assign(?, x) g from ?", [[], pts], "a non-empty array of at most 20 centroids"],
    ["select kmeans_assign(?, x) g from ?", [[1, 2], pts], "a non-empty array of at most 20 centroids"],
    [
      "select kmeans_assign(?, x) g from ?",
      [Array.from({ length: 21 }, (_, i) => [i]), pts],
      "a non-empty array of at most 20 centroids",
    ],
    ["select kmeans_assign(?, x) g from ?", [[[1], ["a"]], pts], "only finite numbers"],
    ["select kmeans_assign(?, x, y) g from ?", [[[1, 1], [2]], pts], "centroid 2 of 1 numbers beside 2 point values"],
    ["select kmeans_assign(?) g from ?", [[[1]], pts], "one point value per clustered column"],
    ["select kmeans_assign(?, ?) g from ?", [[[-1e200], [1e200]], 1.5e200, pts], "fits in a finite number"],
    ["select kmeans_assign(?, x, y) g from ?", [[[1, 1]], [{ x: 1, y: "" }]], "a finite number"],
  ];
  for (const [code, params, said] of refused) assertThrows(() => engine(code, params), Error, said, code);
});

Deno.test("min() and max() over a text column answer, in both engines", () => {
  const t = [
    { key: "0", name: "code", type: "text" },
    { key: "1", name: "population", type: "num" },
    { key: "2", name: "region", type: "enum:north,south" },
    { key: "3", name: "due", type: "date" },
  ];
  const one = { "table:t": t };
  // `code` is text here and a number there, so nothing can say which min() the
  // author meant. A name typed two ways is left alone.
  const two = { "table:t": t, "table:u": [{ key: "0", name: "code", type: "num" }] };

  const cases: [string, string, Record<string, { name: string; type: string }[]>][] = [
    ["select min(code) as lo from SHEET('table:t')", "select min_text(code) as lo from SHEET('table:t')", one],
    ["select max(c.code) from SHEET('table:t') c", "select max_text(c.code) from SHEET('table:t') c", one],
    ["select min([code]) from SHEET('table:t')", "select min_text([code]) from SHEET('table:t')", one],
    ["select min(region) from SHEET('table:t')", "select min_text(region) from SHEET('table:t')", one],
    // Untouched, each for its own reason: a number the engine already compares,
    // an expression the pass cannot resolve to a column, a window applyWindows
    // computes itself and rewriteWindows finds by name, text inside a literal
    // that is not a call at all, and the ambiguous name above.
    ["select min(population) from SHEET('table:t')", "select min(population) from SHEET('table:t')", one],
    ["select min(upper(code)) from SHEET('table:t')", "select min(upper(code)) from SHEET('table:t')", one],
    [
      "select min(code) over (partition by region) from SHEET('table:t')",
      "select min(code) over (partition by region) from SHEET('table:t')",
      one,
    ],
    ["select 'min(code)' as note from SHEET('table:t')", "select 'min(code)' as note from SHEET('table:t')", one],
    ["select min(code) from SHEET('table:t')", "select min(code) from SHEET('table:t')", two],
    // register() defines min_text and MIN_TEXT and nothing between, so the
    // author's casing cannot ride along: `MIN(` rewritten to `MIN_text` died as
    // a raw TypeError, which is a worse answer than the empty column was.
    ["SELECT MIN(code) FROM SHEET('table:t')", "SELECT min_text(code) FROM SHEET('table:t')", one],
    ["Select Max(code) From SHEET('table:t')", "Select max_text(code) From SHEET('table:t')", one],
    // A date reaches the engine as the ISO string the document holds, so AlaSQL
    // drops it the same way, and ISO sorts lexicographically.
    ["select min(due) from SHEET('table:t')", "select min_text(due) from SHEET('table:t')", one],
    // A name the query invents for itself is a number wearing a text column's
    // name: comparing it as text answered "10" for a minimum of 9.
    [
      "select min(code) as m from (select population as code from SHEET('table:t')) z",
      "select min(code) as m from (select population as code from SHEET('table:t')) z",
      one,
    ],
  ];
  for (const [code, want, colsOf] of cases) assertEquals(rewriteExtremes(code, colsOf), want);

  const rows = [
    { code: "no", population: 5, region: "north", due: "2026-03-04" },
    { code: "dz", population: 45, region: "south", due: "2026-01-02" },
  ];

  // The bound, and the reason it is there: an unclosed call costs a scan to the
  // end of the statement, so a body of nothing but `min(` was quadratic.
  assertThrows(
    () => rewriteExtremes(`select ${"min(code), ".repeat(MAX_EXTREMES + 1)}1 from SHEET('table:t')`, one),
    Error,
    `more than ${MAX_EXTREMES}`,
  );
  const started = Date.now();
  rewriteExtremes(`select ${"min(".repeat(20_000)}code from SHEET('table:t')`, one);
  assert(Date.now() - started < 1000, "an unbalanced call should stop the pass, not restart the scan");
  for (const [name, engine] of engines) {
    serveSheets(engine);
    const scanned = scanRefs(
      "select min(code) as lo, MAX(code) as hi, min(population) as small, min(due) as first from @table:t",
    );
    const plan = planQuery(scanned.sql, scanned.cells, { "table:t": rows }, one);
    assertEquals(
      engine(plan.sql, [{ "table:t": rows }]).data,
      [{ lo: "dz", hi: "no", small: 5, first: "2026-01-02" }],
      `${name}: a text min() should answer rather than drop its column`,
    );

    // The documented cost of the rewrite: an unaliased call is renamed with its
    // column, so the answer arrives under min_text(code).
    const plain = scanRefs("select min(code) from @table:t");
    const bare = planQuery(plain.sql, plain.cells, { "table:t": rows }, one);
    assertEquals(engine(bare.sql, [{ "table:t": rows }]).data, [{ "min_text(code)": "dz" }], name);
  }
});

Deno.test("an aggregate over a call skips the rows the call answers no value for, in both engines", () => {
  const days = ["2026-03-05", "", "2026-06-01"];
  const orders = [days, ["", ...days], [null, ...days], [...days, undefined]].map((ds) => ds.map((d) => ({ d })));
  for (const [name, engine] of engines) {
    for (const rows of orders) {
      const ask = (sql: string) => engine(sql, [rows]) as { columns: { columnid: string }[]; data: Row[] };
      const { columns, data } = ask(
        `select min(year(d)), max(month(d)), sum(month(d)), avg(month(d)), count(month(d)), min(date(d)) || '' as day,
                min(datediff(day, d, '2026-06-02')) as gap
         from ? group by 1 having min(month(d)) = 3 order by sum(month(d))`,
      );
      assertEquals(columns.map((c) => c.columnid), [
        "MIN(YEAR(d))",
        "MAX(MONTH(d))",
        "SUM(MONTH(d))",
        "AVG(MONTH(d))",
        "COUNT(MONTH(d))",
        "day",
        "gap",
      ]);
      assertEquals(data.map((row) => Object.values(row)), [[2026, 6, 9, 4.5, 2, "2026-03-05T00:00:00.000Z", 1]], name);
    }
  }
});

Deno.test("every aggregate skips a blank and keeps a 0, over a column, a call and an expression, in both engines", () => {
  type Reads = [string, (x: never) => unknown][];
  const { fn } = engines[0][1];
  const at = (text: string) => Date.parse(text.length > 10 ? `${text.replace(" ", "T")}Z` : text);
  const house = (call: string, ...rest: unknown[]): Reads[number] => {
    const args = ["x", ...rest.map((v) => typeof v === "string" ? `'${v}'` : v)].join(", ");
    return [`${call}(${args})`, (x) => fn[call](x, ...rest)];
  };
  const numbers: Reads = [
    ["x", (x) => x],
    ["-x", (x) => -x],
    ["x + 1", (x) => x + 1],
    ["abs(x) + 1", (x) => Math.abs(x) + 1],
    ["abs(x)", Math.abs],
    ["floor(x)", (x) => x],
    ["ceil(x)", (x) => x],
    ["ceiling(x)", (x) => x],
    ["round(x)", (x) => x],
    ["sqrt(x)", Math.sqrt],
    ["exp(x)", (x) => Math.pow(Math.E, x)],
    ["power(x, 2)", (x) => x ** 2],
    ["power(2, x)", (x) => 2 ** x],
    ["cast(x as int)", (x) => x],
    ["cast(x as float)", (x) => x],
    ["cast(x as string)", String],
    ["ifnull(x, null)", (x) => x],
    ["coalesce(x, null)", (x) => x],
    ["Number(x)", (x) => x],
    ["String(x)", String],
    ["dateadd(day, x, '2026-01-01')", (x) => new Date(Date.UTC(2026, 0, 1 + x))],
    ["date_add('month', x, '2026-01-01')", (x) => new Date(Date.UTC(2026, x, 1))],
    ["DATE_ADD('2026-01-01', x)", (x) => new Date(Date.UTC(2026, 0, 1) + x)],
    ["subdate('2026-01-01', x)", (x) => new Date(Date.UTC(2026, 0, 1) - x)],
    house("haversine_km", 1, 1, 1),
    house("geohash", 1, 5),
    house("width_bucket", -10, 30, 6),
  ];
  type Text = (x: string) => unknown;
  const texts = ([
    ["x", (x) => x],
    ["len(x)", (x) => x.length],
    ["length(x)", (x) => x.length],
    ["lower(x)", (x) => x],
    ["upper(x)", (x) => x.toUpperCase()],
    ["trim(x)", (x) => x],
    ["ltrim(x)", (x) => x],
    ["rtrim(x)", (x) => x],
    ["instr(x, 'a')", (x) => x.indexOf("a") + 1],
    ["substr(x, 2)", (x) => x.slice(1)],
    ["mid(x, 1, 2)", (x) => x.slice(0, 2)],
    ["ascii(x)", (x) => x.charCodeAt(0)],
    ["replace(x, 'a', 'z')", (x) => x.replaceAll("a", "z")],
    ["regexp_like(x, 'a')", (x) => x.includes("a")],
    house("levenshtein", "abd"),
    house("soundex"),
  ] as [string, Text][]) as Reads;
  const dates = ([
    ["x", (x) => x],
    ["date(x)", (x) => new Date(at(x))],
    ["month(x)", (x) => new Date(at(x)).getUTCMonth() + 1],
    ["hour(x)", (x) => new Date(at(x)).getUTCHours()],
    ["datediff(day, x, '2026-06-02')", (x) => Math.trunc((at("2026-06-02") - at(x)) / 86400000)],
    ["dateadd(day, 1, x)", (x) => new Date(at(x) + 86400000)],
    house("iso_week"),
    house("fiscal_year", 10),
  ] as [string, Text][]) as Reads;

  type Known = number & string & Date;
  const sorted = (v: Known[]) => [...v].sort((a, b) => a > b ? 1 : a < b ? -1 : 0);
  const sum = (v: number[]) => v.reduce((a, b) => a + b, 0);
  const variance = (v: number[], less: number) =>
    v.length > less ? sum(v.map((x) => (x - sum(v) / v.length) ** 2)) / (v.length - less) : 0;
  const quarter = (n: number) => (v: Known[]) => {
    const p = n * (v.length + 1) / 4;
    return sorted(v)[Number.isInteger(p) ? p - 1 : Math.floor(p)];
  };
  const text = (v: unknown) => v instanceof Date ? v.toISOString() : String(v);
  const ends = (end: number) => (v: Known[]) =>
    sorted(v.filter((x) => typeof x === "number" || x as unknown instanceof Date)).at(end);
  const any: Record<string, (v: Known[]) => unknown> = {
    "count(": (v) => v.length,
    "count(distinct ": (v) => new Set(v.map(text)).size,
    "min_text(": (v) => v.map(text).sort()[0],
    "max_text(": (v) => v.map(text).sort().at(-1),
    "array_agg(": (v) => v,
    "group_concat(": (v) => v.map(text).join(),
    "mode(": (v) => v.find((x) => v.every((y) => v.filter((z) => z === y).length <= v.filter((z) => z === x).length)),
    "quart(": quarter(1),
    "quart2(": quarter(2),
    "quart3(": quarter(3),
  };
  const compared = { "min(": ends(0), "max(": ends(-1) };
  const added: Record<string, (v: number[]) => unknown> = {
    "sum(": sum,
    "sum(distinct ": (v) => sum([...new Set(v)]),
    "total(": sum,
    "avg(": (v) => sum(v) / v.length,
    "median(": (v) => (sorted(v as Known[])[(v.length - 1) >> 1] + sorted(v as Known[])[v.length >> 1]) / 2,
    "var(": (v) => variance(v, 1),
    "varp(": (v) => variance(v, 0),
    "stdev(": (v) => Math.sqrt(variance(v, 1)),
    "stdevp(": (v) => Math.sqrt(variance(v, 0)),
    "stddev(": (v) => Math.sqrt(variance(v, 0)),
    "std(": (v) => Math.sqrt(variance(v, 0)),
  };
  // A blank is no value, whichever of the two spellings of none it has. A float is compared to nine digits.
  const flat = (v: unknown): unknown =>
    typeof v === "number"
      ? Number(v.toPrecision(9)) + 0
      : Array.isArray(v)
      ? v.map(flat)
      : v instanceof Date
      ? v.toISOString()
      : v ?? null;
  const blank = (v: unknown) => v === null || v === undefined || v === "" || Number.isNaN(v);
  // The blank takes each place in the group, and the 0 follows it.
  const orders = (xs: unknown[]) => xs.map((_, i) => [...xs.slice(i), ...xs.slice(0, i)]);

  for (
    const [reads, values] of [
      [numbers, [0, 5, 3]],
      [texts, ["0", "abc", "a"]],
      [dates, ["1970-01-01", "2026-03-05", "2026-06-01 07:08:09"]],
    ] as [Reads, unknown[]][]
  ) {
    for (const [sql, read] of reads) {
      // An operator reads an empty text its own way, and an empty text has a length.
      // One of our own functions reads undefined as a column nobody has, and refuses it.
      const ours = sql.replace(/\(.*/, "") in fn;
      const blanks = [null, ...(ours ? [] : [undefined]), ...(/^(x|\w+\(.*\))$/.test(sql) ? [""] : [])];
      const groups = blanks.flatMap((none) => orders([none, ...values]));
      const rows = groups.flatMap((xs, g) => xs.map((x) => ({ g, x })));
      const kept = groups.map((xs) =>
        xs.filter((x) => reads === texts ? x !== null && x !== undefined : !blank(x))
          .map((x) => read(x as never)).filter((v) => !blank(v)) as Known[]
      );
      const all = { ...any, ...compared, ...(kept[0].every((v) => typeof v === "number") ? added : {}) };
      // Every aggregate reads the column. A call or an expression is the same value to each, so a few read it.
      const oracle = Object.fromEntries(
        Object.entries(all).filter(([call]) =>
          sql === "x" || ["min(", "max(", "avg(", "count(", "varp("].includes(call)
        ),
      );
      const want = kept.map((v) => Object.values(oracle).map((of) => flat(of(v as never))));
      const list = Object.keys(oracle).map((call, i) => `${call}${sql}) as a${i}`).join(", ");
      for (const [name, engine] of engines) {
        const got = engine(`select g, ${list} from ? group by g`, [rows]).data;
        for (const [i, row] of got.entries()) {
          assertEquals(
            Object.keys(oracle).map((call, j) => [call, flat(row[`a${j}`])]),
            Object.keys(oracle).map((call, j) => [call, want[i][j]]),
            `${name}: ${sql} over ${JSON.stringify(groups[i])}`,
          );
        }
      }
    }
  }

  const rows = [{ g: 1, n: null, t: "", b: null }, { g: 1, n: 0, t: "a", b: 5n }, { g: 2, n: 4, t: null, b: 2n }];
  for (const [name, engine] of engines) {
    const ask = (sql: string) => engine(sql, [rows]).data.map((row) => Object.values(row).map(flat));
    // No value is no answer, and only a count or a total of nothing is 0.
    const nothing =
      "select sum(n), avg(n), min(n), varp(n), median(n), min_text(t), mode(n), count(n), total(n) from ?";
    assertEquals(ask(`${nothing} where n is null`), [[null, null, null, null, null, null, null, 0, 0]], name);
    assertEquals(ask(`${nothing} where g = 9`), [[0, null, null, null, null, null, null, 0, 0]], name);
    assertEquals(ask("select sum(b), avg(b), min(b), max(b), total(b), count(b) from ?"), [[7n, 3n, 2n, 5n, 7n, 2]]);
    assertEquals(ask("select g, median(n), min(n) from ? group by rollup(g)"), [[null, 2, 0], [1, 0, 0], [2, 4, 4]]);
    assertEquals(ask("select median(case when t = 'a' then 1 else 3 end) from ?"), [[3]], name);
    assertEquals(ask("select g, min(n) from ? group by g having min(n) < 1 order by max(n)"), [[1, 0]], name);
    const names = engine("select min(abs(n)), COUNT(distinct n), sum(n) + 1 from ?", [rows]).columns;
    assertEquals(names.map((c) => c.columnid), ["MIN(ABS(n))", "COUNT(DISTINCT n)", "SUM(n) + 1"], name);
    // An absent cell of a column the sheet has is a blank, and a column it does not have is a misspelling.
    const cells = toRecords([{ 0: { name: "lat", key: "0" }, 1: { name: "k", key: "1" } }, { 0: 1, 1: 1 }, { 1: 2 }]);
    assertEquals(cells[1], { lat: null, k: 2 });
    assertEquals(engine("select count(haversine_km(lat, 1, 1, 1)) as v from ?", [cells]).data, [{ v: 1 }], name);
    assertEquals(engine("select count(haversine_km(-lat, 1, 1, 1)) as v from ?", [cells]).data, [{ v: 1 }], name);
    // A value that is wrong and not blank is still refused, and so is a blank outside an aggregate.
    for (
      const call of ["sum(haversine_km(latt, 1, 1, 1))", "max(haversine_km('x', 1, 1, 1))", "haversine_km(n, 1, 1, 1)"]
    ) {
      assertThrows(() => ask(`select ${call} from ?`), Error, "haversine_km() argument 1 received", `${name}: ${call}`);
    }
    for (const call of ["dateadd(year, '6', t)", "DATE_ADD(t, '6')", "adddate(t, '6')", "subdate(t, '6')"])
      assertThrows(() => engine(`select ${call} from ?`, [[{ t: "2026-01-31" }]]), Error, 'received string "6"', call);
    for (const call of ["dateadd(day, n, '2026-01-31')", "DATE_SUB('2026-01-31', n)", "abs(n)", "len(t)", "-n"]) {
      assertEquals(
        flat(Object.values(engine(`select ${call} from ?`, [[{ n: null, t: null }]]).data[0])[0]),
        null,
        call,
      );
    }
  }
});

Deno.test("a query sheet's columns carry their types in the page as well", async () => {
  // The server stamps a query sheet's columns with the types its select list
  // produced, and a sheet reading that query inherits them. The page builds the
  // same row through page.mjs's sheets(), and used to leave every type
  // undefined -- so `describe @query:x` answered one thing here and another on
  // the server, off the same query.
  const shelf = {
    "table:t": { doc: { type: "table", data: [{ 0: { key: "0", name: "price", type: "usd" } }, { 0: 10 }] } },
    "query:q": {
      doc: {
        type: "query",
        data: [{ code: "select count(*) as n, cast(price as string) as price_text, price from @table:t" }],
      },
    },
  };
  const engine = sheets(page, () => shelf, () => Promise.resolve(undefined));
  const { data } = await engine.runSql("describe @query:q", { "": null });
  assertEquals(
    (data as Row[]).map((r) => [r.column, r.type]),
    [["n", "int"], ["price_text", "text"], ["price", "usd"]],
  );
});
