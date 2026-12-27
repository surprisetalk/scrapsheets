// Shared by both AlaSQL engines: the server imports npm:alasql (main.ts), the
// page imports the vendored /alasql.mjs (index.html). Both call register() with
// their own instance, so a query behaves the same wherever it runs.

// --- errors

const fail = (what, expected, received, fix) =>
  new Error([
    `${what} received ${received}.`,
    ``,
    `  Expected: ${expected}`,
    `  Fix:      ${fix}`,
  ].join("\n"));

// The house error shape: a headline, then aligned expected/received/source/fix
// fields. One formatter so every message in both engines reads the same way.
export const explain = (headline, fields) =>
  [
    headline,
    ``,
    ...Object.entries(fields)
      .filter(([, v]) => v !== undefined && v !== null)
      .map(([k, v]) => `  ${(k + ":").padEnd(13)}${v}`),
  ].join("\n");

// JSON.stringify() renders Infinity and NaN as "null", so a message about a
// number that is not finite used to read "received number null" -- which names
// neither the value nor the problem.
// A refusal quotes what arrived, and what arrived is whatever a caller sent. A
// megabyte of it is a refusal nobody reads and a log line nothing survives, so
// the quote is bounded and says how much it is not showing.
const SHOWN_MAX = 200;
const shorten = (text) => text.length <= SHOWN_MAX ? text : `${text.slice(0, SHOWN_MAX)}… (${text.length} characters)`;
export const show = (v) =>
  v === null
    ? "null"
    : v === undefined
    ? "nothing"
    : typeof v === "number" && !Number.isFinite(v)
    ? `number ${v}`
    : shorten(`${typeof v} ${JSON.stringify(v)}`);

// A function that receives nothing at all has two causes and they look identical
// from inside it: the row has no such column, or the call sits in a `group by`,
// which AlaSQL evaluates against an empty row rather than against each group.
// Naming only the first would send someone hunting a typo that is not there.
const MISSING = "check the column name, or move the call into a subquery and group by the column it produces";

// An empty cell. Number("") is 0 and Number(" ") is 0, so every place that
// reached for a number without asking this first read a reading nobody took as a
// reading of zero. checkColumnTypes() is the one place a blank turns into a
// null; everywhere else it is refused or skipped, never converted.
const absent = (v) => v === null || v === undefined || (typeof v === "string" && v.trim() === "");

const str = (fn, arg, v) => {
  if (typeof v !== "string") {
    throw fail(
      `${fn}() argument ${arg}`,
      "a text value",
      show(v),
      v === undefined ? MISSING : `cast it with cast(x as string)`,
    );
  }
  return v;
};

const nums = (fn, arg, v) => {
  if (!Array.isArray(v)) {
    throw fail(
      `${fn}() argument ${arg}`,
      "an array of numbers",
      show(v),
      v === undefined ? MISSING : `build one with array(x), e.g. ${fn}(array(x), array(y))`,
    );
  }
  return v.map((n) => {
    const f = absent(n) ? null : typeof n === "string" ? Number(n) : n;
    if (typeof f !== "number" || !Number.isFinite(f)) {
      throw fail(
        `${fn}() argument ${arg}`,
        "only finite numbers",
        show(n),
        n === undefined ? MISSING : "filter the blanks out with a where clause",
      );
    }
    return f;
  });
};

const num = (fn, arg, v) => {
  const n = absent(v) ? null : typeof v === "string" ? Number(v) : v;
  if (typeof n !== "number" || !Number.isFinite(n)) {
    throw fail(
      `${fn}() argument ${arg}`,
      "a finite number",
      show(v),
      v === undefined ? MISSING : "filter the blanks out with a where clause",
    );
  }
  return n;
};

const pair = (fn, xs_, ys_) => {
  const xs = nums(fn, 1, xs_), ys = nums(fn, 2, ys_);
  if (xs.length !== ys.length) {
    throw fail(
      `${fn}()`,
      "two arrays of the same length",
      `${xs.length} and ${ys.length} values`,
      "aggregate both columns over the same rows",
    );
  }
  if (xs.length < 2) throw fail(`${fn}()`, "at least 2 pairs", `${xs.length}`, "widen the query so more rows match");
  return [xs, ys];
};

// --- dates
//
// Everything is UTC. AlaSQL's own date functions read the host's zone, so register() replaces each one that does.

const UNITS = ["year", "quarter", "month", "week", "day", "hour", "minute", "second"];
const DAY = 86400000;

// ECMAScript reads a date-time with no zone as local time, so a text that names none is given UTC. AlaSQL's DATE() takes
// 20260816, and its cast(x as datetime) writes dots.
const ISO = /^(\d{4})([-.]?)(\d\d)\2(\d\d)(?:[T ](\d\d:\d\d(?::\d\d(?:\.\d+)?)?))?$/i;
const ZONED = /(?:\d ?Z|\b(?:GMT|UTC?|[ECMP][SD]T)\b.*|:\d\d(?:\.\d+)?(?: ?[AP]M)? ?[-+]\d\d?(?::?\d\d)?)$/i;
const instant = (text) => {
  const t = text.trim(), iso = ISO.exec(t);
  if (iso) return new Date(`${iso[1]}-${iso[3]}-${iso[4]}${iso[5] ? `T${iso[5]}Z` : ""}`);
  return new Date(ZONED.test(t) ? t : `${t} UTC`);
};

// Inside a query a date is this text and never a Date, so AlaSQL compares, groups, joins and sorts it right. A year past
// 9999 or before 0 is spelled with a sign, which does not sort. A date that is not valid is a blank.
// NOTE: Such a year is refused. Alternative: answer its signed text. It sorts before every other date.
// NOTE: The digits come from tables. Alternative: toISOString(). It makes a query over dates up to twice as slow.
const two = Array.from({ length: 100 }, (_, n) => String(n).padStart(2, "0"));
const three = Array.from({ length: 1000 }, (_, n) => String(n).padStart(3, "0"));
const written = (fn, d) => {
  const year = d.getUTCFullYear();
  if (Number.isNaN(year)) return null;
  if (year < 0 || year > 9999) {
    throw fail(
      `${fn}() answer`,
      "a date in the years 0 to 9999",
      d.toISOString(),
      "add fewer units, or check the date it starts from",
    );
  }
  const day = `${two[Math.floor(year / 100)]}${two[year % 100]}-${two[d.getUTCMonth() + 1]}-${two[d.getUTCDate()]}`;
  const time = `${two[d.getUTCHours()]}:${two[d.getUTCMinutes()]}:${two[d.getUTCSeconds()]}`;
  return `${day}T${time}.${three[d.getUTCMilliseconds()]}Z`;
};
const INSTANT = /^\d{4}-\d\d-\d\dT\d\d:\d\d(?::\d\d(?:\.\d+)?)?Z$/;

const isDate = (v) => typeof v === "string" && INSTANT.test(v);
// As a number a date's text is NaN, which a query shows as a blank.
const number = (fn, v) => {
  if (!isDate(v)) return v;
  throw fail(
    fn,
    "a number",
    show(v),
    "for its milliseconds write date(a) - date('1970-01-01'), and move it with dateadd()",
  );
};

const date = (fn, v) => {
  const d = typeof v === "number" ? new Date(v) : instant(str(fn, "date", v));
  if (Number.isNaN(d.getTime())) {
    throw fail(
      `${fn}() date`,
      "an ISO timestamp, e.g. '2026-08-16' or '2026-08-16T12:00:00Z'",
      show(v),
      v === undefined ? MISSING : "check the column's type row",
    );
  }
  return d;
};

// A fiscal year is named for the calendar year it ENDS in, unless it starts in
// January: US federal FY2027 runs 2026-10-01 to 2027-09-30. `start` is the
// calendar month the year begins in, 1-12, and is required because no default
// is right for more than one organisation.
const fiscal = (fn, ts, start) => {
  if (!Number.isInteger(start) || start < 1 || start > 12) {
    throw fail(
      `${fn}() argument 2`,
      "a start month from 1 to 12",
      show(start),
      `pass the month the fiscal year begins, e.g. ${fn}(created_at, 10) for an October start`,
    );
  }
  const d = date(fn, ts);
  return { year: d.getUTCFullYear(), month: d.getUTCMonth(), into: (d.getUTCMonth() - (start - 1) + 12) % 12, start };
};

const unit = (fn, u) => {
  const l = str(fn, "unit", u).toLowerCase();
  if (!UNITS.includes(l)) throw fail(`${fn}() unit`, UNITS.join(", "), show(u), `use one of: ${UNITS.join(", ")}`);
  return l;
};

// Date.UTC alone reads the years 0 to 99 as 1900 to 1999.
const utc = (y, m, day, ...time) => {
  const d = new Date(Date.UTC(2000, 0, 1, ...time));
  d.setUTCFullYear(y, m, day);
  return d;
};

const truncate = (u, d) => {
  const [y, m, day] = [d.getUTCFullYear(), d.getUTCMonth(), d.getUTCDate()];
  if (u === "year") return utc(y, 0, 1);
  if (u === "quarter") return utc(y, Math.floor(m / 3) * 3, 1);
  if (u === "month") return utc(y, m, 1);
  // ISO week: Monday starts the week, so Sunday (0) is 6 days in.
  if (u === "week") return utc(y, m, day - ((d.getUTCDay() + 6) % 7));
  if (u === "day") return utc(y, m, day);
  if (u === "hour") return utc(y, m, day, d.getUTCHours());
  if (u === "minute") return utc(y, m, day, d.getUTCHours(), d.getUTCMinutes());
  return utc(y, m, day, d.getUTCHours(), d.getUTCMinutes(), d.getUTCSeconds());
};

const shift = (u, n, d) => {
  const [y, m, day] = [d.getUTCFullYear(), d.getUTCMonth(), d.getUTCDate()];
  const rest = [d.getUTCHours(), d.getUTCMinutes(), d.getUTCSeconds(), d.getUTCMilliseconds()];
  const months = { quarter: 3, month: 1 }[u] ?? 0;
  if (months || u === "year") {
    // The 31st clamps to the last day of a shorter month, as Postgres does.
    const to = utc(months ? y : y + n, m + n * months, 1, ...rest);
    const last = new Date(to);
    last.setUTCMonth(to.getUTCMonth() + 1, 0);
    to.setUTCDate(Math.min(day, last.getUTCDate()));
    return to;
  }
  const ms = { week: 7 * DAY, day: DAY, hour: 3600000, minute: 60000, second: 1000 }[u];
  return new Date(d.getTime() + n * ms);
};

// year, quarter and month count the calendar boundaries crossed; shorter units count whole elapsed units.
const diff = (u, a, b) => {
  if (u === "year") return b.getUTCFullYear() - a.getUTCFullYear();
  if (u === "quarter") {
    return (b.getUTCFullYear() - a.getUTCFullYear()) * 4 +
      (Math.floor(b.getUTCMonth() / 3) - Math.floor(a.getUTCMonth() / 3));
  }
  if (u === "month") return (b.getUTCFullYear() - a.getUTCFullYear()) * 12 + (b.getUTCMonth() - a.getUTCMonth());
  const ms = { week: 7 * DAY, day: DAY, hour: 3600000, minute: 60000, second: 1000 }[u];
  return Math.trunc((b.getTime() - a.getTime()) / ms);
};

// A business day is a weekday, holidays included: table:holidays ends, and a schedule that silently stops skipping
// them is worse than one that never does.
const weekday = (d) => d.getUTCDay() !== 0 && d.getUTCDay() !== 6;

// The day of the month that is the nth weekday of `month` (1-12), counted from the end when n is negative, so -1 is the
// last. Null when the month holds fewer.
export const nthWeekday = (year, month, n) => {
  const days = [];
  for (let day = 1; day <= 31; day++) {
    const d = new Date(Date.UTC(year, month - 1, day));
    if (d.getUTCMonth() !== month - 1) break;
    if (weekday(d)) days.push(day);
  }
  return days.at(n > 0 ? n - 1 : n) ?? null;
};

// --- text similarity

const levenshtein = (a, b) => {
  if (a === b) return 0;
  if (!a.length || !b.length) return a.length || b.length;
  let prev = Array.from({ length: b.length + 1 }, (_, i) => i);
  for (let i = 1; i <= a.length; i++) {
    const row = [i];
    for (let j = 1; j <= b.length; j++)
      row[j] = Math.min(prev[j] + 1, row[j - 1] + 1, prev[j - 1] + (a[i - 1] === b[j - 1] ? 0 : 1));
    prev = row;
  }
  return prev[b.length];
};

const trigrams = (s) => {
  const p = `  ${s.toLowerCase()} `;
  return new Set(Array.from({ length: Math.max(0, p.length - 2) }, (_, i) => p.slice(i, i + 3)));
};

const tokens = (s) => new Set(s.toLowerCase().split(/[^a-z0-9]+/i).filter(Boolean));

const jaccard = (a, b) => {
  if (!a.size && !b.size) return 1;
  let shared = 0;
  for (const x of a) if (b.has(x)) shared++;
  return shared / (a.size + b.size - shared);
};

const soundex = (s) => {
  const up = s.toUpperCase().replace(/[^A-Z]/g, "");
  if (!up) return "";
  const code = (ch) =>
    "BFPV".includes(ch)
      ? "1"
      : "CGJKQSXZ".includes(ch)
      ? "2"
      : "DT".includes(ch)
      ? "3"
      : ch === "L"
      ? "4"
      : "MN".includes(ch)
      ? "5"
      : ch === "R"
      ? "6"
      : "";
  let out = up[0], last = code(up[0]);
  for (const ch of up.slice(1)) {
    const c = code(ch);
    // H and W are transparent: they do not break a run of same-coded letters.
    if (c && c !== last) out += c;
    if (!"HW".includes(ch)) last = c;
    if (out.length === 4) break;
  }
  return out.padEnd(4, "0");
};

// --- statistics

const sorted = (xs) => [...xs].sort((a, b) => a - b);

// Linear interpolation between the bracketing ranks, matching percentile_cont.
const quantile = (xs, p) => {
  const s = sorted(xs), i = (s.length - 1) * p, lo = Math.floor(i);
  return lo === s.length - 1 ? s[lo] : s[lo] + (s[lo + 1] - s[lo]) * (i - lo);
};

const mean = (xs) => xs.reduce((a, b) => a + b, 0) / xs.length;

const fit = (xs, ys) => {
  const [mx, my] = [mean(xs), mean(ys)];
  let sxy = 0, sxx = 0, syy = 0;
  for (let i = 0; i < xs.length; i++) {
    sxy += (xs[i] - mx) * (ys[i] - my);
    sxx += (xs[i] - mx) ** 2;
    syy += (ys[i] - my) ** 2;
  }
  return { mx, my, sxy, sxx, syy };
};

// Sample variance, the n-1 kind: a sheet holds a sample, not a population.
const variance = (xs) => {
  const m = mean(xs);
  return xs.reduce((a, b) => a + (b - m) ** 2, 0) / (xs.length - 1);
};

// Student's t, for t_test() and the mean's confidence interval. There is no
// closed form for either, so both go through the regularized incomplete beta,
// and the interval inverts it by bisection rather than carrying a table that
// only covers the degrees of freedom it happens to list.

// Lanczos approximation, g=7.
const logGamma = (x) => {
  const g = [
    676.5203681218851,
    -1259.1392167224028,
    771.32342877765313,
    -176.61502916214059,
    12.507343278686905,
    -0.13857109526572012,
    9.9843695780195716e-6,
    1.5056327351493116e-7,
  ];
  if (x < 0.5) return Math.log(Math.PI / Math.sin(Math.PI * x)) - logGamma(1 - x);
  let a = 0.99999999999980993;
  for (let i = 0; i < g.length; i++) a += g[i] / (x - 1 + i + 1);
  const t = x - 1 + 7.5;
  return 0.5 * Math.log(2 * Math.PI) + (x - 0.5) * Math.log(t) - t + Math.log(a);
};

// Continued fraction for the incomplete beta (Lentz's method).
const betacf = (a, b, x) => {
  const tiny = 1e-300, qab = a + b, qap = a + 1, qam = a - 1;
  let c = 1, d = 1 - (qab * x) / qap;
  if (Math.abs(d) < tiny) d = tiny;
  d = 1 / d;
  let h = d;
  for (let m = 1; m <= 300; m++) {
    const m2 = 2 * m;
    let aa = (m * (b - m) * x) / ((qam + m2) * (a + m2));
    d = 1 + aa * d, c = 1 + aa / c;
    if (Math.abs(d) < tiny) d = tiny;
    if (Math.abs(c) < tiny) c = tiny;
    d = 1 / d, h *= d * c;
    aa = (-(a + m) * (qab + m) * x) / ((a + m2) * (qap + m2));
    d = 1 + aa * d, c = 1 + aa / c;
    if (Math.abs(d) < tiny) d = tiny;
    if (Math.abs(c) < tiny) c = tiny;
    d = 1 / d;
    const del = d * c;
    h *= del;
    if (Math.abs(del - 1) < 1e-15) return h;
  }
  throw fail(
    "the t distribution",
    "a continued fraction that settles within 300 steps",
    `a=${a}, b=${b}, x=${x}`,
    "this is a bug in sql.mjs, not in the query: report these three numbers",
  );
};

const betaInc = (a, b, x) => {
  if (x <= 0) return 0;
  if (x >= 1) return 1;
  const front = Math.exp(logGamma(a + b) - logGamma(a) - logGamma(b) + a * Math.log(x) + b * Math.log(1 - x));
  return x < (a + 1) / (a + b + 2) ? (front * betacf(a, b, x)) / a : 1 - (front * betacf(b, a, 1 - x)) / b;
};

// The two-sided tail: the share of a t distribution further from zero than t.
const tTail = (t, df) => betaInc(df / 2, 0.5, df / (df + t * t));

// The multiplier for a two-sided interval, by bisection on tTail, which falls
// as t rises. 1000 covers every level a sheet can ask for at df >= 1.
const tCrit = (level, df) => {
  let lo = 0, hi = 1000;
  for (let i = 0; i < 200; i++) {
    const mid = (lo + hi) / 2;
    if (hi - lo < 1e-9) return mid;
    if (tTail(mid, df) > 1 - level) lo = mid;
    else hi = mid;
  }
  throw fail(
    "a confidence interval",
    "a t value that settles within 200 steps",
    `level=${level}, df=${df}`,
    "this is a bug in sql.mjs, not in the query: report both numbers",
  );
};

// --- @sheet references
//
// One scanner for both engines, so `@type:doc_id` means the same thing on the
// server and in the page. The colon is required, which is what keeps AlaSQL's
// own `@params` variable from being mistaken for a sheet reference.
//
// `@type:doc_id.column` is a cell: the one value in that column, from a sheet
// holding a single row. It becomes a scalar subquery, which AlaSQL evaluates
// once, so a query sheet reads its parameters out of cells the same way a
// spreadsheet reads an assumptions block. Nothing is spliced into the SQL as a
// literal, so nothing needs escaping.
//
// A connected database's table is `@codex-db:<id>/<table>`, narrowed by the codex
// filter grammar after a `?`, AND-ed with `&`:
//
//   select * from @codex-db:k3/orders                       -- bare: the table's rows
//   select * from @codex-db:k3/orders?status.eq.paid        -- one filter, <column>.<op>.<value>
//   select * from @codex-db:k3/orders?status.between.1      -- refused: "That filter op is not one this server knows."
//
// A value spells any other character as %XX. The class holds no space, quote,
// paren or comma, so none of them can end a ref early or reach the engine's
// string literal. A table the class cannot hold (a dash, a space) is not
// reachable by ref.
// REVIEW: The ref is the preview route's own grammar after a `/`. Alternative: a snippet-style `using` table of connections. It adds a noun and a second place that names a table.
const FILTER = String.raw`(?:%[0-9A-Fa-f]{2}|[A-Za-z0-9_.:+-])+`;
const CODEX_ID = new RegExp(
  String.raw`^(codex-db:[A-Za-z0-9_-]+)/([A-Za-z_][A-Za-z0-9_]*)(?:\?(${FILTER}(?:&${FILTER})*))?`,
);

const REF = `@(?:${CODEX_ID.source.slice(1)}|[a-z-]+:[A-Za-z0-9_-]+)`;

/** The parts of a codex table ref, or null for any other id. The filters stay
 * percent-encoded: the page sends each as a `where` value as it stands, and the
 * server decodes them. */
export const codexRef = (id) => {
  const m = id.match(CODEX_ID);
  return m?.[0] === id ? { sheet_id: m[1], table: m[2], wheres: m[3] === undefined ? [] : m[3].split("&") } : null;
};

export const CODEX_PREVIEW_MAX = 100;

// Answers what opens at `i` and where it ends, as AlaSQL's lexer reads it: a string, a comment, a quoted name, or
// null for code. A name holds no ', which is how the lexer tells `[it]` from the array `['it']`. A string that nothing
// else closes ends at its last escaped quote, so `'\'` is a backslash,
// unless a later ' closes it, and the SHEET('...') of a later ref has one. An unterminated string runs to the end; an
// unterminated comment or name is code, which the engine refuses. The two bounds keep a run of
// openers that never close linear.
const spansOf = (code) => {
  const lastClose = code.lastIndexOf("*/");
  let noName = 0;
  return (i) => {
    const ch = code[i];
    let end = i + 1;
    if (ch === "'" || ch === '"') {
      let escaped = code.length - 1;
      for (; end < code.length && code[end] !== ch; end++)
        if (code[end] === "\\" && code[++end] === ch) escaped = end;
      return { kind: "string", end: (end < code.length ? end : escaped) + 1 };
    }
    if (ch === "-" && code[end] === "-") {
      while (end < code.length && code[end] !== "\n" && code[end] !== "\r") end++;
      return { kind: "comment", end };
    }
    if (ch === "/" && code[end] === "*" && i + 2 <= lastClose)
      return { kind: "comment", end: code.indexOf("*/", i + 2) + 2 };
    // `@[` and `array[` open an array, whose items are code.
    if (ch === "`" || (ch === "[" && i >= noName && !/(?:@|\barray)$/i.test(code.slice(Math.max(0, i - 6), i)))) {
      const close = ch === "[" ? "]" : ch;
      while (end < code.length && code[end] !== close && code[end] !== "'") end++;
      if (code[end] === close) return { kind: "name", end: end + 1 };
      if (ch === "[") noName = end;
    }
    return null;
  };
};

// The text with every span of the kinds in `blanks` replaced and each position kept, for a pass that reads words. A ref
// is stepped over whole: its id may hold `--`, which starts a comment anywhere else.
const blankSpans = (code, blanks) => {
  const spanAt = spansOf(code), ref = new RegExp(REF, "y");
  let out = "";
  for (let i = 0; i < code.length;) {
    ref.lastIndex = i;
    const span = spanAt(i), text = span ? code.slice(i, span.end) : ref.exec(code)?.[0] ?? code[i];
    out += blanks[span?.kind]?.(text) ?? text;
    i += text.length;
  }
  return out;
};
// The newlines of a comment keep the line numbers.
const comment = (text) => text.replace(/[^\r\n]/g, " ");
const string = (text) => `'${" ".repeat(Math.max(0, text.length - 2))}'`;
const blankComments = (code) => blankSpans(code, { comment });
const blankStrings = (code) => blankSpans(code, { comment, string });

export const scanRefs = (raw) => {
  // A comment is blanked, so no later pass reads a quote or a bracket in it.
  const code = blankComments(raw);
  const spanAt = spansOf(code);
  let out = "", name = 0;
  const ids = [], cells = [];
  for (let i = 0; i < code.length; i++) {
    const ch = code[i], span = i < name ? null : spanAt(i);
    if (span?.kind === "name") name = span.end;
    else if (span) {
      out += code.slice(i, span.end);
      i = span.end - 1;
      continue;
    }
    const codex = ch === "@" ? code.slice(i + 1).match(CODEX_ID) : null;
    const ref = codex
      ? [`@${codex[0]}`, codex[0]]
      : ch === "@"
      ? code.slice(i).match(/^@([a-z-]+:[A-Za-z0-9_-]+)(?:\.([A-Za-z_][A-Za-z0-9_]*))?/)
      : null;
    if (ref) {
      ids.push(ref[1]);
      if (ref[2]) cells.push({ id: ref[1], column: ref[2] });
      out += ref[2] ? `(select ${ref[2]} from SHEET('${ref[1]}'))` : `SHEET('${ref[1]}')`;
      i += ref[0].length - 1;
    } else { out += ch; }
  }
  return { sql: out, ids, cells };
};

// A cell reference is only meaningful over one row, and AlaSQL would answer a
// two-row sheet with whichever row it reached first. Both engines run this
// after loading, so the same query fails the same way in each.
const checkCells = (cells, rowsOf, colsOf = {}) => {
  for (const { id, column } of cells) {
    const rows = rowsOf[id] ?? [];
    if (rows.length !== 1) {
      throw new Error(explain(`A cell reference reads one row, and @${id} does not hold exactly one.`, {
        Expected: "1 row",
        Received: `${rows.length} rows`,
        Source: `@${id}.${column} in this query`,
        Fix: "point it at a sheet holding a single row of settings, or filter that sheet to one row in its own query",
      }));
    }
    const names = colsOf[id]?.map((col) => col.name) ?? Object.keys(rows[0] ?? {});
    if (names.includes(column)) continue;
    const hit = nearest(column, names);
    throw new Error(explain(`The sheet @${id} has no column named "${column}".`, {
      ...(hit ? { "Did you mean": `@${id}.${hit}` } : { Available: names.join(", ") || "(no columns)" }),
      Source: `@${id}.${column} in this query`,
      Fix: hit ? `write @${id}.${hit}` : "check the column names in the sheet's type row",
    }));
  }
};

export const MAX_REF_DEPTH = 8;

// REVIEW: One query opens at most MAX_REF_DEPTH far connections, one per distinct codex ref. Alternative: a budget on the account's far reads. It adds a bucket and a noun.
const CODEX_REFS_MAX = MAX_REF_DEPTH;

// Bounds the @query -> @query chain. A cycle is reported as the path that closes
// it, because "nested too deeply" sends you looking for the wrong problem.
export const checkRefPath = (path, id) => {
  if (path.includes(id)) {
    throw new Error(
      `Query references form a cycle: ${
        [...path, id].map((s) => "@" + s).join(" -> ")
      }.\n\nBreak the loop by pointing one of these at a table instead.`,
    );
  }
  if (path.length >= MAX_REF_DEPTH) {
    throw new Error(
      `Query references nested more than ${MAX_REF_DEPTH} deep: ${
        [...path, id].map((s) => "@" + s).join(" -> ")
      }.\n\nFlatten the chain, or materialize an intermediate step as a table.`,
    );
  }
};

// --- snippets
//
// `using @table:a, @query:b` at the very start of a query names sources of
// `name`/`expr` rows, and `{{name}}` in the query becomes `(expr)`. A query source
// is loaded like any ref: its answer is the rows, so a cycle or a missing sheet
// refuses as it does anywhere else. It runs before scanRefs on
// both hosts, because a body may hold an @ref of its own and scanRefs must see it.
// Every reader of a query's raw code (executeSql, runSql, lineage, the alert's
// upstream walk) expands first, or it misses what the bodies read.

const SNIPPET_DEPTH_MAX = 4;
const SNIPPET_EXPANSIONS_MAX = 200;
const SNIPPET_NAME = /^[A-Za-z_][A-Za-z0-9_]*$/;
// REVIEW: The source bound is SNIPPET_DEPTH_MAX. Alternative: its own constant. It lets the two limits drift apart for no use we have.
const SNIPPET_SOURCES_MAX = SNIPPET_DEPTH_MAX;
const SNIPPET_SOURCE = "@[a-z-]+:[A-Za-z0-9_-]+";
const SNIPPET_USING = new RegExp(`^\\s*using\\s+${SNIPPET_SOURCE}(?:\\s*,\\s*${SNIPPET_SOURCE})*(?=\\s)`, "i");

// Calls `onText(text)` for each stretch outside a quoted string and returns
// the pieces joined with the quoted ones untouched. `inside` is true when the
// text ends in an unterminated string.
const outsideStrings = (text, onText) => {
  let out = "", plain = "", quote = "", skip = false;
  for (const ch of text) {
    if (quote) {
      out += ch;
      // AlaSQL reads \' and \" inside a string as the quote character itself.
      if (skip) skip = false;
      else if (ch === "\\") skip = true;
      else if (ch === quote) quote = "";
    } else if (ch === "'" || ch === '"') {
      out += onText(plain) + ch;
      plain = "";
      quote = ch;
    } else { plain += ch; }
  }
  return { text: out + onText(plain), inside: quote !== "" };
};

export const expandSnippets = async (code, load) => {
  const lead = code.match(SNIPPET_USING);
  const rest = lead ? code.slice(lead[0].length) : code;
  let stray = false, refs = false;
  outsideStrings(rest, (t) => {
    if (/\busing\s+@/i.test(t)) stray = true;
    if (/\{\{/.test(t)) refs = true;
    return t;
  });
  if (!lead && /^\s*using\s+@/i.test(code)) {
    throw new Error(explain(`The using clause is not a list of snippet sources.`, {
      Expected: "using @table:<id> or @query:<id>, separated by commas with none left over, then the query",
      Received: shorten(code.trim()),
      Source: "the start of the query",
      Fix:
        "write each source as @table:<id> or @query:<id>, drop a trailing comma, and follow the list with the select",
    }));
  }
  if (stray) {
    throw new Error(explain(`using @table:… can only open a query.`, {
      Expected: "using @table:<snippets> as the first words of the query",
      Received: shorten(rest.trim()),
      Source: "the query's text",
      Fix: "move `using @table:<snippets>` to the start of the query, before the select",
    }));
  }
  if (!lead) {
    if (!refs) return { code, used: [] };
    throw new Error(explain(`A {{name}} snippet reference has no snippet table to read.`, {
      Expected: "using @table:<snippets> at the start of the query",
      Received: shorten(rest.trim()),
      Source: "the query's text",
      Fix: "write `using @table:<snippets>` first, or quote the text if {{…}} is meant literally",
    }));
  }
  const ids = lead[0].match(new RegExp(SNIPPET_SOURCE, "gi")).map((ref) => ref.slice(1));
  if (ids.length > SNIPPET_SOURCES_MAX) {
    throw new Error(explain(`using names more than ${SNIPPET_SOURCES_MAX} snippet sources.`, {
      Expected: `at most ${SNIPPET_SOURCES_MAX} sources`,
      Received: `${ids.length}: ${ids.map((id) => "@" + id).join(", ")}`,
      Source: "the start of the query",
      Fix: "merge snippet tables, or write the rarely used snippets out in the query",
    }));
  }
  const from = ids.map((id) => "@" + id).join(", ");
  const body = new Map();
  for (const id of ids) {
    if (!id.startsWith("table:") && !id.startsWith("query:")) {
      throw new Error(explain(`Snippets come from a table or query sheet, and @${id} is not one.`, {
        Expected: "using @table:<id> or using @query:<id>",
        Received: `using @${id}`,
        Source: "the start of the query",
        Fix: "put the name and expr rows in a table sheet, or in a query that answers them, and point using at it",
      }));
    }
    if (ids.indexOf(id) !== ids.lastIndexOf(id)) {
      throw new Error(explain(`@${id} is named twice after using.`, {
        Expected: "each snippet source once",
        Received: from,
        Source: "the start of the query",
        Fix: `delete the second @${id}`,
      }));
    }
    const { docs, colsOf } = await load(id);
    const names = colsOf[id].map((col) => col.name);
    for (const need of ["name", "expr"]) {
      if (names.includes(need)) continue;
      const hit = nearest(need, names);
      throw new Error(explain(`The snippet source @${id} has no column named "${need}".`, {
        Expected: "columns named name and expr",
        Received: names.join(", ") || "(no columns)",
        ...(hit ? { "Did you mean": hit } : {}),
        Source: `the column row of @${id}`,
        Fix: `rename a column to ${need}`,
      }));
    }
    docs[id].forEach((row, i) => {
      const at = `row ${i + 1} of @${id}`;
      const { name, expr } = row;
      if (typeof name !== "string" || !SNIPPET_NAME.test(name)) {
        throw new Error(explain(`A snippet name is not a name.`, {
          Expected: "letters, digits and _, starting with a letter or _",
          Received: show(name),
          Source: at,
          Fix: "rename the snippet",
        }));
      }
      const held = body.get(name);
      if (held) {
        throw new Error(explain(`The snippet "${name}" is defined twice.`, {
          Expected: "one row per name",
          Received: held.id === id ? `${name} again` : `${name} in @${held.id} and in @${id}`,
          Source: at,
          Fix: "delete or rename one of the two rows",
        }));
      }
      if (typeof expr !== "string" || !expr.trim()) {
        throw new Error(explain(`The snippet "${name}" has no text to expand to.`, {
          Expected: "a non-empty text expr",
          Received: show(expr),
          Source: at,
          Fix: "write the SQL expression in the expr cell",
        }));
      }
      let depth = 0, broken = "";
      const { inside } = outsideStrings(expr, (t) => {
        if (/;|--|\/\*/.test(t)) broken ||= "a ; or a comment";
        for (const ch of t) {
          if (ch === "(") depth++;
          if (ch === ")" && --depth < 0) broken ||= "a ) with no (";
        }
        return t;
      });
      if (depth > 0) broken ||= "a ( with no )";
      if (inside) broken ||= "a quote that never closes";
      if (broken) {
        throw new Error(explain(`The snippet "${name}" cannot stand alone as an expression.`, {
          Expected: "one balanced expression: no ;, no comment, every ( closed, every quote closed",
          Received: `${broken} in ${shorten(expr)}`,
          Source: at,
          Fix: "write one expression; a body wraps in parentheses when it is used",
        }));
      }
      body.set(name, { expr, id });
    });
  }
  let count = 0;
  // TODO: You write a snippet that takes arguments, like `{{f(x)}}`. It waits for a sheet that needs it.
  // 1. Parse `{{name(a, b)}}` in `expand()`, split on top-level commas outside strings, bounded by `SNIPPET_ARGS_MAX`.
  // 2. A third column `args` names the parameters; a call with another count is refused, naming both counts.
  // 3. Substitute each parameter as a whole word outside strings, each argument in parentheses, before the recursive
  //    expand. Completion inserts `name(` for a snippet with `args`.
  const expand = (text, stack) =>
    outsideStrings(text, (t) =>
      t.replace(/\{\{([^{}]*)\}\}/g, (_, raw) => {
        const name = raw.trim();
        if (!SNIPPET_NAME.test(name)) {
          throw new Error(explain(`A {{…}} snippet reference is not a name.`, {
            Expected: "{{name}}: letters, digits and _, starting with a letter or _",
            Received: `{{${raw}}}`,
            Source: stack.length ? `the body of {{${stack.at(-1)}}}` : "the query",
            Fix: "write the snippet's name, or quote the text if {{…}} is meant literally",
          }));
        }
        const path = [...stack, name].map((n) => `{{${n}}}`).join(" -> ");
        if (!body.has(name)) {
          const hit = nearest(name, [...body.keys()]);
          throw new Error(explain(`There is no snippet named "${name}" in ${from}.`, {
            ...(hit ? { "Did you mean": `{{${hit}}}` } : { Available: [...body.keys()].join(", ") || "(no snippets)" }),
            Source: `{{${name}}} in ${stack.length ? `the body of {{${stack.at(-1)}}}` : "the query"}`,
            Fix: hit ? `write {{${hit}}}` : `add a row named ${name} to ${from}`,
          }));
        }
        if (stack.includes(name)) {
          throw new Error(explain(`Snippets form a cycle: ${path}.`, {
            Expected: "bodies that end in plain SQL",
            Received: path,
            Source: from,
            Fix: "break the loop by writing one of these bodies without the others",
          }));
        }
        if (stack.length >= SNIPPET_DEPTH_MAX) {
          throw new Error(explain(`Snippets nest more than ${SNIPPET_DEPTH_MAX} deep: ${path}.`, {
            Expected: `at most ${SNIPPET_DEPTH_MAX} levels`,
            Received: path,
            Source: from,
            Fix: "write an inner snippet out in the outer one",
          }));
        }
        if (++count > SNIPPET_EXPANSIONS_MAX) {
          throw new Error(explain(`This query expands more than ${SNIPPET_EXPANSIONS_MAX} snippets.`, {
            Expected: `at most ${SNIPPET_EXPANSIONS_MAX} expansions, nested ones included`,
            Received: `${count} by {{${name}}}`,
            Source: "the query and the snippets it uses",
            Fix: "use fewer snippets, or compute the shared part once in a subquery",
          }));
        }
        return `(${expand(body.get(name).expr, [...stack, name])})`;
      })).text;
  return { code: expand(rest, []), used: ids };
};

// --- schema introspection
//
// `describe @table:abc` is not SQL AlaSQL can parse, so both engines intercept it
// before the engine sees the text. One statement, one ref, nothing else: the
// point is to answer "what columns does this sheet have" without writing a query
// that guesses. `explain <query>` below is the other intercepted statement.

export const describeRef = (code) =>
  code.trim().replace(/;+$/, "").match(/^describe\s+@([a-z-]+:[A-Za-z0-9._-]+)\s*$/i)?.[1];

export const DESCRIBE_COLUMNS = ["column", "type", "rows", "nulls", "sample"];

export const describeRows = (id, cols, rows) => {
  if (!cols.length) {
    throw new Error(explain(`The sheet "@${id}" has no columns to describe.`, {
      Received: `${rows.length} rows and an empty column row`,
      Source: "data[0] of the referenced sheet",
      Fix: "add a column to the sheet, then describe it again",
    }));
  }
  return cols.map((col) => {
    const vals = rows.map((row) => row[col.name]);
    const filled = vals.filter((v) => !absent(v));
    return {
      column: col.name,
      type: typeof col.type === "string" ? col.type : JSON.stringify(col.type),
      rows: rows.length,
      nulls: rows.length - filled.length,
      sample: filled.length ? String(filled[0]).slice(0, 60) : null,
    };
  });
};

// --- profiling
//
// `explain <query>` runs the query and answers with where the time went, one
// row per stage. Both engines wrap the calls they already make in `timed`, which
// does nothing without a stage list, so a profiled run and a plain run are one
// code path. One `plan` row rather than one per pass: the passes are regex over
// the text and their split is nothing an author can act on. A `load` of a
// @query ref includes the nested run on both hosts, which is the point -- it
// names the ref that is slow. `total` is wall clock rather than a sum, so
// anything a host does between stages still shows up.

export const profileRef = (code) => {
  // A bare `explain` is claimed too: AlaSQL has an EXPLAIN of its own, and
  // what it says about one is a TypeError naming an internal property.
  const match = code.trim().match(/^explain(?:\s+([\s\S]+?))?\s*;*\s*$/i);
  if (!match) return undefined;
  const inner = match[1] ?? "";
  if (!inner || describeRef(inner) || /^explain\s/i.test(inner)) {
    throw new Error(explain(`explain profiles a query, and this is not one.`, {
      Expected: "explain select …",
      Received: inner ? shorten(inner) : "nothing after explain",
      Source: "the statement after explain",
      Fix: "explain a select; describe already answers without running anything",
    }));
  }
  return inner;
};

export const PROFILE_COLUMNS = ["stage", "rows_in", "rows_out", "ms"];

const tenths = (ms) => Math.round(ms * 10) / 10;

export const timed = async (stages, stage, rows_in, fn, count) => {
  if (!stages) return await fn();
  const t0 = performance.now();
  const out = await fn();
  stages.push({ stage, rows_in, rows_out: count(out), ms: tenths(performance.now() - t0) });
  return out;
};

/** Rows loaded across every sheet a run named: what the stages after the loads
 * take in. Counted off the docs rather than parsed back out of a stage name. */
export const loadedOf = (docs) => Object.values(docs).reduce((n, rows) => n + rows.length, 0);

export const profileRows = (stages, docs, started) => {
  if (!stages.length) throw new Error("profileRows: a profile with no stages; the plan and engine stages always run");
  return [
    ...stages,
    {
      stage: "total",
      rows_in: loadedOf(docs),
      rows_out: stages.at(-1).rows_out,
      ms: tenths(performance.now() - started),
    },
  ];
};

// --- type mismatch, and the one coercion table
//
// A numeric column holding "n/a" reaches the engine as a string, and every sum
// over it is wrong without saying so. The check belongs on the source sheet, not
// the result: the sheet is the only place the declared type and the row number
// both exist.
//
// The same pass is where a cell becomes what its column says it is, because the
// declared type and the cell are only both in hand here. Two coercions, and no
// others anywhere: a blank becomes null, and a numeric string becomes its
// number. Both exist because AlaSQL computes with the raw JavaScript value and
// gets a silently wrong answer otherwise — avg() over [1, "", 2, "", 3] answers
// 1.2, counting each blank as a reading of zero, and avg() over ["1","2","3"]
// answers 41, because "+" concatenated them into "123" first. A null it already
// treats as absent, which is why null is what a blank becomes.
//
// Null, empty and zero stay three different things after this: only a numeric
// column is touched, so an empty string in a text column is still the empty
// string, and a blank that reaches a function anyway came from a text column or
// a literal and is refused by name rather than read as a zero.

// Every type a column may declare, in the one spelling the stack writes, and
// what each one is: `json` is the JSON Schema shape GET /openapi reports, and
// `numeric` is whether a cell has to be a number to hold it.
//
// One table, because this was five hand-kept lists and they had already
// drifted. The page spelled a percentage "pct" and nothing else in the stack
// knew the word, so a percent column typed in the editor stopped being
// type-checked at all -- blanks stayed blanks and avg() counted each one as a
// reading of zero, which is the exact failure the pass below exists to stop.
export const COLUMN_TYPES = {
  text: { json: { type: "string" } },
  num: { json: { type: "number" }, numeric: true },
  int: { json: { type: "integer" }, numeric: true },
  float: { json: { type: "number" }, numeric: true },
  usd: { json: { type: "number" }, numeric: true },
  percentage: { json: { type: "number" }, numeric: true },
  ratio: { json: { type: "number" }, numeric: true },
  bps: { json: { type: "number" }, numeric: true },
  duration: { json: { type: "number" }, numeric: true },
  bool: { json: { type: "boolean" } },
  date: { json: { type: "string", format: "date" } },
  timestamp: { json: { type: "string", format: "date-time" } },
  json: { json: { type: "string" } },
  link: { json: { type: "string", format: "uri" } },
  image: { json: { type: "string", format: "uri" } },
  sheet_id: { json: { type: "string" } },
  form: { json: { type: "string" } },
  create: { json: { type: "string" } },

  // Spellings older documents hold, each read as the type it names and never
  // written. They are in this table rather than beside it because everything
  // that asks "is this a column type" has to say yes to them: a sheet spelling
  // its column `pct` is a sheet somebody made, and refusing to query what the
  // page still renders is the same drift as before, pointed the other way. It
  // also puts them in NUMERIC_TYPES, so a legacy percent column is checked --
  // which is the whole bug, fixed for the documents that actually have it.
  number: { as: "num" },
  string: { as: "text" },
  pct: { as: "percentage" },
  percent: { as: "percentage" },
  datetime: { as: "timestamp" },
};

// Checked when this module loads, because every way this table can be wrong is
// a column that quietly stops being checked -- the one failure it exists to
// prevent. An alias names a type and never another alias, so `canonicalType`
// resolves exactly one level and has no depth to bound.
for (const [type, spec] of Object.entries(COLUMN_TYPES)) {
  const named = spec.as === undefined ? undefined : COLUMN_TYPES[spec.as];
  if (spec.as !== undefined && !named)
    throw new Error(`COLUMN_TYPES: "${type}" is an alias of "${spec.as}", which is not in this table.`);
  if (named?.as !== undefined) {
    throw new Error(
      `COLUMN_TYPES: "${type}" is an alias of "${spec.as}", which is itself an alias. An alias names a type.`,
    );
  }
  if (spec.as === undefined && !spec.json)
    throw new Error(`COLUMN_TYPES: "${type}" is a type and states no JSON shape.`);
}

/** What a spelling means: itself, or the type an alias names. */
export const canonicalType = (type) => COLUMN_TYPES[type]?.as ?? type;

// The spellings anything may write. An alias is read and never written, so a
// second one never enters a document -- `columnTypes` in src/Main.elm is this
// list on the other side of the wire.
export const CANONICAL_TYPES = Object.keys(COLUMN_TYPES).filter((type) => !COLUMN_TYPES[type].as);

// The column types a cell has to be a number to hold, aliases included. Derived
// rather than written beside COLUMN_TYPES: two spellings of one fact is how
// "pct" happened.
export const NUMERIC_TYPES = Object.keys(COLUMN_TYPES).filter((type) => COLUMN_TYPES[canonicalType(type)].numeric);

// `money:EUR` is a family like `enum:`: a prefix and an ISO 4217 shape, not a key of COLUMN_TYPES. The shape is
// checked and the code is not, so a code nobody issued is a column that draws and sums like any other.
export const MONEY_SHAPE = /^money:[A-Z]{3}$/;

// ISO 4217 gives each currency a minor unit, the digits after the point. Only the codes whose minor unit is not 2
// are listed; every other code draws 2. main_test.ts holds this equal to Intl's table, and browser_test.ts holds
// `minorUnits` in src/Main.elm equal to it.
export const MINOR_UNITS = Object.fromEntries([
  ...[
    "BIF",
    "CLP",
    "DJF",
    "GNF",
    "ISK",
    "JPY",
    "KMF",
    "KRW",
    "PYG",
    "RWF",
    "UGX",
    "UYI",
    "VND",
    "VUV",
    "XAF",
    "XOF",
    "XPF",
  ]
    .map((code) => [code, 0]),
  ...["BHD", "IQD", "JOD", "KWD", "LYD", "OMR", "TND"].map((code) => [code, 3]),
  ...["CLF", "UYW"].map((code) => [code, 4]),
]);

/** A column type whose cells are numbers: NUMERIC_TYPES, plus the money family. */
export const numericType = (type) => NUMERIC_TYPES.includes(type) || MONEY_SHAPE.test(type);

// The column types min() and max() drop: every one whose cells reach
// the engine as a string. Read off the JSON shape rather than listed beside
// COLUMN_TYPES -- a second list is exactly how "pct" happened.
//
// `date` and `timestamp` are in. min() reads a date only as the whole text date()
// answers, and a cell may hold '2026-01-01', which it would drop. ISO 8601 sorts
// lexicographically, so comparing it as text is the same order.
//
// `bool` is out: its cells are not strings, and turning min(flag) into "false"
// would be a new wrong answer in place of an old one.
const TEXT_TYPES = Object.keys(COLUMN_TYPES).filter((type) => COLUMN_TYPES[canonicalType(type)].json.type === "string");

/** A type whose values sort as text: the list above, plus the enum family, which
 * carries its options in its name the way knownType() reads it. */
const textType = (type) => TEXT_TYPES.includes(type) || /^enum:.+/.test(type);

/** `enum:a,b` carries its own options, so it is a family rather than a name and
 * is matched by its prefix. */
export const knownType = (type) => {
  const picks = multiOptions(type);
  return picks
    ? picks.length > 0 && new Set(picks).size === picks.length
    : Object.hasOwn(COLUMN_TYPES, type) || /^enum:.+/.test(type) || MONEY_SHAPE.test(type);
};

// TODO: A multi column takes its options from another sheet. It waits for a sheet that needs it.
// 1. `multi:@table:<id>.<column>`; the page draws that column's distinct values as the checkboxes.
// 2. Decide first how `checkColumnTypes` learns the options on the server without a read per write.
/** `multi:a,b` is a family like `enum:`, and its cell is an array of its options.
 * Options split on `,` and are trimmed, as the page's colDecoder reads `enum:`.
 * Null for any other type. */
export const multiOptions = (type) =>
  typeof type === "string" && type.startsWith("multi:")
    ? type.slice(6).split(",").map((x) => x.trim()).filter(Boolean)
    : null;

// The number a cell of a numeric column stands for, or NaN. A duration also reads the h:mm[:ss] that formatNumber in
// src/Main.elm writes, so a cell typed the way it is shown lands as its seconds.
const cellNumber = (type, v) => {
  if (typeof v === "number") return v;
  if (typeof v !== "string") return NaN;
  const n = Number(v.trim());
  if (Number.isFinite(n)) return n;
  const clock = canonicalType(type) === "duration" ? /^(-?)(\d+):([0-5]\d)(?::([0-5]\d))?$/.exec(v.trim()) : null;
  return clock ? (clock[1] ? -1 : 1) * (Number(clock[2]) * 3600 + Number(clock[3]) * 60 + Number(clock[4] ?? 0)) : NaN;
};

export const checkColumnTypes = (id, cols, rows) => {
  for (const col of cols) {
    // A type nobody knows used to take the `continue` below, which is a column
    // that quietly stops being checked at all -- exactly how a percent column
    // spelled "pct" came to sum its blanks as zeros. `describe @ref` skips this
    // pass, so a sheet refused here is still the one statement that inspects it.
    if (!knownType(col.type)) {
      // Matched against every spelling and answered with what it means: the
      // nearest thing to `PCT` is `pct`, and what a sheet should say is
      // `percentage`. Searching the canonical half alone sent `PCT` to `int`.
      const meant = nearest(String(col.type), Object.keys(COLUMN_TYPES));
      throw new Error(explain(`Column "${col.name}" of @${id} declares a type nobody knows.`, {
        Expected: `one of ${
          CANONICAL_TYPES.join(", ")
        }, or enum: or multi: followed by the options, or money: followed by three capital letters, like money:EUR`,
        Received: show(col.type),
        Source: `data[0] of @${id}, column "${col.name}"`,
        "Did you mean": meant && canonicalType(meant),
        Fix: meant
          ? `set that column's type to ${canonicalType(meant)}, or run describe @${id} to see the sheet as it stands`
          : `set that column's type to one of those, or run describe @${id} to see the sheet as it stands`,
      }));
    }
    const picks = multiOptions(col.type);
    if (picks) {
      for (let i = 0; i < rows.length; i++) {
        const v = rows[i][col.name];
        if (absent(v)) {
          rows[i][col.name] = null;
          continue;
        }
        const bad = !Array.isArray(v) || v.some((x) => typeof x !== "string" || !picks.includes(x)) ||
          new Set(v).size !== v.length;
        if (!bad) continue;
        throw new Error(explain(`Column "${col.name}" of @${id} holds a value its type does not allow.`, {
          Expected: `${col.type}, so an array of those options with none twice, or a blank`,
          Received: show(v),
          Source: `row ${i + 1} of @${id}, column "${col.name}"`,
          Fix: `use only ${picks.join(", ")}, or add the option to the column's type`,
        }));
      }
      continue;
    }
    if (!numericType(col.type)) continue;
    for (let i = 0; i < rows.length; i++) {
      const v = rows[i][col.name];
      if (absent(v)) {
        rows[i][col.name] = null;
        continue;
      }
      if (typeof v === "number") continue;
      // Finite, not merely a number: "Infinity" parses and then serializes to
      // null in every export, which is a blank the sheet never held.
      const n = cellNumber(col.type, v);
      if (Number.isFinite(n)) {
        rows[i][col.name] = n;
        continue;
      }
      throw new Error(explain(`Column "${col.name}" of @${id} holds a value its type does not allow.`, {
        Expected: canonicalType(col.type) === "duration"
          ? `${col.type}, so a number of seconds, h:mm, h:mm:ss or a blank`
          : `${col.type}, so a number or a blank`,
        Received: show(v),
        Source: `row ${i + 1} of @${id}, column "${col.name}"`,
        Fix: `clear that cell, or change the column's type to text`,
      }));
    }
  }
};

// A column's `check` in data[0]: what must be true of its cells. src/Main.elm's
// checkDecoder reads the same four keys; browser_test.ts holds them equal.
export const CHECK_KEYS = ["required", "unique", "min", "max"];

const blank = (v) => absent(v) || (Array.isArray(v) && v.length === 0);

/** Refuses the first touched row that breaks a column's `check`. `rows` are the
 * whole table as it will stand after the write, keyed by column name; `touched`
 * are the indexes the write changed. An untouched row is never blamed, so a
 * sheet that already breaks a check still takes a good write; `unique` still
 * compares a touched row with every row. A check that cannot be read is refused
 * on every call. An `enum:` cell outside its options is refused only on a column
 * that carries a check, so no sheet written before checks starts refusing. */
export const checkConstraints = (id, cols, rows, touched) => {
  for (const col of cols) {
    const check = col.check;
    if (check === undefined) continue;
    const misread = (received, fix) =>
      new Error(explain(`Column "${col.name}" of @${id} carries a check nobody can read.`, {
        Expected: `an object with any of ${
          CHECK_KEYS.join(", ")
        }: required and unique true or false, min and max numbers (min at most max) on a numeric column`,
        Received: show(received),
        Source: `data[0] of @${id}, column "${col.name}", key "check"`,
        Fix: fix,
      }));
    if (check === null || typeof check !== "object" || Array.isArray(check))
      throw misread(check, `set that column's check to an object like {"required": true}, or remove it`);
    for (const [k, v] of Object.entries(check)) {
      if (!CHECK_KEYS.includes(k))
        throw misread(k, `remove "${k}" from the check, or use one of ${CHECK_KEYS.join(", ")}`);
      if (k === "required" || k === "unique") {
        if (typeof v !== "boolean") throw misread(`${k}: ${show(v)}`, `set ${k} to true or false`);
      } else if (typeof v !== "number" || !Number.isFinite(v))
        throw misread(`${k}: ${show(v)}`, `set ${k} to a number`);
      else if (!numericType(col.type))
        throw misread(`${k} on a ${show(col.type)} column`, `use ${k} on a numeric column, or remove it`);
    }
    if (check.min !== undefined && check.max !== undefined && check.min > check.max)
      throw misread(`min ${check.min} above max ${check.max}`, `set min at or below max`);
  }
  for (const col of cols) {
    const check = col.check;
    if (check === undefined) continue;
    const options = typeof col.type === "string" && col.type.startsWith("enum:")
      ? col.type.slice(5).split(",").map((x) => x.trim()).filter(Boolean)
      : null;
    // A text cell of a numeric column is the number a query loads, so "5" and 5 are one value.
    const key = (v) => {
      const n = numericType(col.type) ? cellNumber(col.type, v) : NaN;
      return JSON.stringify(Number.isFinite(n) ? n : v);
    };
    // value -> the first two rows that hold it, so a touched row finds a twin that is not itself.
    const seen = new Map();
    if (check.unique) {
      for (let i = 0; i < rows.length; i++) {
        const v = rows[i][col.name];
        if (blank(v)) continue;
        const k = key(v);
        const at = seen.get(k);
        if (!at) seen.set(k, [i]);
        else if (at.length < 2) at.push(i);
      }
    }
    for (const i of touched) {
      const v = rows[i][col.name];
      const refuse = (headline, fields) =>
        new Error(explain(headline, { ...fields, Source: `row ${i + 1} of @${id}, column "${col.name}"` }));
      if (blank(v)) {
        if (!check.required) continue;
        throw refuse(`Column "${col.name}" of @${id} is required, and this row leaves it blank.`, {
          Expected: `a value in "${col.name}", since its check says required`,
          Received: show(v),
          Fix: `give that cell a value, or remove required from the column's check`,
        });
      }
      if (options && !options.includes(v)) {
        throw refuse(`Column "${col.name}" of @${id} holds a value its options do not allow.`, {
          Expected: `one of ${options.join(", ")}, or a blank`,
          Received: show(v),
          Fix: `use one of those, or add the option to the column's type`,
        });
      }
      const n = numericType(col.type) ? cellNumber(col.type, v) : NaN;
      if (check.min !== undefined && n < check.min) {
        throw refuse(`Column "${col.name}" of @${id} holds a value below its min.`, {
          Expected: `at least ${check.min}, which the column's check says as min`,
          Received: show(v),
          Fix: `use a value of ${check.min} or more, or lower min in the column's check`,
        });
      }
      if (check.max !== undefined && n > check.max) {
        throw refuse(`Column "${col.name}" of @${id} holds a value above its max.`, {
          Expected: `at most ${check.max}, which the column's check says as max`,
          Received: show(v),
          Fix: `use a value of ${check.max} or less, or raise max in the column's check`,
        });
      }
      if (check.unique) {
        const twin = seen.get(key(v)).find((j) => j !== i);
        if (twin !== undefined) {
          throw refuse(`Column "${col.name}" of @${id} must be unique, and this value is already in row ${twin + 1}.`, {
            Expected: `a value no other row holds, since the column's check says unique`,
            Received: show(v),
            Fix: `use another value, or remove unique from the column's check`,
          });
        }
      }
    }
  }
};

// --- cost guards
//
// A single-threaded engine cannot be preempted mid-query, so the only guard that
// actually prevents a runaway is the one applied before the engine starts: cap
// the rows loaded, not the time spent. MAX_QUERY_MS bounds how long a caller
// waits for an answer; the work itself still finishes in the background.
//
// Loaded rows are not the whole cost: a join walks the product of its inputs,
// and a five-way self-join of a 200-row sheet is three hundred billion pairs
// the engine materializes before a where clause sees one -- a native
// out-of-memory, with every request in flight. MAX_JOIN_ROWS bounds that
// product, counted over every occurrence in the from clause so a self-join
// multiplies. It is the pairs walked, not the rows kept: a keyed join over big
// sheets pays it too, and the fix is the same, filter each sheet first. The
// bound sits above every bundled demo, which examples_test.ts proves.

// A map that grows with traffic is capped by count as well as swept by idle
// time: a caller can mint keys faster than a sweep runs.
export const bound = (map, max) => {
  while (map.size > max) map.delete(map.keys().next().value);
};

export const MAX_QUERY_ROWS = 200_000;
export const MAX_QUERY_MS = 15_000;
export const MAX_JOIN_ROWS = 10_000_000;
const SERIES_DAYS = 100_000;

// AlaSQL's grammar aggregators, then every alasql.aggr entry after register(),
// by name. examples_test.ts holds this a superset of both engines'.
export const AGGREGATES = [
  "aggr",
  "array",
  "avg",
  "count",
  "first",
  "group_concat",
  "last",
  "max",
  "min",
  "sum",
  "total",
  "array_agg",
  "max_text",
  "median",
  "min_text",
  "mode",
  "quart",
  "quart2",
  "quart3",
  "std",
  "stddev",
  "stdev",
  "stdevp",
  "var",
  "varp",
];

export const checkQueryRows = (total, id) => {
  if (total <= MAX_QUERY_ROWS) return total;
  throw new Error(explain(`This query loads more rows than one run is allowed.`, {
    Received: `${total} rows, the last of them from @${id}`,
    Limit: `${MAX_QUERY_ROWS} rows across every @sheet in one query`,
    Source: "the @sheet refs in this query",
    Fix: "filter the large sheet in its own query sheet, then reference that instead",
  }));
};

const CLAUSE = /\b(select|from|where|group|having|order|limit|offset|union|except|intersect|qualify|pivot|unpivot)\b/gi;
const SET_OP = /\b(?:union(\s+all\s+select\b)?|except|intersect)\b/gi;
const clauseAt = (s, depth, level, from, to) => {
  let last = null;
  for (let m; (m = findAt(s, depth, CLAUSE, level, from, to)); from = m.index + m[0].length) last = m[1].toLowerCase();
  return last;
};

// The ends of a series() that checkJoinRows can date: a literal, today, or one date_add() or date_trunc() of either.
const either = (...names) => names.map((name) => String.raw`\b${name}|\[${name}\]|\x60${name}\x60`).join("|");
const LITERAL = String.raw`'[^'"\\]*'|"[^'"\\]*"`;
// seriesEnd() splits a call on its commas, so a literal in one holds none.
const ARG = LITERAL.replaceAll("^", "^,");
const TODAY = String.raw`(?:${either("now", "getdate", "curdate", "current_date")})\s*\(\s*\)|` +
  String.raw`\b(?:curdate|current_date|current_timestamp)\b`;
const DATED = String.raw`(?:${either("date_add", "date_trunc")})\s*\(\s*(?:${ARG})\s*,` +
  String.raw`(?:\s*[-+]?\s*(?:\d+(?:\.\d+)?|\.\d+)\s*,)?\s*(?:${ARG}|${TODAY})\s*\)`;
const SERIES_ENDS = new RegExp(
  String.raw`^\s*(${LITERAL}|${TODAY}|${DATED})\s*,\s*(${LITERAL}|${TODAY}|${DATED})\s*\)`,
  "i",
);
const seriesEnd = (text) => {
  const call = text.match(/^[[`]?(date_add|date_trunc)[\]`]?\s*\(([^,]*),(?:([^,]*),)?([^,]*)\)$/i);
  if (!call) return /^['"]/.test(text) ? instant(text.slice(1, -1)) : new Date();
  const [, name, unit, n, of] = call;
  // AlaSQL's own DATE_ADD is another function, and only date_add() takes a count.
  if ((name === "date_add") !== (n !== undefined) || name !== name.toLowerCase()) return null;
  const u = unit.trim().slice(1, -1).toLowerCase(), d = seriesEnd(of.trim());
  return n === undefined ? truncate(u, d) : shift(u, Number(n.replace(/\s/g, "")), d);
};

const checkJoinRows = (sql, docs) => {
  // Every SHEET('id') in the scanned SQL is one from-clause occurrence; a cell
  // ref's scalar subquery is one too, over one row, so it multiplies by one.
  // AlaSQL runs a subquery in a from clause once and joins its answer, so an
  // ungrouped subquery whose every column sits inside an aggregate walks its
  // own product and hands the outer one a single row.
  const depth = topLevel(sql);
  // The bracket that holds each position, or -1 at the top level. One forward
  // pass: a backward search from each ref is quadratic in the refs.
  const held = [];
  for (let i = 0, open = [-1]; i < sql.length; i++) {
    if (depth[i] >= 0 && (sql[i] === ")" || sql[i] === "]")) open.pop();
    held.push(open.at(-1));
    if (depth[i] >= 0 && (sql[i] === "(" || sql[i] === "[")) open.push(i);
  }
  const refs = [...sql.matchAll(/SHEET\('([^']+)'\)/g)].filter((m) => docs[m[1]])
    .map(({ index, 1: id }) => ({ index, name: `@${id}`, rows: docs[id].length }));
  // series() is an occurrence too, one row per day.
  // NOTE: A series() with an end that seriesEnd() cannot date is charged as the longest one. Alternative: leave it uncharged. That lets `'2200-01-01'||''` walk past the cap.
  for (const m of sql.matchAll(/(?:\bseries|\[series\]|`series`)\s*\(/gi)) {
    if (depth[m.index] < 0) continue;
    const args = sql.slice(m.index + m[0].length).match(SERIES_ENDS);
    const [from, to] = args ? [seriesEnd(args[1]), seriesEnd(args[2])] : [null, null];
    const days = from && to ? Math.floor((to - from) / DAY) + 1 : SERIES_DAYS;
    // A date that does not parse, or a range that runs backwards, walks nothing: the engine answers it.
    refs.push({ index: m.index, name: from && to ? m[0] + args[0] : `${m[0]}…)`, rows: Math.max(0, days || 0) });
  }
  refs.sort((a, b) => a.index - b.index);
  // A subquery is judged once, off its first ref. Each `continue` leaves it
  // charged to the product around it, as before.
  const judged = new Set(), single = new Set();
  for (const { index: at } of refs) {
    const o = held[at];
    if (o < 0 || sql[o] !== "(" || judged.has(o)) continue;
    judged.add(o);
    // Before the search for the close, which reads to the end of the text when there is none.
    const opens = /\s*select\b/iy;
    opens.lastIndex = o + 1;
    if (!opens.test(sql)) continue;
    const c = closeAt(sql, depth, o), level = depth[o] + 1;
    if (c < 0) continue;
    const from = findAt(sql, depth, /\bfrom\b/gi, level, opens.lastIndex, c);
    if (!from || from.index > at || clauseAt(sql, depth, level, o + 1, at) !== "from") continue;
    if (findAt(sql, depth, /\b(?:union|except|intersect)\b|\bgroup\s+by\b/gi, level, o + 1, c)) continue;
    const outer = held[o] + 1;
    if (!/(?:\bfrom|\bjoin|,)\s*$/i.test(sql.slice(outer, o))) continue;
    if (clauseAt(sql, depth, depth[o], outer, o) !== "from") continue;
    const items = splitAt(sql, depth, opens.lastIndex, from.index, level);
    const aggregated = items.every(([a, b]) => {
      if (/\bover\b/i.test(sql.slice(a, b))) return false;
      let rest = sql.slice(a, b), calls = 0;
      const call = /\b([A-Za-z_][A-Za-z0-9_]*)\s*\(/g;
      call.lastIndex = a;
      for (let m; (m = call.exec(sql)) && m.index < b;) {
        if (depth[m.index] < 0 || !AGGREGATES.includes(m[1].toLowerCase())) continue;
        const open = m.index + m[0].length - 1, close = closeAt(sql, depth, open);
        if (close < 0 || close >= b) return false;
        // AlaSQL parses a min() or max() of two or more arguments as the scalar.
        if (/^m(?:in|ax)$/i.test(m[1]) && splitAt(sql, depth, open + 1, close, depth[open] + 1).length > 1) continue;
        rest = rest.slice(0, m.index - a) + " ".repeat(close + 1 - m.index) + rest.slice(close + 1 - a);
        calls++;
        call.lastIndex = close + 1;
      }
      return calls > 0 && namesIn(rest).length === 0;
    });
    if (items.length && aggregated) single.add(o);
  }
  // Each ref multiplies into the nearest one-row subquery around it, or into
  // the statement's own from clause.
  // A bracket's own bracket opens before it, so one forward pass settles them all.
  const scope = new Map([[-1, -1]]);
  for (const o of new Set(held)) if (o >= 0) scope.set(o, single.has(o) ? o : scope.get(held[o]));
  // The arms of the statement's own `union all` add: each walks its own from clause. AlaSQL compares every pair for any
  // other set operator, so with one of those, and inside a subquery, the arms multiply. A quoted name is not the word.
  const ops = [...blankSpans(sql, { string, name: string }).matchAll(SET_OP)].filter((m) => depth[m.index] === 0);
  const cuts = ops.every((m) => m[1]) ? ops.map((m) => m.index) : [];
  for (const [o, walked] of Map.groupBy(refs, ({ index }) => scope.get(held[index]))) {
    const armOf = ({ index }) => o < 0 ? cuts.findLastIndex((at) => at < index) : -1;
    const arms = [...Map.groupBy(walked, armOf).values()];
    // An empty source counts as one row, or an empty arm hides what the others walk.
    const product = arms.reduce((sum, arm) => sum + arm.reduce((n, { rows }) => n * Math.max(1, rows), 1), 0);
    if (product <= MAX_JOIN_ROWS) continue;
    throw new Error(explain(`This query joins more rows than one run is allowed.`, {
      Received: `${product} pairs to walk: ${
        arms.map((arm) => arm.map(({ name, rows }) => `${name} (${rows})`).join(" × ")).join(" + ")
      }`,
      Limit: `${MAX_JOIN_ROWS} pairs across the from clause of one query, counted before any where or on`,
      Source: walked.some(({ name }) => !name.startsWith("@"))
        ? "the sheets and series() joined in this query"
        : "the @sheet refs joined in this query",
      Fix: "filter each large sheet in its own query sheet first, then join those" +
        (walked.some(({ name }) => name.endsWith("…)"))
          ? `; a series() whose ends this check cannot read counts as ${SERIES_DAYS} days, so write each end as a date, now(), or one date_add() or date_trunc() of either, or give the series a query sheet too`
          : ""),
    }));
  }
};

// --- error formatting

export const nearest = (name, known) => {
  const scored = known
    .filter((k) => k && k !== name)
    .map((k) => ({ k, d: levenshtein(name.toLowerCase(), k.toLowerCase()) }))
    .sort((a, b) => a.d - b.d)[0];
  // Past a third of the name's length the "suggestion" is noise, not a typo fix.
  return scored && scored.d <= Math.max(2, Math.ceil(name.length / 3)) ? scored.k : undefined;
};

// Turns an engine error into a message that points at the offending token.
export const formatQueryError = (error, code) => {
  const msg = error?.message || String(error);
  // AlaSQL discards an exception thrown from a function while an aggregate sits
  // in the same select list, and reports this instead. The message that said
  // what was wrong is gone by the time it reaches us, so the best that can be
  // done is to name what happened and say how to read the real one.
  if (/Cannot read propert(y|ies) of null \(reading 'data'\)/.test(msg)) {
    return explain(`A function in this query failed, and the engine dropped its message.`, {
      Received: msg,
      Cause: "a function threw while a subquery in the from clause was being computed",
      Fix: "read the subquery's rows into a sheet, or run the function on its own, to see what it says",
    });
  }
  const lines = code.split("\n");
  let out = msg;

  const line = msg.match(/line\s+(\d+)/i);
  const pos = msg.match(/position\s+(\d+)/i);
  let n = line ? parseInt(line[1], 10) : null;
  let col = null;
  if (pos && !n) {
    let count = 0;
    for (let i = 0; i < lines.length; i++) {
      if (count + lines[i].length >= parseInt(pos[1], 10)) {
        n = i + 1;
        col = parseInt(pos[1], 10) - count;
        break;
      }
      count += lines[i].length + 1;
    }
  }
  if (n && n <= lines.length) {
    out = `Line ${n}${col ? `:${col}` : ""}: ${out}`;
    out += `\n\n  ${n} │ ${lines[n - 1]}`;
    if (col) out += `\n    │ ${" ".repeat(col - 1)}^`;
  }
  return out;
};

// AlaSQL does not reject an unknown column: `select populaton from ...` returns
// a column of undefined for every row, so a typo reads as "no data" instead of
// an error. Catch that here and name the column, with the nearest real one.
//
// Aliased columns are exempt. `select null as note` also yields undefined, and
// wrongly rejecting a working query is worse than missing a typo the author
// went out of their way to name.
//
// The one list of words a name in a statement's own text is not a column by.
// Widened past the clause keywords the alias capture below needed so namesIn()
// can read it too: an alias spelled as one of the added words is now read as no
// alias, which costs the min()/max() message below on `min(x) as end` and buys
// one keyword list here instead of two that drift. Nothing whose reading is
// also a plausible column name is on it -- QUALIFY_WORDS holds `date`, `int`
// and `number`, and a sheet has columns by all three names.
const KEYWORD =
  /^(select|from|where|group|by|order|having|limit|offset|top|join|inner|left|right|full|outer|cross|natural|on|using|and|or|not|in|is|null|like|between|exists|case|when|then|else|end|as|asc|desc|distinct|all|union|intersect|except|into|values|over|partition|qualify|unpivot|pivot|for|with)$/i;

export const checkResultColumns = (cols, rows, known = [], code = "") => {
  if (!rows.length) return;
  const aliased = new Set(
    [...code.matchAll(/\bas\s+["'`[]?([A-Za-z_][A-Za-z0-9_]*)/gi)].map((m) => m[1]),
  );
  // Every min()/max() in the query, by the name its column will carry: the alias
  // if it has one, otherwise AlaSQL's own MIN(expr) spelling. One level of
  // nesting is allowed in the argument, because `min(upper(code))` is a dropped
  // column too and an argument-shaped hole in this scan is a silent wrong answer
  // wearing the guard as a disguise.
  const extremes = new Set(
    [...code.matchAll(
      /\b(min|max)\s*\(([^()]*(?:\([^()]*\)[^()]*)*)\)(?:\s+(?:as\s+)?(["'`\[])?([A-Za-z_][A-Za-z0-9_]*))?/gi,
    )]
      // A quoted or bracketed alias is a name the author wrote to be a name, the
      // same reading namesIn() gives a bracket ("a name in brackets is in them
      // because it is a column the engine would not otherwise parse") -- so it
      // is never filtered by KEYWORD, which is now widened past the clause
      // words this bare check still needs (`min(x) from t` must not read "from"
      // as an implied alias) to the words namesIn() reads bare too, `end` and
      // `order` among them, which is exactly what `as [end]` writes past.
      .flatMap(([, fn, arg, delim, as]) => [
        `${fn.toUpperCase()}(${arg.trim()})`,
        ...(as && (delim || !KEYWORD.test(as)) ? [as] : []),
      ]),
  );
  for (const { columnid } of cols) {
    if (known.includes(columnid)) continue;
    // Strictly undefined, never null: `select null as x` is a real answer.
    if (!rows.every((row) => row[columnid] === undefined)) continue;
    // The set above reads the query's text; this reads what came back. An
    // unaliased extreme arrives under its own call, whatever spelling AlaSQL
    // gave it, and that shape is the one thing no other column has.
    if (extremes.has(columnid) || /^(min|max)\s*\(/i.test(columnid)) {
      throw new Error(explain(`min() and max() cannot compare the text in "${columnid}".`, {
        Received: `"${columnid}" is empty in all ${rows.length} rows`,
        Cause: "min() and max() compare numbers and dates only, and drop a text value. rewriteExtremes() " +
          "aims the call at min_text()/max_text() when the argument is a bare column the loaded sheets type as text, " +
          "and this one is not: an expression, a name nothing loaded holds, or a name typed two ways",
        Fix: `use min_text() or max_text(), which compare as text`,
      }));
    }
    if (!/^[A-Za-z_][A-Za-z0-9_]*$/.test(columnid)) continue;
    if (aliased.has(columnid)) continue;
    const hit = nearest(columnid, known);
    throw new Error(explain(`No column named "${columnid}".`, {
      ...(hit ? { "Did you mean": hit } : { Available: known.join(", ") || "(the referenced sheets have no columns)" }),
      Source: known.length ? "the sheets this query references" : "no @sheet is referenced",
      Fix: hit ? `rename "${columnid}" to "${hit}"` : "check the column names in the sheet's type row",
    }));
  }
};

// Every identifier a statement mentions, which is every name a column of some
// sheet it reads could be. It answers what is written and never which sheet a
// name belongs to: scope is not something a regex can see, so a caller that
// needs the sheet decides by who else holds the name.
//
// Three things are blanked before a name is read, and all three for the same
// reason -- what is left is only what the statement could be naming a column
// by. String literals go the way rewriteWindows() blanks them. So does every
// sheet ref, down to the column a cell ref names: `@table:x` is an address
// whose own words are not columns, while `@table:x.col` names col. And so does
// the name after an `as`, which is the alias the statement gives its OWN
// result and never a column it read -- `qty as price` claims qty, never price,
// even when the ref this statement reads also holds a column spelled price;
// chartSql's `[x] as x` would otherwise claim a column named `x` on every
// chart that has one, and its box branch five more nobody wrote. Blanked here
// rather than skipped at the match, because deciding it there means reading
// back over the whole statement for every name in it, which is quadratic on
// text a browser syncs in at whatever length it likes.
//
// What is matched is then read once, forwards: a name a `(` follows is a
// function, a name a `.` follows is the qualifier and not the column beside
// it, and a bracketed name is the bare one, because chartSql writes every
// column it names quoted. The identifier is `\p{L}`, not `A-Za-z`, because a
// column named in another script is a name and not a fragment of one --
// matching ASCII alone split `café` into `caf` and a bracket around it, which
// is a wrong guess in the one place this file promises never to guess.
export const MAX_NAMES = 500;

export const namesIn = (code) => {
  let text = blankStrings(code).replace(/@[a-z-]+:[A-Za-z0-9_-]+/g, " ");
  // An alias this statement gives its OWN result is blanked everywhere it is
  // spelled again, not only at its own `as`: a cohort table's `as cohort`
  // reads again in its own `group by cohort` and `c.cohort`, and a window's
  // `as trend` a caller wraps in `where trend > 0` the same way. Missing this
  // is how a query built from cohortSql() or a window claimed its own
  // generated names -- cohort, active, trend -- as columns of the sheet it
  // reads, which a source column of that same name would make look right by
  // coincidence and a bare mis-attribution otherwise. Blanking every mention
  // can lose a genuine same-named column too, but the honesty rule already
  // prefers losing a name to claiming one that is not there.
  const aliases = new Set(
    [...text.matchAll(/\bas\s+\[?([\p{L}_][\p{L}\p{N}_]*)\]?/giu)].map((m) => m[1]),
  );
  // Each alias is one more pass over the whole text, so the aliases are bounded
  // before the names are: a statement a browser synced in could otherwise spell
  // thousands of them and make this loop quadratic again.
  if (aliases.size > MAX_NAMES) {
    throw new Error(explain(`This statement names more than ${MAX_NAMES} aliases.`, {
      Received: `${aliases.size} distinct aliases`,
      Limit: `${MAX_NAMES} distinct aliases in one statement`,
      Source: "the statement's own text",
      Fix: "split it into a query sheet per part, and select from those",
    }));
  }
  for (const alias of aliases) {
    // `x as x` (qualified or bracketed either side) is not an invented name --
    // cohortSql writes its key column exactly this way -- so it is left as the
    // ordinary reference it is rather than blanked into losing the one column
    // lineage most needs to keep, the key a rename would actually break.
    if (new RegExp(`(?:^|[.\\s,(])\\[?${alias}\\]?\\s+as\\s+\\[?${alias}\\]?\\b`, "iu").test(text)) continue;
    text = text.replace(new RegExp(`\\[?\\b${alias}\\b\\]?`, "giu"), " ");
  }
  const names = new Set();
  // The first lookahead is what stops the second from being satisfied by a
  // shorter name: without it `count(` backtracks to `coun`, which no `(`
  // follows, and the function is read as a column.
  const word = /\[[\p{L}_][\p{L}\p{N}_]*\](?!\s*[(.])|[\p{L}_][\p{L}\p{N}_]*(?![\p{L}\p{N}_])(?!\s*[(.])/gu;
  for (const m of text.matchAll(word)) {
    // A keyword is only a keyword bare: a name in brackets is in them because
    // it is a column the engine would not otherwise parse, which is what
    // chartSql writes an axis named `end` or `order` as.
    if (m[0][0] !== "[" && KEYWORD.test(m[0])) continue;
    const name = bare(m[0]);
    names.add(name);
    if (names.size > MAX_NAMES) {
      throw new Error(explain(`This statement names more than ${MAX_NAMES} identifiers.`, {
        Received: `${names.size} distinct names, counted through "${name}"`,
        Limit: `${MAX_NAMES} distinct identifiers in one statement`,
        Source: "the statement's own text",
        Fix: "split it into a query sheet per part, and select from those",
      }));
    }
  }
  return [...names];
};

// --- window functions
//
// AlaSQL parses `over (partition by ...)` and then computes it wrong: `sum(x)
// over (partition by k)` comes back 0, and only row_number() is right. So a
// window never reaches the engine. rewriteWindows() lifts each one out of the
// top-level select list, leaves `null as <alias>` where it stood, and appends
// the plain columns the window reads; applyWindows() computes it over the rows
// the engine returns and drops those columns again.

// The type each window produces. null means "whatever its argument already was",
// exactly as it does in SELECT_TYPES -- sum and avg follow their argument there,
// so a window of one name and a select item of one name have to agree. They did
// not: `sum(amount_usd) over (...)` read usd as a select item and num as a
// window, which is the same fact spelled twice.
export const WINDOW_TYPES = {
  row_number: "int",
  rank: "int",
  dense_rank: "int",
  ntile: "int",
  count: "int",
  percent_rank: "num",
  cume_dist: "num",
  sum: null,
  avg: null,
  stddev: "num",
  lag: null,
  lead: null,
  first_value: null,
  last_value: null,
  nth_value: null,
  min: null,
  max: null,
  trend: null,
  seasonal: null,
  deseasonalized: null,
};

// Ranking and offset functions read the whole partition; a frame never applies.
const OFFSET = ["lag", "lead"];
// The classical additive decomposition, which reads the whole partition too.
export const DECOMPOSE = ["trend", "seasonal", "deseasonalized"];
// The functions that return a row's own value, and so can be asked to look past
// a null to the last row that had one. Everything else skips nulls already.
const NULLABLE = ["lag", "lead", "first_value", "last_value", "nth_value"];
const HIDDEN = /^__w\d+[apo]\d+$/;
// A window lifted out of a qualify clause: computed, filtered on, then dropped.
const LIFTED = /^__q\d+$/;
// The words a qualify condition may hold that are not column names.
const QUALIFY_WORDS =
  /^(and|or|not|in|is|null|between|like|escape|true|false|case|when|then|else|end|as|cast|convert|int|integer|float|number|string|date|boolean|distinct)$/i;

// Depth of every character, -1 inside a string literal, computed in one pass so
// a keyword inside a subquery or a quoted value is never read as a top-level one.
const topLevel = (s) => {
  const depth = new Array(s.length).fill(-1);
  const spanAt = spansOf(s);
  let d = 0, name = 0;
  for (let i = 0; i < s.length; i++) {
    const ch = s[i], span = i < name ? null : spanAt(i);
    if (span?.kind === "string") {
      i = span.end - 1;
      continue;
    }
    if (span?.kind === "name") name = span.end;
    if (ch === "(" || ch === "[") {
      depth[i] = d++;
      continue;
    }
    if (ch === ")" || ch === "]") {
      depth[i] = --d;
      continue;
    }
    depth[i] = d;
  }
  return depth;
};

const findAt = (s, depth, re, level, from = 0, to = s.length) => {
  re.lastIndex = from;
  for (let m; (m = re.exec(s));) {
    if (m.index >= to) return null;
    if (depth[m.index] === level) return m;
  }
  return null;
};

// The matching close, or -1. The select-type pass runs before the engine, so an
// unbalanced expression has to reach AlaSQL, which is the one that can point at
// the character.
const closeAt = (s, depth, open) => {
  for (let i = open + 1; i < s.length; i++) if (s[i] === ")" && depth[i] === depth[open]) return i;
  return -1;
};

// The same search for the window pass, where an unbalanced bracket is this
// pass's own to explain: nothing downstream will ever see the over(...) clause.
const closeParen = (s, depth, open) => {
  const i = closeAt(s, depth, open);
  if (i >= 0) return i;
  throw new Error(explain(`A window function is missing a closing bracket.`, {
    Received: s.slice(open, open + 40),
    Source: "the over(...) clause in this query",
    Fix: "close every bracket in the over(...) clause",
  }));
};

const splitAt = (s, depth, from, to, level) => {
  const spans = [];
  let start = from;
  for (let i = from; i < to; i++) {
    if (s[i] === "," && depth[i] === level) {
      spans.push([start, i]);
      start = i + 1;
    }
  }
  spans.push([start, to]);
  return spans.filter(([a, b]) => s.slice(a, b).trim() !== "");
};

const FRAME_EDGE = /^(?:(unbounded)\s+(preceding|following)|(current)\s+row|(\d+)\s+(preceding|following))$/i;

const frameEdge = (text, spec) => {
  const m = text.trim().match(FRAME_EDGE);
  if (!m) {
    throw new Error(explain(`A window frame bound is not one I understand.`, {
      Expected: "unbounded preceding, N preceding, current row, N following, or unbounded following",
      Received: JSON.stringify(text.trim()),
      Source: `over (${spec.trim()})`,
      Fix: "write the bound in one of those five forms",
    }));
  }
  if (m[1]) return { at: m[2].toLowerCase() === "preceding" ? -Infinity : Infinity };
  if (m[3]) return { at: 0 };
  return { at: (m[5].toLowerCase() === "preceding" ? -1 : 1) * Number(m[4]) };
};

const parseFrame = (text, spec) => {
  const m = text.trim().match(/^(rows|range)\s+(?:between\s+([\s\S]+?)\s+and\s+([\s\S]+)|([\s\S]+))$/i);
  if (!m) {
    throw new Error(explain(`A window frame clause is not one I understand.`, {
      Expected: "rows|range between <bound> and <bound>",
      Received: JSON.stringify(text.trim()),
      Source: `over (${spec.trim()})`,
      Fix: "e.g. rows between 6 preceding and current row",
    }));
  }
  const mode = m[1].toLowerCase();
  const start = frameEdge(m[2] ?? m[4], spec);
  const end = m[3] === undefined ? { at: 0 } : frameEdge(m[3], spec);
  // A range frame counts peers, not rows, so an offset in rows has no meaning here.
  if (mode === "range" && [start.at, end.at].some((n) => Number.isFinite(n) && n !== 0)) {
    throw new Error(explain(`A range frame cannot count a number of rows.`, {
      Received: JSON.stringify(text.trim()),
      Cause: "range measures peers of the order-by value; only unbounded and current row are defined for it",
      Source: `over (${spec.trim()})`,
      Fix: `write "rows between ..." instead, which counts rows`,
    }));
  }
  return { mode, start, end };
};

// Parses `fn(args) over (spec)` starting at `from`, or returns null if there is
// no call there. Naming it is the caller's job: a select item takes its alias
// from the text after, a window inside qualify gets a generated one.
const parseCall = (code, depth, from, to, index, alias) => {
  const call = code.slice(from, to).match(/^\s*([A-Za-z_][A-Za-z0-9_]*)\s*\(/);
  if (!call) return null;
  const open = from + call[0].length - 1;
  const argEnd = closeParen(code, depth, open);
  const after = code.slice(argEnd + 1, to).match(/^\s*(?:(ignore|respect)\s+nulls\s+)?over\s*\(/i);
  if (!after) return null;
  const ignoreNulls = (after[1] ?? "").toLowerCase() === "ignore";

  const fn = call[1].toLowerCase();
  if (!(fn in WINDOW_TYPES)) {
    const hit = nearest(fn, Object.keys(WINDOW_TYPES));
    throw new Error(explain(`"${fn}()" is not a window function.`, {
      ...(hit ? { "Did you mean": `${hit}()` } : { Available: Object.keys(WINDOW_TYPES).join(", ") }),
      Source: `${fn}(...) over (...) in this query`,
      Fix: hit ? `write ${hit}(...) over (...)` : "use one of the listed functions, or drop the over(...) clause",
    }));
  }

  const specOpen = argEnd + 1 + after[0].length - 1;
  const specEnd = closeParen(code, depth, specOpen);
  const level = depth[specOpen] + 1;
  const spec = code.slice(specOpen + 1, specEnd);

  const named = alias ??
    code.slice(specEnd + 1, to).match(/^\s*(?:as\s+)?["'`[]?([A-Za-z_][A-Za-z0-9_]*)["'`\]]?\s*$/i)?.[1];
  if (!named) {
    throw new Error(explain(`A window function needs a name of its own.`, {
      Expected: `${fn}(...) over (...) as some_name`,
      Received: code.slice(from, to).trim(),
      Source: "the select list of this query",
      Fix: `add "as <name>" after the over(...) clause, and do not wrap it in another expression`,
    }));
  }

  const p = findAt(code, depth, /\bpartition\s+by\b/gi, level, specOpen + 1, specEnd);
  const o = findAt(code, depth, /\border\s+by\b/gi, level, specOpen + 1, specEnd);
  const f = findAt(code, depth, /\b(?:rows|range)\b/gi, level, (o ?? p)?.index ?? specOpen + 1, specEnd);
  const stop = (...xs) => Math.min(...xs.filter((n) => n !== undefined && n !== null));

  const partition = p
    ? splitAt(code, depth, p.index + p[0].length, stop(o?.index, f?.index, specEnd), level)
      .map(([a, b]) => code.slice(a, b).trim())
    : [];
  const order = o
    ? splitAt(code, depth, o.index + o[0].length, stop(f?.index, specEnd), level).map(([a, b]) => {
      const text = code.slice(a, b).trim();
      const dir = text.match(/\s+(asc|desc)$/i);
      return { expr: dir ? text.slice(0, dir.index).trim() : text, desc: !!dir && dir[1].toLowerCase() === "desc" };
    })
    : [];
  const frame = f
    ? parseFrame(code.slice(f.index, specEnd), spec)
    // The standard default: with an order by, everything up to the current row
    // and its peers; without one, the whole partition.
    : { mode: "range", start: { at: -Infinity }, end: { at: order.length ? 0 : Infinity } };

  const rawArgs = splitAt(code, depth, open + 1, argEnd, depth[open] + 1).map(([a, b]) => code.slice(a, b).trim());
  const star = rawArgs.length === 1 && rawArgs[0] === "*";
  // lag/lead/ntile/nth_value take a literal count after the value expression;
  // only the value expression becomes a column.
  const counted = rawArgs.slice(1).map((t) => {
    if (/^-?\d+$/.test(t)) return Number(t);
    if (/^null$/i.test(t)) return null;
    if (/^'([^']*)'$/.test(t)) return t.slice(1, -1);
    throw new Error(explain(`${fn}() takes a literal after its value, not an expression.`, {
      Expected: "a whole number, a quoted text value, or null",
      Received: JSON.stringify(t),
      Source: `${fn}(${rawArgs.join(", ")}) over (...)`,
      Fix: `write the offset as a number, e.g. ${fn}(x, 1)`,
    }));
  });
  const args = star || !rawArgs.length ? [] : [rawArgs[0]];

  if (ignoreNulls && !NULLABLE.includes(fn)) {
    throw new Error(explain(`${fn}() has no nulls to ignore.`, {
      Expected: `ignore nulls only applies to ${NULLABLE.join(", ")}`,
      Received: `${fn}(...) ignore nulls over (...)`,
      Cause: `${fn}() skips nulls already, the way every aggregate does`,
      Source: `the ${named} column in this query`,
      Fix: `drop "ignore nulls"`,
    }));
  }

  return {
    fn,
    alias: named,
    end: specEnd + 1,
    ignoreNulls,
    star,
    args,
    counted,
    partition,
    order,
    frame,
    span: [from, to],
    hidden: {
      args: args.map((_, j) => `__w${index}a${j}`),
      partition: partition.map((_, j) => `__w${index}p${j}`),
      order: order.map((_, j) => `__w${index}o${j}`),
    },
  };
};

const rewriteWindows = (code) => {
  const depth = topLevel(code);
  // Cheap exit: no over( and no qualify outside a string means nothing to lift.
  if (!/\bover\s*\(|\bqualify\b/i.test(blankStrings(code)))
    return { sql: code, windows: [], qualify: null, limit: null, offset: 0 };

  const select = findAt(code, depth, /\bselect\b/gi, 0);
  if (!select) {
    throw new Error(explain(`A window function needs a select statement around it.`, {
      Received: code.trim().slice(0, 60),
      Source: "this query",
      Fix: "put the over(...) clause in the select list of a select statement",
    }));
  }
  const listStart = select.index + select[0].length;
  const tail = findAt(
    code,
    depth,
    /\b(?:from|where|group|having|qualify|order|limit|offset|union|into)\b/gi,
    0,
    listStart,
  );
  const listEnd = tail ? tail.index : code.length;

  if (/^\s*(?:distinct|top\b)/i.test(code.slice(listStart, listEnd))) {
    throw new Error(explain(`A window function cannot share a select list with distinct or top.`, {
      Received: code.slice(listStart, listEnd).trim().slice(0, 60),
      Cause: "both change which rows exist, and a window is defined over the rows that do",
      Source: "the select list of this query",
      Fix: "compute the window in its own query sheet, then select distinct from that",
    }));
  }

  // qualify is where `row_number() over (...) = 1` belongs, and the condition
  // cannot name a column the select list does not have, so a window written
  // there is lifted into a hidden column of its own and the condition is
  // pointed at that. The clause itself never reaches the engine.
  const qual = findAt(code, depth, /\bqualify\b/gi, 0, listEnd);
  const qualStop = qual && findAt(code, depth, /\b(?:order|limit|offset)\b/gi, 0, qual.index + qual[0].length);
  const qualFrom = qual ? qual.index + qual[0].length : 0;
  const qualTo = qual ? (qualStop ? qualStop.index : code.length) : 0;

  // Everything outside the select list and the qualify clause: no window works there.
  const blank = (from, to) => " ".repeat(Math.max(0, to - from));
  const outside = code.slice(0, listStart) + blank(listStart, listEnd) +
    (qual ? code.slice(listEnd, qual.index) + blank(qual.index, qualTo) + code.slice(qualTo) : code.slice(listEnd));
  const buried = blankStrings(outside).match(/[A-Za-z_][A-Za-z0-9_]*\s*\([^()]*\)\s*over\s*\(/i);
  if (buried) {
    throw new Error(explain(`A window function only works in the outermost select list.`, {
      Received: buried[0].trim(),
      Cause: "windows are computed after the engine returns its rows, so a nested one would see the wrong rows",
      Source: "a subquery or clause of this query",
      Fix: "move that select into its own query sheet and reference it with @query:",
    }));
  }

  const windows = [];
  const edits = [];
  // Lifts every window written at this depth out of [from, to), leaving the
  // text with each one replaced by the hidden column that will hold its answer.
  const lift = (from, to) => {
    const swaps = [];
    for (const call of code.slice(from, to).matchAll(/[A-Za-z_][A-Za-z0-9_]*\s*\(/g)) {
      const at = from + call.index;
      if (swaps.some(([a, b]) => at >= a && at < b)) continue;
      if (depth[at] !== depth[from]) continue;
      const w = parseCall(code, depth, at, to, windows.length, `__q${windows.length}`);
      if (!w) continue;
      windows.push(w);
      swaps.push([at, w.end, w.alias]);
    }
    return {
      swaps,
      text: swaps
        .sort((x, y) => y[0] - x[0])
        .reduce((t, [a, b, name]) => t.slice(0, a - from) + name + t.slice(b - from), code.slice(from, to)),
    };
  };

  for (const [a, b] of splitAt(code, depth, listStart, listEnd, 0)) {
    const w = parseCall(code, depth, a, b, windows.length);
    if (w) {
      windows.push(w);
      edits.push([a, b, ` null as ${w.alias} `]);
      continue;
    }
    // A window wrapped in an expression cannot be lifted: the item's other
    // operands are consumed by the same expression, and computing it after the
    // engine has returned would need them as columns nobody asked for.
    const stray = blankStrings(code.slice(a, b)).match(
      /([A-Za-z_][A-Za-z0-9_]*)\s*\([^()]*\)\s*over\s*\(/i,
    );
    if (stray) {
      throw new Error(explain(`A window function has to be a select item on its own.`, {
        Expected: `${stray[1]}(...) over (...) as some_name`,
        Received: code.slice(a, b).trim(),
        Source: "the select list of this query",
        Fix: "give the window a column of its own, then do the arithmetic in a query sheet that reads this one",
      }));
    }
  }

  let qualify = null;
  if (qual) {
    qualify = lift(qualFrom, qualTo).text.replace(/;\s*$/, "").trim();
    if (!qualify) {
      throw new Error(explain(`qualify needs a condition after it.`, {
        Expected: "qualify <condition>, e.g. qualify recency = 1",
        Received: code.slice(qual.index, qualTo).trim(),
        Source: "the qualify clause of this query",
        Fix: "name the window column and the value it must have",
      }));
    }
    if (!windows.length) {
      throw new Error(explain(`qualify filters on a window function, and this query has none.`, {
        Received: code.slice(qual.index, qualTo).trim().slice(0, 60),
        Cause: "qualify runs after the windows are computed; with no window it can only repeat what where already did",
        Source: "the qualify clause of this query",
        Fix: "write it as a where clause instead",
      }));
    }
    edits.push([qual.index, qualTo, " "]);
  }
  if (!windows.length) return { sql: code, windows: [], qualify: null, limit: null, offset: 0 };

  // Two columns with one name: AlaSQL keeps whichever it wrote last and the
  // window silently overwrites the other. Name the collision instead.
  const taken = new Map();
  for (const [a, b] of splitAt(code, depth, listStart, listEnd, 0)) {
    const item = code.slice(a, b).trim();
    const named = item.match(/\bas\s+["'`[]?([A-Za-z_][A-Za-z0-9_]*)/i) ??
      item.match(/^(?:[A-Za-z_][A-Za-z0-9_]*\.)?([A-Za-z_][A-Za-z0-9_]*)$/);
    if (named) taken.set(named[1].toLowerCase(), (taken.get(named[1].toLowerCase()) ?? 0) + 1);
  }
  for (const w of windows) {
    if (taken.get(w.alias.toLowerCase()) > 1) {
      throw new Error(explain(`Two columns in this query are both named "${w.alias}".`, {
        Cause: "the window is written into that column after the engine runs, so it would overwrite the other one",
        Source: "the select list of this query",
        Fix: `rename one of them, e.g. ${w.alias}_window`,
      }));
    }
  }

  const added = [
    ...windows.filter((w) => LIFTED.test(w.alias)).map((w) => `null as ${w.alias}`),
    ...windows.flatMap((w) => [
      ...w.args.map((expr, j) => `${expr} as ${w.hidden.args[j]}`),
      ...w.partition.map((expr, j) => `${expr} as ${w.hidden.partition[j]}`),
      ...w.order.map(({ expr }, j) => `${expr} as ${w.hidden.order[j]}`),
    ]),
  ];
  edits.push([listEnd, listEnd, added.length ? `, ${added.join(", ")} ` : " "]);

  // A window is computed over every row the query produced, so the row cap has
  // to come off before the engine applies it and go back on afterwards.
  let limit = null, offset = 0;
  const lim = findAt(code, depth, /\blimit\b/gi, 0, listEnd);
  if (lim) {
    const rest = code.slice(lim.index).match(/^limit\s+(\d+)(?:\s+offset\s+(\d+))?\s*;?\s*$/i);
    if (!rest) {
      throw new Error(explain(`I cannot read the row limit on a query that uses a window function.`, {
        Expected: "limit <n>, or limit <n> offset <m>, at the very end",
        Received: code.slice(lim.index).trim(),
        Source: "the end of this query",
        Fix: "write the limit as a plain number at the end of the query",
      }));
    }
    limit = Number(rest[1]);
    offset = rest[2] ? Number(rest[2]) : 0;
    edits.push([lim.index, code.length, " "]);
  }

  let sql = code;
  for (const [a, b, text] of edits.sort((x, y) => y[0] - x[0])) sql = sql.slice(0, a) + text + sql.slice(b);
  return { sql, windows, qualify, limit, offset };
};

// Nulls sort last ascending and first descending, matching Postgres.
const winCompare = (a, b) => {
  const [na, nb] = [a === null || a === undefined, b === null || b === undefined];
  if (na || nb) return na && nb ? 0 : na ? 1 : -1;
  if (typeof a === "number" && typeof b === "number") return a - b;
  const [x, y] = [String(a), String(b)];
  return x < y ? -1 : x > y ? 1 : 0;
};

const winNum = (fn, v) => {
  if (absent(v)) return null;
  const n = typeof v === "string" ? Number(number(`${fn}()`, v)) : v;
  if (typeof n !== "number" || !Number.isFinite(n)) {
    throw new Error(explain(`${fn}() over a window received a value it cannot add up.`, {
      Expected: "a number or a blank",
      Received: `${typeof v} ${JSON.stringify(v)}`,
      Source: `the ${fn}(...) over (...) column in this query`,
      Fix: "filter the non-numeric rows out, or use min()/max() which compare instead of add",
    }));
  }
  return n;
};

// Classical additive decomposition: y = trend + seasonal + what is left. Every
// row of a partition answers off the whole series, so it is computed once and
// kept against the `ord` array, which applyWindows allocates fresh per window
// and per partition -- so no row walks the series again, and the three
// functions of one query each walk it once.
// Nothing here can check that the series is evenly spaced -- it must be one row
// per step of the cycle, in order, with no step missing.
const decomposed = new WeakMap();

const decompose = (w, rows, ord) => {
  const hit = decomposed.get(ord);
  if (hit) return hit;
  const size = ord.length;
  const period = w.counted.length ? w.counted[0] : null;
  if (!Number.isInteger(period) || period < 2) {
    throw new Error(explain(`${w.fn}() needs a whole number of steps in one cycle.`, {
      Expected: "a whole number of at least 2, e.g. trend(visits, 12) for monthly rows over a year",
      Received: JSON.stringify(period),
      Source: `the ${w.alias} column in this query`,
      Fix: `write ${w.fn}(<column>, 12) over (order by <the column that steps>)`,
    }));
  }
  if (size < period * 2) {
    throw new Error(explain(`${w.fn}() needs two whole cycles to tell a season from a trend.`, {
      Expected: `at least ${period * 2} rows in a partition, two cycles of ${period}`,
      Received: `${size} rows`,
      Source: `the ${w.alias} column in this query`,
      Fix: "shorten the period, widen the partition, or drop the decomposition",
    }));
  }

  // A blank cell is the normal state of a spreadsheet column, so a blank y is a
  // null trend and a null deseasonalized rather than a refusal. What is refused
  // is a step of the cycle no trend row covers at all: averaging nothing is a
  // NaN, and a NaN rides every row downstream saying nothing about why.
  const y = ord.map((i) => winNum(w.fn, rows[i][w.hidden.args[0]]));
  // The centred moving average: an even period has no middle row, so it is the
  // 2 x period average -- half weight on each end point of period + 1 rows.
  const half = Math.floor(period / 2);
  const even = period % 2 === 0;
  const trend = new Array(size).fill(null);
  for (let p = half; p + half < size; p++) {
    let total = 0;
    for (let q = p - half; q <= p + half; q++) {
      if (y[q] === null) {
        total = null;
        break;
      }
      total += even && (q === p - half || q === p + half) ? y[q] / 2 : y[q];
    }
    if (total !== null) trend[p] = total / period;
  }

  const sums = new Array(period).fill(0), counts = new Array(period).fill(0);
  for (let p = 0; p < size; p++) {
    if (trend[p] === null) continue;
    sums[p % period] += y[p] - trend[p];
    counts[p % period]++;
  }
  const means = sums.map((total, phase) => {
    if (!counts[phase]) {
      throw new Error(explain(`${w.fn}() found no row to read step ${phase + 1} of the cycle from.`, {
        Expected: `a value at every one of the ${period} steps of a cycle, on a row the trend covers`,
        Received: `${counts.filter((n) => n).length} of ${period} steps`,
        Source: `the ${w.alias} column in this query`,
        Fix: "fill the blanks in that column, or widen the partition so another cycle covers the step",
      }));
    }
    return total / counts[phase];
  });
  // Centred so one cycle of the pattern sums to zero: what it moves is the
  // level, and the level belongs to the trend.
  const centre = means.reduce((a, b) => a + b, 0) / period;
  const seasonal = means.map((m) => m - centre);

  const answer = { trend, seasonal, y };
  decomposed.set(ord, answer);
  return answer;
};

const frameBounds = (frame, pos, peer, size) => {
  const edge = ({ at }, fallback) => at === -Infinity ? 0 : at === Infinity ? size - 1 : at === 0 ? fallback : pos + at;
  // A range frame moves to the edge of the peer group; a rows frame counts rows.
  const lo = frame.mode === "range" && frame.start.at === 0 ? peer.first : edge(frame.start, pos);
  const hi = frame.mode === "range" && frame.end.at === 0 ? peer.last : edge(frame.end, pos);
  return [Math.max(0, lo), Math.min(size - 1, hi)];
};

// `peers` is the run of rows with the same order-by value, and `dense` its place among those runs. With no order by
// every row in the partition is a peer, which is what makes rank() all 1s. `seen` lives as long as the partition.
const winValue = (w, rows, ord, pos, { first, last, dense }, seen) => {
  const size = ord.length;
  const at = (p) => rows[ord[p]];
  const arg = (p) => (w.hidden.args.length ? at(p)[w.hidden.args[0]] : null);

  if (w.fn === "row_number") return pos + 1;
  if (w.fn === "rank") return first + 1;
  if (w.fn === "dense_rank") return dense;
  if (w.fn === "percent_rank") return size === 1 ? 0 : first / (size - 1);
  if (w.fn === "cume_dist") return (last + 1) / size;
  if (w.fn === "ntile") {
    const n = w.counted.length ? w.counted[0] : Number(w.args[0]);
    if (!Number.isInteger(n) || n < 1) {
      throw new Error(explain(`ntile() needs a whole number of buckets.`, {
        Expected: "a positive whole number, e.g. ntile(4)",
        Received: JSON.stringify(w.counted[0] ?? w.args[0] ?? null),
        Source: `the ${w.alias} column in this query`,
        Fix: "write ntile(4) over (...) for quartiles",
      }));
    }
    const big = size % n, small = Math.floor(size / n);
    const cut = big * (small + 1);
    return pos < cut ? Math.floor(pos / (small + 1)) + 1 : big + Math.floor((pos - cut) / small) + 1;
  }
  const missing = (v) => v === null || v === undefined;
  if (OFFSET.includes(w.fn)) {
    const back = w.fn === "lag";
    let want = w.counted.length ? Number(w.counted[0]) : 1;
    if (!w.ignoreNulls) {
      const p = pos + (back ? -want : want);
      return p >= 0 && p < size ? arg(p) : (w.counted.length > 1 ? w.counted[1] : null);
    }
    // ignore nulls: step over the rows that have no value, which is what makes
    // lag() a forward fill and last_value() an as-of read.
    for (let p = pos + (back ? -1 : 1); p >= 0 && p < size; p += back ? -1 : 1) {
      if (missing(arg(p))) continue;
      if (--want === 0) return arg(p);
    }
    return w.counted.length > 1 ? w.counted[1] : null;
  }
  if (DECOMPOSE.includes(w.fn)) {
    const { trend, seasonal, y } = decompose(w, rows, ord);
    if (w.fn === "trend") return trend[pos];
    const s = seasonal[pos % seasonal.length];
    if (w.fn === "seasonal") return s;
    return y[pos] === null ? null : y[pos] - s;
  }

  const [lo, hi] = frameBounds(w.frame, pos, { first, last }, size);
  // Peers, and every row of an unordered window, share one frame.
  if (seen.lo !== lo || seen.hi !== hi) Object.assign(seen, { lo, hi, value: frameValue(w, arg, lo, hi, seen.prefix) });
  return seen.value;
};

// `prefix[p]` is what sum, avg, count, min and max hold after rows 0 to p, so a running frame reads each row once. It
// grows only to the frame's end: a cell that no frame covers is never read, and so never refused.
// TODO: A window whose frame is long and does not start at the first row, or a running stddev or ignore-nulls scan, takes one pass instead of a pass per row.
// 1. Keep the answers identical, float sums included: a sliding sum that subtracts the row it leaves rounds differently.
// 2. min and max take a monotonic queue, count a difference of two prefixes, ignore nulls the index of the last filled row.
// 3. Bound the cells that a sum, avg or stddev over the other frames reads, and refuse past it with the counter.
const frameValue = (w, arg, lo, hi, prefix) => {
  const missing = (v) => v === null || v === undefined;
  if (hi < lo) return w.fn === "count" ? 0 : null;
  if (w.fn === "count" && w.star) return hi - lo + 1;
  if (["first_value", "last_value", "nth_value"].includes(w.fn)) {
    const n = w.fn === "nth_value" ? (w.counted.length ? w.counted[0] : 1) : 1;
    const step = w.fn === "last_value" ? -1 : 1;
    let want = n;
    for (let p = w.fn === "last_value" ? hi : lo; p >= lo && p <= hi; p += step) {
      if (w.ignoreNulls && missing(arg(p))) continue;
      if (--want === 0) return arg(p);
    }
    return null;
  }
  if (["sum", "avg", "count", "min", "max"].includes(w.fn)) {
    const add = ({ n, held }, p) => {
      const v = w.fn === "sum" || w.fn === "avg" ? winNum(w.fn, arg(p)) : arg(p);
      if (missing(v)) return { n, held };
      if (w.fn === "count") return { n: n + 1, held };
      if (w.fn === "sum" || w.fn === "avg") return { n: n + 1, held: held + v };
      const keep = n === 0 || (w.fn === "min" ? winCompare(v, held) < 0 : winCompare(v, held) > 0);
      return { n: n + 1, held: keep ? v : held };
    };
    let state = { n: 0, held: 0 };
    if (lo > 0) { for (let p = lo; p <= hi; p++) state = add(state, p); }
    else {
      for (let p = prefix.length; p <= hi; p++) prefix.push(add(prefix[p - 1] ?? state, p));
      state = prefix[hi];
    }
    if (w.fn === "count") return state.n;
    return state.n === 0 ? null : w.fn === "avg" ? state.held / state.n : state.held;
  }
  const xs = [];
  for (let p = lo; p <= hi; p++) {
    const n = winNum(w.fn, arg(p));
    if (n !== null) xs.push(n);
  }
  if (xs.length < 2) return null;
  const total = xs.reduce((a, b) => a + b, 0);
  const m = total / xs.length;
  return Math.sqrt(xs.reduce((a, b) => a + (b - m) ** 2, 0) / (xs.length - 1));
};

export const applyWindows = ({ columns, data }, { windows, qualify, limit, offset }, run) => {
  for (const w of windows) {
    const groups = new Map();
    data.forEach((row, i) => {
      const key = JSON.stringify(w.hidden.partition.map((k) => row[k] ?? null));
      if (!groups.has(key)) groups.set(key, []);
      groups.get(key).push(i);
    });
    for (const idxs of groups.values()) {
      // Stable: the engine's own row order breaks a tie, so repeated runs agree.
      const ord = [...idxs].sort((a, b) => {
        for (let j = 0; j < w.order.length; j++) {
          const c = winCompare(data[a][w.hidden.order[j]], data[b][w.hidden.order[j]]) * (w.order[j].desc ? -1 : 1);
          if (c) return c;
        }
        return a - b;
      });
      const seen = { prefix: [] };
      for (let first = 0, dense = 1, last; first < ord.length; first = last + 1, dense++) {
        const tied = (pos) => w.hidden.order.every((k) => winCompare(data[ord[first]][k], data[ord[pos]][k]) === 0);
        for (last = first; last + 1 < ord.length && tied(last + 1);) last++;
        for (let pos = first; pos <= last; pos++)
          data[ord[pos]][w.alias] = winValue(w, data, ord, pos, { first, last, dense }, seen);
      }
    }
  }
  for (const row of data) for (const key of Object.keys(row)) if (HIDDEN.test(key)) delete row[key];

  // The engine evaluates its own predicate over the finished rows: a hand-rolled
  // expression evaluator here would be a second SQL dialect to keep in step.
  let kept = data;
  if (qualify) {
    // AlaSQL reads an unknown column as undefined, so `qualify nope = 1` is
    // false for every row and the answer is an empty sheet rather than an error.
    const known = new Set([...columns.map((col) => col.columnid), ...windows.map((w) => w.alias)]);
    const text = blankStrings(qualify);
    for (const m of text.matchAll(/[A-Za-z_][A-Za-z0-9_]*/g)) {
      const word = m[0];
      const before = text[m.index - 1], after = text.slice(m.index + word.length);
      if (before === "." || /^\s*\(/.test(after)) continue;
      if (QUALIFY_WORDS.test(word) || known.has(word)) continue;
      const hit = nearest(word, [...known]);
      throw new Error(explain(`The qualify condition names "${word}", which this query does not return.`, {
        ...(hit ? { "Did you mean": hit } : { Available: [...known].join(", ") || "(no columns)" }),
        Source: `qualify ${qualify}`,
        Fix: hit ? `write ${hit} instead` : "the condition may only name columns the select list produces",
      }));
    }
    try {
      kept = run(`select * from ? where ${qualify}`, [data]);
    } catch (err) {
      throw new Error(explain(`I could not apply this qualify condition.`, {
        Received: qualify,
        Cause: err instanceof Error ? err.message.split("\n")[0] : String(err),
        Source: "the qualify clause of this query",
        Fix: "the condition may only name columns the query returns, including the window ones",
      }));
    }
  }
  for (const row of kept) for (const key of Object.keys(row)) if (LIFTED.test(key)) delete row[key];
  return {
    columns: columns.filter((col) => !HIDDEN.test(col.columnid) && !LIFTED.test(col.columnid)),
    data: limit === null || limit === undefined ? kept : kept.slice(offset, offset + limit),
  };
};

// --- result types
//
// A query column used to be typed by its name alone: whatever column of that
// name some loaded sheet declared, or text. So `cast(price as string) as price`
// still read usd, `count(*) as n` read text, and every sheet downstream of that
// query inherited the lie. A type is a property of the select item, so it is
// read off the select item.
//
// This is WINDOW_TYPES for the rest of the select list, and null means the same
// thing here as it does there: whatever its argument already was, which is what
// makes sum(amount_usd) usd and round(avg(price), 2) usd as well.
const SELECT_TYPES = {
  count: "int",
  sum: null,
  avg: null,
  min: null,
  max: null,
  round: null,
  min_text: "text",
  max_text: "text",
  ols: "json",
  logit: "json",
  ols_predict: "num",
  logit_predict: "num",
  kmeans: "json",
  kmeans_assign: "int",
  sample_uniform: "num",
  sample_normal: "num",
  sample_triangular: "num",
};

// A cast is the one expression whose type is stated rather than inferred — but
// only where AlaSQL performs the cast. `cast(x as text)`, `as bool` and `as json`
// pass the value through untouched, and `cast('2026-01-02' as date)` answers the
// string "26.01.02", so stating a type for any of those would be this bug again
// in a new place. They are absent, which lands them in the fallback.
const CAST_TYPES = {
  string: "text",
  varchar: "text",
  char: "text",
  int: "int",
  integer: "int",
  smallint: "int",
  bigint: "int",
  number: "num",
  float: "num",
  double: "num",
  decimal: "num",
  numeric: "num",
  boolean: "bool",
};

// How deep a select item is peeled before the type stops being worth chasing.
const SELECT_DEPTH = 8;

// Brackets are how AlaSQL quotes a name its parser will not take bare, and
// `[total]` is the same column as `total`. Every pass here that reads a name out
// of the query's own text reads it through this, or a quoted column is a
// different column to that pass than the bare one: a select item that loses the
// type hint it would have carried, an unpivot that wraps a second bracket round
// a name that already had one.
const bare = (text) => text.trim().replace(/^\[(.*)\]$/, "$1").trim();

const itemType = (expr, nameToType) => {
  let text = expr.trim();
  let averaged = false;
  for (let i = 0; i < SELECT_DEPTH; i++) {
    if (/^'(?:[^']|'')*'$/.test(text)) return "text";
    if (/^-?\d+(?:\.\d+)?$/.test(text)) return "num";
    const plain = bare(text).match(/^(?:[A-Za-z_][A-Za-z0-9_]*\s*\.\s*)?([A-Za-z_][A-Za-z0-9_]*)$/);
    // An average of whole numbers is not a whole number. Every other function
    // that follows its argument hands the type back untouched.
    if (plain) return averaged && nameToType[plain[1]] === "int" ? "num" : nameToType[plain[1]];
    const head = text.match(/^([A-Za-z_][A-Za-z0-9_]*)\s*\(/);
    if (!head) return undefined;
    const depth = topLevel(text);
    const open = head[0].length - 1;
    // The call has to be the whole item: `sum(a) + 1` is arithmetic, not a sum.
    if (closeAt(text, depth, open) !== text.length - 1) return undefined;
    const fn = head[1].toLowerCase();
    const args = splitAt(text, depth, open + 1, text.length - 1, depth[open] + 1)
      .map(([a, b]) => text.slice(a, b).trim());
    if (fn === "cast") {
      const as = findAt(text, depth, /\bas\b/gi, depth[open] + 1, open + 1, text.length - 1);
      return as ? CAST_TYPES[text.slice(as.index + 2, text.length - 1).trim().toLowerCase()] : undefined;
    }
    if (!(fn in SELECT_TYPES)) return undefined;
    if (SELECT_TYPES[fn]) return SELECT_TYPES[fn];
    if (!args.length) return undefined;
    averaged = averaged || fn === "avg";
    text = args[0];
  }
  return undefined;
};

/** The [start, end) of each top-level select item, empty when there is no select. */
const selectSpans = (code, depth) => {
  const select = findAt(code, depth, /\bselect\b/gi, 0);
  if (!select) return [];
  const listStart = select.index + select[0].length;
  const tail = findAt(
    code,
    depth,
    /\b(?:from|where|group|having|qualify|order|limit|offset|union|into)\b/gi,
    0,
    listStart,
  );
  return splitAt(code, depth, listStart, tail ? tail.index : code.length, 0);
};

/** The type each top-level select item produces, keyed by the name its column
 * will carry: its alias, or the column's own name.
 *
 * An item this cannot type is left out rather than guessed at, and the caller
 * falls back to the source column of that name, which is all typing did before
 * this existed. A type is a hint about an answer the engine already computed, so
 * an expression nobody anticipated costs the hint and never the answer.
 */
export const selectTypes = (raw, nameToType) => {
  const code = blankComments(raw);
  const depth = topLevel(code);
  const out = {};
  for (const [a, b] of selectSpans(code, depth)) {
    // The first `as` written at the item's own depth. The one inside
    // `cast(x as int)` sits a bracket deeper and is not an alias.
    const as = findAt(code, depth, /\bas\s+["'`[]?([A-Za-z_][A-Za-z0-9_]*)/gi, 0, a, b);
    const item = code.slice(a, b).trim();
    const name = as ? as[1] : bare(item).match(/^(?:[A-Za-z_][A-Za-z0-9_]*\s*\.\s*)?([A-Za-z_][A-Za-z0-9_]*)$/)?.[1];
    if (!name) continue;
    const type = itemType(as ? code.slice(a, as.index) : item, nameToType);
    if (type) out[name] = type;
  }
  return out;
};

// --- currencies
//
// Two amounts in different currencies have no sum. This reads the author's own text, so it sees only a
// select item that adds or subtracts bare columns, each one maybe wrapped in sum, avg, min, max, round or
// parentheses (a snippet body arrives in them), which are split again. The where clause, each join's on and
// each case are read the same way, as comparisons: both sides of one, and every then and else value of one
// case, share a currency, and a literal or a scalar multiple has none. The check is textual, not typed.
// `usd` counts as the code USD, so `usd` and `money:USD` mix. A name is read by itself, so the same name in two sheets
// stands for one column, and two currencies on it are refused whenever the statement adds it.
const currencyOf = (type) => type === "usd" ? "USD" : MONEY_SHAPE.test(type) ? type.slice(6) : null;

// convert(amount, 'USD', 'EUR', 0.92) is a term typed by its literal `to` code. The amount is a column that
// must already be in the `from` code. A `to` that is not a literal leaves the term untyped. Null for any other term.
const convertCall = (term) => {
  if (!/^convert\s*\(/i.test(term)) return null;
  const d = topLevel(term);
  const open = term.indexOf("(");
  if (closeAt(term, d, open) !== term.length - 1) return null;
  const args = splitAt(term, d, open + 1, term.length - 1, d[open] + 1).map(([a, b]) => term.slice(a, b).trim());
  if (args.length !== 4) return null;
  const literal = (arg) => arg.match(/^'([A-Z]{3})'$/)?.[1] ?? null;
  return { amount: args[0], from: literal(args[1]), to: literal(args[2]) };
};

// A wrapped item (a snippet body arrives in parentheses) is split again on its own top-level + and -.
const termsOf = (text, hops) => {
  let wrapped = false;
  for (let i = 0; i < SELECT_DEPTH; i++) {
    const head = text.match(/^(?:(?:sum|avg|min|max|round)\s*)?\(/i);
    if (!head) break;
    const d = topLevel(text);
    const open = head[0].length - 1;
    if (closeAt(text, d, open) !== text.length - 1) break;
    text = splitAt(text, d, open + 1, text.length - 1, d[open] + 1).map(([x, y]) => text.slice(x, y))[0] ?? "";
    text = text.trim();
    wrapped = true;
  }
  if (!wrapped || hops >= SELECT_DEPTH) return [text];
  const d = topLevel(text);
  const parts = [];
  let from = 0;
  for (let i = 0; i < text.length; i++) {
    if (d[i] === 0 && (text[i] === "+" || text[i] === "-")) {
      parts.push(text.slice(from, i));
      from = i + 1;
    }
  }
  parts.push(text.slice(from));
  return parts.length > 1 ? parts.flatMap((part) => termsOf(part.trim(), hops + 1)) : [text];
};

const NAME = /^(?:[A-Za-z_][A-Za-z0-9_]*\s*\.\s*)?([A-Za-z_][A-Za-z0-9_]*)$/;

// One term's currency, or null when it has none. A convert() call is checked against its amount's column
// and typed by its `to`. A name two loaded sheets type in two currencies is refused when `strict`, else the
// caller refuses it only beside a second term, so a comparison with a literal passes.
const typedTerm = (term, held, strict, label) => {
  const call = convertCall(term);
  if (call) {
    const column = bare(call.amount).match(NAME)?.[1];
    const sheets = call.from && column && held.get(column);
    const wrong = sheets && sheets.find((x) => currencyOf(x.type) !== call.from);
    if (wrong) {
      throw new Error(explain(`The column "${column}" is converted from the wrong currency.`, {
        Received: `${wrong.type} in @${wrong.id}, converted from '${call.from}'`,
        Expected: `the from code '${currencyOf(wrong.type)}', the currency the column is typed in`,
        Source: `the convert() call in ${label} of this query`,
        Fix: `write '${currencyOf(wrong.type)}' as the second argument, or convert a column in ${call.from}`,
      }));
    }
    return call.to ? { name: term, type: `money:${call.to}`, code: call.to } : null;
  }
  const name = bare(term).match(NAME)?.[1];
  const sheets = name && held.get(name);
  if (!sheets) return null;
  const codes = new Set(sheets.map((x) => currencyOf(x.type)));
  return { name, type: sheets[0].type, code: [...codes][0], sheets: codes.size > 1 ? sheets : null, strict };
};

const refuseClash = (seen, label) => {
  for (const x of seen) {
    if (x.sheets && (x.strict || seen.length > 1)) {
      throw new Error(explain(`The column "${x.name}" is typed in two currencies.`, {
        Received: x.sheets.map((y) => `${y.type} in @${y.id}`).join(", "),
        Expected: "one currency for one column name in a statement that adds, subtracts or compares it",
        Source: `${label} of this query`,
        Fix: `rename "${x.name}" in one sheet, or select it from one sheet only`,
      }));
    }
  }
  const first = seen[0];
  const clash = first && seen.find((x) => x.code !== first.code);
  if (clash) {
    throw new Error(explain(`This query mixes two currencies in ${label}.`, {
      Received: `"${first.name}" is ${first.type} and "${clash.name}" is ${clash.type}`,
      Expected: "amounts in one currency on both sides of +, - and every comparison",
      Source: `${label} of this query`,
      Fix: "convert one side first, or keep the two columns apart",
    }));
  }
};

const CONDITION = /[<>=]|\b(?:and|or|not|like|in|between|is)\b/gi;

// The terms of a clause's text: cut at every top-level + - comparison sign, `not`, `like`, `in` and
// `between`, then peeled by termsOf. A term that is not a bare column, a convert() call or a wrapped sum of
// them (a scalar multiple, a literal, a function) has no currency here. `and` / `or` start a new group,
// which the caller checks apart, except the `and` of a `between`. A group that is one parenthesised
// condition is read again from inside, and an `in (a, b)` list is one term per item. A term that is a bracketed
// condition answers true or false, which has no currency, so it is groups of its own. A `case` answers one of its
// values, whatever its whens compare, so it is no condition.
const clauseGroups = (written, hops = 0) => {
  // The arrow of a JSON field is neither a minus nor a comparison, and a name in backticks is the same name in brackets.
  const text = written.replaceAll("->", "  ").replace(/`([^`]*)`/g, "[$1]");
  if (hops > SELECT_DEPTH) {
    throw new Error(explain(`This condition nests brackets deeper than ${SELECT_DEPTH}.`, {
      Received: `${hops} levels in "${text.slice(0, 40)}"`,
      Source: "a where, case or on condition of this query",
      Fix: "flatten the brackets",
    }));
  }
  const d = topLevel(text);
  const breaks = [];
  const plain = new Set();
  let between = false;
  for (let m, re = /\b(?:and|or|between)\b/gi; (m = re.exec(text));) {
    if (d[m.index] !== 0) continue;
    const word = m[0].toLowerCase();
    if (word === "between") between = true;
    else if (word === "and" && between) {
      between = false;
      plain.add(m.index);
    } else { breaks.push([m.index, m[0].length]); }
  }
  let from = 0;
  const pieces = [];
  for (const [at, len] of breaks) {
    pieces.push([from, at]);
    from = at + len;
  }
  pieces.push([from, text.length]);
  const out = [];
  for (const [x, y] of pieces) {
    const piece = text.slice(x, y).trim().replace(/^not\s+/i, "");
    const open = piece.indexOf("(");
    if (open === 0 && closeAt(piece, topLevel(piece), 0) === piece.length - 1) {
      const inner = piece.slice(1, -1);
      if (!/^\s*select\b/i.test(inner)) {
        out.push(...clauseGroups(inner, hops + 1));
        continue;
      }
    }
    const cuts = [[x - 1, 1]];
    for (let i = x; i < y; i++) if (d[i] === 0 && "+-<>=!".includes(text[i])) cuts.push([i, 1]);
    for (let m, re = /\b(?:between|like|not|in)\b/gi; (m = re.exec(text));)
      if (m.index >= x && m.index < y && d[m.index] === 0) cuts.push([m.index, m[0].length]);
    for (const at of plain) if (at >= x && at < y) cuts.push([at, 3]);
    cuts.sort((a, b) => a[0] - b[0]);
    cuts.push([y, 0]);
    const terms = [];
    for (let k = 0; k + 1 < cuts.length; k++) {
      const term = text.slice(cuts[k][0] + cuts[k][1], cuts[k + 1][0]).trim();
      const td = topLevel(term);
      if (term.startsWith("(") && closeAt(term, td, 0) === term.length - 1 && !/^\(\s*select\b/i.test(term)) {
        for (const [a, b] of splitAt(term, td, 1, term.length - 1, td[0] + 1)) {
          let item = term.slice(a, b).trim();
          for (let i = 0; i < SELECT_DEPTH && item[0] === "("; i++) {
            if (closeAt(item, topLevel(item), 0) !== item.length - 1) break;
            item = item.slice(1, -1).trim();
          }
          const [before, ...cases] = blankStrings(item).split(/\bcase\b/i);
          const outside = cases.length ? `${before} ${cases.at(-1).split(/\bend\b/i).at(-1)}` : before;
          if (findAt(outside, topLevel(outside), CONDITION, 0)) out.push(...clauseGroups(item, hops + 1));
          else terms.push(...termsOf(`(${item})`, 0));
        }
      } else { terms.push(...termsOf(term, 0)); }
    }
    out.push(terms);
  }
  return out;
};

// Each case's then and else values share a currency; each when is read as a where comparison, against the
// operand of a `case x when y` form. Nested cases are told apart by a stack over the code with its string
// literals blanked.
const caseParts = (code) => {
  const flat = blankStrings(code);
  const stack = [];
  const done = [];
  for (let m, re = /\b(case|when|then|else|end)\b/gi; (m = re.exec(flat));) {
    const word = m[1].toLowerCase();
    if (word === "case") {
      stack.push({ kind: "case", from: re.lastIndex, whens: [], values: [] });
      continue;
    }
    const top = stack[stack.length - 1];
    if (!top) continue;
    if (top.kind === "case" && word === "when") top.operand = code.slice(top.from, m.index);
    if (top.kind === "when") top.whens.push(code.slice(top.from, m.index));
    if (top.kind === "then" || top.kind === "else") top.values.push(code.slice(top.from, m.index));
    if (word === "end") {
      const inner = stack.pop();
      done.push(inner);
      const parent = stack[stack.length - 1];
      if (parent && (parent.kind === "then" || parent.kind === "else")) parent.values.push(...inner.values);
    } else { Object.assign(top, { kind: word, from: re.lastIndex }); }
  }
  return done;
};

const rejectMixedCurrency = (code, colsOf) => {
  const held = new Map();
  for (const [id, cols] of Object.entries(colsOf ?? {})) {
    for (const col of cols) {
      if (!currencyOf(col.type)) continue;
      held.set(col.name, [...(held.get(col.name) ?? []), { id, type: col.type }]);
    }
  }
  if (!held.size) return;
  const depth = topLevel(code);
  for (const [a, whole] of selectSpans(code, depth)) {
    const b = findAt(code, depth, /\bas\b/gi, 0, a, whole)?.index ?? whole;
    const cuts = [a - 1];
    for (let i = a; i < b; i++) if (depth[i] === 0 && (code[i] === "+" || code[i] === "-")) cuts.push(i);
    cuts.push(b);
    const seen = [];
    for (let k = 0; k + 1 < cuts.length; k++) {
      let text = code.slice(cuts[k] + 1, cuts[k + 1]).trim();
      // An alias written without `as`, and the dot of a qualified name stays whole.
      const unaliased = text.replace(/\s+(?:"[^"]*"|`[^`]*`|[A-Za-z_][A-Za-z0-9_]*)$/, "");
      if (unaliased && !unaliased.endsWith(".")) text = unaliased;
      for (const term of termsOf(text, 0)) {
        const typed = typedTerm(term, held, true, "the select list");
        if (typed) seen.push(typed);
      }
    }
    refuseClash(seen, "the select list");
  }
  const check = (text, label) => {
    for (const terms of clauseGroups(text))
      refuseClash(terms.map((t) => typedTerm(t, held, false, label)).filter(Boolean), label);
  };
  const ends = /\b(?:group|having|qualify|order|limit|offset|union|into)\b/gi;
  const where = findAt(code, depth, /\bwhere\b/gi, 0);
  if (where) {
    const from = where.index + where[0].length;
    check(code.slice(from, findAt(code, depth, ends, 0, from)?.index ?? code.length), "the where clause");
  }
  const joinEnds =
    /\b(?:join|inner|left|right|full|cross|natural|on|where|group|having|qualify|order|limit|offset|union|into)\b/gi;
  for (let on = findAt(code, depth, /\bon\b/gi, 0); on;) {
    const from = on.index + on[0].length;
    const end = findAt(code, depth, joinEnds, 0, from)?.index ?? code.length;
    check(code.slice(from, end), "a join's on");
    on = findAt(code, depth, /\bon\b/gi, 0, end);
  }
  for (const { whens, values, operand = "" } of caseParts(code)) {
    for (const when of whens) check(operand.trim() ? `${operand} = ${when}` : when, "a case");
    check(values.join(" + "), "a case");
  }
};

// --- pivot and unpivot
//
// AlaSQL's own `pivot` works, with one trap: an in-list of quoted strings
// matches nothing and returns zero rows instead of failing. `unpivot` is worse
// — it drops every column that is not being unpivoted, and the value column too
// once you name it in the select list — so it never reaches the engine either.
// Both run before the window pass, on SQL that scanRefs has already rewritten.

const checkPivot = (code) => {
  const m = code.match(/\bpivot\s*\([\s\S]*?\bin\s*\(([^()]*)\)/i);
  if (!m || !m[1].includes("'")) return;
  throw new Error(explain(`A pivot in-list takes column names, not quoted text.`, {
    Received: m[1].trim(),
    Cause: "AlaSQL matches a quoted value against no column at all and answers with zero rows rather than failing",
    Source: "the pivot clause in this query",
    Fix: "write the names bare or in brackets, e.g. in ([jan], [feb])",
  }));
};

export const rewriteUnpivot = (code, columnsOf) => {
  if (!/\bunpivot\b/i.test(blankStrings(code))) return code;
  const depth = topLevel(code);
  const re = /SHEET\('([^']+)'\)\s*(?:as\s+)?([A-Za-z_][A-Za-z0-9_]*\s+)?unpivot\s*\(/gi;
  const edits = [];
  for (let m; (m = re.exec(code));) {
    const open = m.index + m[0].length - 1;
    const close = closeParen(code, depth, open);
    const spec = code.slice(open + 1, close);
    const ident = "[A-Za-z_][A-Za-z0-9_]*|\\[[^\\]]*\\]";
    const parsed = spec.match(new RegExp(`^\\s*(${ident})\\s+for\\s+(${ident})\\s+in\\s*\\(([\\s\\S]+)\\)\\s*$`, "i"));
    if (!parsed) {
      throw new Error(explain(`I cannot read this unpivot clause.`, {
        Expected: "unpivot (<value column> for <name column> in (col, col, ...))",
        Received: `unpivot (${spec.trim()})`,
        Source: "the from clause of this query",
        Fix: "e.g. unpivot (amount for month in (jan, feb, mar))",
      }));
    }
    const [value, name] = [bare(parsed[1]), bare(parsed[2])];
    // The ident pattern above admits a bracketed name, whose content is anything
    // but a `]` -- a space, a quote, another `[` -- and both of these are
    // spliced straight back out inside brackets below. The in-list beside them
    // is already held to a bare column name, so all three names in one clause
    // obey the one rule rather than two.
    for (const [what, col] of [["value column", value], ["name column", name]]) {
      if (/^[A-Za-z_][A-Za-z0-9_]*$/.test(col)) continue;
      throw new Error(explain(`An unpivot's ${what} takes a column name.`, {
        Expected: "a column name in letters, digits and underscores, e.g. amount",
        Received: col,
        Source: `unpivot (${spec.trim()})`,
        Fix: `write the ${what} as a bare name, e.g. unpivot (amount for month in (jan, feb))`,
      }));
    }
    const wide = parsed[3].split(",").map(bare);
    for (const col of wide) {
      if (/^[A-Za-z_][A-Za-z0-9_]*$/.test(col)) continue;
      throw new Error(explain(`An unpivot in-list takes column names, not values.`, {
        Received: col,
        Source: `unpivot (${spec.trim()})`,
        Fix: "name the wide columns themselves, e.g. in (jan, feb, mar)",
      }));
    }
    const id = m[1];
    const known = (columnsOf[id] ?? []).map((col) => col.name);
    for (const col of wide) {
      if (known.includes(col)) continue;
      const hit = nearest(col, known);
      throw new Error(explain(`The sheet @${id} has no column named "${col}" to unpivot.`, {
        ...(hit ? { "Did you mean": hit } : { Available: known.join(", ") || "(no columns)" }),
        Source: `unpivot (${spec.trim()})`,
        Fix: hit ? `write ${hit} instead` : "check the column names in the sheet's type row",
      }));
    }
    const keys = known.filter((col) => !wide.includes(col));
    const alias = (m[2] ?? "").trim() || `unpivoted`;
    const branches = wide.map((col) =>
      `select ${
        [...keys.map((k) => `[${k}]`), `'${col}' as [${name}]`, `[${col}] as [${value}]`].join(", ")
      } from SHEET('${id}')`
    );
    edits.push([m.index, close + 1, `(${branches.join(" union all ")}) ${alias}`]);
  }
  if (!edits.length) {
    throw new Error(explain(`unpivot reads a sheet, not a subquery.`, {
      Expected: "@type:doc_id unpivot (<value> for <name> in (col, ...))",
      Received: code.trim().slice(0, 80),
      Cause: "the wide columns are read from the sheet's own type row, which a subquery does not have",
      Source: "the from clause of this query",
      Fix: "materialize the subquery as its own query sheet, then unpivot that",
    }));
  }
  let out = code;
  for (const [a, b, text] of edits.sort((x, y) => y[0] - x[0])) out = out.slice(0, a) + text + out.slice(b);
  return out;
};

/** `min(x)` and `max(x)` over a text column, pointed at the two aggregates that
 * can answer them.
 *
 * min() and max() compare numbers, bigints and dates, and turn a text value into
 * undefined, because a column of numbers held as text would sort "10" before "9".
 * min_text()/max_text() are ours and compare as text; this pass aims the call at
 * them whenever the argument is a column the loaded sheets type as text.
 *
 * Rewriting the call is the fix available to us. src/alasql.mjs is a minified
 * bundle `deno task vendor` regenerates from deno.json, so a patch to the engine
 * would not survive the next re-vendor.
 *
 * Only a bare column name, and only one that every sheet holding it types as
 * text. An expression, a name nothing loaded holds, and a name typed two ways
 * are all left alone and land on checkResultColumns()'s message, which still
 * names min_text() as the way out.
 *
 * Two calls it must not touch. One inside a string literal is not a call at all,
 * which is what the depth array says. A window is: `min(x) over (...)` is
 * computed by applyWindows, whose comparison already handles text, and
 * rewriteWindows finds it by the name this pass would have changed.
 *
 * An unaliased call is renamed with its column: `min(code)` answers under
 * `min_text(code)` rather than `MIN(code)`. selectTypes reads the author's own
 * text, before this pass runs, so the result type is the same either way.
 */
export const MAX_EXTREMES = 100;

// AlaSQL reserves `convert(` for its own two-argument cast, and a four-argument call does not parse. A bracketed
// name reaches alasql.fn.convert instead.
// REVIEW: Every `convert(` outside a string is ours, so AlaSQL's CONVERT(expr, type) cast is unreachable. Alternative:
// rewrite only four-argument calls. It costs an argument counter in this text pass, for a cast no sheet uses.
const rewriteConvert = (code) => {
  const depth = topLevel(code);
  return code.replace(
    /\bconvert(\s*)\(/gi,
    (whole, space, at) => depth[at + whole.length - 1] < 0 ? whole : `[convert]${space}(`,
  );
};

export const rewriteExtremes = (code, colsOf) => {
  const text = new Map();
  for (const cols of Object.values(colsOf ?? {})) {
    for (const col of cols) {
      const is = textType(col.type);
      text.set(col.name, text.has(col.name) ? text.get(col.name) && is : is);
    }
  }
  if (![...text.values()].some(Boolean)) return code;

  // A name the query invents for itself. `select min(a) from (select n as a ...)`
  // is a number wearing the name of somebody's text column, and comparing it as
  // text answers "10" for a minimum of 9 -- the silent wrong answer this whole
  // pass exists to remove, put back one level down. Scope is not something a
  // regex can see, so an aliased name is simply not rewritten.
  const aliased = new Set(
    [...code.matchAll(/\bas\s+["'`[]?([A-Za-z_][A-Za-z0-9_]*)/gi)].map((m) => m[1]),
  );

  const depth = topLevel(code);
  const edits = [];
  const re = /\b(min|max)\s*\(/gi;
  let seen = 0;
  for (let m; (m = re.exec(code));) {
    // Bounded like every other loop here, and the message carries the counter.
    // Each unclosed call below costs a scan to the end of the statement, so
    // without this a body of nothing but `min(` is quadratic -- 80KB took 1.5s
    // on the machine this was written on, and BODY_CAP is 1MiB.
    if (++seen > MAX_EXTREMES) {
      throw new Error(explain(`This query calls min() or max() more than ${MAX_EXTREMES} times.`, {
        Limit: `${MAX_EXTREMES} min() and max() calls in one statement`,
        Received: `at least ${seen}`,
        Source: "the select list of this query",
        Fix: "split the query, or aggregate in a subquery first",
      }));
    }
    const open = m.index + m[0].length - 1;
    if (depth[open] < 0) continue;
    const close = closeAt(code, depth, open);
    // Unbalanced, so this is not SQL the engine will accept either. Stop rather
    // than scan to the end for every call after it, and let the engine be the
    // one that points at the character.
    if (close < 0) return code;
    if (/^\s*over\b/i.test(code.slice(close + 1))) continue;
    const arg = bare(code.slice(open + 1, close)).replace(/^[A-Za-z_][A-Za-z0-9_]*\s*\.\s*/, "");
    if (!/^[A-Za-z_][A-Za-z0-9_]*$/.test(arg) || !text.get(arg) || aliased.has(arg)) continue;
    // Lowercase whatever the author wrote: register() defines min_text and
    // MIN_TEXT and nothing between, so `MIN(` used to be rewritten to a
    // `MIN_text` that does not exist and died as a raw TypeError.
    edits.push([m.index, m.index + m[1].length, `${m[1].toLowerCase()}_text`]);
  }
  let out = code;
  for (const [a, b, name] of edits.sort((x, y) => y[0] - x[0])) out = out.slice(0, a) + name + out.slice(b);
  return out;
};

// --- charts
//
// A chart is a sheet: a source ref, a kind, the two columns to plot, and
// optionally the column that splits them into series. Both engines build the
// same query out of that, so the picture the page draws and the rows the server
// exports are the same answer.

// One of the columns a generated statement names, quoted for the engine.
// `total`, `store` and `class` are AlaSQL keywords that will not parse as a bare
// identifier, so a column named one of them used to reach the reader as a parse
// error with a caret into SQL nobody wrote. Brackets are what AlaSQL quotes a
// name with, and a name holding a `]` is refused below rather than quoted, which
// is what keeps every statement built out of this well formed. `whose` is the
// thing that named the column -- a chart, a cohort table -- because the refusal
// is read beside the settings it is about.
const chartIdent = (whose, what, value) => {
  // Typed, not coerced: /^[A-Za-z_]\w*$/.test(NaN) reads the string "NaN" and
  // passes, which would splice a bare NaN into the select list.
  if (typeof value === "string" && /^[A-Za-z_][A-Za-z0-9_]*$/.test(value)) return `[${value}]`;
  throw new Error(explain(`A ${whose}'s ${what} has to be a column name.`, {
    Expected: "a plain column name, e.g. month",
    Received: show(value),
    Source: `this ${whose}'s settings`,
    Fix: `pick a column from the sheet the ${whose} reads`,
  }));
};

// Only what a query can reference: the page refuses any other prefix while
// loading, and a statement that runs on the server but not in the page is worse
// than one refused in both.
const writtenFrom = (whose, source) => {
  if (!/^@(?:table|query):[A-Za-z0-9_-]+$/.test(source ?? "")) {
    throw new Error(explain(`A ${whose} reads one table or query sheet.`, {
      Expected: "@table:doc_id or @query:doc_id",
      Received: show(source ?? null),
      Source: `this ${whose}'s settings`,
      Fix: `build the ${whose} from a table or query sheet, e.g. @table:orders`,
    }));
  }
};

// Every way a chart may be drawn, and the one list of them: `kindSpec` in
// src/Main.elm is this list on the other side of the wire, and browser_test.ts
// fails when the two stop agreeing. A kind nobody draws used to render as a
// line and say nothing, so a typo survived in the document forever.
//
// `box` is the one kind that changes the query. Every other chart reads one row
// per point and asks the page to draw it; a box is five numbers about the rows
// that share an x, and there is no way to carry five numbers on a point whose
// whole shape is one. So it aggregates here, where the sheet's own rows still
// are, rather than in a second reader on the page that the server's export and
// the MCP read would not have.
export const CHART_KINDS = ["line", "bar", "area", "scatter", "kpi", "box"];

// The quartiles a box is drawn from, in the order it draws them. Written down
// once because the select list and the page's reader have to name the same five
// columns, and a sixth would otherwise mean editing two lists that look
// unrelated.
const BOX_QUANTILES = [["q1", 0.25], ["med", 0.5], ["q3", 0.75]];

export const chartSql = ({ source, kind = "line", x, y, y2 = "", series = "" }) => {
  writtenFrom("chart", source);
  // A chart that was never given a kind is a line, which is what the page's own
  // decoder defaults to. Anything else that is not on the list is refused.
  if (!CHART_KINDS.includes(kind)) {
    // show(), never JSON.stringify: a chart document can hold a megabyte in that
    // field, and stringifying it twice is a two-megabyte message in the error
    // log. show() shortens, and says "number NaN" where JSON says "null".
    const meant = typeof kind === "string" ? nearest(kind, CHART_KINDS) : undefined;
    throw new Error(explain(`That is not a kind of chart.`, {
      Expected: CHART_KINDS.join(", "),
      Received: show(kind),
      "Did you mean": meant,
      Source: "this chart's settings",
      Fix: meant ? `set the kind to ${meant}` : `set the kind to one of ${CHART_KINDS.join(", ")}`,
    }));
  }
  const across = chartIdent("chart", "x column", x);
  const up = chartIdent("chart", "y column", y);
  // A box already splits its rows -- the five numbers per x are the split -- so
  // a second way to split them is a question with two answers. Refused by name
  // rather than ignored: a series box drawn as a plain one is a picture of rows
  // somebody thinks are separate.
  if (kind === "box") {
    for (const [what, value] of [["series column", series], ["second y column", y2]]) {
      if (value !== "") {
        throw new Error(explain(`A box chart is already the spread of its rows, so it takes no ${what}.`, {
          Expected: "a box chart with an x column and a y column and nothing else",
          Received: `${what} ${show(value)}`,
          Source: "this chart's settings",
          Fix: `clear the ${what}, or pick a kind that draws one`,
        }));
      }
    }
    const spread = BOX_QUANTILES.map(([name, at]) => `percentile(array(${up}), ${at}) as ${name}`).join(", ");
    // A blank cell is dropped, the way every other kind of chart drops a row
    // whose y does not read as a number. It is filtered here and not left to the
    // aggregate because `percentile` refuses a null outright: one blank cell
    // anywhere in the column took down the whole chart, every group of it,
    // including the groups that had nothing wrong with them -- and a blank cell
    // is the normal state of a spreadsheet, not an error in one. A group whose
    // every cell is blank has no rows left and simply does not appear, which is
    // what "nothing to draw here" looks like on every other kind.
    return `select ${across} as x, min(${up}) as lo, ${spread}, max(${up}) as hi from ${source} where ${up} is not null group by ${across} order by 1`;
  }
  // A tile is one number and its change, so there is no second scale to put a
  // second column on. Refused rather than dropped, for the reason every other
  // unread field here is: a document holding a y2 nobody draws is a chart whose
  // settings lie about what is on screen.
  if (y2 !== "" && kind === "kpi") {
    throw new Error(explain(`A kpi tile draws one number, so it has no second scale.`, {
      Expected: "a kpi with one y column",
      Received: `second y column ${show(y2)}`,
      Source: "this chart's settings",
      Fix: "clear the second y column, or draw this as a line",
    }));
  }
  // The second scale rides the same row as the first: one statement, one pass
  // over the source, and two columns the page gives two axes to.
  const plot = y2 === ""
    ? `${across} as x, ${up} as y`
    : `${across} as x, ${up} as y, ${chartIdent("chart", "second y column", y2)} as y2`;
  // Ordered by the x column, so the line is drawn in the order it is read and
  // two runs of the same chart agree; by the series first when there is one, so
  // each series arrives whole and in that same order. Absent or blank is the one
  // unnamed series every chart drew before there was more than one: clearing the
  // box in the page writes "", and a chart that broke when you emptied a field
  // you never filled is worse than one series. Anything else goes through
  // chartIdent, so a series held as a number -- or as a null somebody hand-wrote
  // into the document -- is refused by name the way an x column is rather than
  // quietly drawing one series.
  //
  // The series' position is counted and not typed: it is the third column of a
  // chart with one scale and the fourth of a chart with two, and `order by 3` on
  // the second of those sorts by the second scale's values.
  return series === ""
    ? `select ${plot} from ${source} order by 1`
    : `select ${plot}, ${chartIdent("chart", "series column", series)} as series from ${source} order by ${
      y2 === "" ? 3 : 4
    }, 1`;
};

// --- cohorts
//
// A cohort table, written once. `chartSql` runs on every read of a chart sheet,
// because a chart keeps its settings and nothing else; this runs at creation
// instead -- the text it answers becomes an ordinary query sheet's `code`, which
// its owner then edits, and there is no cohort sheet type for anything to build
// it from a second time.

// How much of `date_trunc`'s ISO string names the cohort. ISO 8601 writes a year
// in four characters, a month in seven and a day in ten, and a quarter and a
// week truncate to a day. One entry per unit `UNITS` lists, and these keys are
// what a grain is checked against rather than that list: a unit added there with
// no width here is refused by name rather than reaching `substr` as an undefined
// length.
const COHORT_LABEL = { year: 4, quarter: 10, month: 7, week: 10, day: 10, hour: 13, minute: 16, second: 19 };

const refuseTaken = (whose, fields) => {
  for (const [what, column, taken] of fields) {
    if (taken.includes(column)) {
      throw new Error(explain(`A ${whose}'s ${what} has to be a column it does not already name.`, {
        Expected: `a ${what} other than ${taken.join(", ")}`,
        Received: show(column),
        Source: `this ${whose}'s settings`,
        Fix: `rename that column in the sheet, or pick a different ${what}`,
      }));
    }
  }
};

export const cohortSql = ({ source, date, key, value = "", grain }) => {
  writtenFrom("cohort table", source);
  if (!Object.hasOwn(COHORT_LABEL, grain)) {
    const grains = Object.keys(COHORT_LABEL);
    const meant = typeof grain === "string" ? nearest(grain, grains) : undefined;
    throw new Error(explain(`That is not a period to group a cohort by.`, {
      Expected: grains.join(", "),
      Received: show(grain),
      "Did you mean": meant,
      Source: "this cohort table's settings",
      Fix: meant ? `group the cohort by ${meant}` : `group the cohort by one of ${grains.join(", ")}`,
    }));
  }
  const when = chartIdent("cohort table", "date column", date);
  const who = chartIdent("cohort table", "key column", key);
  // A cohort table with no value column counts its keys and nothing else, the
  // way a chart with no series draws one. Blank is what the page writes for a
  // sheet holding no money column, and a sheet that broke over an empty field
  // nobody filled is worse than a table of counts.
  const amount = value === "" ? "" : chartIdent("cohort table", "value column", value);
  const period = `${grain}_no`;
  // The names this statement gives columns of its own. A source column spelled
  // one of them lands in the generated SQL twice, and AlaSQL answers rows rather
  // than refusing: a key named `cohort` is joined against the truncated first
  // date and matches nothing, so the table comes back empty; one named
  // `<grain>_no` overwrites the period number in every row; and a value summed
  // off the key or the date column is text AlaSQL drops, so the field is missing
  // from every row rather than zero. Which collisions corrupt and which happen
  // to survive is AlaSQL's own alias shadowing, which promises nothing, so all
  // of them are refused. A blank value is no column and collides with none of
  // them, because `chartIdent` has already refused an empty date and key.
  const named = ["cohort", "first_seen", "active", period];
  refuseTaken("cohort table", [
    ["date column", date, named],
    ["key column", key, named],
    ["value column", value, [...named, date, key]],
  ]);
  // `min_text` and not `min`: `min` drops text and a date column reaches
  // the engine as the ISO text it is stored as, so the first period a key appears
  // in would be null for every key.
  const first =
    `select ${who}, date_trunc('${grain}', first_seen) as cohort from (select ${who}, min_text(${when}) as first_seen from ${source} group by ${who})`;
  const carried = amount === "" ? "" : `, o.${amount} as ${amount}`;
  const each = `select substr(c.cohort, 1, ${
    COHORT_LABEL[grain]
  }) as cohort, date_diff('${grain}', c.cohort, o.${when}) as ${period}, o.${who} as ${who}${carried} from ${source} o join (${first}) c on c.${who} = o.${who}`;
  const measures = amount === ""
    ? ""
    : `, round(sum(${amount}), 2) as ${amount}, round(sum(${amount}) / count(distinct ${who}), 2) as [${value}_per_active]`;
  return `select cohort, ${period}, count(distinct ${who}) as active${measures} from (${each}) group by cohort, ${period} order by cohort, ${period}`;
};

// --- scores
//
// Recency, frequency and monetary scores per key, written once the way a cohort
// table is. This is quantile scoring and not clustering, which is `kmeansSql`'s
// job: no distances, no centroids and no combined segment label. Each score is
// `ntile` over one measure, and the
// highest bucket is the best: the most recent, the most frequent, the most
// spent. Recency orders by the last date seen and never by `now()`, so the two
// hosts answer the same scores on different days. `applyWindows` splits a tie
// in the order the rows arrive, which the outer `order by` makes key order.

// Percentiles are the finest grade anybody names. Past them a score is a row
// rank, which `row_number()` already answers.
const RFM_BUCKETS_MAX = 100;

export const rfmSql = ({ source, date, key, value, buckets }) => {
  writtenFrom("score table", source);
  if (!Number.isInteger(buckets) || buckets < 2 || buckets > RFM_BUCKETS_MAX) {
    throw new Error(explain(`A score table's buckets have to be a whole number from 2 to ${RFM_BUCKETS_MAX}.`, {
      Expected: `a whole number from 2 to ${RFM_BUCKETS_MAX}, e.g. 5`,
      Received: show(buckets ?? null),
      Source: "this score table's settings",
      Fix: "score into 5 buckets, the usual RFM scale",
    }));
  }
  const when = chartIdent("score table", "date column", date);
  const who = chartIdent("score table", "key column", key);
  const amount = chartIdent("score table", "value column", value);
  // A source column spelled like an output name lands in the generated SQL
  // twice, and AlaSQL's alias shadowing decides which one a row keeps.
  const named = ["last_seen", "orders", "r", "f", "m"];
  refuseTaken("score table", [
    ["date column", date, named],
    ["key column", key, [...named, date]],
    ["value column", value, [...named, date, key]],
  ]);
  // `max_text` and not `max`: `max` drops text, and a date reaches the
  // engine as its ISO text.
  const each =
    `select ${who}, max_text(${when}) as last_seen, count(*) as orders, round(sum(${amount}), 2) as ${amount} from ${source} group by ${who}`;
  const score = (measure, name) => `ntile(${buckets}) over (order by ${measure}) as ${name}`;
  return `select ${who}, last_seen, orders, ${amount}, ${score("last_seen", "r")}, ${score("orders", "f")}, ${
    score(amount, "m")
  } from (${each}) order by ${who}`;
};

// --- segments
//
// A k-means segment table, written once the way a cohort table is: every source
// row's key and clustered columns, and the 1-based segment `kmeans_assign`
// reads back off one `kmeans` over the whole source. Scaling stays the
// author's: the statement divides nothing, so a column in dollars outweighs one
// in years until the owner rescales it in the code.

// Past this a segmentation is a list nobody reads as segments, and every pass
// costs points times k.
const KMEANS_K_MAX = 20;
// With KMEANS_POINTS in register(), this bounds one pass of `kmeans`: points
// times k times dimensions.
export const KMEANS_DIMS = 12;

export const kmeansSql = ({ source, key, columns, k }) => {
  writtenFrom("segment table", source);
  if (!Number.isInteger(k) || k < 2 || k > KMEANS_K_MAX) {
    throw new Error(explain(`A segment table's k has to be a whole number from 2 to ${KMEANS_K_MAX}.`, {
      Expected: `a whole number of segments from 2 to ${KMEANS_K_MAX}, e.g. 3`,
      Received: show(k ?? null),
      Source: "this segment table's settings",
      Fix: "ask for the number of segments you mean to read, e.g. 3",
    }));
  }
  if (!Array.isArray(columns) || !columns.length || columns.length > KMEANS_DIMS) {
    throw new Error(explain(`A segment table clusters on 1 to ${KMEANS_DIMS} columns.`, {
      Expected: `a list of 1 to ${KMEANS_DIMS} column names, e.g. ["lat", "lon"]`,
      Received: show(columns ?? null),
      Source: "this segment table's settings",
      Fix: "list the numeric columns that tell the segments apart",
    }));
  }
  const who = chartIdent("segment table", "key column", key);
  const on = columns.map((column) => chartIdent("segment table", "clustered column", column));
  // A source column spelled like the output name lands in the generated SQL
  // twice, and AlaSQL's alias shadowing decides which one a row keeps.
  refuseTaken("segment table", [
    ["key column", key, ["segment"]],
    ...columns.map((column, i) => ["clustered column", column, ["segment", key, ...columns.slice(0, i)]]),
  ]);
  const point = on.map((column) => `s.${column}`).join(", ");
  return `select s.${who}, ${point}, kmeans_assign(m.centroids, ${point}) as segment from ${source} s, (select kmeans(${k}, ${
    on.map((column) => `array(${column})`).join(", ")
  }) as centroids from ${source}) m order by segment, s.${who}`;
};

// --- resolving a query's sheet references
//
// Both engines do the same three things before AlaSQL sees anything: load every
// sheet the query names, check what only a loaded sheet can be checked against,
// and lift the windows out. Where the sheets come from is the only real
// difference — a database and an access check on the server, a library entry or
// an automerge document in the page — so that is the part each one passes in.

/** A sheet's rows keyed by column name, which is the shape a query reads. */
export const toRecords = ([cols, ...rows]) =>
  rows.map((row) =>
    Object.fromEntries(
      Object.values(cols).map((c) => [c.name, row[c.key] instanceof Date ? row[c.key].toJSON() : row[c.key] ?? null]),
    )
  );

/** Load every sheet a query names, in the order it names them.
 *
 * `fetch(id)` returns one as `[cols, ...rows]`. `onLoad(id, rows)` runs after
 * each, which is where the server spends its row budget; the page has no budget.
 * `describing` skips the column-type check, because a sheet whose cells are wrong
 * is exactly the sheet `describe` exists to inspect. `stages`, when given,
 * collects one timed row per load; a plain run passes none.
 */
export const loadRefs = async (ids, { path, describing, fetch, onLoad, stages }) => {
  const docs = {}, colsOf = {};
  const far = [...new Set(ids)].filter(codexRef);
  if (far.length > CODEX_REFS_MAX) {
    throw new Error(
      explain(`This query reads ${far.length} codex table refs, and one run opens at most ${CODEX_REFS_MAX}.`, {
        Expected: `at most ${CODEX_REFS_MAX} distinct @codex-db:<id>/<table> refs`,
        Received: far.length,
        Source: far.slice(0, CODEX_REFS_MAX).map((id) => "@" + id).join(", ") + ", ...",
        Fix: "read the tables in separate queries, or filter each ref so one ref serves",
      }),
    );
  }
  for (const id of ids) {
    if (docs[id]) continue;
    checkRefPath(path, id);
    await timed(stages, `load @${id}`, null, async () => {
      const sheet = await fetch(id);
      colsOf[id] = Object.values(sheet[0]);
      docs[id] = toRecords(sheet);
      await onLoad(id, docs[id]);
      // Only table sheets: a query column keeps its source column's declared type,
      // so `cast(price as string) as price` would trip a check meant for a bad cell.
      if (!describing && id.startsWith("table:")) checkColumnTypes(id, colsOf[id], docs[id]);
      return docs[id];
    }, (rows) => rows.length);
  }
  return { docs, colsOf };
};

/** Everything the engine cannot be trusted with, in the order it has to happen:
 * a cell reference needs its sheet loaded to be checked, unpivot needs its column
 * names, and a window has to be lifted out of whatever those two produce.
 *
 * The extremes pass reads the author's own call, so it runs before either
 * rewrite touches the text -- and before the window pass, which would otherwise
 * be handed a `min_text` it does not know by that name.
 */
export const planQuery = (sql, cells, docs, colsOf) => {
  checkCells(cells, docs, colsOf);
  checkJoinRows(sql, docs);
  checkPivot(sql);
  rejectMixedCurrency(sql, colsOf);
  return rewriteWindows(rewriteUnpivot(rewriteConvert(rewriteExtremes(sql, colsOf)), colsOf));
};

// --- registration

// AlaSQL compiles a statement to JavaScript text, and most names and literals go into it as they were written. A query is
// a stranger's: on the page it would run beside the reader's session. On the server it runs in a worker that reads
// nothing but its own rows. So a parsed statement is read before it is compiled, and only what is known to be data passes.
// NOTE: A list of the parts a query may hold. Alternative: a list of the parts it may not. Each part nobody thought of is then a way in, and AlaSQL has raw JavaScript literals, file readers, shared tables and method calls.
const PARTS = [
  "Select",
  "Search",
  "Expression",
  "Op",
  "UniOp",
  "Column",
  "Table",
  "Join",
  "StringValue",
  "NumValue",
  "LogicValue",
  "NullValue",
  "ParamValue",
  "VarValue",
  "FuncValue",
  "AggrValue",
  "ArrayValue",
  "CaseValue",
  "ExistsValue",
  "OrderExpression",
  "GroupExpression",
  "Convert",
  "Json",
];
// What the shop's templates walk a response with. Every other selector runs an expression or writes what it walks.
const SELECTORS = ["PROP", "CHILD", "AS", "RETURN"];
const walksOnly = ({ selectors = [] }) =>
  selectors.every(({ srchid, args }) => SELECTORS.includes(srchid) && !(srchid === "AS" && args[0] === "params"));
const checkParts = (ast, kinds) => {
  const refuse = (what, fix) => {
    throw new Error(explain(`A query cannot hold ${what}.`, {
      Expected: "one select or search statement, made of names, literals, operators and functions",
      Source: "the SQL in this query",
      Fix: fix,
    }));
  };
  const statements = ast.statements.filter(Boolean);
  if (statements.length !== 1 || !["Select", "Search"].includes(kinds.get(statements[0].constructor))) {
    refuse(
      statements.length > 1 ? "more than one statement" : "a statement that is not a select or a search",
      "write one select; put a `with` step in a from-clause subquery or in its own query sheet",
    );
  }
  // A stack and not recursion: the text decides how deep this goes.
  for (const left = [["", statements[0], false]]; left.length;) {
    const [key, node, folded] = left.pop();
    if (typeof node === "string") {
      // The engine escapes a text value and pastes a name.
      if (
        /[\\'`\t\r\n\u2028\u2029]/.test(node) || node === "__proto__" || (node.includes('"') && !NAMES.includes(key))
      ) {
        refuse(
          `the name or {…} text ${JSON.stringify(node.slice(0, 80))}`,
          "leave quotes, backslashes, tabs and line breaks out of a name, and out of a text inside {…}",
        );
      }
      continue;
    }
    if (typeof node === "function") refuse("a function", "call a function by its name");
    if (node === null || typeof node !== "object") continue;
    if (Array.isArray(node)) {
      for (const item of node) left.push([key, item, folded]);
      continue;
    }
    const kind = kinds.get(node.constructor);
    if (!kind && Object.getPrototypeOf(node) !== Object.prototype)
      refuse("that kind of expression", "write it with a function or an operator from the reference");
    if (kind === "Search" && (node !== statements[0] || !walksOnly(node))) {
      refuse(
        "that kind of search",
        "walk with names, / and as @name, then return (…); filter in a query over the answer",
      );
    }
    // NOTE: These are refused, because AlaSQL answers them with wrong rows. Alternative: replace its doJoin(), which is private to it, so that costs a fork.
    for (const [i, { joinmode }] of (kind === "Select" ? node.joins ?? [] : []).entries()) {
      if (joinmode === "SEMI" || joinmode === "ANTI") {
        refuse(
          `${joinmode === "ANTI" ? "an anti" : "a semi"} join`,
          joinmode === "ANTI"
            ? "write `a left join b on a.x = b.x where b.x is null`"
            : "write `where x in (select ...)`",
        );
      }
      if ((joinmode === "RIGHT" || joinmode === "OUTER") && i + (node.from?.length ?? 0) > 1) {
        refuse(
          `${joinmode === "OUTER" ? "an outer" : "a right"} join after another join`,
          "make it the first join, or put the joins before it in a from-clause subquery or their own query sheet",
        );
      }
    }
    if (node.into) refuse("an into", "a query answers rows; read them from another sheet with @query:id");
    // It reads the other aggregates before they are finished.
    if (kind === "AggrValue" && node.aggregatorid === "AGGR")
      refuse("aggr()", "write the arithmetic itself, e.g. sum(a) / count(a)");
    if (kind === "FuncValue" && node.newid) refuse("a new", "call the function without it");
    if (kind === "Op" && (node.op === "!" || (node.op === "->" && kinds.get(node.right?.constructor) === "FuncValue")))
      refuse("a method call", "read a field with ->name, and change a value with a function, e.g. upper(name)");
    // The engine reads `order by 'x'` as the column x.
    if (key === "order" && kinds.get(node.expression?.constructor) === "StringValue")
      left.push(["columnid", node.expression.value]);
    // REDUCE is AlaSQL's route to alasql.aggr. A pivot reads its aggregate by name, and a window has its own.
    if (
      kind === "AggrValue" && FOLDS.includes(node.aggregatorid) && !node.over && key !== "expr" &&
      node.expression.columnid !== "*"
    ) {
      Object.assign(node, { aggregatorid: "REDUCE", funcid: node.aggregatorid });
    }
    if (kind === "FuncValue") node.folded = folded;
    const folds = folded || (kind === "AggrValue" && node.aggregatorid === "REDUCE");
    for (const [name, value] of Object.entries(node)) {
      if (kind === "StringValue" && name === "value") continue;
      left.push(["", name], [name, value, folds]);
    }
  }
};
const NAMES = ["as", "columnid"];
// NOTE: These six are ours, in register(). Alternative: AlaSQL's own, compiled inline. They lose a 0 that follows a blank first row, count a '' as a value, and read a call's argument for its answer.
const FOLDS = ["MIN", "MAX", "SUM", "TOTAL", "AVG", "COUNT"];

const confine = (alasql) => {
  const { yy } = alasql.parser, { parse } = alasql, { toJS } = yy.Op.prototype;
  const kinds = new Map(PARTS.map((name) => [yy[name], name]));
  alasql.parse = (sql) => {
    // A search's `as @name` writes a variable that every later query in this process could read. The page sets params.
    for (const name of Object.keys(alasql.vars)) if (name !== "params") delete alasql.vars[name];
    alasql.sets = [];
    const ast = parse(sql);
    checkParts(ast, kinds);
    return ast;
  };
  // scanRefs blanks every comment, and AlaSQL's own pass for it reads one inside a quoted name.
  alasql.utils.uncomment = (sql) => sql;
  // The cache pastes the values of an `in` list unescaped, and it finds a statement by a 32-bit hash of its text.
  alasql.options.cache = false;
  // x->name reads what the data holds, never what JavaScript puts on every value.
  alasql.utils.arrow = (of, key) =>
    of !== null && of !== undefined && typeof of !== "function" && Object.hasOwn(Object(of), key) ? of[key] : undefined;
  // One set for each list of literals. Without its cache AlaSQL builds the set again for every row, and a null in the
  // list voids the whole test. A parse, its compile and its run are one synchronous step, so no other query's sets land here.
  const literal = (part) =>
    part instanceof yy.StringValue || part instanceof yy.NumValue || part instanceof yy.LogicValue ||
    part instanceof yy.NullValue ||
    (part instanceof yy.UniOp && part.op === "-" && part.right instanceof yy.NumValue);
  const none = (v) => v === null || v === undefined || Number.isNaN(v);
  alasql.utils.within = (v, set, want) => none(v) ? undefined : set.has(v) === want;
  // Two dates subtract to milliseconds. A date and a number would add to a text that is neither.
  const ms = (v) => isDate(v) ? Date.parse(v) : v;
  alasql.utils.number = number;
  alasql.utils.minus = (a, b) => none(a) || none(b) ? undefined : ms(a) - ms(b);
  alasql.utils.plus = (a, b) => {
    if (none(a) || none(b)) return undefined;
    if (typeof a !== typeof b && (isDate(a) || isDate(b))) {
      throw fail(
        "+",
        "two numbers or two texts",
        `${show(a)} and ${show(b)}`,
        "move a date with dateadd(), e.g. dateadd(day, 1, created_at)",
      );
    }
    return a + b;
  };
  // NOTE: A date that a call answers has no order with a number, and says so. Two bare cells of the two kinds are only
  // not in order. Alternative: refuse those too. One date in a key and value sheet would then void `value > 5`.
  alasql.utils.paired = (op, a, ...others) => {
    for (const b of others) {
      if ((isDate(a) && typeof b === "number") || (typeof a === "number" && isDate(b))) {
        throw fail(
          op,
          "two dates or two numbers",
          `${show(a)} and ${show(b)}`,
          "read the number as a date with date(ms), or write both as dates",
        );
      }
    }
    return a;
  };
  const called = (part) => part instanceof yy.FuncValue || part instanceof yy.Convert;
  yy.Op.prototype.toJS = function (...at) {
    const { left, right, op } = this, js = (part) => part.toJS(...at);
    if ((op === "IN" || op === "NOT IN") && Array.isArray(right) && right.length) {
      const set = right.every(literal)
        ? `alasql.sets[${
          alasql.sets.push(new Set(right.map((part) => part instanceof yy.UniOp ? -part.right.value : part.value))) - 1
        }]`
        : `new Set([${right.map(js).join(",")}])`;
      return `alasql.utils.within(${js(left)},${set},${op === "IN"})`;
    }
    if (op === "-" || op === "+") return `alasql.utils.${op === "-" ? "minus" : "plus"}(${js(left)},${js(right)})`;
    if (op === "*" || op === "/" || op === "%") {
      const read = (part) =>
        literal(part) ? part : { toJS: () => `alasql.utils.number(${JSON.stringify(op)},${js(part)})` };
      return toJS.apply(new yy.Op({ ...this, left: read(left), right: read(right) }), at);
    }
    const others = /BETWEEN/.test(op) ? [this.right1, this.right2] : [right];
    if (/^[<>]=?$|BETWEEN/.test(op) && !this.allsome && [left, ...others].some(called)) {
      const first = { toJS: () => `alasql.utils.paired(${[JSON.stringify(op), js(left), ...others.map(js)]})` };
      return toJS.apply(new yy.Op({ ...this, left: first }), at);
    }
    if (op !== "->") return toJS.apply(this, at);
    return `alasql.utils.arrow(${js(left)},${typeof right === "object" ? js(right) : JSON.stringify(right)})`;
  };
  // AlaSQL joins a grouped term's name to its compiled text with a tab, then compiles what follows the first tab. A text
  // spells its tab as an escape in both, and checkParts refuses one in a name.
  for (const spelling of ["toJS", "toString"]) {
    const spell = yy.StringValue.prototype[spelling];
    yy.StringValue.prototype[spelling] = function () {
      return spell.call(this).replaceAll("\t", "\\t");
    };
  }
  // AlaSQL finds a joined row by its key's text in a plain object: a blank key would match a blank one, and the word
  // constructor would match a function. So a key starts with =, and a blank one is a word that the other side lacks.
  const text = (v) => typeof v === "object" ? JSON.stringify(v) : v;
  const keyed = (source, left, right) => {
    const key = (read, side) =>
      read && ((...at) => {
        const v = read(...at);
        return none(v) ? side : `=${text(v)}`;
      });
    source.onleftfn = key(left, "left");
    source.onrightfn = key(right, "right");
  };
  // To join `from a, b`, AlaSQL looks the rows of one sheet up by an equality of the where with another. It finds a column
  // only bare or under an operator, so one inside a call, brackets, a sign or a case would be read too early.
  const { compileWhereJoins } = yy.Select.prototype;
  const visible = (part) =>
    literal(part) || (part instanceof yy.Column && !!part.tableid) ||
    (part instanceof yy.Op && visible(part.left) && visible(part.right));
  yy.Select.prototype.compileWhereJoins = function (query) {
    const kept = [];
    for (const left = [this.where?.expression]; left.length;) {
      const part = left.pop();
      if (!(part instanceof yy.Op)) continue;
      if (part.op === "AND") left.push(part.right, part.left);
      else if (part.op === "=" && visible(part)) kept.push(part);
    }
    // A row that a left join did not match has no cells yet when this test runs.
    if (!kept.length || query.sources.some(({ joinmode }) => joinmode && joinmode !== "INNER")) return;
    const loose = query.sources.filter((source) => !source.onleftfn);
    compileWhereJoins.call({ where: kept.reduce((left, right) => new yy.Op({ left, op: "AND", right })) }, query);
    for (const source of loose) keyed(source, source.onleftfn, source.onrightfn);
  };
  const { compileJoins } = yy.Select.prototype;
  yy.Select.prototype.compileJoins = function (query) {
    const first = query.sources.length;
    compileJoins.call(this, query);
    for (const [i, { using }] of this.joins.entries()) {
      const at = first + i, source = query.sources[at];
      if (["RIGHT", "OUTER"].includes(source.joinmode)) {
        // AlaSQL marks a matched row with a cell of this name, which `select *` would list.
        const { datafn } = source;
        const hide = (row) =>
          Object.defineProperty(row, "_rightjoin", { value: false, writable: true, configurable: true });
        source.datafn = (query, params, cb, ...rest) =>
          datafn(query, params, (rows, ...more) => cb(rows.map(hide), ...more), ...rest);
      }
      if (using) {
        // A chain of using has one column of each name: the cell of the nearest sheet that has the column.
        const cells = (sheets) => (p) => {
          const rows = sheets.map(({ alias, tableid }) => p[alias || tableid]);
          const parts = using.map(({ columnid }) =>
            rows.find((row) => row && Object.hasOwn(row, columnid))?.[columnid]
          );
          return parts.some(none) ? null : JSON.stringify(parts.map((v) => String(text(v))));
        };
        keyed(source, cells(query.sources.slice(0, at).reverse()), cells([source]));
      } else if (source.optimization === "ix") { keyed(source, source.onleftfn, source.onrightfn); }
    }
  };
  // A sign makes a 0 of a blank.
  const sign = yy.UniOp.prototype.toJS;
  yy.UniOp.prototype.toJS = function (...at) {
    if (this.op !== "-" && this.op !== "+") return sign.apply(this, at);
    return `(y=alasql.utils.number("${this.op}",${
      this.right.toJS(...at)
    }),y===undefined?y:y===null||y===""?null:${this.op}y)`;
  };
  // Our own functions refuse a blank by name. Inside an aggregate that row has no value, so it is skipped.
  const call = yy.FuncValue.prototype.toJS;
  alasql.utils.skipping = (run, args) => {
    try {
      return run(...args);
    } catch (e) {
      // Undefined is a column nobody has, so that refusal stands.
      if (!args.includes(undefined) && args.some(absent)) return null;
      throw e;
    }
  };
  yy.FuncValue.prototype.toJS = function (...at) {
    if (!this.folded || !alasql.fn[this.funcid]) return call.apply(this, at);
    const args = (this.args ?? []).map((arg) => arg.toJS(...at));
    return `alasql.utils.skipping(alasql.fn[${JSON.stringify(this.funcid)}],[${args.join(",")}])`;
  };
  // AlaSQL lists an aggregate once for each grouping set of a rollup, and would finish it as often. It also looks for the
  // aggregate under its escaped name, and never finishes one whose argument holds a quote.
  const { compileGroup } = yy.Select.prototype, escaped = { n: "\n", r: "\r" };
  yy.Select.prototype.compileGroup = function (query) {
    const run = compileGroup.call(this, query);
    query.aggrKeys = [...new Set(query.aggrKeys)].map(({ funcid, args, nick }) => ({
      funcid,
      args,
      nick: nick.replace(/\\(?:u(....)|(.))/g, (_, hex, c) => hex ? String.fromCharCode(`0x${hex}`) : escaped[c] ?? c),
    }));
    return run;
  };
  // Every source and target that is a file, a URL or a table, and the one function that writes to its argument.
  for (const bag of [alasql.from, alasql.into]) for (const name of Object.keys(bag)) delete bag[name];
  delete alasql.stdfn.EXTEND;
  // JavaScript's own Date, which ignores its argument when it is called. Without it, Date(x) is date(x).
  delete alasql.fn.Date;
  for (const bag of [alasql.from, alasql.fn, alasql.aggr, alasql.stdfn, alasql.stdlib, alasql.vars])
    Object.setPrototypeOf(bag, null);
};

export const register = (alasql) => {
  confine(alasql);
  const fn = alasql.fn, aggr = alasql.aggr, std = alasql.stdfn;

  // AlaSQL's own answer 0, 1 or the word null for a blank, or crash on it. A 0 for a blank is a wrong minimum.
  const none = (v) => v === undefined ? undefined : null;
  const missing = (v) => v === null || v === undefined;
  const known = (blank, functions, read = (_, v) => v) => {
    for (const [name, run] of Object.entries(functions)) {
      delete alasql.stdlib[name];
      std[name] = (...args) => {
        const at = args.findIndex(blank);
        return at < 0 ? run(...args.map((v) => read(`${name.toLowerCase()}()`, v))) : none(args[at]);
      };
    }
  };
  known(absent, {
    ABS: Math.abs,
    CEIL: Math.ceil,
    CEILING: Math.ceil,
    CHAR: String.fromCharCode,
    EXP: (n) => Math.pow(Math.E, n),
    FLOOR: Math.floor,
    INTERVAL: std.INTERVAL,
    POWER: Math.pow,
    SQRT: Math.sqrt,
  }, number);
  // AlaSQL's own keep the last of a value and a blank.
  const best = (op) => (...args) => `[${args}].reduce((a, b) => b === null ? a : a === null ? b : a ${op} b ? a : b)`;
  alasql.stdlib.MAX = alasql.stdlib.GREATEST = best(">");
  alasql.stdlib.MIN = alasql.stdlib.LEAST = best("<");
  const round = alasql.stdlib.ROUND;
  alasql.stdlib.ROUND = (n, ...digits) => round(`alasql.utils.number("round()",${n})`, ...digits);
  // To these an empty text is a value: its length is 0.
  const lower = (s) => String(s).toLowerCase(), upper = (s) => String(s).toUpperCase(), length = (s) => s.length;
  const part = (s, from, count) => s.substr(from - 1, count);
  known(missing, {
    ASCII: (s) => s === "" ? null : s.charCodeAt(0),
    INSTR: (s, find) => s.indexOf(find) + 1,
    LCASE: lower,
    LEN: length,
    LENGTH: length,
    LOWER: lower,
    LTRIM: (s) => s.replace(/^[ ]+/, ""),
    MID: part,
    REGEXP_LIKE: std.REGEXP_LIKE,
    REPLACE: std.REPLACE,
    RTRIM: (s) => s.replace(/[ ]+$/, ""),
    SUBSTR: part,
    SUBSTRING: part,
    TRIM: (s) => s.trim(),
    UCASE: upper,
    UPPER: upper,
  });
  fn.Number = (v) => absent(v) ? none(v) : Number(number("Number()", v));
  fn.String = (v) => missing(v) ? v : String(v);

  // AlaSQL ships these uppercase only, so `select var(x)` fails with
  // "alasql.fn.var is not a function". Alias the lowercase spellings.
  for (const name of ["VAR", "VARP", "STDEV", "STDEVP", "STDDEV", "STD", "MEDIAN", "QUART", "QUART2", "QUART3"])
    if (aggr[name]) aggr[name.toLowerCase()] = aggr[name];

  // Aggregates: (value, accumulator, stage) with stage 1 init, 2 accumulate, 3 finalize. The loop below keeps every
  // blank from them, so stage 1 is the first value and a group with no value reaches none of them.
  const collect = (finish) => (v, acc, stage) => stage === 1 ? [v] : stage === 2 ? (acc.push(v), acc) : finish(acc);
  const running = (first, next) => (v, acc, stage) => stage === 1 ? first(v) : stage === 2 ? next(acc, v) : acc;

  // min() and max() compare numbers, bigints and whole dates, a number before any date. Other text answers undefined, never
  // null, which is how checkResultColumns knows to point at min_text() and max_text(): these compare as text.
  const extreme = (read, better) =>
    running(read, (acc, v) => {
      const val = read(v);
      return acc === undefined || (val !== undefined && better(val, acc)) ? val : acc;
    });
  // Only one spelling sorts as text: the 24 characters date() answers.
  const ordered = (v) => {
    if (typeof v === "number" || typeof v === "bigint") return v;
    if (!isDate(v)) return undefined;
    return v.length === 24 ? v : written("min", new Date(v));
  };
  const before = (a, b) => (typeof a === "string") === (typeof b === "string") ? a < b : typeof b === "string";
  aggr.MIN = extreme(ordered, before);
  aggr.MAX = extreme(ordered, (a, b) => before(b, a));
  aggr.min_text = aggr.MIN_TEXT = extreme(String, (a, b) => a < b);
  aggr.max_text = aggr.MAX_TEXT = extreme(String, (a, b) => a > b);

  // A value that cannot be added leaves the answer undefined.
  const numeric = (v) => typeof v === "number" || typeof v === "bigint" ? v : undefined;
  const plus = (a, b) =>
    a === undefined || b === undefined ? undefined : typeof a === typeof b ? a + b : BigInt(a) + BigInt(b);
  const summing = (read) => running(read, (acc, v) => plus(acc, read(v)));
  aggr.SUM = summing(numeric);
  aggr.TOTAL = summing((v) => numeric(v) ?? (Number(v) || 0));
  aggr.COUNT = running(() => 1, (n) => n + 1);
  aggr.AVG = (v, acc, stage) => {
    if (stage === 3) return typeof acc.sum === "bigint" ? acc.sum / BigInt(acc.n) : acc.sum && acc.sum / acc.n;
    const one = typeof v === "boolean" ? Number(v) : numeric(v);
    return stage === 1 ? { sum: one, n: 1 } : { sum: plus(acc.sum, one), n: acc.n + 1 };
  };

  aggr.array_agg = aggr.ARRAY_AGG = collect((acc) => acc);
  aggr.mode = aggr.MODE = collect((acc) => {
    const counts = new Map();
    for (const v of acc) counts.set(v, (counts.get(v) ?? 0) + 1);
    let best, top = -1;
    // Ties resolve to the first value seen, so repeated runs agree.
    for (const [v, n] of counts) if (n > top) [best, top] = [v, n];
    return best;
  });

  // One rule for every aggregate, AlaSQL's own included: a row with no value is skipped, and a 0 is a value.
  // NOTE: array(), first() and last() keep their blanks. Alternative: skip them too. corr(array(x), array(y)) would then pair values of two different rows.
  for (const [name, step] of Object.entries(aggr)) {
    const nothing = () => /^(count|total)$/i.test(name) ? 0 : /^array_agg$/i.test(name) ? [] : null;
    aggr[name] = (v, held, stage, separator, direction) => {
      // Nothing held is a query over no rows at all.
      if (stage === 3)
        return held?.any ? step(undefined, held.acc, 3, separator, direction) : name === "SUM" && !held ? 0 : nothing();
      const next = held ?? { any: false, acc: undefined };
      if (absent(v) || Number.isNaN(v)) return next;
      next.acc = step(v, next.acc, next.any ? 2 : 1, separator, direction);
      next.any = true;
      return next;
    };
  }

  // Scalars over arrays. Two-argument aggregates are not expressible in
  // AlaSQL's single-value protocol, so these pair with array(): corr(array(x), array(y)).
  fn.percentile = (xs, p) => {
    const v = nums("percentile", 1, xs);
    if (typeof p !== "number" || p < 0 || p > 1) {
      throw fail(
        "percentile() argument 2",
        "a fraction between 0 and 1",
        show(p),
        "use 0.5 for the median, 0.95 for p95",
      );
    }
    if (!v.length) return null;
    return quantile(v, p);
  };
  fn.corr = (xs, ys) => {
    const [x, y] = pair("corr", xs, ys), { sxy, sxx, syy } = fit(x, y);
    return sxx === 0 || syy === 0 ? null : sxy / Math.sqrt(sxx * syy);
  };
  fn.regr_slope = (xs, ys) => {
    const [x, y] = pair("regr_slope", xs, ys), { sxy, sxx } = fit(x, y);
    return sxx === 0 ? null : sxy / sxx;
  };
  fn.regr_intercept = (xs, ys) => {
    const [x, y] = pair("regr_intercept", xs, ys), { mx, my, sxy, sxx } = fit(x, y);
    return sxx === 0 ? null : my - (sxy / sxx) * mx;
  };
  fn.r2 = (xs, ys) => {
    const c = fn.corr(xs, ys);
    return c === null ? null : c * c;
  };

  fn.regr_predict = (xs, ys, at) => {
    const [x, y] = pair("regr_predict", xs, ys), { mx, my, sxy, sxx } = fit(x, y);
    const a = num("regr_predict", 3, at);
    return sxx === 0 ? null : my + (sxy / sxx) * (a - mx);
  };
  // The spread of the points around the line, in the units of y. A slope with no
  // standard error beside it is a number nobody can argue with, which is worse
  // than one nobody can use.
  fn.regr_stderr = (xs, ys) => {
    const [x, y] = pair("regr_stderr", xs, ys), { mx, my, sxy, sxx } = fit(x, y);
    if (sxx === 0 || x.length < 3) return null;
    const b = sxy / sxx, a = my - b * mx;
    let ss = 0;
    for (let i = 0; i < x.length; i++) ss += (y[i] - (a + b * x[i])) ** 2;
    return Math.sqrt(ss / (x.length - 2));
  };

  // Curve fitting by the transform that straightens the curve: a log on y for
  // exponential decay (a well, a half-life), a log on both for a power law (a
  // learning curve). A value at or below zero has no logarithm, so it is refused
  // by name rather than dropped, which would bend the fit silently.
  const curve = (name, xs, ys, at, logX) => {
    const [x0, y0] = pair(name, xs, ys);
    const positive = (arg, v) => {
      if (v <= 0) {
        throw fail(
          `${name}() argument ${arg}`,
          "only values above zero",
          show(v),
          "a log curve has no value at zero: filter those rows out first",
        );
      }
      return Math.log(v);
    };
    const x = logX ? x0.map((v) => positive(1, v)) : x0;
    const y = y0.map((v) => positive(2, v));
    const { mx, my, sxy, sxx } = fit(x, y);
    if (sxx === 0) return null;
    const a = num(name, 3, at);
    return Math.exp(my + (sxy / sxx) * ((logX ? positive(3, a) : a) - mx));
  };
  fn.fit_exponential = (xs, ys, at) => curve("fit_exponential", xs, ys, at, false);
  fn.fit_power = (xs, ys, at) => curve("fit_power", xs, ys, at, true);

  // Arps hyperbolic decline, q(t) = qi / (1 + b*Di*t)^(1/b), which is the curve a
  // well actually follows and the one every reserve report is written in. The
  // shape parameter b sits in the exponent, so no log straightens this one: it is
  // fit by nonlinear least squares instead. Levenberg-Marquardt, because the
  // damping shrinks a step that lands where the curve has no value rather than
  // taking it, which is where plain Gauss-Newton walks off.
  const HYPERBOLIC_STEPS = 200;
  // b is the shape: 0 is exponential decline, 1 is harmonic, and larger is a
  // flatter tail. Past 2 the curve integrates to infinite cumulative production,
  // so a fit that wants to go there is one this family will not answer -- not a
  // statement about whether the points decline, which they may do perfectly well.
  const B_MAX = 2;
  // The fit walks every point four times per step -- the residual and three
  // Jacobian columns -- so its cost is points times steps, and only the steps
  // were bounded: a million pairs out of one sheet was seconds of blocked,
  // uninterruptible event loop from one query. The linear fits need no such
  // bound; they are a single pass. Two orders of magnitude above any decline
  // anybody reads by hand, which is a monthly rate over a well's life.
  const HYPERBOLIC_POINTS = 5000;
  // A step this small beside the parameter it moves has stopped saying anything,
  // whatever the damping does next.
  const LM_STOP = 1e-10;
  // The b column of the Jacobian is a 0/0 limit at b = 0 -- the exponential
  // member of the family, and where this fit starts. A forward difference crosses
  // that point without a series expansion for it.
  const LM_DIFF = 1e-7;
  const arps = (qi, di, b, t) => qi * Math.exp(b === 0 ? -di * t : -Math.log1p(b * di * t) / b);
  // Gaussian elimination with partial pivoting over the damped normal equations.
  // null is a matrix singular even under the damping, which the caller answers by
  // damping harder.
  const solve3 = (a, rhs) => {
    const m = a.map((row, i) => [...row, rhs[i]]);
    for (let c = 0; c < 3; c++) {
      let piv = c;
      for (let r = c + 1; r < 3; r++) if (Math.abs(m[r][c]) > Math.abs(m[piv][c])) piv = r;
      [m[c], m[piv]] = [m[piv], m[c]];
      if (m[c][c] === 0) return null;
      for (let r = c + 1; r < 3; r++) {
        const f = m[r][c] / m[c][c];
        for (let k = c; k < 4; k++) m[r][k] -= f * m[c][k];
      }
    }
    const out = [0, 0, 0];
    for (let r = 2; r >= 0; r--) {
      let s = m[r][3];
      for (let k = r + 1; k < 3; k++) s -= m[r][k] * out[k];
      out[r] = s / m[r][r];
    }
    return out.every(Number.isFinite) ? out : null;
  };
  fn.fit_hyperbolic = (xs, ys, at) => {
    const [x0, y0] = pair("fit_hyperbolic", xs, ys);
    // Three parameters need three points: two of them are fit exactly by every b.
    if (x0.length < 3)
      throw fail("fit_hyperbolic()", "at least 3 pairs", `${x0.length}`, "widen the query so more rows match");
    if (x0.length > HYPERBOLIC_POINTS) {
      throw fail(
        "fit_hyperbolic()",
        `at most ${HYPERBOLIC_POINTS} pairs`,
        `${x0.length}`,
        "aggregate the rate to one point per period first, e.g. group by month",
      );
    }
    for (const v of y0) {
      if (v <= 0) {
        throw fail(
          "fit_hyperbolic() argument 2",
          "only values above zero",
          show(v),
          "a decline curve has no rate at or below zero: filter those rows out first",
        );
      }
    }
    // The step, the damping and LM_STOP all read in the units of the columns, so
    // the same curve in barrels and in cubic feet, or over months and over unix
    // seconds, was a different search each time: one settled, one ran out of
    // steps, one never moved b off the exponential seed. Fit the shape in a unit
    // box instead and undo the scaling in the answer. A spread throws a
    // RangeError past about a hundred thousand arguments and a query loads up to
    // MAX_QUERY_ROWS points, so the three extremes are taken in one pass.
    let scale = y0[0], t0 = x0[0], tn = x0[0];
    for (let i = 1; i < x0.length; i++) {
      if (y0[i] > scale) scale = y0[i];
      if (x0[i] < t0) t0 = x0[i];
      if (x0[i] > tn) tn = x0[i];
    }
    // Every x the same is a column with no time in it, which the exponential
    // seed below answers null on; the span only has to be non-zero to get there.
    const span = tn - t0 || 1;
    const x = x0.map((v) => (v - t0) / span);
    const y = y0.map((v) => v / scale);
    // The exponential fit is the b = 0 member of the same family, so it is both
    // the starting point and the answer for a rate that declines straight.
    const { mx, my, sxy, sxx } = fit(x, y.map(Math.log));
    if (sxx === 0) return null;
    const slope = sxy / sxx;
    let p = [Math.exp(my - slope * mx), -slope, 0];
    const cost = (guess) => {
      let sum = 0;
      for (let i = 0; i < x.length; i++) sum += (arps(guess[0], guess[1], guess[2], x[i]) - y[i]) ** 2;
      // Where the curve has no value the step is not one to take, at any damping.
      return Number.isFinite(sum) ? sum : Infinity;
    };
    let best = cost(p), lambda = 1e-3, steps = 0, climbing = false;
    for (;;) {
      if (++steps > HYPERBOLIC_STEPS) {
        throw new Error(explain(`fit_hyperbolic() did not settle on a curve.`, {
          Limit: `${HYPERBOLIC_STEPS} least-squares steps`,
          Received: `${HYPERBOLIC_STEPS} steps, still moving at b ${p[2].toPrecision(4)}`,
          Source: "the points handed to fit_hyperbolic()",
          Fix: "read fit_exponential() or fit_power() on the same points to see the shape they have",
        }));
      }
      const base = x.map((t) => arps(p[0], p[1], p[2], t));
      const cols = p.map((v, j) => {
        const h = LM_DIFF * (Math.abs(v) || 1);
        const bumped = [...p];
        bumped[j] = v + h;
        return x.map((t, i) => (arps(bumped[0], bumped[1], bumped[2], t) - base[i]) / h);
      });
      const dot = (r, c) => {
        let sum = 0;
        for (let i = 0; i < x.length; i++) sum += cols[r][i] * cols[c][i];
        return sum;
      };
      // Damping is added to the diagonal rather than scaling it, because a
      // parameter the curve is flat in has a diagonal of zero — b on a rate that
      // does not move — and scaling zero leaves the matrix singular forever.
      const diag = [dot(0, 0), dot(1, 1), dot(2, 2)];
      const damp = lambda * (Math.max(...diag) || 1);
      const g = [0, 1, 2].map((r) => {
        let sum = 0;
        for (let i = 0; i < x.length; i++) sum += cols[r][i] * (y[i] - base[i]);
        return sum;
      });
      // b is at one end of its range and the fit wants to leave. Hold it there
      // and solve the other two on their own: a step whose b component is thrown
      // away afterwards is not the step the other two needed, and the fit crawls
      // a millionth at a time instead of converging.
      const bStep = g[2] / (diag[2] || 1);
      const held = (p[2] === 0 && bStep < 0) || (p[2] === B_MAX && bStep > 0);
      // Whether the settled fit is pinned at the top of the range and the
      // descent still pushes past it — read after the loop, where the fit is the
      // one it kept rather than a trial step that overshot and came back.
      climbing = p[2] === B_MAX && bStep > LM_STOP;
      const normal = [0, 1, 2].map((r) =>
        [0, 1, 2].map((c) => (held && (r === 2 || c === 2) ? (r === c ? 1 : 0) : r === c ? diag[r] + damp : dot(r, c)))
      );
      const d = solve3(normal, held ? [g[0], g[1], 0] : g);
      if (!d) {
        lambda *= 10;
        continue;
      }
      if (d.every((v, j) => Math.abs(v) <= LM_STOP * (Math.abs(p[j]) + LM_STOP))) break;
      const next = p.map((v, j) => v + d[j]);
      // Both ends of b's range stop the step rather than refusing it: zero is the
      // exponential member of the family and B_MAX is a curve that never runs
      // out, and a trial step that overshoots either one comes back.
      next[2] = Math.min(Math.max(next[2], 0), B_MAX);
      const s = cost(next);
      if (s < best) {
        p = next;
        best = s;
        lambda = Math.max(lambda / 10, 1e-12);
      } else { lambda *= 10; }
    }
    if (climbing) {
      // What actually happened, and not "these points do not decline": a fit
      // pinned at B_MAX wanting more b is a tail that flattens faster than the
      // family's bound allows, which an ordinary shale decline reaches. The old
      // headline sent whoever read it looking for a rate column that rises,
      // which was never their problem, and called a flattening tail steepening.
      throw new Error(explain(`fit_hyperbolic() could not settle on a decline exponent inside its range.`, {
        Expected: `a best fit with b between 0 and ${B_MAX}`,
        Received: `a fit pinned at b ${B_MAX} whose tail is still flattening there`,
        Source: "the points handed to fit_hyperbolic()",
        Fix:
          `b past ${B_MAX} integrates to infinite cumulative production, so it is not fit here: read fit_exponential() on the same points, or fit the later rows on their own`,
      }));
    }
    const a = num("fit_hyperbolic", 3, at);
    const answer = arps(p[0], p[1], p[2], (a - t0) / span) * scale;
    if (!Number.isFinite(answer)) {
      // b = 0 is the exponential member and has no asymptote, so there is no x to
      // name: -1 / (0 * di) is -Infinity, a bound every x already clears. That
      // one overflowed instead.
      const [expected, why] = p[2] === 0
        ? ["an x where the fitted rate is still a number", "the rate overflows there"]
        : [
          `an x above ${(t0 + span * (-1 / (p[2] * p[1]))).toPrecision(4)}, where the fitted curve begins`,
          "the curve is vertical there",
        ];
      throw fail(
        "fit_hyperbolic() argument 3",
        expected,
        show(a),
        `${why}: predict inside the ${t0} to ${tn} the points cover`,
      );
    }
    return answer;
  };

  // A distribution on an input, sampled without Math.random: the same call has
  // to answer the same number on the server and in the page, and a sheet whose
  // numbers move on every reload is a sheet nobody can check. The seed is a
  // hash of the whole call, the function's own name included, so one `trial`
  // column draws an independent-looking value per distribution and per
  // parameter set and still draws the same one tomorrow.
  //
  // Only sample_normal reads a transcendental. ECMAScript pins sqrt to IEEE 754
  // and leaves log and cos implementation-defined, so a normal draw is bit-equal
  // wherever one engine runs both hosts and may differ in the last ulp between a
  // browser and the server; uniform and triangular are exact everywhere.
  //
  // The hash reads the call one value at a time: kmeans() hands it every
  // coordinate it clusters, and one string of all of them is a copy of the sheet.
  const seedOf = (name, args) => {
    // FNV-1a, 32 bits: Math.imul is the multiply that wraps the way the hash is
    // defined to, rather than the one that loses the low bits to a double.
    let h = 0x811c9dc5;
    const feed = (text) => {
      for (const ch of text) h = Math.imul(h ^ ch.codePointAt(0), 0x01000193) >>> 0;
    };
    feed(`${name}(`);
    for (const [i, a] of args.entries()) feed(i ? `,${a}` : `${a}`);
    feed(")");
    return h;
  };
  // mulberry32: one multiply-xor round per draw, every step on a uint32.
  const mulberry32 = (seed) => {
    let a = seed >>> 0;
    return () => {
      a = (a + 0x6d2b79f5) >>> 0;
      let t = Math.imul(a ^ (a >>> 15), 1 | a);
      t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
      return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
    };
  };
  // A range whose bounds are the wrong way round is a typo, and a mode outside
  // it is a triangle with no apex. Both are refused by name: a sampler that
  // quietly answers NaN puts it in a percentile and every number downstream.
  const range = (name, lo, hi) => {
    if (lo > hi) {
      throw fail(
        `${name}() argument 2`,
        `a low bound at or below the high bound ${hi}`,
        show(lo),
        "swap the two bounds",
      );
    }
  };
  // Two finite arguments a mulberry32 fraction is multiplied against or added
  // to can still overflow a double -- (hi - lo) past 1.8e308, or (mu + sd *
  // factor) past it the same way -- and 0 times that Infinity is a NaN, not an
  // Infinity, on whichever draw lands on a fraction of exactly zero. Checked on
  // the draw itself rather than the bounds, because a wide range and a seed
  // that never overflows it is not this sampler's problem to refuse.
  const drawn = (name, v, a, b) => {
    if (!Number.isFinite(v)) {
      throw fail(
        `${name}()`,
        "a draw that fits in a finite number",
        `${a} and ${b} drew ${show(v)}`,
        "scale the inputs down before sampling",
      );
    }
    return v;
  };
  fn.sample_uniform = (seed, lo, hi) => {
    const s = num("sample_uniform", 1, seed);
    const a = num("sample_uniform", 2, lo), b = num("sample_uniform", 3, hi);
    range("sample_uniform", a, b);
    return drawn("sample_uniform", a + (b - a) * mulberry32(seedOf("sample_uniform", [s, a, b]))(), a, b);
  };
  fn.sample_normal = (seed, mu, sd) => {
    const s = num("sample_normal", 1, seed);
    const m = num("sample_normal", 2, mu), d = num("sample_normal", 3, sd);
    if (d < 0) {
      throw fail(
        "sample_normal() argument 3",
        "a standard deviation at or above zero",
        show(d),
        "a spread is a distance: use 0 for an input nobody is unsure about",
      );
    }
    const draw = mulberry32(seedOf("sample_normal", [s, m, d]));
    // Box-Muller, over 1 - u rather than u: mulberry32 answers [0, 1) and
    // log(0) is -Infinity, which would write one Infinity per 4 billion draws.
    const v = m + d * Math.sqrt(-2 * Math.log(1 - draw())) * Math.cos(2 * Math.PI * draw());
    return drawn("sample_normal", v, m, d);
  };
  fn.sample_triangular = (seed, lo, mode, hi) => {
    const s = num("sample_triangular", 1, seed);
    const a = num("sample_triangular", 2, lo), c = num("sample_triangular", 3, mode);
    const b = num("sample_triangular", 4, hi);
    range("sample_triangular", a, b);
    if (c < a || c > b) {
      throw fail(
        "sample_triangular() argument 3",
        `a mode between ${a} and ${b}`,
        show(c),
        "the most likely value lies inside the range, not outside it",
      );
    }
    // One value is the whole distribution, and the inverse CDF divides by the
    // width to find it.
    if (a === b) return a;
    const u = mulberry32(seedOf("sample_triangular", [s, a, c, b]))();
    const at = (c - a) / (b - a);
    const v = u < at ? a + Math.sqrt(u * (b - a) * (c - a)) : b - Math.sqrt((1 - u) * (b - a) * (b - c));
    return drawn("sample_triangular", v, a, b);
  };

  // Multiple regression: a plane rather than a line. AlaSQL's aggregate protocol
  // takes one value, so the columns arrive as arrays the way corr() takes them --
  // ols(array(y), array(x1), array(x2)) -- and the answer is the coefficient
  // array [b0, b1, ...] that ols_predict() reads back one row at a time.
  //
  // One call walks the points once per pair of terms, and logit() pays that again
  // on every step, so the points and the terms are both bounded here.
  const OLS_POINTS = 5000;
  const OLS_TERMS = 12;
  // Every predictor is scaled to a root-mean-square of one and the normal
  // equations are divided through by their own total weight, so Cauchy-Schwarz
  // holds every entry in [-1, 1] and a pivot this small is a column the ones
  // before it already span -- whatever units the sheet happens to hold.
  const OLS_SINGULAR = 1e-10;
  const design = (name, ys, xss) => {
    const y = nums(name, 1, ys);
    if (!xss.length) {
      throw fail(
        `${name}()`,
        "at least one predictor column",
        "only the response",
        `add one, e.g. ${name}(array(y), array(x))`,
      );
    }
    if (xss.length > OLS_TERMS) {
      throw fail(
        `${name}()`,
        `at most ${OLS_TERMS} predictor columns`,
        `${xss.length}`,
        "fit the predictors that move the answer and drop the rest",
      );
    }
    const cols = xss.map((xs, j) => nums(name, j + 2, xs));
    for (const [j, x] of cols.entries()) {
      if (x.length !== y.length) {
        throw fail(
          `${name}()`,
          "every array the same length",
          `${y.length} values in argument 1 and ${x.length} in argument ${j + 2}`,
          "aggregate every column over the same rows",
        );
      }
    }
    if (y.length > OLS_POINTS) {
      throw fail(
        `${name}()`,
        `at most ${OLS_POINTS} points`,
        `${y.length}`,
        "aggregate the rows to one point per period first, e.g. group by month",
      );
    }
    // Fewer points than coefficients is a system with infinitely many answers,
    // and the one that came back would be whichever the pivoting happened on.
    if (y.length < cols.length + 1) {
      throw fail(
        `${name}()`,
        `at least one point per coefficient: ${cols.length + 1}, one per predictor and one intercept`,
        `${y.length} points`,
        "widen the query so more rows match, or fit fewer predictors",
      );
    }
    const scale = cols.map((x) => {
      // Squaring a raw value first overflows past 1e154 and underflows past
      // 1e-162, so a column of ordinary numbers in an extreme unit (nanoseconds
      // since epoch, say) squared to Infinity or to 0 and then reached the
      // divide as a zero column -- a real predictor refused as one the other
      // columns already span. Dividing by the largest magnitude first keeps
      // every squared term in [0, 1], so the sum cannot overflow, and multiplying
      // the root back out by that same magnitude cannot overflow either.
      let peak = 0;
      for (const v of x) if (Math.abs(v) > peak) peak = Math.abs(v);
      // A column of nothing but zeros has no scale to take out. It reaches the
      // solve as it is and comes back named as the column nothing identifies.
      if (peak === 0) return 1;
      let sum = 0;
      for (const v of x) sum += (v / peak) ** 2;
      return peak * Math.sqrt(sum / x.length);
    });
    return { y, cols: cols.map((x, j) => x.map((v) => v / scale[j])), scale };
  };
  // Column 0 of the design matrix is the intercept, which is all ones.
  const term = (cols, j, i) => (j === 0 ? 1 : cols[j - 1][i]);
  // The normal equations X'WX b = X'v, both sides divided through by the total
  // weight rather than by the point count: logit() reweights by p(1-p), and every
  // weight shrinking together is a fit running away rather than a column going
  // collinear, which is what an unweighted divisor turned the matrix into.
  const equations = (cols, w, v) => {
    const n = w.length, p = cols.length + 1, a = [], rhs = [];
    let total = 0;
    for (const x of w) total += x;
    for (let r = 0; r < p; r++) {
      const row = [];
      for (let c = 0; c < p; c++) {
        let s = 0;
        for (let i = 0; i < n; i++) s += w[i] * term(cols, r, i) * term(cols, c, i);
        row.push(s / total);
      }
      let s = 0;
      for (let i = 0; i < n; i++) s += term(cols, r, i) * v[i];
      a.push(row);
      rhs.push(s / total);
    }
    return [a, rhs];
  };
  // Gaussian elimination with partial pivoting. A failure carries the column it
  // stopped on, which is the predictor the columns before it reproduce.
  const gauss = (a, rhs) => {
    const p = rhs.length, m = a.map((row, i) => [...row, rhs[i]]);
    for (let c = 0; c < p; c++) {
      let piv = c;
      for (let r = c + 1; r < p; r++) if (Math.abs(m[r][c]) > Math.abs(m[piv][c])) piv = r;
      [m[c], m[piv]] = [m[piv], m[c]];
      if (Math.abs(m[c][c]) <= OLS_SINGULAR) return { singular: c };
      for (let r = c + 1; r < p; r++) {
        const f = m[r][c] / m[c][c];
        for (let k = c; k <= p; k++) m[r][k] -= f * m[c][k];
      }
    }
    const out = new Array(p).fill(0);
    for (let r = p - 1; r >= 0; r--) {
      let s = m[r][p];
      for (let k = r + 1; k < p; k++) s -= m[r][k] * out[k];
      out[r] = s / m[r][r];
    }
    // Every pivot cleared the tolerance and the answer still overflowed: there is
    // no column to name, and the refusal does not invent one.
    return out.every(Number.isFinite) ? { out } : { singular: 0 };
  };
  const singular = (name, c) =>
    c === 0
      ? fail(
        `${name}()`,
        "a system with one answer",
        "a singular one",
        "vary the predictor columns, or fit fewer of them",
      )
      : fail(
        `${name}()`,
        "predictor columns no other column reproduces",
        `argument ${c + 1}, which the columns before it already span`,
        "drop that column, or the one it repeats",
      );
  fn.ols = (ys, ...xss) => {
    const { y, cols, scale } = design("ols", ys, xss);
    const solved = gauss(...equations(cols, y.map(() => 1), y));
    if (!solved.out) throw singular("ols", solved.singular);
    // The predictors were solved scaled, so their coefficients come back scaled.
    // The intercept is in the units of y already.
    return solved.out.map((b, j) => (j === 0 ? b : b / scale[j - 1]));
  };
  const linear = (name, coefs, ats) => {
    // nums() reads a column somebody aggregated with array(), and its fix says
    // so. These coefficients are a fit's own answer instead, so a value that is
    // not one is refused here rather than sent off to wrap a number in array().
    if (!Array.isArray(coefs)) {
      throw fail(
        `${name}() argument 1`,
        "the coefficient array a fit answered",
        show(coefs),
        `fit in a subquery and read its column here, e.g. ${name}(m.coefs, x)`,
      );
    }
    const b = nums(name, 1, coefs);
    if (b.length !== ats.length + 1) {
      throw fail(
        `${name}()`,
        `one more coefficient than predictor values: ${ats.length + 1} for ${ats.length}`,
        `${b.length} coefficients`,
        "hand it the whole array the fit answered, and one value per predictor in the order they were fit",
      );
    }
    let sum = b[0];
    for (const [j, a] of ats.entries()) sum += b[j + 1] * num(name, j + 2, a);
    return sum;
  };
  fn.ols_predict = (coefs, ...ats) => linear("ols_predict", coefs, ats);

  // Logistic regression, for an outcome that happened or did not. Iteratively
  // reweighted least squares: the same normal equations, reweighted by p(1-p) and
  // solved again until the step stops moving them.
  const LOGIT_STEPS = 50;
  // A step this small beside the coefficient it moves has stopped saying
  // anything, the way LM_STOP reads for the decline fit.
  const LOGIT_STOP = 1e-10;
  // A residual under this on every point is a fit that has separated the two
  // outcomes rather than one that has settled.
  const LOGIT_FIT = 1e-8;
  fn.logit = (ys, ...xss) => {
    const { y, cols, scale } = design("logit", ys, xss);
    for (const v of y) {
      if (v !== 0 && v !== 1) {
        throw fail(
          "logit() argument 1",
          "only 0 and 1",
          show(v),
          "write the outcome as a 0/1 column, e.g. case when status = 'won' then 1 else 0 end",
        );
      }
    }
    // A boundary the predictors draw exactly is a likelihood with no maximum:
    // the coefficients run off to infinity and every further step still improves
    // the fit. It arrives two ways -- every point fitted exactly, and the weights
    // of every point but the tied ones collapsing until the reweighted matrix is
    // singular -- and both are this one refusal, because the coefficients a
    // bounded run hands back read as enormous effects rather than as a column
    // that gives the answer away.
    const separated = () =>
      fail(
        "logit()",
        "two outcomes the predictors do not separate",
        "a boundary that separates them exactly",
        "drop the predictor that already decides the outcome, or fit the rows where the two outcomes overlap",
      );
    let b = new Array(cols.length + 1).fill(0);
    for (let steps = 1;; steps++) {
      if (steps > LOGIT_STEPS) {
        throw new Error(explain(`logit() did not settle on a fit.`, {
          Limit: `${LOGIT_STEPS} reweighted least-squares steps`,
          Received: `${LOGIT_STEPS} steps, still moving`,
          Source: "the points handed to logit()",
          Fix: "fit fewer predictors, or check whether one of them already decides the outcome",
        }));
      }
      const w = [], resid = [];
      let exact = true;
      for (let i = 0; i < y.length; i++) {
        let eta = b[0];
        for (let j = 0; j < cols.length; j++) eta += b[j + 1] * cols[j][i];
        const p = 1 / (1 + Math.exp(-eta));
        w.push(p * (1 - p));
        resid.push(y[i] - p);
        if (Math.abs(y[i] - p) > LOGIT_FIT) exact = false;
      }
      if (exact) throw separated();
      const solved = gauss(...equations(cols, w, resid));
      // b starts at zero, so every p is a half and the first step weighs every
      // point the same: its matrix is the one ols() solves, and a singular one
      // there is a column another column reproduces. A singular one after it is
      // the weights collapsing, which is the fit running away.
      if (!solved.out) throw steps === 1 ? singular("logit", solved.singular) : separated();
      b = b.map((v, j) => v + solved.out[j]);
      if (solved.out.every((d, j) => Math.abs(d) <= LOGIT_STOP * (Math.abs(b[j]) + LOGIT_STOP))) break;
    }
    return b.map((v, j) => (j === 0 ? v : v / scale[j - 1]));
  };
  // exp() of a large negative number is 0 and of a large positive one is
  // Infinity, so both ends answer a probability rather than a NaN.
  fn.logit_predict = (coefs, ...ats) => 1 / (1 + Math.exp(-linear("logit_predict", coefs, ats)));

  // Segmentation: kmeans(k, array(x1), array(x2), ...) answers k centroids and
  // kmeans_assign(centroids, x1, x2, ...) reads back each row's 1-based cluster,
  // the way ols() and ols_predict() split a fit from its reading.
  //
  // Distance is raw Euclidean, so a column in dollars outweighs one in years:
  // scale the inputs first. Scaling here would make kmeans_assign carry the
  // scale beside the centroids.
  //
  // Start points are k-means++, drawn from mulberry32 the way the samplers draw,
  // and every step after is +, -, *, / and comparisons, which ECMAScript pins to
  // IEEE 754: both hosts answer bit for bit.
  const KMEANS_STEPS = 100;
  // design() validates a response beside its predictors and scales them, which
  // a clustering has no use for. With KMEANS_DIMS this bounds the cost design()
  // bounds.
  const KMEANS_POINTS = 5000;
  const closest = (point, centroids) => {
    let best = 0, far = Infinity;
    for (let j = 0; j < centroids.length; j++) {
      let d = 0;
      for (let c = 0; c < point.length; c++) d += (point[c] - centroids[j][c]) ** 2;
      // Strict: a tie goes to the lower index.
      if (d < far) [best, far] = [j, d];
    }
    return [best, far];
  };
  fn.kmeans = (k_, ...xss) => {
    const k = num("kmeans", 1, k_);
    if (!Number.isInteger(k) || k < 2 || k > KMEANS_K_MAX) {
      throw fail(
        "kmeans() argument 1",
        `a whole number of clusters from 2 to ${KMEANS_K_MAX}`,
        show(k_),
        "ask for the number of segments you mean to read, e.g. kmeans(3, array(x), array(y))",
      );
    }
    if (!xss.length)
      throw fail("kmeans()", "at least one column to cluster on", "only k", "add one, e.g. kmeans(3, array(x))");
    if (xss.length > KMEANS_DIMS) {
      throw fail(
        "kmeans()",
        `at most ${KMEANS_DIMS} columns to cluster on`,
        `${xss.length}`,
        "cluster on the columns that tell the segments apart and drop the rest",
      );
    }
    const cols = xss.map((xs, j) => nums("kmeans", j + 2, xs));
    const n = cols[0].length;
    for (const [j, x] of cols.entries()) {
      if (x.length !== n) {
        throw fail(
          "kmeans()",
          "every array the same length",
          `${n} values in argument 2 and ${x.length} in argument ${j + 2}`,
          "aggregate every column over the same rows",
        );
      }
    }
    if (n > KMEANS_POINTS) {
      throw fail(
        "kmeans()",
        `at most ${KMEANS_POINTS} points`,
        `${n}`,
        "cluster a sample, or aggregate the rows to one point per customer first",
      );
    }
    const points = Array.from({ length: n }, (_, i) => cols.map((x) => x[i]));
    const distinct = new Set(points.map((p) => p.join(","))).size;
    if (distinct < k) {
      throw fail(
        "kmeans()",
        `at least ${k} distinct points for ${k} clusters`,
        `${distinct} distinct points`,
        "ask for fewer clusters, or widen the query so more rows match",
      );
    }
    // Every centroid is a mean of points, so it stays inside their box, and no
    // distance inside the box is past its diagonal. A finite diagonal is every
    // distance finite, and a mean summed as offsets from the low corner cannot
    // overflow either.
    const lo = cols.map((x) => x.reduce((a, b) => (b < a ? b : a))),
      hi = cols.map((x) => x.reduce((a, b) => (b > a ? b : a)));
    let diagonal = 0;
    for (let c = 0; c < cols.length; c++) diagonal += (hi[c] - lo[c]) ** 2;
    if (!Number.isFinite(diagonal)) {
      throw fail(
        "kmeans()",
        "points whose squared distances fit in a finite number",
        `a squared spread of ${show(diagonal)} across the columns`,
        "scale the inputs down first, e.g. divide by the column's largest value",
      );
    }
    const draw = mulberry32(seedOf("kmeans", [k, ...cols.flat()]));
    // k-means++: each start point is drawn in proportion to its squared distance
    // from the nearest one already drawn. A drawn point has weight zero, so no
    // start point repeats while the weights sum to a finite number above zero.
    // A sum that overflows or underflows can draw a repeat, and the empty
    // cluster it leaves takes a new point below.
    const centroids = [[...points[Math.floor(draw() * n)]]];
    const weight = points.map((p) => closest(p, centroids)[1]);
    while (centroids.length < k) {
      let total = 0;
      for (const w of weight) total += w;
      const target = draw() * total;
      let at = 0;
      for (let sum = weight[0]; sum <= target && at < n - 1;) sum += weight[++at];
      centroids.push([...points[at]]);
      for (let i = 0; i < n; i++) {
        const d = closest(points[i], [centroids[centroids.length - 1]])[1];
        if (d < weight[i]) weight[i] = d;
      }
    }
    const assigned = new Array(n).fill(-1), own = new Array(n);
    for (let steps = 1;; steps++) {
      let moved = 0;
      const counts = new Array(k).fill(0);
      for (let i = 0; i < n; i++) {
        const [j, d] = closest(points[i], centroids);
        if (assigned[i] !== j) moved++;
        assigned[i] = j;
        own[i] = d;
        counts[j]++;
      }
      const empty = counts.filter((c) => !c).length;
      if (!moved && !empty) break;
      if (steps >= KMEANS_STEPS) {
        throw new Error(explain(`kmeans() did not settle on ${k} clusters.`, {
          Limit: `${KMEANS_STEPS} assignment passes`,
          Received: `${steps} passes, the last moving ${moved} points and leaving ${empty} clusters empty`,
          Source: "the points handed to kmeans()",
          Fix: "ask for fewer clusters, or scale the columns so no one of them decides every distance",
        }));
      }
      const sums = Array.from({ length: k }, () => new Array(cols.length).fill(0));
      for (let i = 0; i < n; i++) for (let c = 0; c < cols.length; c++) sums[assigned[i]][c] += points[i][c] - lo[c];
      for (let j = 0; j < k; j++) if (counts[j]) centroids[j] = sums[j].map((s, c) => lo[c] + s / counts[j]);
      // An empty cluster takes the point farthest from its own centroid, lowest
      // index on a tie. With k distinct points some point sits off every
      // centroid, and a point taken is at distance zero, so the next empty
      // cluster takes another.
      for (let j = 0; j < k; j++) {
        if (counts[j]) continue;
        let at = 0;
        for (let i = 1; i < n; i++) if (own[i] > own[at]) at = i;
        centroids[j] = [...points[at]];
        own[at] = 0;
      }
    }
    // Sorted by their coordinates, so a cluster's number does not hang on which
    // start point happened to be drawn first.
    return centroids.sort((a, b) => {
      for (let c = 0; c < a.length; c++) if (a[c] !== b[c]) return a[c] - b[c];
      return 0;
    });
  };
  fn.kmeans_assign = (centroids, ...xs) => {
    if (!xs.length) {
      throw fail(
        "kmeans_assign()",
        "one point value per clustered column after the centroids",
        "only the centroids",
        "add them, e.g. kmeans_assign(m.centroids, x, y)",
      );
    }
    const shape = `a non-empty array of at most ${KMEANS_K_MAX} centroids, each an array of ${xs.length} numbers`;
    // kmeans() never answers more than KMEANS_K_MAX centroids, so a longer array
    // is a column passed by mistake, and every row would walk all of it.
    if (
      !Array.isArray(centroids) || !centroids.length || centroids.length > KMEANS_K_MAX ||
      !centroids.every(Array.isArray)
    ) {
      throw fail(
        "kmeans_assign() argument 1",
        shape,
        show(centroids),
        "cluster in a subquery and read its column here, e.g. kmeans_assign(m.centroids, x, y)",
      );
    }
    const at = centroids.map((c) => nums("kmeans_assign", 1, c));
    for (const [j, c] of at.entries()) {
      if (c.length !== xs.length) {
        throw fail(
          "kmeans_assign()",
          shape,
          `centroid ${j + 1} of ${c.length} numbers beside ${xs.length} point values`,
          "hand it one value per column, in the order kmeans() clustered them",
        );
      }
    }
    const point = xs.map((x, c) => num("kmeans_assign", c + 2, x));
    const [j, d] = closest(point, at);
    // kmeans() checks its own box, but a row read back can sit far outside it.
    // Two squared distances that both overflow tie at Infinity, and the tie
    // would name centroid 1 whichever is nearer.
    if (!Number.isFinite(d)) {
      throw fail(
        "kmeans_assign()",
        "a point whose squared distance to some centroid fits in a finite number",
        `${show(point)}, whose squared distance to every centroid overflows`,
        "scale the point the way the clustered columns were scaled",
      );
    }
    return j + 1;
  };

  // Median absolute deviation, and the outlier score built on it. 1.4826 scales
  // a MAD to the standard deviation of a normal sample, so robust_z reads on the
  // same scale as a z-score — except that the outlier being measured cannot move
  // the ruler, which is exactly what a z-score gets wrong on the day that matters.
  const middle = (xs) => {
    const m = quantile(xs, 0.5);
    return [m, quantile(xs.map((v) => Math.abs(v - m)), 0.5)];
  };
  fn.mad = (xs) => {
    const v = nums("mad", 1, xs);
    return v.length ? middle(v)[1] : null;
  };
  fn.robust_z = (v, xs) => {
    const n = num("robust_z", 1, v), x = nums("robust_z", 2, xs);
    if (!x.length) return null;
    const [m, d] = middle(x);
    // Half the sample identical: there is no spread to score against, and 0/0
    // would read as "perfectly normal" for a value that is nothing of the kind.
    return d === 0 ? null : (n - m) / (1.4826 * d);
  };

  // Welch's two-sample t-test, which assumes neither equal sizes nor a shared
  // variance, because the version that does is the one that quietly reports a
  // difference that is not there. Returns the two-sided p-value.
  fn.t_test = (as, bs) => {
    const a = nums("t_test", 1, as), b = nums("t_test", 2, bs);
    for (const [i, s] of [[1, a], [2, b]]) {
      if (s.length < 2)
        throw fail(`t_test() argument ${i}`, "at least 2 values", `${s.length}`, "widen the query so more rows match");
    }
    const [va, vb] = [variance(a) / a.length, variance(b) / b.length];
    if (va + vb === 0) return null;
    const t = (mean(a) - mean(b)) / Math.sqrt(va + vb);
    const df = (va + vb) ** 2 / (va ** 2 / (a.length - 1) + vb ** 2 / (b.length - 1));
    return tTail(Math.abs(t), df);
  };

  // The mean's confidence interval, t-based, so eight rows widen it the way they
  // should instead of reporting the precision of eight hundred.
  const interval = (name, xs, level, sign) => {
    const v = nums(name, 1, xs);
    if (typeof level !== "number" || level <= 0 || level >= 1) {
      throw fail(
        `${name}() argument 2`,
        "a confidence level between 0 and 1",
        show(level),
        "use 0.95 for a 95% interval",
      );
    }
    if (v.length < 2)
      throw fail(`${name}()`, "at least 2 values", `${v.length}`, "widen the query so more rows match");
    return mean(v) + sign * tCrit(level, v.length - 1) * Math.sqrt(variance(v) / v.length);
  };
  fn.ci_low = (xs, level) => interval("ci_low", xs, level, -1);
  fn.ci_high = (xs, level) => interval("ci_high", xs, level, 1);

  // The standard-SQL histogram bin. Below the range is bucket 0 and above it is
  // n+1, so the tails stay visible instead of being folded into the end bars,
  // which is the one thing a histogram must never do.
  fn.width_bucket = (v, lo, hi, count) => {
    const x = num("width_bucket", 1, v), a = num("width_bucket", 2, lo), b = num("width_bucket", 3, hi);
    const n = num("width_bucket", 4, count);
    if (!Number.isInteger(n) || n < 1) {
      throw fail(
        "width_bucket() argument 4",
        "a whole bucket count of 1 or more",
        show(count),
        "e.g. width_bucket(lead_days, 0, 30, 6)",
      );
    }
    if (a >= b) {
      throw fail(
        "width_bucket()",
        "a low end below the high end",
        `${a} and ${b}`,
        "swap arguments 2 and 3, or widen the range",
      );
    }
    if (x < a) return 0;
    if (x >= b) return n + 1;
    return Math.floor(((x - a) / (b - a)) * n) + 1;
  };

  // Regex. regexp_like already works in AlaSQL, so it is left alone.
  const re = (name, pattern, flags) => {
    try {
      return new RegExp(str(name, "pattern", pattern), flags);
    } catch (e) {
      throw fail(
        `${name}() pattern`,
        "a valid regular expression",
        `${show(pattern)} (${e.message})`,
        "escape the special characters",
      );
    }
  };
  fn.regexp_replace = (s, pattern, replacement, flags = "g") =>
    str("regexp_replace", 1, s).replace(re("regexp_replace", pattern, flags), str("regexp_replace", 3, replacement));
  fn.regexp_extract = (s, pattern, group = 0) => {
    const m = str("regexp_extract", 1, s).match(re("regexp_extract", pattern));
    return m ? (m[group] ?? null) : null;
  };
  fn.regexp_split = (s, pattern) => str("regexp_split", 1, s).split(re("regexp_split", pattern));

  // Fuzzy matching, for entity dedupe.
  fn.levenshtein = (a, b) => levenshtein(str("levenshtein", 1, a), str("levenshtein", 2, b));
  fn.similarity = (a, b) => jaccard(trigrams(str("similarity", 1, a)), trigrams(str("similarity", 2, b)));
  fn.token_set_ratio = (a, b) => jaccard(tokens(str("token_set_ratio", 1, a)), tokens(str("token_set_ratio", 2, b)));
  fn.soundex = (s) => soundex(str("soundex", 1, s));

  // Dates, all UTC. AlaSQL's own keep their names and answers, read through date(). A blank answers a blank.
  const { CONVERT, DATE_ADD, DATE_SUB } = std;
  const read = (name, v, answer) => {
    if (absent(v)) return none(v);
    const fn = name.toLowerCase(), got = answer(date(fn, v));
    return got instanceof Date ? written(fn, got) : got;
  };
  const parts = {
    YEAR: (d) => d.getUTCFullYear(),
    MONTH: (d) => d.getUTCMonth() + 1,
    DAY: (d) => d.getUTCDate(),
    DAYOFMONTH: (d) => d.getUTCDate(),
    DAYOFWEEK: (d) => d.getUTCDay(),
    WEEKDAY: (d) => d.getUTCDay(),
    HOUR: (d) => d.getUTCHours(),
    MINUTE: (d) => d.getUTCMinutes(),
    SECOND: (d) => d.getUTCSeconds(),
    DATE: (d) => d,
  };
  for (const [name, part] of Object.entries(parts)) std[name] = (v) => read(name, v, part);
  std.NOW = std.GETDATE = std.CURRENT_TIMESTAMP = () => new Date().toISOString();
  std.CURDATE = std.CURRENT_DATE = () => new Date().toISOString().slice(0, 10);
  const counted = (name, unit, eg, n, answer) => {
    if (absent(n)) return none(n);
    if (typeof n !== "number") throw fail(`${name}() argument 2`, `a number of ${unit}`, show(n), `e.g. ${eg}`);
    return answer();
  };
  const shifted = (name, shift_) => (v, ms) =>
    counted(
      name,
      "milliseconds",
      `${name.toUpperCase()}(created_at, 86400000)`,
      ms,
      () => read(name, v, (d) => shift_(d, ms)),
    );
  std.DATE_ADD = std.ADDDATE = shifted("date_add", DATE_ADD);
  std.DATE_SUB = std.SUBDATE = shifted("date_sub", DATE_SUB);
  const span = (name, period) => {
    const ms = std.INTERVAL(1, str(name, "unit", period));
    if (ms) return ms;
    const known = [...UNITS, "millisecond"].join(", ");
    throw fail(`${name}() unit`, known, show(period), `use one of: ${known}`);
  };
  std.DATEADD = (period, n, v) => {
    const ms = span("dateadd", period), u = period.toLowerCase();
    const move = (d) => ["year", "quarter", "month"].includes(u) ? shift(u, n, d) : new Date(d.getTime() + n * ms);
    return counted("dateadd", "units", "dateadd(day, 7, created_at)", n, () => read("dateadd", v, move));
  };
  std.DATEDIFF = (period, a, b) => {
    const ms = span("datediff", period), size = { year: 12, quarter: 3, month: 1 }[period.toLowerCase()];
    // NOTE: It counts whole months, so it undoes dateadd(). Alternative: the month boundaries crossed, as SQL Server counts. January 31 to February 1 would then be a month.
    const months = (from, to) => {
      const n = (to.getUTCFullYear() - from.getUTCFullYear()) * 12 + to.getUTCMonth() - from.getUTCMonth();
      const at = shift("month", n, from);
      return to >= from ? n - (at > to) : n + (at < to);
    };
    const count = (from, to) => Math.trunc(size ? months(from, to) / size : (to - from) / ms) + 0;
    return read("datediff", a, (from) => read("datediff", b, (to) => count(from, to)));
  };
  std.CONVERT = (v, to) => {
    const type = to.dbtypeid?.toUpperCase();
    if (!["DATE", "DATETIME", "DATETIME2"].includes(type)) {
      const text = /CHAR|STRING|TEXT/.test(type);
      return missing(v) || (absent(v) && !text) ? none(v) : CONVERT(text ? v : number("cast()", v), to);
    }
    return read("cast", v, (d) => {
      const text = written("cast", d).slice(0, -1).replace("T", " ").replaceAll("-", ".");
      return type === "DATE" ? text.slice(2, 10) : text;
    });
  };
  fn.date_trunc = (u, ts) => written("date_trunc", truncate(unit("date_trunc", u), date("date_trunc", ts)));
  fn.date_add = (u, n, ts) => {
    if (typeof n !== "number")
      throw fail("date_add() argument 2", "a number of units", show(n), "e.g. date_add('day', 7, created_at)");
    return written("date_add", shift(unit("date_add", u), n, date("date_add", ts)));
  };
  fn.date_diff = (u, a, b) => diff(unit("date_diff", u), date("date_diff", a), date("date_diff", b));
  fn.iso_week = (ts) => {
    const d = truncate("day", date("iso_week", ts));
    // Thursday of this ISO week decides which year the week belongs to.
    d.setUTCDate(d.getUTCDate() + 3 - ((d.getUTCDay() + 6) % 7));
    const jan4 = utc(d.getUTCFullYear(), 0, 4);
    return 1 + Math.round((d.getTime() - jan4.getTime()) / (7 * DAY) + ((jan4.getUTCDay() + 6) % 7) / 7);
  };
  fn.fiscal_year = (ts, start) => {
    const { year, month, start: s } = fiscal("fiscal_year", ts, start);
    return s === 1 || month < s - 1 ? year : year + 1;
  };
  fn.fiscal_quarter = (ts, start) => Math.floor(fiscal("fiscal_quarter", ts, start).into / 3) + 1;
  fn.fiscal_period = (ts, start) => fiscal("fiscal_period", ts, start).into + 1;

  // Great-circle distance in kilometres. AlaSQL ships no trigonometry at all, and
  // "how far apart are these two rows" is the only thing anyone wants it for, so
  // this is one function rather than six primitives to compose wrongly.
  fn.haversine_km = (lat1, lon1, lat2, lon2) => {
    const rad = [lat1, lon1, lat2, lon2].map((v, i) =>
      (degrees("haversine_km", i + 1, v, i % 2 ? "longitude" : "latitude") * Math.PI) / 180
    );
    const [a1, o1, a2, o2] = rad;
    const h = Math.sin((a2 - a1) / 2) ** 2 + Math.cos(a1) * Math.cos(a2) * Math.sin((o2 - o1) / 2) ** 2;
    // 6371.0088 km is the IUGG mean Earth radius.
    return 2 * 6371.0088 * Math.asin(Math.min(1, Math.sqrt(h)));
  };

  const degrees = (name, arg, v, kind) => {
    const n = num(name, arg, v), limit = kind === "latitude" ? 90 : 180;
    if (Math.abs(n) > limit) {
      throw fail(
        `${name}() argument ${arg}`,
        `a ${kind} in degrees, between -${limit} and ${limit}`,
        show(v),
        kind === "latitude" ? "latitude comes first; check the order" : "check the column's units",
      );
    }
    return n;
  };

  // A polygon is a JSON array of [lat, lon] pairs — the shape a cell can hold and
  // a query can build. The ring closes itself, so the last point need not repeat
  // the first.
  const ring = (name, arg, value) => {
    let raw = value;
    if (typeof raw === "string") {
      try {
        raw = JSON.parse(raw);
      } catch {
        throw fail(
          `${name}() argument ${arg}`,
          "a JSON array of [lat, lon] pairs",
          show(value),
          `e.g. '[[40.7,-74.0],[40.8,-74.0],[40.8,-73.9]]'`,
        );
      }
    }
    if (!Array.isArray(raw) || raw.length < 3) {
      throw fail(
        `${name}() argument ${arg}`,
        "at least 3 [lat, lon] pairs",
        show(value),
        "a polygon needs three corners to enclose anything",
      );
    }
    // Math.max(...lons) below throws a RangeError past about a hundred thousand
    // arguments, which says nothing about the polygon. Refuse it by size first.
    if (raw.length > 10000) {
      throw fail(
        `${name}() argument ${arg}`,
        "at most 10000 points in a polygon",
        `${raw.length} points`,
        "simplify the ring before storing it, or split it into parts",
      );
    }
    const pts = raw.map((p, i) => {
      if (!Array.isArray(p) || p.length < 2) {
        throw fail(
          `${name}() argument ${arg}, point ${i + 1}`,
          "a [lat, lon] pair",
          show(p),
          "each point is a two-element array, latitude first",
        );
      }
      return [
        degrees(name, `${arg}, point ${i + 1}`, p[0], "latitude"),
        degrees(name, `${arg}, point ${i + 1}`, p[1], "longitude"),
      ];
    });
    const lons = pts.map(([, lon]) => lon);
    // A ring wider than half the world is one that wraps the antimeridian, and
    // every formula below would read it inside out. Refuse it rather than answer.
    if (Math.max(...lons) - Math.min(...lons) > 180) {
      throw fail(
        `${name}() argument ${arg}`,
        "a polygon that does not cross the antimeridian",
        `longitudes from ${Math.min(...lons)} to ${Math.max(...lons)}`,
        "split the polygon at 180 degrees and add the two halves",
      );
    }
    return pts;
  };

  // Ray casting. Exact for the polygons a sheet holds — a parcel, a zoning
  // district, a delivery zone — and a point exactly on the edge falls on one
  // side of it, consistently, rather than on both.
  fn.point_in_polygon = (lat, lon, polygon) => {
    const y = degrees("point_in_polygon", 1, lat, "latitude"), x = degrees("point_in_polygon", 2, lon, "longitude");
    const pts = ring("point_in_polygon", 3, polygon);
    let inside = false;
    for (let i = 0, j = pts.length - 1; i < pts.length; j = i++) {
      const [yi, xi] = pts[i], [yj, xj] = pts[j];
      if ((yi > y) !== (yj > y) && x < ((xj - xi) * (y - yi)) / (yj - yi) + xi) inside = !inside;
    }
    return inside;
  };

  // Spherical, not planar: a county-sized polygon read as flat is wrong by more
  // than the decision it is feeding.
  fn.polygon_area_km2 = (polygon) => {
    const pts = ring("polygon_area_km2", 1, polygon), rad = Math.PI / 180;
    let total = 0;
    for (let i = 0, j = pts.length - 1; i < pts.length; j = i++) {
      const [lat1, lon1] = pts[j], [lat2, lon2] = pts[i];
      total += (lon2 - lon1) * rad * (2 + Math.sin(lat1 * rad) + Math.sin(lat2 * rad));
    }
    return Math.abs((total * 6371.0088 * 6371.0088) / 2);
  };

  // Initial bearing, degrees clockwise from north. It is the direction you leave
  // in, not the one you arrive on: a great circle turns as it goes.
  fn.bearing_deg = (lat1, lon1, lat2, lon2) => {
    const rad = Math.PI / 180;
    const a1 = degrees("bearing_deg", 1, lat1, "latitude") * rad;
    const o1 = degrees("bearing_deg", 2, lon1, "longitude") * rad;
    const a2 = degrees("bearing_deg", 3, lat2, "latitude") * rad;
    const o2 = degrees("bearing_deg", 4, lon2, "longitude") * rad;
    const y = Math.sin(o2 - o1) * Math.cos(a2);
    const x = Math.cos(a1) * Math.sin(a2) - Math.sin(a1) * Math.cos(a2) * Math.cos(o2 - o1);
    return (((Math.atan2(y, x) / rad) % 360) + 360) % 360;
  };

  // Geohash: the cheap spatial bucket. Two points sharing a prefix are near each
  // other, so `group by geohash(lat, lon, 5)` is a hotspot map without a spatial
  // index. The cells are fixed, which is what makes two runs agree.
  const GEOHASH32 = "0123456789bcdefghjkmnpqrstuvwxyz";
  fn.geohash = (lat, lon, precision) => {
    const y = degrees("geohash", 1, lat, "latitude"), x = degrees("geohash", 2, lon, "longitude");
    const p = num("geohash", 3, precision);
    if (!Number.isInteger(p) || p < 1 || p > 12) {
      throw fail(
        "geohash() argument 3",
        "a whole precision between 1 and 12",
        show(precision),
        "5 is about 5km across, 7 about 150m",
      );
    }
    const lats = [-90, 90], lons = [-180, 180];
    let hash = "", bits = 0, ch = 0, even = true;
    while (hash.length < p) {
      const [range, v] = even ? [lons, x] : [lats, y];
      const mid = (range[0] + range[1]) / 2;
      if (v >= mid) ch = ch * 2 + 1, range[0] = mid;
      else ch = ch * 2, range[1] = mid;
      even = !even;
      if (++bits === 5) hash += GEOHASH32[ch], bits = 0, ch = 0;
    }
    return hash;
  };

  // An exchange rate is the caller's: nothing here knows one, and nothing guesses.
  fn.convert = (amount, from, to, rate) => {
    for (const [arg, v] of [[2, from], [3, to]]) {
      if (typeof v !== "string" || !/^[A-Z]{3}$/.test(v)) {
        throw fail(
          `convert() argument ${arg}`,
          "a currency code of three capital letters, e.g. 'USD'",
          show(v),
          "write the code in capitals",
        );
      }
    }
    if (typeof rate !== "number" || !Number.isFinite(rate) || rate <= 0) {
      throw fail(
        "convert() argument 4",
        "a positive finite number",
        show(rate),
        "pass the rate to multiply by, e.g. 0.92",
      );
    }
    return absent(amount) ? null : num("convert", 1, amount) * rate;
  };

  fn.business_days = (a, b) => {
    let [from, to] = [truncate("day", date("business_days", a)), truncate("day", date("business_days", b))];
    const sign = from <= to ? 1 : -1;
    if (sign < 0) [from, to] = [to, from];
    // Any 7 days hold 5 weekdays, so only the remainder is walked.
    const days = (to - from) / DAY, rest = days % 7;
    let n = ((days - rest) / 7) * 5;
    for (let i = 0; i < rest; i++) if (weekday(new Date(from.getTime() + i * DAY))) n++;
    return n * sign;
  };

  // A multi column's cell is an array of its picks; a query that crosses a json
  // boundary sees it as the JSON text of one.
  fn.has_pick = (cell, pick) => {
    str("has_pick", 2, pick);
    if (cell === null || cell === undefined) return null;
    let picks = cell;
    if (typeof cell === "string") {
      try {
        picks = JSON.parse(cell);
      } catch {
        picks = cell;
      }
    }
    if (!Array.isArray(picks)) {
      throw fail(
        "has_pick() argument 1",
        "an array of picks, or the JSON text of one",
        show(cell),
        "pass a multi: column, e.g. has_pick(tags, 'red')",
      );
    }
    return picks.includes(pick);
  };

  // JSON.
  fn.json_extract = (value, path) => {
    const p = str("json_extract", 2, path), { arrow } = alasql.utils;
    let cur = typeof value === "string" ? JSON.parse(value) : value;
    for (const key of p.replace(/^\$/, "").replace(/\[(\d+)\](?=[.[]|$)/g, ".$1").split(".").filter(Boolean))
      cur = arrow(cur, key);
    return cur ?? null;
  };
  fn.to_json = (v) => JSON.stringify(v ?? null);

  // A sheet reference in an expression position: `where x = @table:cfg` reaches
  // the engine as a call to a function that does not exist, and "alasql.fn.SHEET
  // is not a function" says nothing about the query. A sheet is not a value.
  fn.SHEET = (id) => {
    throw new Error(explain(`A sheet reference cannot be used as a single value.`, {
      Received: `@${id}`,
      Expected: `@${id}.<column>, which reads one value out of a one-row sheet`,
      Source: "an expression in this query",
      Fix: `name the column, e.g. @${id}.amount, or read the sheet in the from clause instead`,
    }));
  };

  // From-functions. AlaSQL's own range() yields empty objects, as many as it is asked for, and unnest() throws.
  alasql.from.RANGE = () => {
    throw fail("range()", "a from-function that yields rows", "range()", "read days from series(start, stop) instead");
  };
  alasql.from.UNNEST = (arr, _opts, cb, idx, query) => {
    if (!Array.isArray(arr)) throw fail("unnest()", "an array", show(arr), "pass a json array column");
    let res = arr.map((
      value,
    ) => (value !== null && typeof value === "object" && !Array.isArray(value) ? value : { value }));
    if (cb) res = cb(res, idx, query);
    return res;
  };
  // Date spine, so gaps become zero rows instead of missing rows.
  alasql.from.SERIES = (start, stop, cb, idx, query) => {
    const [from, to] = [date("series", start), date("series", stop)];
    const res = [];
    for (let d = from; d <= to; d = shift("day", 1, d)) {
      if (res.length >= SERIES_DAYS) {
        throw fail(
          "series()",
          `at most ${SERIES_DAYS} days`,
          `${from.toISOString()}..${to.toISOString()}`,
          "narrow the range",
        );
      }
      res.push({ date: d.toISOString() });
    }
    return cb ? cb(res, idx, query) : res;
  };

  return alasql;
};
