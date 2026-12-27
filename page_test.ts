// The page, booted — without a browser.
//
// This file is the table and the query sheet: how they render, sort, arrange and
// take the keyboard. `library_test.ts` is the other half of the `boot` harness --
// the library itself, the sheets opened from it, and the parts of src/page.mjs
// that need no page at all -- and it is a separate file because `deno test
// --parallel` runs files and not tests side by side. Keep the two even in boots,
// which is what either file costs: `grep -c "await boot(" page_test.ts
// library_test.ts`.
import { assert, assertEquals } from "@std/assert";
import { EXAMPLES } from "./src/examples.mjs";
import { checkAnswer } from "./src/page.mjs";
import { boot, El, shelf, until } from "./page_harness.ts";

// Three tests boot the library and then only read what it rendered, so they
// share one page. What that saves is Elm's first paint and not the harness
// around it: a jsdom, a re-evaluation of the already-hoisted bundle and Elm's
// init together are a rounding error beside the paint, and it is the same paint
// all three times. Nothing else in the file can share one -- every other boot
// either opens a different url, which is a different paint, or sends a port,
// clicks, types or fires, and a shared page carries whatever the test before it
// did to the model.
// Only the reading surface goes out: `app`, `click`, `type_`, `fire` and
// `settle` stay behind the memo. A shared page nobody can write to needs no
// rule that nobody should -- and the rule was not enforceable, since sending a
// doc down `docSelected` is what other tests in this file do to the page
// they booted, and doing it to this one replaced the library for every reader
// after, three tests failing on code nobody had touched.
let libraryPage: ReturnType<typeof boot> | undefined;
const rendered = async () => {
  const { text, all } = await (libraryPage ??= boot("http://localhost/", { tutorial: -1 }));
  return { text, all };
};

Deno.test("the page boots: Elm initializes and renders the library", async () => {
  const { text, all } = await rendered();
  assert(text().includes("scrapsheets"), `expected the app shell, got: ${text().slice(0, 200)}`);
  assert(!text().includes("loading"), "the library should have resolved, not stayed on loading");
  // Every tag in the library becomes a filter chip, so this is also the check
  // that the bundled sheets arrived through the port at all.
  const chips = all("button.chip").map((b) => b.textContent);
  for (const tag of ["demo", "reference", "dataset", "healthcare", "legal"])
    assert(chips.includes(tag), `expected a "${tag}" filter chip, got: ${chips.join("|")}`);
});

// `boot` owns the process globals between `globalize` and Elm's init, and this
// is the check that it never lets go of them mid-boot: a boot that suspends
// there loses the globals to the next one and renders an empty body -- no
// throw, no refusal, just a blank page and an assertion failing somewhere else.
// Awaiting two pages together is exactly what chasing this file's wall time
// invites, so the failure mode is bought back by a test rather than by a rule.
Deno.test("two pages booted at once each render their own document", async () => {
  const [countries, lib] = await Promise.all([
    boot("http://localhost/table:countries"),
    boot("http://localhost/"),
  ]);
  assert(
    countries.text().includes("China"),
    `Expected the page at /table:countries to render its rows, received a body of ` +
      `${countries.text().length} characters. Source: boot() writes the process globals the compiled Elm ` +
      `captures. Fix: do not await between globalize() and Elm's init.`,
  );
  assert(
    lib.text().includes("start from a demo"),
    `Expected the page at / to render the library, received: ${lib.text().slice(0, 160)}. ` +
      `Source: boot() writes the process globals the compiled Elm captures. ` +
      `Fix: do not await between globalize() and Elm's init.`,
  );
});

Deno.test("the gallery strip links every demo pipeline, and only those", async () => {
  const { all, text } = await rendered();
  assert(text().includes("start from a demo"), "expected the gallery strip");

  // The strip renders each demo as an <a class="chip"> whose title is the sheet
  // id, so read the links rather than the page text: every demo's name also
  // appears in the library table below, and matching there would pass even with
  // the strip missing entirely.
  const linked = all("a.chip").map((a) => a.getAttribute("title")).filter((id): id is string => !!id);
  const expected = Object.entries(EXAMPLES as Record<string, { tags: string[] }>)
    .filter(([id, e]) => id.startsWith("query:") && e.tags.includes("demo"))
    .map(([id]) => id);
  assert(expected.length > 20, `the gallery is the point of the demos; only ${expected.length} are tagged`);
  assertEquals(
    linked.slice().sort(),
    expected.slice().sort(),
    "the strip should link exactly the demo-tagged query sheets",
  );
});

Deno.test("a first visit gets the tutorial, and -1 dismisses it", async () => {
  const fresh = await boot("http://localhost/", { tutorial: 0 });
  assert(fresh.text().includes("get started"), "a first visit should show the tutorial card");
  assert(fresh.text().includes("create a table"), "expected the first tutorial step");

  const dismissed = await rendered();
  assert(!dismissed.text().includes("get started"), "-1 means the tutorial was dismissed");
});

Deno.test("a bundled table renders its rows, its grips and its stats", async () => {
  const { doc, all, text, app, settle } = await boot("http://localhost/table:countries");
  const rows = all("tbody tr");
  assert(rows.length > 190, `expected a row per country, got ${rows.length}`);
  assert(text().includes("China"), "expected the countries themselves");
  assertEquals(all(".grip").length, all("span.sort").length, "every column header carries a resize grip");
  assert(doc.querySelector("td.c0"), "the first column should be addressable for the frozen-column style");
  // The totals row sums the numeric columns over the rows on screen.
  assert(doc.querySelector("tr.totals"), "expected a totals row");

  // The tabs sharing a sheet: a dot and a name each, from what the glue sends. A bad
  // colour drops the peer unseen, another sheet's list is ignored, and none draws nothing.
  assert(!doc.querySelector(".peer"), "a sheet nobody else has open draws no dots");
  const peers = (data: unknown[]) => app.ports.peersChanged.send({ id: "table:countries", data });
  peers([
    { colour: "#4a8000", name: "Ann", cell: { x: 1, y: 1 } },
    { colour: "red", name: "Bad", cell: null },
    { colour: "#0000ff", name: "n".repeat(100), cell: { x: -1, y: 2 } },
    { colour: "url(x)", name: "Zed", cell: null },
  ]);
  await settle();
  assertEquals(all(".peer").map((d) => (d as unknown as { style: { background: string } }).style.background), [
    "rgb(74, 128, 0)",
    "rgb(0, 0, 255)",
  ]);
  assert(text().includes("2 here"), "the toolbar counts the dots drawn");
  assertEquals(
    all(".peer-name").map((n) => n.textContent),
    ["Ann", "n".repeat(40)],
    "each name is drawn, cut to its bound",
  );
  assert(!text().includes("Bad") && !text().includes("Zed"), "a dropped peer is not named");
  const held = all("td.peer-cell");
  assertEquals(held.length, 1, "one outline: the peer with a cell, and not the one whose cell is negative");
  assertEquals(
    (held[0] as unknown as { style: { outlineColor: string } }).style.outlineColor,
    "rgb(74, 128, 0)",
    "the outline is in the peer's colour",
  );
  assertEquals(
    all("tbody tr").findIndex((r) => [...r.querySelectorAll("td.peer-cell")].length === 1) - 2,
    1,
    "on the row the cell names",
  );
  peers([{ colour: "#4a8000", name: "Ann", cell: { x: 1, y: 5000 } }]);
  await settle();
  assertEquals(all("td.peer-cell").length, 0, "a cell no row draws is outlined nowhere");
  app.ports.peersChanged.send({ id: "table:other", data: [] });
  await settle();
  assertEquals(all(".peer").length, 1, "a list for another sheet changes nothing");
  peers([]);
  await settle();
  assert(!doc.querySelector(".peer"), "an empty list draws nothing");
});

Deno.test("clicking a header sorts, and shift-clicking adds a second key", async () => {
  const { all, click } = await boot("http://localhost/table:countries");
  const headers = () => all("span.sort").map((s) => s.textContent).join("|");

  await click(all("span.sort")[0]);
  assert(headers().includes("▲"), `expected an ascending arrow, got: ${headers()}`);

  // A second key gets a rank digit; a single key stays a bare arrow.
  await click(all("span.sort")[1], { shiftKey: true });
  assert(
    headers().includes("▲1") && headers().includes("▲2"),
    `expected ranked arrows, got: ${headers()}`,
  );

  // Shift-clicking the primary key again flips it without losing its rank.
  await click(all("span.sort")[0], { shiftKey: true });
  assert(
    headers().includes("▼1") && headers().includes("▲2"),
    `the primary key should flip and hold rank 1, got: ${headers()}`,
  );
});

// The bug this covers: a header rename emitted a whole rebuilt column object
// with `type` re-encoded beside the name, so renaming a column silently turned
// `int` into `num`, `percentage` into `pct` and `float` into a spelling the
// decoder did not know. One field per patch is the fix, and this is the proof.
Deno.test("renaming a column leaves its type exactly as the document spelled it", async () => {
  const { dom, doc, app, all, settle, type_, text } = await boot("http://localhost/table:currencies");
  const patches: { action: string; path: unknown[]; value: unknown }[] = [];
  app.ports.changeDoc.subscribe((sent: { data: typeof patches }) => patches.push(...sent.data));
  const asked: string[] = [];
  app.ports.lineageFor.subscribe((id: string) => asked.push(id));
  const here = "table:currencies";
  const dialogs = () => all("div[role='dialog']").map((el) => el.getAttribute("aria-label"));
  const button = async (label: string) => {
    const found = all("div[role='dialog'] button").find((b) => b.textContent === label);
    assert(found, `expected a ${label} button in ${JSON.stringify(dialogs())}`);
    found.dispatchEvent(new dom.window.MouseEvent("click", { bubbles: true }));
    await settle();
  };

  // `minor` is table:currencies' int column -- the spelling that used to be
  // flattened. Its header cell is the td the sort span sits in.
  const rename = async () => {
    const span = all("span.sort").find((s) => s.textContent?.startsWith("minor"));
    assert(span, "expected a `minor` column in table:currencies");
    const cell = (span as unknown as { closest: (s: string) => El | null }).closest("td");
    assert(cell, "the header span should sit in a td");
    for (const type of ["mouseenter", "click", "dblclick"]) {
      cell.dispatchEvent(new dom.window.MouseEvent(type, { bubbles: true }));
      await settle();
    }
    const editor = all("#new-cell")[0];
    assert(editor, "double-clicking a header should open its editor");
    await type_(editor, "minor units");
    editor.dispatchEvent(new dom.window.FocusEvent("blur", { bubbles: false }));
    await settle();
  };

  // A dependent that reads `minor` by name: the rename waits, and the warning
  // names the sheet and why. An answer about another sheet is not this one's.
  await rename();
  assertEquals(asked, [here], "a rename asks who reads this sheet");
  assertEquals(patches, [], "and writes nothing until it hears back");

  // C2 x run 8: Alt+Shift+arrow is gated over the palette, the shortcut sheet
  // and the settings, but a held rename opens a dialog the same way and was
  // missing from that list -- a move here would slip a patch under a table
  // the user cannot currently edit through the normal door.
  doc.body.dispatchEvent(
    new dom.window.KeyboardEvent("keydown", { key: "ArrowRight", altKey: true, shiftKey: true, bubbles: true }),
  );
  await settle();
  assertEquals(patches, [], "Alt+Shift+right while a rename is still asking must move nothing");

  const edge = { sheet_id: "query:fx", type: "query", depends_on: here, depends_on_name: "currencies" };
  app.ports.lineageLoaded.send({ id: "table:countries", rows: [{ ...edge, name: "elsewhere", columns: "minor" }] });
  await settle();
  assertEquals(dialogs(), [], "an answer about another sheet opens nothing");
  app.ports.lineageLoaded.send({
    id: here,
    rows: [{ ...edge, name: "fx totals", columns: "code, minor" }, { ...edge, name: "near miss", columns: "minor_x" }],
  });
  await settle();
  assertEquals(dialogs(), ["sheets this change can break"]);
  assert(text().includes("fx totals") && text().includes('reads "minor"'), `names the dependent, got ${text()}`);
  assert(!text().includes("near miss"), "a column whose name only starts with this one is not at risk");
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "k", ctrlKey: true, bubbles: true }));
  await settle();
  assertEquals(dialogs(), ["sheets this change can break"], "Ctrl+K opens nothing over the warning");
  doc.body.dispatchEvent(
    new dom.window.KeyboardEvent("keydown", { key: "ArrowRight", altKey: true, shiftKey: true, bubbles: true }),
  );
  await settle();
  assertEquals(patches, [], "and Alt+Shift+right over the warning must move nothing either");
  await button("Cancel");
  assertEquals(dialogs(), [], "Cancel closes the warning");
  assertEquals(patches, [], "and writes nothing");

  // Anonymous, so nobody can say who reads it: the glue answers why, and the
  // typist decides.
  await rename();
  app.ports.lineageLoaded.send({ id: here, error: "you are not logged in." });
  await settle();
  assert(text().includes("could not be read: you are not logged in."), `says why, got ${text()}`);
  await button("Rename");

  assertEquals(patches.length, 1, `a rename is one patch, got ${JSON.stringify(patches)}`);
  assertEquals(patches[0].value, "minor units");
  assertEquals(
    patches[0].path[2],
    "name",
    `a rename must write the name field alone, got ${JSON.stringify(patches[0].path)}`,
  );
  assert(
    !JSON.stringify(patches).includes('"type"'),
    `a rename must not mention the type at all, got ${JSON.stringify(patches)}`,
  );
});

Deno.test("a share answer that cannot be read says which field failed", async () => {
  const here = { id: "table:countries", action: "list" };
  const { app, settle, text, all } = await boot("http://localhost/table:countries#settings");

  // A reader or a buyer is refused the list: members null is "no share", not an
  // empty list and not an error.
  app.ports.shareLoaded.send({ ...here, members: null, public: null });
  await settle();
  assert(text().includes("You read this sheet without a share"), `expected the line, got: ${text().slice(0, 400)}`);
  assert(!text().includes("Only you."), "and not the empty-list line");
  assert(!text().includes("could not read") && !text().includes("missing, not empty"), "and no error");
  assertEquals(all("[role=dialog] input[type=email]").length, 0, "and no share form");
  assert(
    !text().includes("private") && !text().includes("public: anyone can read"),
    "and no claim about public or private: the answer that held the flag was refused, and a public sheet read here is not private",
  );

  // A hook answer is about something else: it must not bring the form back.
  app.ports.shareLoaded.send({ ...here, action: "hook", hook: { url: "u", secret: "s", repro: "r" } });
  await settle();
  assert(text().includes("You read this sheet without a share"), "a hook answer keeps the no-share line");
  assert(
    !text().includes("could not read") && !text().includes("missing, not empty"),
    "an absent field is not an unreadable one",
  );
  assertEquals(all("[role=dialog] input[type=email]").length, 0, "and the form stays gone");

  // A member with no role. The panel used to keep the last list it understood
  // and say nothing, which is a permissions UI showing stale permissions as
  // current -- the one lie this screen must not tell.
  app.ports.shareLoaded.send({ ...here, members: [{ email: "a@b.c" }], public: true });
  await settle();
  assert(text().includes("member list"), `expected the field named, got: ${text().slice(0, 400)}`);
  assert(text().includes("role"), `expected the missing field named, got: ${text().slice(0, 400)}`);

  // Every unreadable field, not the first: a banner about the member list while
  // the public flag quietly shows the previous sheet's value is worse than one
  // that names both.
  const both = await boot("http://localhost/table:countries");
  both.app.ports.shareLoaded.send({ ...here, members: [{ email: "a@b.c" }], public: "yes" });
  await both.settle();
  assert(both.text().includes("member list"), `expected the member list named, got: ${both.text().slice(0, 400)}`);
  assert(both.text().includes("public flag"), `expected the public flag named too, got: ${both.text().slice(0, 400)}`);
});

Deno.test("a share answer names the sheet it is about, or it does not land", async () => {
  // A list for sheet A that resolves after the user has opened sheet B used to
  // write A's member list and public flag into B's panel, with nothing on
  // screen to say so. The id is what makes that answer droppable.
  const elsewhere = await boot("http://localhost/table:countries");
  elsewhere.app.ports.shareLoaded.send({
    id: "table:us-states",
    action: "list",
    members: [{ email: "somebody@else.example", role: "owner" }],
    public: true,
  });
  await elsewhere.settle();
  assert(
    !elsewhere.text().includes("somebody@else.example"),
    `another sheet's members must not land here, got: ${elsewhere.text().slice(0, 400)}`,
  );
  assert(
    !elsewhere.text().includes("could not read"),
    "an answer about another sheet is dropped, not reported",
  );

  // An answer that names neither is the one case this cannot resolve, so it
  // says so rather than guessing which sheet asked.
  elsewhere.app.ports.shareLoaded.send({ members: [], public: false });
  await elsewhere.settle();
  assert(
    elsewhere.text().includes("which sheet"),
    `expected the answer to be refused by name, got: ${elsewhere.text().slice(0, 400)}`,
  );

  // A field this action promises but did not send is an error. An absent field
  // and a renamed one look the same from here; the action is what tells them
  // apart, and a renamed "members" must not read as an empty member list.
  const renamed = await boot("http://localhost/table:countries");
  renamed.app.ports.shareLoaded.send({ id: "table:countries", action: "list", people: [], public: true });
  await renamed.settle();
  assert(
    renamed.text().includes("member list") && renamed.text().includes("missing, not empty"),
    `expected a renamed field to be named as missing, got: ${renamed.text().slice(0, 400)}`,
  );
});

Deno.test("hiding a column stops it rendering, and show-all brings it back", async () => {
  const { app, all, click, doc, dom, settle, text, type_ } = await boot("http://localhost/table:countries");
  // A hidden column keeps its x coordinate and only stops rendering, so the cell
  // is still in the DOM carrying display:none rather than being spliced out --
  // filtering the column array instead would shift every selection index in the
  // file. The old browser test read innerText, which is layout-aware and so hid
  // the distinction; there is no layout here, so the style is the thing to read.
  const blanked = () =>
    all("tbody td").filter((td) => (td.getAttribute("style") ?? "").includes("display: none")).length;
  const cells = all("tbody td").length;
  assertEquals(blanked(), 0, "nothing is hidden to begin with");

  await click(all("span.funnel")[0]);
  const hide = all("button").find((b) => b.textContent?.trim() === "Hide column");
  await click(hide);
  assert(text().includes("1 columns hidden"), "the filter bar should report the hidden column");
  assert(blanked() > 0, "the hidden column's cells should render as display:none");
  assertEquals(all("tbody td").length, cells, "a hidden column keeps its place in the row");

  const showAll = all("button").find((b) => b.textContent?.trim() === "Show all columns");
  await click(showAll);
  assertEquals(blanked(), 0, "show all should bring the column back");
  assert(!text().includes("columns hidden"), "and the filter bar should stop saying so");

  // Replace All writes only the cells on screen, whether the column was hidden before the search or after it.
  const patches: { path: unknown[]; value: unknown }[] = [];
  app.ports.changeDoc.subscribe((sent: { data: typeof patches }) => patches.push(...sent.data));
  const found = async (hidden: boolean) => {
    const cols = [{ name: "a", type: "text", key: "0" }, { name: "b", type: "text", key: "1", hidden }];
    app.ports.docSelected.send({
      id: "table:found",
      data: { doc: { type: "table", data: [cols, { "0": "cat", "1": "cat" }] } },
    });
    await settle();
    doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "h", ctrlKey: true, bubbles: true }));
    await settle();
    await type_(all("#find-input")[0], "cat");
    await type_(all("input[placeholder='Replace with...']")[0], "dog");
  };
  const replaceAll = () => click(all("button").find((b) => b.textContent === "Replace All"));
  await found(true);
  await replaceAll();
  assertEquals(patches.map((p) => [p.path, p.value]), [[[1, "0"], "dog"]], "a hidden cell is not found");
  patches.length = 0;
  await found(false);
  await click(all("span.funnel")[1]);
  await click(all("button").find((b) => b.textContent?.trim() === "Hide column"));
  await replaceAll();
  assertEquals(patches, [], "a match hidden since it was found refuses the replace");
  assert(text().includes('received one in "b", which is hidden'), `the refusal names the column, got ${text()}`);
});

// Sort, filter, hidden columns and dragged widths used to live in the model and
// die with the tab. They live on the columns in data[0] now, which is both where
// applyPatches can reach (it is rooted at `data`) and where a share carries them.
Deno.test("arranging a sheet writes the arrangement onto its columns", async () => {
  const { app, dom, doc, all, click, settle, text, type_ } = await boot("http://localhost/table:countries");
  const patches: { action: string; path: unknown[]; value: unknown }[] = [];
  app.ports.arrangeDoc.subscribe((sent: { data: typeof patches }) => patches.push(...sent.data));

  await click(all("span.sort")[1]);
  assertEquals(
    patches.map((p) => [p.path[1], p.path[2], p.value]),
    [["1", "sort", "asc"], ["1", "rank", 1]],
    "a sort click stores which way and which key",
  );

  patches.length = 0;
  await click(all("span.funnel")[0]);
  await click(all("button").find((b) => b.textContent?.trim() === "Hide column"));
  assertEquals(
    patches.map((p) => [p.path[1], p.path[2], p.value]),
    [["0", "hidden", true]],
    "hiding stores only the hidden flag, and only for the column hidden",
  );

  // Closing a filter panel that changed nothing must write nothing: the write is
  // a diff against what the document already holds, not a rewrite of it.
  patches.length = 0;
  await click(all("span.funnel")[1]);
  await click(all("span.funnel")[1]);
  assertEquals(patches, [], `closing an untouched panel should write nothing, got ${JSON.stringify(patches)}`);

  // A numeric column is shaded by its values, and the colour goes on a wrapper
  // inside the cell: an inline background on the td itself outranks
  // `td.selected` and the match highlight, so selection and find would vanish
  // on every shaded column.
  patches.length = 0;
  app.ports.docSelected.send({
    id: "table:shaded",
    data: {
      doc: { type: "table", data: [[{ name: "n", type: "money:EUR", key: "0" }], { "0": 1 }, { "0": 5 }, { "0": 9 }] },
    },
  });
  await settle();
  await click(all("span.funnel")[0]);
  await type_(all("label.shading select")[0], "bar");
  assertEquals(
    patches.map((p) => [p.path[1], p.path[2], p.value]),
    [["0", "shade", "bar"]],
    "choosing a shade stores one word on the column",
  );

  // A money column draws its code before the digits, sums in its totals row, and takes a shade like any number.
  const drawn = all("tbody td").map((td) => td.textContent ?? "").filter((cell) => /^EUR \d+\.\d\d$/.test(cell));
  assertEquals(drawn, ["EUR 1.00", "EUR 5.00", "EUR 9.00"]);
  assertEquals(all("tr.totals")[0]?.textContent?.includes("EUR 15.00"), true);

  const shaded = all("tbody td div.shade").map((d) => d.getAttribute("style") ?? "");
  assertEquals(shaded.length, 3, `every data cell of a shaded column draws the wrapper, got ${shaded.join(" | ")}`);
  assert(
    shaded.every((style) => style.includes("linear-gradient")),
    `a bar is drawn as a gradient, got ${shaded.join(" | ")}`,
  );
  assert(
    shaded[0].includes(" 0%") && shaded[2].includes(" 100%"),
    `bars run from nothing at the column's smallest value to full at its largest, got ${shaded.join(" | ")}`,
  );

  // Arrows mark the column's thirds. The glyph is an attribute CSS draws, so
  // the cell's text is still its value.
  patches.length = 0;
  await type_(all("label.shading select")[0], "arrows");
  assertEquals(
    patches.map((p) => [p.path[1], p.path[2], p.value]),
    [["0", "shade", "arrows"]],
    "choosing arrows stores the word the reader reads",
  );
  const arrows = all("tbody td div.shade");
  assertEquals(
    arrows.map((d) => [d.getAttribute("data-icon"), d.textContent, d.getAttribute("style") ?? ""]),
    [["▼", "EUR 1.00", ""], ["▬", "EUR 5.00", ""], ["▲", "EUR 9.00", ""]],
    "arrows point down for the bottom third, flat for the middle, up for the top, and draw no bar",
  );

  // A column's check is one patch at `check` beside its type, addressed by the column's position and not by its key.
  // The rule goes to the glue's engine first (`checkAnswer`, the function the glue calls), over every row of the
  // document: a rule the rows already break is refused and writes nothing.
  const checks: { action: string; path: unknown[]; value: unknown }[] = [];
  app.ports.changeDoc.subscribe((sent: { data: typeof checks }) => checks.push(...sent.data));
  const tables: Record<string, unknown[]> = {};
  app.ports.checkColumn.subscribe(
    ({ id, key, check }: { id: string; key: string; check: Record<string, unknown> }) =>
      app.ports.checkLoaded.send(checkAnswer(id, key, check, tables[id])),
  );
  const open = (id: string, data: unknown[]) => {
    tables[id] = data;
    app.ports.docSelected.send({ id, data: { doc: { type: "table", data } } });
  };
  open("table:checked", [[{ name: "sku", type: "text", key: "7" }, { name: "n", type: "int", key: "3" }], {
    "7": "a",
    "3": 1,
  }, { "7": "a", "3": 5 }]);
  await settle();
  await click(all("span.funnel")[0]);
  await click(all("input[aria-label='unique sku']")[0]);
  await until(
    settle,
    "the unique refusal in the banner",
    () => doc.body.textContent?.includes("must be unique") ?? false,
  );
  assertEquals(checks, [], "two rows repeat a sku, so unique is refused");
  const unique = () => all("input[aria-label='unique sku']")[0] as unknown as { checked: boolean };
  assertEquals(unique().checked, false, "a refused rule leaves its box clear");
  await click(all("input[aria-label='unique sku']")[0]);
  assertEquals(unique().checked, false, "and so does the same refusal again");
  await click(all("input[aria-label='required sku']")[0]);
  await until(settle, "the required patch", () => checks.length === 1);
  assertEquals(checks.map((c) => [c.path, c.value]), [[[0, "0", "check"], { required: true }]]);
  await click(all("span.funnel")[0]);
  await click(all("span.funnel")[1]);
  const change = async (el: { dispatchEvent: (e: unknown) => boolean } | undefined, value: string) => {
    (el as unknown as { value: string }).value = value;
    el?.dispatchEvent(new dom.window.Event("change", { bubbles: true }));
    await settle();
  };
  checks.length = 0;
  await change(all("input[aria-label='max n']")[0], "3");
  await until(settle, "the max refusal in the banner", () => doc.body.textContent?.includes("above its max") ?? false);
  assertEquals(checks, [], "a row holds 5, so a max of 3 is refused");
  await change(all("input[aria-label='max n']")[0], "9");
  await until(settle, "the max patch", () => checks.length === 1);
  assertEquals(checks.map((c) => [c.path, c.value]), [[[0, "1", "check"], { max: 9 }]]);
  await click(all("span.funnel")[1]);

  // Ctrl+Z takes the rule back as a `del` (the column had none), and Ctrl+Y puts it again.
  checks.length = 0;
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "z", ctrlKey: true, bubbles: true }));
  await until(settle, "the undo patch", () => checks.length === 1);
  assertEquals(checks.map((c) => [c.action, c.path]), [["del", [0, "1", "check"]]], "undo removes the rule");
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "y", ctrlKey: true, bubbles: true }));
  await until(settle, "the redo patch", () => checks.length === 2);
  assertEquals(checks[1].value, { max: 9 }, "redo writes the rule again");

  // A number the column holds as text counts as that number, as the server reads it.
  open("table:textual", [[{ name: "n", type: "int", key: "3" }], { "3": "5" }]);
  await settle();
  checks.length = 0;
  await click(all("span.funnel")[0]);
  await change(all("input[aria-label='max n']")[0], "3");
  await until(
    settle,
    "the max refusal for a numeric string",
    () => doc.body.textContent?.includes("above its max") ?? false,
  );
  assertEquals(checks, [], 'a "5" in an int column refuses a max of 3');
  // An answer whose error is not text is refused as unreadable, never read as a clean one.
  app.ports.checkLoaded.send({ id: "table:textual", key: "3", check: { max: 9 }, error: 5 });
  await until(
    settle,
    "the unreadable answer in the banner",
    () => doc.body.textContent?.includes("could not read") ?? false,
  );
  assertEquals(checks, [], "an error that is not text writes nothing");
  await click(all("span.funnel")[0]);

  // Clearing the last rule removes the check. An empty one would still count as a check on the server, which
  // holds an enum column to its options only where a check is present.
  open("table:cleared", [[{ name: "size", type: "enum:s,m", key: "4", check: { required: true } }], { "4": "s" }]);
  await settle();
  checks.length = 0;
  await click(all("span.funnel")[0]);
  await click(all("input[aria-label='required size']")[0]);
  await until(settle, "the del patch", () => checks.length === 1);
  assertEquals(checks.map((c) => [c.action, c.path]), [["del", [0, "0", "check"]]]);
  await click(all("span.funnel")[0]);

  // Undoing a column delete puts the column's rule and its arrangement back with it, in the document and on screen.
  const ruled = { name: "size", type: "num", key: "4", check: { required: true } };
  const kept = { name: "n", type: "int", key: "3", sort: "asc", rank: 2 };
  const whole = [[{ ...ruled, decimals: 2, sort: "desc", rank: 1 }, kept], { "4": 1.5, "3": 1 }];
  open("table:undeleted", whole);
  await settle();
  checks.length = 0;
  const sized = all("td").find((td) => td.textContent?.trim() === "1.50");
  for (const type of ["mouseenter", "mousedown", "mouseup"])
    sized?.dispatchEvent(new dom.window.MouseEvent(type, { bubbles: type !== "mouseenter" }));
  await settle();
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "Backspace", ctrlKey: true, bubbles: true }));
  await settle();
  app.ports.lineageLoaded.send({ id: "table:undeleted", rows: [] });
  await until(settle, "the column delete", () => checks.length > 0);
  const changed = async (data: unknown[]) => {
    app.ports.docChanged.send({
      id: "table:undeleted",
      data: { doc: { type: "table", data }, handle: null, patchInfo: null, patches: [] },
    });
    await settle();
  };
  const sorts = () => all("span.sort").map((s) => s.textContent);
  await changed([[kept], { "3": 1 }]);
  assertEquals(sorts(), ["n ▲"]);
  checks.length = 0;
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "z", ctrlKey: true, bubbles: true }));
  await until(settle, "the undo of the column delete", () => checks.length > 0);
  assertEquals(
    checks.map((c) => [c.path, c.value]),
    [
      [[0], [0, 0, ruled]],
      [[1, "4"], 1.5],
      [[0, "0", "decimals"], 2],
      [[0, "0", "sort"], "desc"],
      [[0, "0", "rank"], 1],
    ],
    "the column comes back whole, its check and its arrangement included",
  );
  await changed(whole);
  assert(all("td").some((td) => td.textContent?.trim() === "1.50"), "and it draws at its two decimals with no reload");
  assertEquals(sorts(), ["size ▼1", "n ▲2"], "in its old place among the sort keys");

  // A shade written directly on a text column -- never offered by this panel,
  // whose select sits behind the same numeric gate as decimals and format, but
  // reachable by a document from anywhere else, a collaborator's older client
  // among them -- must draw nothing. `format` and `decimals` already cannot
  // touch a text cell: `cellDecoder`'s `Text` branch never reads them. Shading
  // has no such branch to fall through, so it must refuse by column type
  // itself rather than by what a number-shaped string happens to parse as.
  app.ports.docSelected.send({
    id: "table:shaded-text",
    data: {
      doc: {
        type: "table",
        data: [[{ name: "zip", type: "text", key: "0", shade: "bar" }], { "0": "02139" }, { "0": "94103" }],
      },
    },
  });
  await settle();
  assertEquals(
    all("tbody td div.shade").length,
    0,
    "a shade word on a text column must not paint a background behind digit-shaped text",
  );

  // The grid's own label falls back to "untitled sheet" for a document with no
  // name -- neither "table:shaded" nor "table:shaded-text" above is in the
  // library, so `info.name` defaults to "". No bundled sheet holds a `json`
  // column with a numeric array either, so this is also where the sparkline
  // is proven live in the real table, not just through Test.Html.Query.
  assertEquals(
    all("table[role='grid']").map((t) => t.getAttribute("aria-label")),
    ["untitled sheet"],
    "a synthetic sheet the library has never heard of draws no blank label",
  );

  app.ports.docSelected.send({
    id: "table:json-spark",
    data: {
      doc: {
        type: "table",
        data: [[{ name: "series", type: "json", key: "0" }], { "0": [1, 5, 3] }, { "0": "not an array" }],
      },
    },
  });
  await settle();
  assertEquals(
    all("tbody td div[style*='width: 3px']").length,
    3,
    "the numeric-array cell draws three bars in the real table, not just the fixture Query.fromHtml exercises",
  );
  assertEquals(
    all("tbody tr")[4]?.textContent?.trim(),
    "not an array",
    "a json cell that is not a numeric array still draws the text it always did, beside a sparkline row",
  );

  // "subtotal by this column" groups the drawn rows under the table: a footer row per group, in first-seen order.
  app.ports.docSelected.send({
    id: "table:grouped",
    data: {
      doc: {
        type: "table",
        data: [
          [{ name: "k", type: "text", key: "0" }, { name: "n", type: "number", key: "1" }],
          { "0": "b", "1": 1 },
          {
            "0": "a",
            "1": 2,
          },
          { "0": "b", "1": 4 },
          { "0": "", "1": 8 },
          { "0": "(blank)", "1": 16 },
        ],
      },
    },
  });
  await settle();
  assertEquals(all("tr.subtotal").length, 0, "no grouping until asked");
  await click(all("span.funnel")[0]);
  const group = () => all("button").find((b) => b.textContent === "subtotal by this column")!;
  await click(group());
  assertEquals(group().getAttribute("aria-pressed"), "true");
  assertEquals(all("tr.subtotal").map((tr) => tr.textContent), ["b5", "a2", "(blank)8", "(blank)16"]);
  assertEquals(
    all("tr.subtotal .blank").length,
    1,
    "only the blank group draws as blank; the text (blank) is its own group",
  );

  // A subtotal row collapses its group: its rows leave tbody, its totals stay, and the keyboard never lands on a hidden row.
  const bodyRows = () => all("tbody tr").length;
  const base = bodyRows();
  const footer = (i: number) => all("tr.subtotal")[i];
  assertEquals(footer(0).getAttribute("role"), "button");
  assertEquals(footer(0).getAttribute("aria-expanded"), "true");
  await click(footer(0));
  assertEquals(bodyRows(), base - 2, "the two b rows are gone");
  assertEquals(footer(0).getAttribute("aria-expanded"), "false");
  assertEquals(footer(0).textContent, "b5", "its totals still show");
  await click(footer(2));
  assertEquals(bodyRows(), base - 3, "the blank group collapses alone, not the text (blank)");
  footer(2).dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "Enter", bubbles: true }));
  await settle();
  assertEquals(bodyRows(), base - 2, "Enter expands it again");

  for (const i of [1, 2, 3]) await click(footer(i));

  // The filter bar counts what the filter keeps, not what a collapse folds away.
  await type_(all("div.panel input[placeholder='contains...']")[0], "b");
  assert(text().includes("Showing 3 of 5 rows"), `a filter keeps b, b and (blank), got ${text().slice(0, 400)}`);
  await click(footer(0));
  assert(
    text().includes("Showing 3 of 5 rows"),
    `collapsing the b group does not change what the filter keeps, got ${text().slice(0, 200)}`,
  );
  await click(footer(0));
  await click(group());
  assertEquals(all("tr.subtotal").length, 0, "pressing again clears the grouping");
});

// One boot reaches every control a screen reader had nothing to read: the
// fragment opens the settings modal and the tutorial flag draws its panel, so
// the states that need no click are already on screen. A glyph is not a name and
// neither is a placeholder -- a placeholder is gone the moment anything is typed.
Deno.test("every modal, icon button and bare input says what it is", async () => {
  const { dom, doc, app, all, click, settle, type_ } = await boot("http://localhost/table:countries#settings", {
    tutorial: 0,
  });
  const labels = (sel: string) => all(sel).map((el) => el.getAttribute("aria-label") ?? "");
  const key = async (k: string) => {
    doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: k, ctrlKey: true, bubbles: true }));
    await settle();
  };

  const grid = all("table[role='grid']");
  assertEquals(grid.length, 1, "the rows are a grid");
  assertEquals(grid[0].getAttribute("aria-label"), "countries", "named off the sheet");

  assertEquals(
    labels("div[role='dialog'][aria-modal='true']"),
    ["sheet settings"],
    "#settings opens one labelled dialog",
  );
  assertEquals(
    labels("a[href='/']").filter((l) => l !== ""),
    ["library"],
    "the ⊞ link is named, and the wordmark beside it needs no label",
  );
  assertEquals(labels("#account input"), ["email", "password"]);

  // The tags box keeps what is typed, separators included, and a navigation with the panel up gives the next sheet a
  // box of its own.
  const tagged: { id: string; data: { tags: string[] } }[] = [];
  app.ports.updateLibrary.subscribe((sent: (typeof tagged)[number]) => {
    tagged.push(sent);
    app.ports.librarySynced.send({ ...shelf, [sent.id]: { name: "countries", tags: sent.data.tags } });
  });
  const tags = () => all("input[placeholder='tag1, tag2, tag3']")[0] as unknown as El & { value: string };
  for (const typed of ["a", "a,", "a, ", "a, b"]) {
    await type_(tags(), typed);
    assertEquals(tags().value, typed);
  }
  assertEquals(tagged.at(-1), { id: "table:countries", data: { ...tagged[0].data, tags: ["a", "b"] } });
  const go = async (path: string) => {
    dom.window.history.pushState({}, "", path);
    dom.window.dispatchEvent(new dom.window.PopStateEvent("popstate"));
    await settle();
  };
  await go("/table:currencies#settings");
  const others = (shelf as Record<string, { tags?: string[] }>)["table:currencies"].tags ?? [];
  assertEquals(tags().value, others.join(", "), "another sheet's box holds that sheet's tags");
  await type_(tags(), "c");
  assertEquals([tagged.at(-1)?.id, tagged.at(-1)?.data.tags], ["table:currencies", ["c"]]);
  await go("/table:countries#settings");
  assertEquals(labels("main > input"), ["search the rows"]);
  assertEquals(
    labels(".grip[role='separator'][tabindex='0']").slice(0, 2),
    ["resize flag", "resize name"],
    "every resize grip is a focusable separator named for its column",
  );
  assertEquals(all(".grip").length, all(".grip[aria-label^='resize ']").length);

  // Every icon-only button on screen at once: the settings close and the
  // tutorial dismiss. A `button.x` with nothing but a × reads as "button".
  const crosses = all("button.x");
  assertEquals(crosses.length, 2, `expected the settings and tutorial crosses, got ${crosses.length}`);
  assert(
    crosses.every((b) => (b.getAttribute("aria-label") ?? "").length > 0),
    `every × is named, got ${JSON.stringify(labels("button.x"))}`,
  );

  // One modal at a time: each opens over the last by closing it. Settings
  // closes through the URL, or a reload would open it again.
  await key("k");
  assertEquals(labels("div[role='dialog']"), ["command palette"], "the palette opens over settings by closing it");
  assertEquals(doc.location.hash, "", "and #settings leaves the URL");

  const input = doc.getElementById("palette");
  assertEquals(input.getAttribute("role"), "combobox");
  assertEquals(input.getAttribute("aria-controls"), "palette-list");
  assertEquals(doc.getElementById("palette-list")?.getAttribute("role"), "listbox");
  assertEquals(input.getAttribute("aria-activedescendant"), null, "nothing is pointed at before an arrow");
  input.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "ArrowDown", bubbles: true }));
  await settle();
  const lit = all("#palette-list button")
    .filter((b) => !(b.getAttribute("style") ?? "").includes("transparent"))
    .map((b) => b.getAttribute("id"));
  assertEquals(lit.length, 1, "one row is highlighted");
  assertEquals(input.getAttribute("aria-activedescendant"), lit[0], "the input names the highlighted row");
  assertEquals(all("#palette-list [aria-selected='true']").map((b) => b.getAttribute("id")), lit);

  // An arrow over no matches once crashed Elm (`modBy 0`). The crash leaves
  // the DOM as it was, so only the window's error event tells.
  let crashed: unknown = null;
  dom.window.addEventListener("error", (e: unknown) => {
    crashed = e;
  });
  await type_(input, "no such command");
  assertEquals(all("#palette-list button").length, 0, "nothing matches");
  input.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "ArrowDown", bubbles: true }));
  await settle();
  assertEquals(input.getAttribute("aria-activedescendant"), null, "nothing to point at");
  assertEquals(crashed, null, `an arrow key over no matches should not throw, got ${(crashed as ErrorEvent)?.message}`);

  await key("/");
  assertEquals(labels("div[role='dialog']"), ["keyboard shortcuts"], "the shortcut sheet closes the palette");

  await key("k");
  assertEquals(labels("div[role='dialog']"), ["command palette"], "and the palette closes the shortcut sheet");
  assertEquals(labels("#palette"), ["jump to a sheet, or run a command"]);

  await key("f");
  assert(
    labels("button.x").includes("close find and replace"),
    `Ctrl+F's × is named, got ${JSON.stringify(labels("button.x"))}`,
  );

  await click(all("span.funnel")[0]);
  assertEquals(labels("div.panel input[placeholder='contains...']"), ["filter flag"]);

  // An import preview closes the others, and nothing opens over it: closing it
  // would drop the file it read.
  assertEquals(labels("div[role='dialog']"), ["command palette"], "the palette is still up when the preview lands");
  app.ports.importPreviewed.send({ filename: "a.csv", name: "a", cols: [], rows: [], count: 0 });
  await settle();
  assertEquals(labels("div[role='dialog']"), ["import a file"]);
  await key("k");
  await key("/");
  assertEquals(labels("div[role='dialog']"), ["import a file"], "Ctrl+K and Ctrl+/ do nothing over an import");
});

Deno.test("a sheet opens arranged the way it was left", async () => {
  const { dom, doc, app, all, text, fire, settle, type_ } = await boot("http://localhost/table:countries");
  app.ports.docSelected.send({
    id: "table:arranged",
    data: {
      doc: {
        type: "table",
        data: [
          [
            { name: "n", type: "text", key: "0", sort: "asc", rank: 1 },
            { name: "wide", type: "text", key: "1", hidden: true, width: 220 },
            { name: "f", type: "text", key: "2", filter: "yes" },
          ],
          { "0": "b", "1": "x", "2": "yes" },
          { "0": "a", "1": "y", "2": "yes" },
          { "0": "c", "1": "z", "2": "no" },
        ],
      },
    },
  });
  await settle();

  assert(
    all("span.sort").some((s) => s.textContent === "n ▲"),
    `the stored sort should be on screen, got: ${all("span.sort").map((s) => s.textContent).join("|")}`,
  );
  const styles = all("tbody td").map((td) => td.getAttribute("style") ?? "");
  assert(styles.some((style) => style.includes("display: none")), "the stored hidden column should not render");
  assert(styles.some((style) => style.includes("220px")), "the stored width should be on the column");
  assert(text().includes("Showing 2 of 3 rows"), `the stored filter should be applied, got: ${text().slice(0, 300)}`);

  // Ascending on the first column, over the rows the filter left.
  const first = all("tbody tr").map((tr) => tr.querySelector("td")?.textContent).filter((t) => t === "a" || t === "b");
  assertEquals(first, ["a", "b"], "the rows should arrive in the stored order");

  // The filter draws two of three rows. A write reaches only a drawn row: the
  // keyboard stops at the last one, and a selection the filter then hides is
  // refused by name rather than written onto document row 3's hidden "c".
  const patches: { action: string; path: unknown[]; value: unknown }[] = [];
  app.ports.changeDoc.subscribe((sent: { data: typeof patches }) => patches.push(...sent.data));
  const key = async (k: string) => {
    doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: k, bubbles: true }));
    await settle();
  };
  const a = all("td").find((td) => td.textContent?.trim() === "a");
  assert(a, "row a is drawn");
  await fire(a, "mouseenter");
  await fire(a, "mousedown");
  await fire(a, "mouseup");
  await key("ArrowDown");
  await key("ArrowDown");
  await key("ArrowDown");
  assertEquals(
    all("td.selected:not(.r0)").map((td) => td.textContent?.trim()),
    ["b"],
    "ArrowDown stops at the last drawn row",
  );
  await key("Delete");
  assertEquals(
    patches.map((p) => [p.action, p.path, p.value]),
    [["set", [1, "0"], ""]],
    "Delete clears the drawn row b, which is document row 1, and never the hidden row 3",
  );

  // A collaborator's edit moves b out of the filter while it is selected.
  patches.length = 0;
  app.ports.docChanged.send({
    id: "table:arranged",
    data: {
      doc: null,
      handle: null,
      patchInfo: null,
      patches: [{ action: "put", path: ["data", 1, "2"], value: "no" }],
    },
  });
  await settle();
  assert(text().includes("Showing 1 of 3 rows"), `the filter now hides b, got: ${text().slice(0, 300)}`);
  await key("Delete");
  assertEquals(patches, [], `a write onto a row the filter hides writes nothing, got ${JSON.stringify(patches)}`);
  assert(text().includes("received one on row 2,"), `the refusal names the row, got: ${text().slice(0, 400)}`);

  // A second collaborator edit hides "a" too: the filter now draws nothing.
  // Arrow keys must not walk the selection onto the header row (y = 0) in
  // that state, or a keystroke there would silently rename column "n".
  patches.length = 0;
  app.ports.docChanged.send({
    id: "table:arranged",
    data: {
      doc: null,
      handle: null,
      patchInfo: null,
      patches: [{ action: "put", path: ["data", 2, "2"], value: "no" }],
    },
  });
  await settle();
  assert(text().includes("Showing 0 of 3 rows"), `the filter now hides every row, got: ${text().slice(0, 300)}`);
  const headerBefore = all("span.sort").find((s) => s.textContent?.startsWith("n"))?.textContent;
  await key("ArrowDown");
  await key("ArrowDown");
  await key("Z");
  assert(text().includes("received one on row 1,"), `the keystroke is refused by name, got: ${text().slice(0, 400)}`);
  // A refused keystroke leaves no pending write for the next selected cell.
  const header = all("td[role='columnheader']").find((td) => td.textContent?.trim().startsWith("n"));
  assert(header, "column n's header is drawn");
  await fire(header, "mouseenter");
  await fire(header, "mousedown");
  await fire(header, "mouseup");
  assertEquals(all("#new-cell").length, 0, "no editor opens on the header with the refused keystroke in it");
  assertEquals(patches, [], `typing with nothing drawn must write nothing, got ${JSON.stringify(patches)}`);
  assertEquals(
    all("span.sort").find((s) => s.textContent?.startsWith("n"))?.textContent,
    headerBefore,
    "an arrow key on an empty filter must never land the selection on the header, so a keystroke cannot rename the column",
  );

  // A multi column stores the picks as an array, draws them joined, and refuses a pick its type does not list.
  app.ports.docSelected.send({
    id: "table:tagged",
    data: {
      doc: {
        type: "table",
        data: [[{ name: "tags", type: "multi:red,green,blue", key: "0" }], { "0": ["green"] }],
      },
    },
  });
  await settle();
  const cell = all("tbody td").find((td) => td.textContent?.trim() === "green");
  assert(cell, "an array cell draws its picks joined");
  patches.length = 0;
  const write = async (picks: string) => {
    for (const type of ["mouseenter", "mousedown", "mouseup", "click", "dblclick"]) await fire(cell, type);
    await type_(all("#new-cell")[0], picks);
    all("#new-cell")[0].dispatchEvent(new dom.window.FocusEvent("blur"));
    await settle();
  };
  await write("purple");
  assertEquals(patches, [], "a pick outside the options writes nothing");
  assert(text().includes('received "purple"'), `the refusal names the pick, got: ${text().slice(0, 300)}`);
  await write("red, blue");
  assertEquals(patches.map((p) => [p.action, p.path, p.value]), [["set", [1, "0"], ["red", "blue"]]]);

  // A blank multi cell copies as nothing, so pasting it back is a blank and not the word NULL, which no option lists.
  app.ports.docSelected.send({
    id: "table:tagged",
    data: {
      doc: {
        type: "table",
        data: [[{ name: "tags", type: "multi:red,green,blue", key: "0" }], { "0": ["red", "blue"] }, { "0": null }],
      },
    },
  });
  await settle();
  const copied: string[] = [];
  app.ports.copyToClipboard.subscribe((text: string) => copied.push(text));
  const blank = all("tbody td").find((td) => td.textContent?.trim() === "NULL");
  assert(blank, "a null multi cell draws NULL");
  for (const type of ["mouseenter", "mousedown", "mouseup", "click"]) await fire(blank, type);
  app.ports.requestCopy.send(null);
  await settle();
  assertEquals(copied.map((t) => t.trim()), [""]);

  // Opening a blank multi cell and leaving it unchanged keeps it blank and refuses nothing.
  patches.length = 0;
  for (const type of ["mouseenter", "mousedown", "mouseup", "click", "dblclick"]) await fire(blank, type);
  all("#new-cell")[0].dispatchEvent(new dom.window.FocusEvent("blur"));
  await settle();
  assertEquals(patches.map((p) => p.value), [null], "an untouched blank multi cell stays null");
  assert(!text().includes('received "NULL"'), `a blank multi cell is not refused as NULL: ${text().slice(0, 300)}`);

  // An open multi cell offers one box per option, checked for the picks it holds; a click edits the text, and the
  // write on blur is the whole array.
  patches.length = 0;
  const held = all("tbody td").find((td) => td.textContent?.trim() === "red, blue");
  assert(held, "the cell holding two picks draws them joined");
  for (const type of ["mouseenter", "mousedown", "mouseup", "click", "dblclick"]) await fire(held, type);
  const box = (option: string) =>
    all(`input[type='checkbox'][aria-label='${option}']`)[0] as unknown as { checked: boolean; click(): void };
  assertEquals(["red", "green", "blue"].map((o) => box(o).checked), [true, false, true]);
  box("green").click();
  await settle();
  box("red").click();
  await settle();
  all("#new-cell")[0].dispatchEvent(new dom.window.FocusEvent("blur"));
  await settle();
  assertEquals(patches.map((p) => [p.action, p.path, p.value]), [["set", [1, "0"], ["blue", "green"]]]);

  // What a double-click opens, by row: stats, types, names, then the data.
  const opened = async (row: number, col: number) => {
    const cols = [
      { name: "price", type: "num", key: "0" },
      { name: "size", type: "enum:s,m", key: "1" },
      { name: "ok", type: "bool", key: "2" },
      { name: "tags", type: "multi:a,b", key: "3" },
    ];
    app.ports.docSelected.send({
      id: "table:opened",
      data: { doc: { type: "table", data: [cols, { "0": null, "1": "s", "2": true, "3": ["a"] }] } },
    });
    await settle();
    patches.length = 0;
    const td = [...all("tbody tr")[row].querySelectorAll("td")][col];
    for (const type of ["mouseenter", "mousedown", "mouseup", "click", "dblclick"]) await fire(td, type);
    return all("#new-cell").map((el) => el as unknown as El & { tagName: string; value: string });
  };
  const left = async () => {
    all("#new-cell")[0]?.dispatchEvent(new dom.window.FocusEvent("blur"));
    await settle();
    return patches.map((p) => [p.path, p.value]);
  };
  assertEquals((await opened(0, 0)).length, 0, "the stats row is computed, so it opens no editor");
  assertEquals(await left(), [], "and leaving it renames nothing");
  for (const [row, col, value] of [[1, 1, "enum:s,m"], [2, 1, "size"], [1, 2, "bool"], [2, 2, "ok"]] as const) {
    assertEquals(
      (await opened(row, col)).map((el) => [el.tagName, el.value]),
      [["INPUT", value]],
      "a name or a type is edited as text, whatever the column holds",
    );
  }
  const [retype] = await opened(1, 1);
  await type_(retype, "enum:s,m,l");
  assertEquals(await left(), [[[0, "1", "type"], "enum:s,m,l"]]);
  for (const typed of ["multi:a,b,c", "text", "multi:a,b"]) {
    const [box] = await opened(1, 3);
    await type_(box, typed);
    assertEquals(await left(), [[[0, "3", "type"], typed]], "a type is not read as picks from the options it replaces");
    assert(!text().includes("Expected picks"), text());
  }
  assertEquals((await opened(3, 1)).map((el) => el.tagName), ["SELECT"], "an option is still picked from the list");
  assertEquals((await opened(3, 2)).length, 0, "a boolean cell is its checkbox");
  // Nobody answers the patches here, so both ticks are edits that the document never took.
  const ticks = () => all("#table-scroll input[type='checkbox']") as unknown as { checked: boolean; click(): void }[];
  for (let i = 0; i < ticks().length; i++) {
    const before = ticks()[i].checked;
    ticks()[i].click();
    await settle();
    assertEquals(ticks()[i].checked, before, "a box shows the document, not the click");
  }
  assertEquals((await opened(3, 0)).map((el) => el.value), [""], "a null cell opens empty");
  assertEquals(await left(), [[[1, "0"], ""]], "and leaving it unchanged never stores the word NULL");
});

// A query's columns sort, filter and hide, and its rows are a table the view
// already draws, so the keyboard walks it the way it walks a table. A cell in
// it is computed, so a keystroke that would open an editor is refused by name.
Deno.test("the keyboard moves over a query's result, and a write to it is refused by name", async () => {
  const { dom, doc, app, all, text, fire, settle } = await boot("http://localhost/query:budget-burn");
  app.ports.docQueried.send({
    id: "query:budget-burn",
    data: [
      [{ key: "department", name: "department", type: "text" }, { key: "burn_ratio", name: "burn_ratio", type: "num" }],
      { department: "Police", burn_ratio: 1.05 },
      { department: "Parks", burn_ratio: 0.62 },
      { department: "Fire", burn_ratio: 0.3 },
    ],
  });
  await settle();
  const key = async (init: Record<string, unknown>) => {
    doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { bubbles: true, ...init }));
    await settle();
  };
  const selected = () => all("td.selected:not(.r0)").map((td) => td.textContent?.trim());

  // jsdom lays nothing out, so this test draws the geometry that `follow`
  // measures, on this page's window only. Every row is 20px tall and every cell
  // 100px wide. The box is 70px tall and cuts the first data row in half at
  // scroll 0. The header sticks at -1px, where src/style.css puts it. A follow
  // is a chain of `Dom` calls that each wait a frame, which outlasts a settle.
  type Laid = {
    scrollTop: number;
    parentElement: Laid;
    children: Iterable<Laid>;
    classList: { contains: (name: string) => boolean };
  };
  const box = doc.getElementById("table-scroll") as unknown as Laid;
  Object.defineProperty(box, "clientHeight", { value: 70 });
  Object.defineProperty(box, "clientWidth", { value: 1000 });
  const rect = (top: number, left: number, width: number, height: number) => ({
    top,
    left,
    width,
    height,
    x: left,
    y: top,
    right: left + width,
    bottom: top + height,
  });
  dom.window.HTMLElement.prototype.getBoundingClientRect = function (this: Laid) {
    if (this === box) return rect(0, 0, 1000, 70);
    const row = this.parentElement;
    const top = [...row.parentElement.children].indexOf(row) * 20 - box.scrollTop;
    const left = [...row.children].indexOf(this) * 100;
    return rect(this.classList.contains("r0") ? Math.max(top, -1) : top, left, 100, 20);
  };

  app.ports.copyToClipboard.subscribe((tsv: string) => assert(tsv, "nothing selected copies nothing"));
  app.ports.requestCopy.send(null);
  await settle();

  const police = all("td").find((td) => td.textContent?.trim() === "Police");
  assert(police, "the result is drawn");
  await fire(police, "mouseenter");
  await fire(police, "mousedown");
  await fire(police, "mouseup");
  const scrolled = (top: number) => until(settle, `the box scrolled to ${top}px`, () => box.scrollTop === top);
  assertEquals(selected(), ["Police"], "a click selects the cell it lands on");
  await settle();
  await settle();
  assertEquals(box.scrollTop, 0, "and scrolls nothing, though the cell is half in view");

  await key({ key: "ArrowDown" });
  // Parks lands whole on the bottom edge. The header has not stuck yet, so it
  // covers only its own height, not the rows above it.
  await scrolled(30);
  await key({ key: "ArrowDown" });
  assertEquals(selected(), ["Fire"], "ArrowDown walks the result's rows");
  await scrolled(50);
  await key({ key: "ArrowRight" });
  assertEquals(selected(), ["0.3"], "ArrowRight walks its columns");
  assertEquals(
    all("td[aria-selected]").map((td) => [td.getAttribute("aria-selected"), td.textContent?.trim()]),
    [["true", "0.3"]],
    "the selected cell says so to a screen reader, and no other cell does",
  );
  assertEquals(all("table[role='grid'][aria-multiselectable='true']").length, 1);
  assertEquals(
    all("td[role='columnheader']").length,
    2,
    "each header cell is a column header",
  );
  await key({ key: "ArrowDown" });
  await key({ key: "ArrowRight" });
  assertEquals(selected(), ["0.3"], "and the edge of the result is the edge");
  await key({ key: "Home", ctrlKey: true });
  assertEquals(selected(), ["Police"], "Ctrl+Home is the first cell");
  await scrolled(41); // Police just below the stuck header, not at the box's top
  await key({ key: "End", ctrlKey: true });
  assertEquals(selected(), ["0.3"], "Ctrl+End is the last");
  await scrolled(50);
  const copied: string[] = [];
  app.ports.copyToClipboard.subscribe((tsv: string) => copied.push(tsv));
  const copy = async () => {
    app.ports.requestCopy.send(null);
    await settle();
  };
  await copy();
  assertEquals(copied, ["0.3"], "a computed cell copies as a typed one does");
  await key({ key: "a", ctrlKey: true });
  assertEquals(selected().length, 6, "Ctrl+A selects the whole result");

  // A modal covers the table, so a background scroll under it would only show
  // once the modal closes, moved by a key the modal itself never saw.
  await key({ key: "/", ctrlKey: true });
  await key({ key: "ArrowUp" });
  await settle();
  await settle();
  assertEquals(box.scrollTop, 50, "a keyboard move under the shortcut sheet scrolls nothing");
  await key({ key: "/", ctrlKey: true });

  await key({ key: "x" });
  assertEquals(all("#new-cell").length, 0, "a computed cell opens no editor");
  assert(text().includes("computed, not typed"), `the refusal names the reason, got: ${text().slice(0, 300)}`);
});

Deno.test("a query sheet opens arranged the way it was left", async () => {
  const { app, all, text, settle } = await boot("http://localhost/query:budget-burn");
  app.ports.docSelected.send({
    id: "query:arranged",
    data: {
      doc: {
        type: "query",
        data: [{
          lang: "sql",
          code: "select 1",
          view: { b: { sort: "asc", rank: 1 }, c: { hidden: true, width: 220 } },
        }],
      },
    },
  });
  app.ports.docQueried.send({
    id: "query:arranged",
    data: [
      [{ key: "b", name: "b", type: "text" }, { key: "c", name: "c", type: "text" }],
      { b: "z", c: "1" },
      { b: "a", c: "2" },
    ],
  });
  await settle();

  assert(
    all("span.sort").some((s) => s.textContent === "b ▲"),
    `the stored sort should be on screen, got: ${all("span.sort").map((s) => s.textContent).join("|")}`,
  );
  const styles = all("tbody td").map((td) => td.getAttribute("style") ?? "");
  assert(styles.some((style) => style.includes("display: none")), "the stored hidden column should not render");
  assert(styles.some((style) => style.includes("220px")), "the stored width should be on the column");
  assert(text().includes("1 columns hidden"), `the filter bar should say so, got: ${text().slice(0, 300)}`);

  // The editor names five sheets a query can read, and says there are more only when there are.
  const listed = async (ids: string[]) => {
    app.ports.librarySynced.send(Object.fromEntries(ids.map((id) => [id, { name: id }])));
    await settle();
    return all("div").map((d) => d.textContent ?? "").find((t) => t.startsWith("Sheet refs: "));
  };
  const others = ["chart:a", "chart:b", "chart:c", "alert:a", "alert:b"];
  assertEquals(await listed([...others, "table:a", "query:a"]), "Sheet refs: @query:a, @table:a");
  assertEquals(
    await listed(["a", "b", "c", "d", "e", "f"].map((n) => `table:${n}`)),
    "Sheet refs: @table:a, @table:b, @table:c, @table:d, @table:e ...",
  );
});

// A pinned column stays put while the table scrolls sideways. Its left edge is
// the widths of the sticky columns before it, so a column that sizes itself gets
// one written when it is pinned -- an inexact sum overlaps the columns.
Deno.test("pinning a column sticks it at the sum of the widths before it, and a grip resizes from the keyboard", async () => {
  const { app, all, click, doc, dom, fire, settle } = await boot("http://localhost/table:countries");
  const patches: { action: string; path: unknown[]; value: unknown }[] = [];
  app.ports.arrangeDoc.subscribe((sent: { data: typeof patches }) => patches.push(...sent.data));

  app.ports.docSelected.send({
    id: "table:pinnable",
    data: {
      doc: {
        type: "table",
        data: [
          [
            { name: "a", type: "text", key: "0", width: 100 },
            { name: "b", type: "text", key: "1", width: 60 },
            { name: "c", type: "text", key: "2" },
            { name: "d", type: "text", key: "3" },
          ],
          { "0": "x", "1": "y", "2": "z", "3": "w" },
        ],
      },
    },
  });
  await settle();

  // The grip takes the keyboard too: 8px an arrow, 32 with Shift, and one width
  // stored when the key comes up, however many presses went before it.
  const grip = all(".grip")[1];
  assertEquals(grip.getAttribute("aria-valuenow"), "60", "the grip reads out the width it holds");
  const press = (type: string, shiftKey = false) =>
    grip.dispatchEvent(new dom.window.KeyboardEvent(type, { key: "ArrowRight", shiftKey, bubbles: true }));
  press("keydown");
  press("keydown", true);
  await settle();
  assertEquals(patches, [], `a width is stored when the key comes up, got ${JSON.stringify(patches)}`);
  press("keyup");
  await settle();
  assertEquals(patches.map((p) => [p.path[1], p.path[2], p.value]), [["1", "width", 100]], "one width, 60 + 8 + 32");
  assertEquals(all(".grip")[1].getAttribute("aria-valuenow"), "100");
  patches.length = 0;

  await click(all("span.funnel")[2]);
  await click(all("button").find((b) => b.textContent?.trim() === "Pin column"));
  assertEquals(
    patches.map((p) => [p.path[1], p.path[2], p.value]),
    [["2", "pinned", true], ["2", "width", 140]],
    "pinning a column that sizes itself fixes its width too",
  );

  // Column 0 is sticky whether or not anybody pinned it, so its width counts and
  // column 1's, which nobody pinned, does not.
  const pinned = all("td.pin").map((td) => td.getAttribute("style") ?? "");
  assert(
    pinned.some((style) => style.includes("left: 100px")),
    `the pinned column should sit past column 0, got: ${JSON.stringify(pinned)}`,
  );

  // The keyboard follow counts a sticky column where it sticks, not where it
  // sits. This test draws the geometry jsdom lacks: every cell 100px wide, a
  // box 320px wide, and a sticky cell at no less than its `left`. At scroll 0,
  // c sits at 200 and sticks at 100. So End onto d scrolls 80px and d lands
  // whole. Counted where c sits, d would not fit right of it and stay cut.
  type Laid = {
    scrollLeft: number;
    style: { left: string };
    parentElement: Laid;
    children: Iterable<Laid>;
    classList: { contains: (name: string) => boolean };
  };
  const box = doc.getElementById("table-scroll") as unknown as Laid;
  Object.defineProperty(box, "clientHeight", { value: 1000 });
  Object.defineProperty(box, "clientWidth", { value: 320 });
  dom.window.HTMLElement.prototype.getBoundingClientRect = function (this: Laid) {
    const rect = (top: number, left: number, width: number, height: number) => ({
      top,
      left,
      width,
      height,
      x: left,
      y: top,
      right: left + width,
      bottom: top + height,
    });
    if (this === box) return rect(0, 0, 320, 1000);
    const row = this.parentElement;
    const left = [...row.children].indexOf(this) * 100 - box.scrollLeft;
    const stuck = this.classList.contains("pin") ? Math.max(left, parseFloat(this.style.left)) : left;
    return rect([...row.parentElement.children].indexOf(row) * 20, stuck, 100, 20);
  };
  const x = all("td").find((td) => td.textContent?.trim() === "x");
  assert(x, "the row is drawn");
  await fire(x, "mouseenter");
  await fire(x, "mousedown");
  await fire(x, "mouseup");
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "End", bubbles: true }));
  await until(settle, "the box scrolled 80px sideways", () => box.scrollLeft === 80);

  // Column 0 sizes itself here, so nothing knows how wide it renders and the sum
  // would be a guess: a narrow column 0 leaves a gap the rows scroll through, a
  // wide one puts the pinned column underneath it. Pinning fixes column 0 too.
  patches.length = 0;
  app.ports.docSelected.send({
    id: "table:autowide",
    data: {
      doc: {
        type: "table",
        data: [
          [{ name: "a", type: "text", key: "0" }, { name: "b", type: "text", key: "1" }],
          { "0": "x", "1": "y" },
        ],
      },
    },
  });
  await settle();
  await click(all("span.funnel")[1]);
  await click(all("button").find((b) => b.textContent?.trim() === "Pin column"));
  assertEquals(
    patches.map((p) => [p.path[1], p.path[2], p.value]),
    [["0", "width", 140], ["1", "pinned", true], ["1", "width", 140]],
    "every sticky column ends up with a width the sum can use — column 0's included, in column order",
  );
});

// Reorder is a splice on data[0], not a display permutation: rows are keyed by
// col.key, so moving a column moves no cell and the display index stays the
// document index -- which is what keeps every selection index in Main.elm right
// without a display-to-document map. It rides changeDoc rather than arrangeDoc
// because everyone looking at the sheet sees the new order, which makes it an
// edit and not an arrangement -- so it undoes, and a viewer's is refused.
Deno.test("dragging a column onto another moves it there, and off the table moves nothing", async () => {
  const { app, all, dom, doc, fire, settle } = await boot("http://localhost/table:countries");
  const patches: { action: string; path: unknown[]; value: unknown }[] = [];
  app.ports.changeDoc.subscribe((sent: { data: typeof patches }) => patches.push(...sent.data));
  await settle();

  // Grab column 2's handle, hover column 0, let go.
  const firstCell = () => [...all("tbody tr")[0].querySelectorAll("td")][0];
  await fire(all("span.grab")[2], "mousedown");
  await fire(firstCell(), "mouseenter");
  await fire(doc, "mouseup");
  assertEquals(
    patches.map((p) => [p.action, p.path, p.value]),
    [["move", [0], [2, 0]]],
    "a drop on a column moves the dragged one to it",
  );

  // Let go with the pointer off the table and nothing moves.
  patches.length = 0;
  await fire(all("span.grab")[2], "mousedown");
  await fire(all("table")[0], "mouseleave");
  await fire(doc, "mouseup");
  assertEquals(patches, [], `a drop off the table should move nothing, got ${JSON.stringify(patches)}`);

  // A move has an exact inverse, so it undoes rather than leaving Ctrl+Z to
  // reach past it for whatever was edited before.
  patches.length = 0;
  await fire(all("span.grab")[2], "mousedown");
  await fire(firstCell(), "mouseenter");
  await fire(doc, "mouseup");
  patches.length = 0;
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "z", ctrlKey: true, bubbles: true }));
  await settle();
  assertEquals(
    patches.map((p) => [p.action, p.value]),
    [["move", [0, 2]]],
    "undoing a move puts the column back where it was",
  );

  // The keyboard's way: the same one patch, and the selection goes with it.
  // Elm updates on each event as it arrives, so one settle draws all four.
  const cell = (x: number) => [...all("tbody tr")[3].querySelectorAll("td")][x];
  for (const type of ["mouseenter", "mousedown", "mouseup"])
    cell(2).dispatchEvent(new dom.window.MouseEvent(type, { bubbles: type !== "mouseenter" }));
  patches.length = 0;
  doc.body.dispatchEvent(
    new dom.window.KeyboardEvent("keydown", { key: "ArrowRight", altKey: true, shiftKey: true, bubbles: true }),
  );
  await settle();
  assertEquals(patches.map((p) => [p.action, p.path, p.value]), [["move", [0], [3, 2]]], "Alt+Shift+→ is one move");
  assert(cell(3).getAttribute("aria-selected") === "true", "the selection moves with the column");

  // The palette's Dom.focus is a Task that lands a frame later, so the document
  // still hears the key while it is up: a move there must not edit the table
  // nobody can see.
  patches.length = 0;
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "k", ctrlKey: true, bubbles: true }));
  await settle();
  assertEquals(all("div[role='dialog']").length, 1, "the palette opened");
  doc.body.dispatchEvent(
    new dom.window.KeyboardEvent("keydown", { key: "ArrowLeft", altKey: true, shiftKey: true, bubbles: true }),
  );
  await settle();
  assertEquals(patches, [], `Alt+Shift+← over an open palette should move nothing, got ${JSON.stringify(patches)}`);
});

// A row moves the same way: one `move` patch, at the root of `data` rather than
// on `data[0]`. Only while the table is in document order -- a sorted view has
// no honest target for the drop, so the handle is not there to grab.
Deno.test("dragging a row onto another moves it there, and a sorted table offers no handle", async () => {
  const { app, all, dom, doc, fire, settle, click, type_, text } = await boot("http://localhost/table:countries");
  const patches: { action: string; path: unknown[]; value: unknown }[] = [];
  app.ports.changeDoc.subscribe((sent: { data: typeof patches }) => patches.push(...sent.data));
  await settle();

  // Data rows start after the three meta rows; row 3 of the document is the
  // fourth data row. Grab its handle, hover row 1, let go.
  const rowHandle = (y: number) =>
    [...all("tbody tr")[2 + y].querySelectorAll(`span.grab[title^="drag onto the row"]`)][0];
  const rowCell = (y: number) => [...all("tbody tr")[2 + y].querySelectorAll("td")][0];
  assert(rowHandle(3), "a table in document order offers a handle on every row");
  await fire(rowHandle(3), "mousedown");
  await fire(rowCell(1), "mouseenter");
  await fire(doc, "mouseup");
  assertEquals(patches.map((p) => [p.action, p.path, p.value]), [["move", [], [3, 1]]]);

  patches.length = 0;
  await fire(rowHandle(3), "mousedown");
  await fire(all("table")[0], "mouseleave");
  await fire(doc, "mouseup");
  assertEquals(patches, [], `a drop off the table should move nothing, got ${JSON.stringify(patches)}`);

  patches.length = 0;
  await fire(rowHandle(3), "mousedown");
  await fire(rowCell(1), "mouseenter");
  await fire(doc, "mouseup");
  patches.length = 0;
  doc.body.dispatchEvent(new dom.window.KeyboardEvent("keydown", { key: "z", ctrlKey: true, bubbles: true }));
  await settle();
  assertEquals(patches.map((p) => [p.action, p.path, p.value]), [["move", [], [1, 3]]], "undo puts the row back");

  // Alt+Shift+↓ moves the selected row past the one below it: that row moves
  // above it, one patch, and the selection follows the row it was on. Elm
  // updates on each event as it arrives, so one settle draws all four.
  const nudge = async (y: number) => {
    for (const type of ["mouseenter", "mousedown", "mouseup"])
      rowCell(y).dispatchEvent(new dom.window.MouseEvent(type, { bubbles: type !== "mouseenter" }));
    doc.body.dispatchEvent(
      new dom.window.KeyboardEvent("keydown", { key: "ArrowDown", altKey: true, shiftKey: true, bubbles: true }),
    );
    await settle();
  };
  patches.length = 0;
  await nudge(1);
  assertEquals(patches.map((p) => [p.action, p.path, p.value]), [["move", [], [2, 1]]], "Alt+Shift+↓ is one move");
  assert(rowCell(2).getAttribute("aria-selected") === "true", "the selection moves with the row");

  // A sort taken with the button still down: the row under the pointer is a
  // display row again, and the drop is refused rather than spliced blind.
  patches.length = 0;
  await fire(rowHandle(3), "mousedown");
  await click(all("span.sort")[0]);
  await fire(rowCell(1), "mouseenter");
  await fire(doc, "mouseup");
  assertEquals(patches, [], `a drop after a mid-drag sort should move nothing, got ${JSON.stringify(patches)}`);
  assertEquals(all(`span.grab[title^="drag onto the row"]`).length, 0, "a sorted table offers no row handle");
  await nudge(1);
  assertEquals(patches, [], `a sorted table should move no row from the keyboard, got ${JSON.stringify(patches)}`);
  assert(text().includes("received a sorted, filtered or searched view"), "and says why");
  assertEquals(all("span.grab").length, all("span.sort").length, "the column handles are still there");

  // A search is the other way a display row stops being a document row.
  await click(all("span.sort")[0]);
  await click(all("span.sort")[0]);
  assert(all(`span.grab[title^="drag onto the row"]`).length > 0, "unsorted again, the handles are back");
  await type_(all('input[placeholder="search"]')[0], "Fr");
  assertEquals(all(`span.grab[title^="drag onto the row"]`).length, 0, "a searched table offers no row handle");
});

// A feed's rows are the log of what happened to the sheet, and `arrange` has
// nowhere to put an arrangement on one, so a sort there worked and then forgot
// on reload -- which reads as a bug in saving rather than as a sheet with no
// columns of its own. The library keeps its controls: its order is how you read
// the list, not a fact about it, and nobody expects a reload to hold it.
Deno.test("a feed offers no arrangement controls, and a listing still does", async () => {
  const { app, all, text, settle, type_ } = await boot("http://localhost/");
  assert(all("span.funnel").length > 0, "the library is a listing, and sorting it is how you read it");

  // The search box writes `?q=`, and the word "embed" in it is not `?embed=`.
  const search = () => all("input[placeholder=search]")[0];
  await type_(search(), "embed");
  assert(search(), "searching for embed keeps the search box");
  await type_(search(), "");

  // The shop is the one sheet Elm fetches for itself. An answer that lands after
  // the page moved to a query must not replace the query's rows.
  const requests: { timeout: number; answer: (status: number, body: string) => void }[] = [];
  // Every boot installs its own window's XMLHttpRequest, so nothing puts it back.
  Object.defineProperty(globalThis, "XMLHttpRequest", {
    configurable: true,
    writable: true,
    value: class {
      timeout = 0;
      status = 0;
      statusText = "";
      response = "";
      responseURL = "";
      heard: Record<string, () => void> = {};
      addEventListener(name: string, listener: () => void) {
        this.heard[name] = listener;
      }
      open() {}
      setRequestHeader() {}
      getAllResponseHeaders() {
        return "";
      }
      send() {
        requests.push({
          timeout: this.timeout,
          answer: (status, body) => {
            this.status = status;
            this.response = body;
            this.heard.load();
          },
        });
      }
    },
  });
  const openShop = async () => {
    app.ports.docSelected.send({ id: "shop", data: { doc: { type: "shop" } } });
    await settle();
  };
  await openShop();
  assertEquals(requests.map((r) => r.timeout), [10000], "the shop's one request gives up after 10 s");
  app.ports.docSelected.send({
    id: "query:late",
    data: { doc: { type: "query", data: [{ lang: "sql", code: "select 1" }] } },
  });
  app.ports.docQueried.send({ id: "query:late", data: [[{ name: "n", type: "text", key: "n" }], { n: "my row" }] });
  await settle();
  requests[0].answer(200, JSON.stringify({ data: [[{ name: "n", type: "text", key: "n" }], { n: "a listing" }] }));
  await settle();
  assert(all("td").some((td) => td.textContent?.trim() === "my row"), "the query keeps its own rows");
  assert(!text().includes("a listing"), "and draws none of the shop's");
  await openShop();
  requests[1].answer(503, "");
  await settle();
  assert(text().includes("received HTTP 503. Source: GET /shop."), `a refusal says what came back: ${text()}`);

  app.ports.docSelected.send({
    id: "net-http:feed",
    data: { doc: { type: "net-http", data: [{ url: "https://example.com/feed.json", interval: 3600 }] } },
  });
  await settle();

  assert(text().includes("created_at"), "the feed's own columns still render");
  assertEquals(all("span.funnel").length, 0, "a feed offers no filter");
  assertEquals(all(".grip").length, 0, "no resize grip");
  assertEquals(all("span.sort").length, 0, "and nothing to click for a sort");
});
