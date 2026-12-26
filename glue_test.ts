// The glue, actually executed: what it does to a document.
//
// Split out of page_test.ts so the two harnesses run side by side, and split
// again into this file and sync_test.ts for the same reason: `deno test
// --parallel` runs files, not tests, in parallel, so a single file holding every
// `glue()` was the critical path of the suite on its own. `glue_harness.ts` is
// what the two share.
//
// This half is the document: the arrangement held for a sheet this browser
// cannot write, the cleaning and splitting verbs landing as patches, a cell
// edit, a sort that must not re-run the SQL and a change under a query that
// must, and the share and publish requests. sync_test.ts is the other half --
// what arrives from outside.
//
// The two are kept even in `glue()` calls, because one of those is a jsdom, an
// evaluation of src/index.html's module script and Elm's first paint, and that
// is what either file costs. Counted, not eyeballed:
// `grep -c "await glue(" glue_test.ts sync_test.ts`.
import { assert, assertEquals } from "@std/assert";
import { decodeHeads } from "@automerge/automerge-repo";
import { EXAMPLES } from "./src/examples.mjs";
import { editAdvice, PORTALS, sheets } from "./src/page.mjs";
import { El, until } from "./page_harness.ts";
import { glue, holdTimers } from "./glue_harness.ts";

// The paging mode is a field on the document like any other, and the inputs
// beside it -- the page parameter, the cursor path -- follow whatever the
// document answers back rather than the click itself: `InputChange NetPageBy`
// sends the patch and waits, the way every other field on this form does.
Deno.test({
  name: "the paging and keeping forms write the document, and their own fields follow the mode",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const doc = {
      type: "net-http",
      data: [{ url: "https://example.com/feed.json", interval: 3600, method: "GET", page_by: "page" }],
    };
    const page = await glue("http://localhost/net-http:feed", { docs: { feed: doc } });
    const cfg = () =>
      doc.data[0] as { page_by?: string; page_path?: string; mode?: string; key?: string; rows_path?: string };

    const pageSelect = page.all("select").find((s) =>
      [...s.querySelectorAll("option")].some((o) => o.textContent === "no, one request")
    );
    assert(pageSelect, "the feed offers a way to read every page");
    assertEquals(
      page.all("label").some((l) => l.textContent?.includes("cursor path")),
      false,
      'no cursor path input under "page"',
    );

    await page.type_(pageSelect, "cursor");
    assertEquals(cfg().page_by, "cursor", "choosing a page mode writes it to the document");

    const pathInput = page.all("label").find((l) => l.textContent?.includes("cursor path"))?.querySelector("input");
    assert(pathInput, "a cursor path input appears once the mode asks for one");
    await page.type_(pathInput, "meta.next");
    assertEquals(cfg().page_path, "meta.next", "typing into the cursor path field writes it to the document");

    // What a good run does to the runs before it is the same kind of field: a
    // select over the modes, and the key it supersedes by drawn only under the
    // one mode that reads one.
    const keepSelect = page.all("select").find((s) =>
      [...s.querySelectorAll("option")].some((o) => o.textContent === "append, every run")
    );
    assert(keepSelect, "the feed offers a way to keep less than every run");
    assertEquals(
      page.all("label").some((l) => l.textContent?.includes("key")),
      false,
      "no key input while the feed appends",
    );
    await page.type_(keepSelect, "upsert");
    assertEquals(cfg().mode, "upsert", "choosing a mode writes it to the document");

    const keyInput = page.all("label").find((l) => l.textContent?.includes("key"))?.querySelector("input");
    assert(keyInput, "a key input appears once the mode asks for one");
    await page.type_(keyInput, "id");
    assertEquals(cfg().key, "id", "typing into the key field writes it to the document");

    // The rows path is not per-mode: any feed whose rows sit in an envelope
    // names it, so it is drawn whatever the sheet keeps.
    const rowsInput = page.all("label").find((l) => l.textContent?.includes("rows path"))?.querySelector("input");
    assert(rowsInput, "the rows path is asked for whatever the mode is");
    await page.type_(rowsInput, "data");
    assertEquals(cfg().rows_path, "data", "typing into the rows path field writes it to the document");
    page.close();
  },
});

// A column of "city, country" is two facts in one column, and pulling them apart
// used to mean writing a query. The box says what stands between the parts and
// the button pushes a column per part position, through the same changeDoc every
// other verb in that panel rides.
Deno.test({
  name: "splitting a column from its panel pushes the columns and writes their cells",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const doc = {
      type: "table",
      data: [
        [{ name: "where", type: "text", key: "0" }],
        { "0": "Oslo, NO" },
        { "0": "Bergen" },
      ],
    } as { type: string; data: unknown[] };
    const was = JSON.stringify(doc.data);
    const page = await glue("http://localhost/table:split1", { docs: { split1: doc } });
    await page.click(page.all("span.funnel")[0]);
    await page.type_(page.all(".split input")[0], ", ");
    await page.click(page.all("button").find((b) => b.textContent === "Split"));
    assertEquals(
      doc.data[0],
      [
        { name: "where", type: "text", key: "0" },
        { name: "where 1", type: "text", key: 1 },
        { name: "where 2", type: "text", key: 2 },
      ],
      "a column per part position, named after the column split and keyed past the ones the sheet had",
    );
    assertEquals(
      doc.data.slice(1),
      [{ "0": "Oslo, NO", "1": "Oslo", "2": "NO" }, { "0": "Bergen", "1": "Bergen" }],
      "one cell per part, the row with fewer parts leaving its later cell unwritten, and the column split from left alone",
    );

    await page.key({ key: "z", ctrlKey: true });
    assertEquals(JSON.stringify(doc.data), was, "undo takes the pushed columns off and the cells it wrote back out");

    // Presence: opening the sheet announces this tab by a colour and nothing
    // else; a peer's colour reaches the toolbar, its goodbye takes it away, and
    // leaving the sheet says goodbye and empties the row.
    const handle = page.handles.split1;
    const marker = "__presence";
    const hello = (handle.broadcasts[0] as Record<string, { type: string; state: { colour: string } }>)[marker];
    assertEquals(hello.type, "snapshot", "opening a sheet announces this tab");
    assertEquals(Object.keys(hello.state), ["colour"], "the announcement carries a colour and nothing identifying");
    assert(/^#[0-9a-f]{6}$/.test(hello.state.colour), `expected a #rrggbb colour, received ${hello.state.colour}`);
    type Peer = { colour: string; name: string | null; cell: { x: number; y: number } | null };
    const sent: { id: string; data: Peer[] }[] = [];
    const send = page.app.ports.peersChanged.send;
    page.app.ports.peersChanged.send = (d: unknown) => (sent.push(d as (typeof sent)[0]), send(d));
    handle.hear("peer-b", { [marker]: { type: "snapshot", state: { colour: "#4a8000", name: "Ann" } } });
    assertEquals(
      sent.at(-1),
      { id: "table:split1", data: [{ colour: "#4a8000", name: "Ann", cell: null }] },
      "a peer's colour and the name the server stamped, and not this tab's own",
    );
    await page.settle();
    assert(page.text().includes("1 here"), `expected the toolbar to count one other tab, got: ${page.text()}`);
    assert(page.text().includes("Ann"), `expected the toolbar to name the peer, got: ${page.text()}`);
    handle.hear("peer-b", { [marker]: { type: "update", channel: "cell", value: { x: 1, y: 2 } } });
    assertEquals(sent.at(-1)?.data[0].cell, { x: 1, y: 2 }, "a peer's cell rides the same list");
    handle.hear("peer-b", { [marker]: { type: "goodbye" } });
    assertEquals(sent.at(-1)?.data, [], "a goodbye takes the peer away");
    // A peer's state is whatever it sent over the wire: a colour with no toString crashed the listener.
    handle.hear("bad-1", { [marker]: { type: "snapshot", state: { colour: { toString: 1 } } } });
    handle.hear("bad-2", { [marker]: { type: "snapshot", state: { colour: "#4a8000" } } });
    assertEquals(
      sent.at(-1)?.data.map((p) => p.colour),
      ["#4a8000"],
      "a hostile colour is dropped and the listener lives",
    );
    handle.hear("bad-2", { [marker]: { type: "goodbye" } });
    handle.hear("peer-b", { [marker]: { type: "snapshot", state: { colour: "#4a8000" } } });

    // This tab's focus cell: the first move goes out at once, the moves inside
    // the next 200 ms collapse into the last one, and a cleared selection is null.
    const cells = () =>
      handle.broadcasts.map((m) => (m as Record<string, { type: string; channel?: string; value: unknown }>)[marker])
        .filter((m) => m.type === "update" && m.channel === "cell").map((m) => m.value);
    const tds = page.all("tbody tr").map((r) => [...r.querySelectorAll("td")]);
    const visit = (...moves: (typeof tds)[0]) =>
      Promise.all(moves.flatMap((cell) => ["mouseenter", "click"].map((type) => page.fire(cell, type))));
    await visit(tds[3][0]);
    await until(page.settle, "the leading cell send", () => cells().length === 1);
    // Both in one tick: a wait between them can outlast the 200 ms on a busy machine.
    await visit(tds[4][0], tds[3][0]);
    await until(page.settle, "the trailing cell send", () => cells().length === 2);
    const [first, last] = cells() as { x: number; y: number }[];
    assertEquals(first, last, "three moves, two sends: the row between was folded away and the last position landed");
    assertEquals(first.x, 0);

    await page.go("/table:countries");
    assertEquals(handle.broadcasts.at(-1), { [marker]: { type: "goodbye" } }, "leaving the sheet says goodbye");
    assertEquals(sent.at(-1), { id: "", data: [] }, "and empties the row, a bundled sheet having no peers to add");
    page.close();
  },
});

// The whole of it, for the first time: a click in Elm, out through the real
// `arrangeDoc`, into the real browser store, and back into the document Elm is
// handed on the next load. A bundled sheet has no document of this browser's to
// write to, so the arrangement is kept here or nowhere.
Deno.test({
  name: "a sheet this browser cannot write keeps its arrangement, and opens with it again",
  // The page runs timers by design -- a freshness poll, a query debounce -- and
  // `close` stops the ones it owns.
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const first = await glue("http://localhost/table:countries");
    const name = first.all("span.sort").find((s) => s.textContent?.startsWith("name"));
    await first.click(name);

    const kept = first.held();
    assertEquals(
      kept,
      { "table:countries": { "1": { sort: "asc", rank: 1 } } },
      "the arrangement is held under the column's own key, not its position",
    );
    // The document first and the store last: the bundled doc got the patch too,
    // which is what the session is rendering from.
    const bundled = (EXAMPLES as unknown as Record<string, { doc: { data: Record<string, string>[][] } }>)[
      "table:countries"
    ];
    assertEquals(bundled.doc.data[0][1].sort, "asc", "the document the session reads is patched as well");

    // A bundled sheet has no handle: the rule is graded off its module object and written there.
    await first.click(first.all("span.funnel")[1]);
    await first.click(first.all("input[aria-label='unique name']")[0]);
    const first0 = bundled.doc.data[0][1] as unknown as { check?: unknown };
    for (let tries = 0; tries < 40 && first0.check === undefined; tries++) await first.settle(25);
    assertEquals(first0.check, { unique: true }, "the rule reached the bundled document");
    delete first0.check;
    first.close();

    // A bundled document is a module object, and the page patched it in place. A
    // reload re-reads the file, so this has to put it back -- or the sort would
    // come back from memory and the store would be proving nothing.
    delete bundled.doc.data[0][1].sort;
    delete bundled.doc.data[0][1].rank;

    // A reload: a new page over the same browser store.
    const again = await glue("http://localhost/table:countries", { stored: { views: kept } });
    assert(
      again.all("span.sort").some((s) => s.textContent === "name ▲"),
      `the kept arrangement should come back, got: ${again.all("span.sort").map((s) => s.textContent).join("|")}`,
    );
    again.close();
  },
});

// main.ts refuses a viewer's write with a `type: "error"` frame naming the
// document. The vendored adapter logs that frame at a debug namespace and emits
// nothing, so the edit used to vanish with no word to anybody.
Deno.test({
  name: "a refused write reaches the writer, and the arrangement it carried is kept here",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const doc = {
      type: "table",
      data: [
        [{ name: "a", type: "text", key: "0" }, { name: "b", type: "text", key: "1" }],
        { "0": "x", "1": "y" },
      ],
    };
    const page = await glue("http://localhost/table:shared1", { docs: { shared1: doc } });
    assert(page.text().includes("a"), "the shared sheet should render");

    // Sorted before the refusal arrives, which is the case that used to lose it:
    // the write goes to the document, and only a round trip later does the
    // server say it was not saved.
    await page.click(page.all("span.sort").find((s) => s.textContent?.startsWith("b")));
    assertEquals(page.held(), null, "nothing is held until the server refuses");

    await page.refuse("shared1", "You have viewer access to this sheet, so your edit was not saved.");
    assert(
      page.text().includes("your edit was not saved"),
      `the server's own words should reach the writer, got: ${page.text().slice(-300)}`,
    );
    assert(
      page.text().includes("arranged is kept in this browser"),
      `and the writer is told the arrangement is not lost, got: ${page.text().slice(-300)}`,
    );
    assertEquals(
      page.held(),
      { "table:shared1": { "1": { sort: "asc", rank: 1 } } },
      "and the arrangement that was refused is kept in this browser instead",
    );

    // The owner deletes the column and puts it back, arranged their own way.
    const change = async (cols: unknown[]) => {
      page.handles.shared1.change((d) => (d.data as unknown[]).splice(0, 1, cols));
      await page.settle();
    };
    const sorts = () => page.all("span.sort").map((s) => s.textContent?.trim());
    const [a] = doc.data[0] as unknown[];
    await change([a]);
    assertEquals(sorts(), ["a"], "the column is gone");
    await change([a, { name: "b", type: "text", key: "1", sort: "desc", rank: 1 }]);
    assertEquals(sorts(), ["a", "b ▲"], "a column that comes back takes the arrangement held here, not the owner's");
    page.close();
  },
});

// Opening a sheet stamps when, on the stored library entry, and only for a
// sheet the library already lists: a sheet opened from somebody's link is not
// thereby yours. A bundled sheet gets a stored entry of this one field.
Deno.test({
  name: "opening a sheet records when, for the library's opened column",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const doc = { type: "table", data: [[{ name: "a", type: "text", key: "0" }], { "0": "x" }] };
    const page = await glue("http://localhost/", {
      docs: { shared1: doc, nowhere1: doc },
      stored: { library: { "table:shared1": { name: "shared", tags: [] } } },
    });
    await page.go("/table:shared1");
    const seen = page.stored("library")["table:shared1"].seen;
    assert(Date.now() - Date.parse(seen) < 60_000, `seen should be now, got ${seen}`);

    await page.go("/table:countries");
    const bundled = page.stored("library")["table:countries"];
    assert(bundled.seen, "a bundled sheet gets a stored entry for when it was opened");
    assertEquals(bundled.name, undefined, "and nothing else: the bundled entry stays the bundled one");

    await page.go("/table:nowhere1");
    assertEquals(
      page.stored("library")["table:nowhere1"],
      undefined,
      "a sheet the library does not list is not added to it",
    );

    await page.go("/");
    const row = page.all("tbody tr").find((tr) => tr.textContent?.includes("shared"));
    assert(row?.textContent?.includes(seen), "the library row shows when the sheet was opened");

    // Elm asks for the shop itself, over XMLHttpRequest, which the harness does not record. The search box writes `?q=`,
    // and a url change that stays on the shop must not select it again.
    const shop: string[] = [];
    Object.defineProperty(globalThis, "XMLHttpRequest", {
      configurable: true,
      writable: true,
      value: class {
        addEventListener() {}
        open(_method: string, url: string) {
          shop.push(url);
        }
        setRequestHeader() {}
        send() {}
      },
    });
    await page.go("/shop");
    await until(page.settle, "the shop's listings to be asked for", () => shop.length > 0);
    assertEquals(shop.length, 1, "opening the shop asks once");
    for (const typed of ["b", "bu"]) await page.type_(page.all("input[placeholder=search]")[0], typed);
    assertEquals(page.search(), "?q=bu", "the search reached the url");
    assertEquals(shop.length, 1, `a search in the shop asks for nothing, received ${shop.join(", ")}`);
    await page.go("/");
    await page.go("/shop");
    await until(page.settle, "the shop to be asked for again", () => shop.length > 1);
    page.close();
  },
});

// A held arrangement exists because the document would not take it. Once the
// document does -- an owner granted this browser editor access -- the document
// is the truth again, and the server says so the only way it can: its next
// sync frame carries the head this browser wrote. Refusals are remembered for
// one open of the sheet, not the whole session, or the grant is never tried.
Deno.test({
  name: "a held arrangement is dropped once the document takes one",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const doc = {
      type: "table",
      data: [
        [{ name: "a", type: "text", key: "0" }, { name: "b", type: "text", key: "1" }],
        { "0": "x", "1": "y" },
      ],
    };
    const page = await glue("http://localhost/table:shared1", { docs: { shared1: doc } });
    const sortOn = async (name: string) =>
      await page.click(page.all("span.sort").find((s) => s.textContent?.startsWith(name)));
    await sortOn("b");
    await page.refuse("shared1", "You have viewer access to this sheet, so your edit was not saved.");
    assertEquals(page.held(), { "table:shared1": { "1": { sort: "asc", rank: 1 } } }, "refused, so held");
    await sortOn("a");
    assertEquals(
      (doc.data[0] as { sort?: string }[])[0].sort,
      undefined,
      "a second arrangement in the same open goes to the store, not the document",
    );

    // Granted editor access in the meantime. The next open tries the document
    // again, and this time nothing refuses it.
    await page.go("/");
    assertEquals(page.path(), "", "on the library");
    await page.go("/table:shared1");
    assertEquals(page.path(), "table:shared1", "back on the sheet");
    // The held view opened the sheet sorted on a already, so this click is the
    // toggle -- and it goes to the document.
    await sortOn("a");
    assertEquals(
      (doc.data[0] as { sort?: string }[])[0].sort,
      "desc",
      "on a new open the arrangement is written to the document again",
    );
    assert(page.held()?.["table:shared1"], "and still held until the server says it landed");

    await page.land("shared1", ["cd".repeat(32)]);
    assert(page.held()?.["table:shared1"], "a reply that does not cover the write drops nothing");
    await page.land("shared1", decodeHeads(page.handles.shared1.heads()));
    assertEquals(page.held(), {}, "a reply that covers the write is the document holding it, so nothing is held");
    page.close();
  },
});

// The column's own panel is where a column is hidden and pinned, so it is where
// it is cleaned too. Each verb is one DocMsg, which is what buys undo, the
// viewer refusal and the sync path without any of them being written again.
Deno.test({
  name: "cleaning a column from its panel lands on the document",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const doc = {
      type: "table",
      data: [
        [{ name: "city", type: "text", key: "0" }, { name: "note", type: "text", key: "1" }],
        { "0": " Oslo ", "1": "a" },
        { "0": "bergen", "1": "b" },
        { "0": "  ", "1": "c" },
      ],
    } as { type: string; data: unknown[] };
    const page = await glue("http://localhost/table:clean1", { docs: { clean1: doc } });
    // The panel is a toggle, and a verb may leave it open or closed depending on
    // whether the row it acted on is still there to re-render under it.
    const verb = async (label: string) => {
      if (!page.all("button").some((b) => b.textContent === label)) await page.click(page.all("span.funnel")[0]);
      await page.click(page.all("button").find((b) => b.textContent === label));
    };

    await verb("Trim");
    assertEquals(doc.data.slice(1), [{ "0": "Oslo", "1": "a" }, { "0": "bergen", "1": "b" }, { "0": "", "1": "c" }]);

    await verb("UPPER");
    assertEquals(
      doc.data.slice(1).map((r) => (r as Record<string, string>)["0"]),
      ["OSLO", "BERGEN", ""],
      "and only the column whose panel was open",
    );
    assertEquals((doc.data[1] as Record<string, string>)["1"], "a", "the other column is untouched");

    await verb("Drop blank rows");
    assertEquals(doc.data.slice(1), [{ "0": "OSLO", "1": "a" }, { "0": "BERGEN", "1": "b" }], "the blank row goes");
    page.close();
  },
});

// A sheet this browser no longer has is a sheet with nothing to hold a view for.
Deno.test({
  name: "trashing a sheet keeps what this browser held for it, and purging it does not",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const held = { "table:shared1": { "1": { sort: "asc", rank: 1 } }, "table:other": { "0": { width: 80 } } };
    const page = await glue("http://localhost/", {
      stored: {
        library: { "table:shared1": { name: "shared", tags: [] } },
        views: { ...held },
      },
    });
    const button = (label: string) =>
      [...(page.all("tbody tr").find((tr) => tr.textContent?.includes("shared"))?.querySelectorAll("button") ?? [])]
        .find((b) => b.textContent === label);

    await page.click(button("trash"));
    // The flag and the name, not the whole entry: the page also stores a
    // thumbnail for a sheet it has drawn, and whether it has by now is not what
    // this test is about.
    const entry = () =>
      (page.stored("library") as Record<string, { name?: string; trashed?: boolean }>)["table:shared1"];
    assertEquals(
      [entry()?.name, entry()?.trashed],
      ["shared", true],
      "trashing flags the entry rather than removing it",
    );
    // The arrangement has to survive the trash, or restoring gives you back a
    // sheet with somebody else's sort on it.
    assertEquals(page.held(), held, "and leaves the held view alone");

    await page.click(page.all("button.chip").find((b) => b.textContent?.startsWith("🗑")));
    await page.click(button("delete"));
    await page.click(page.all("button").find((b) => b.textContent === "Delete"));
    assertEquals(page.stored("library"), {}, "purging from the trash is what takes the sheet out of the library");
    assertEquals(page.held(), { "table:other": { "0": { width: 80 } } }, "and its held view goes with it");
    page.close();
  },
});

// A sort, a filter and a dragged width land on the same document as the query,
// and every change to that document used to start the SQL again. A synced sheet
// is where that shows: the write goes to the handle, the handle reports a
// change, and the change is what used to re-run the query. A change to a sheet
// the query reads is the other way round: it is a new answer to the same
// question, and nothing else asks it.
Deno.test({
  name: "sorting a query result does not run its SQL again, and a change to a sheet it reads does",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    let runs = 0;
    const found: string[] = [];
    const finds = (doc_id: string) => found.filter((f) => f === doc_id).length;
    const ints = (n: number) => ({ type: "table", data: [{ 0: { key: "0", name: "n", type: "int" } }, { 0: n }] });
    const asked = {
      type: "query",
      data: [{ lang: "sql", code: "select n from @query:mid1 union all select n from @table:u1", cols: {} }],
    } as { data: Record<string, unknown>[] };
    let opened!: () => void;
    const open = new Promise<void>((resolve) => (opened = resolve));
    const change = (n: number) => page.handles.u1.change((d) => ((d.data as unknown[])[1] = { 0: n }));
    const page = await glue("http://localhost/query:asked1", {
      docs: {
        asked1: asked,
        mid1: { type: "query", data: [{ lang: "sql", code: "select n from @table:t1" }] },
        t1: ints(31),
        u1: ints(32),
      },
      watching: {
        sheets: (...[engine, shelf, find, heads]: Parameters<typeof sheets>) => {
          const made = sheets(engine, shelf, (doc_id: string) => (found.push(doc_id), find(doc_id)), heads);
          const run = made.runSql as (...a: unknown[]) => Promise<unknown>;
          return {
            ...made,
            runSql: async (...q: unknown[]) => {
              const first = ++runs === 1;
              const answer = await run(...q);
              // The first run has read u1, and nothing listens to u1 until the
              // run has returned: a change now is heard by nobody.
              if (first) await open.then(() => change(417));
              return answer;
            },
          };
        },
      },
    });
    opened();
    const drawn = (n: number) => page.all("td").some((td) => td.textContent?.trim() === `${n}`);
    await until(page.settle, "the debounce to run the query once", () => runs >= 1);
    await until(page.settle, "a change the first run missed to draw the new answer", () => drawn(417));
    assertEquals(runs, 2, "opening a query sheet runs it once, and a change under that run asks it once more");

    change(418);
    await until(page.settle, "a change to a sheet the query reads to draw the new answer", () => drawn(418));
    assertEquals(runs, 3, "the change asks the question once, with no keystroke");
    assertEquals(
      { u1: finds("u1"), t1: finds("t1") },
      { u1: 3, t1: 1 },
      "the changed table is read again, and the table under the unchanged nested query is not",
    );

    const sortN = () => page.all("span.sort").find((s) => s.textContent?.startsWith("n"));
    await page.click(sortN());
    assertEquals(
      (asked.data[0] as { view?: unknown }).view,
      { n: { sort: "asc", rank: 1 } },
      "the arrangement went to the document, under the name its select list gave the column",
    );
    assertEquals(page.held(), null, "and this browser has no reason to hold a copy");
    await page.go("/");
    change(419);
    // Proving nothing ran has no earlier moment than the debounce itself, so
    // this one stays a flat wait -- 320 for src/index.html's 300, and not a
    // rounder number, because every millisecond over is one the suite spends
    // watching a clock. One wait covers both: a run the sort started would
    // land in it too.
    await page.settle(320);
    assertEquals(runs, 3, "neither the sort nor a change after the sheet closed asks the engine anything");
    page.close();
  },
});

// Leaving a sheet stops what it had running, and an answer to a question the page
// has since replaced draws nothing. Each late answer here is a promise the test
// holds, and each timer of a second or more fires only when the test says so.
Deno.test({
  name: "a sheet left behind stops its socket and its poll, and a late answer never draws over a newer one",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const timers = holdTimers();
    const table = (cell: string) => ({ type: "table", data: [[{ name: "a", type: "text", key: "0" }], { "0": cell }] });
    const late = () => Promise.withResolvers<Record<string, unknown>>();
    const [slow1, slow2, slow3] = [late(), late(), late()];
    // An answer the engine has, held back until the test opens its gate.
    const gates: Record<string, PromiseWithResolvers<void>> = {};
    const ran: string[] = [];
    let feedLog = (): unknown => ({ data: [[]] });
    const page = await glue("http://localhost/net-socket:feed1", {
      stored: { user: { usr_id: "u1", jwt: "a-token" } },
      docs: {
        feed1: { type: "net-socket", data: [{ url: "wss://feed.example/ticks" }] },
        slow1: slow1.promise,
        slow2: slow2.promise,
        slow3: slow3.promise,
        plain1: table("plain cell"),
        q1: { type: "query", data: [{ lang: "sql", code: "select 1 as n", cols: {} }] },
      },
      respond: (url) => url.includes("/net/") ? feedLog() : { data: [] },
      watching: {
        sheets: (...args: Parameters<typeof sheets>) => {
          const made = sheets(...args);
          const run = made.runSql as (...a: unknown[]) => Promise<unknown>;
          return {
            ...made,
            runSql: async (...q: unknown[]) => {
              ran.push(q[0] as string);
              try {
                return await run(...q);
              } finally {
                await gates[q[0] as string]?.promise;
              }
            },
          };
        },
      },
    });
    const open = () => page.sockets.filter((s) => !s.closed).map((s) => s.url);
    const feed = "wss://feed.example/ticks";
    const polls = () => timers.count(10_000);
    await until(page.settle, "the poll's first answer, which plans the next", () => polls() > 0);
    assertEquals([open(), polls()], [[feed], 1], "the feed opens one socket and one poll");

    // A fork selects its copy without going through the address bar.
    await page.click(page.all("button").find((b) => b.textContent === "fork"));
    await until(page.settle, "the poll's first answer, which plans the next", () => polls() > 0);
    assertEquals([open(), polls()], [[feed], 1], "the fork's own socket and poll replace the source's");

    await page.go("/table:slow1");
    assertEquals([open(), polls()], [[], 0], "leaving stops both while the next sheet is still being found");
    await page.go("/table:countries");
    slow1.resolve(table("late cell"));
    await page.settle();
    assert(page.text().includes("Norway"), "the sheet the url names stays drawn");
    assert(!page.text().includes("late cell"), "and the sheet found after the page moved on is not drawn over it");

    // Back before the find answers: the feed left is still on screen, and live again.
    await page.go("/net-socket:feed1");
    await page.go("/table:slow2");
    await page.go("/net-socket:feed1");
    await until(page.settle, "the poll's first answer, which plans the next", () => polls() > 0);
    assertEquals([open(), polls()], [[feed], 1], "coming back to a sheet left a moment ago starts its feed again");
    slow2.resolve(table("late cell"));
    await page.settle();
    assertEquals(open(), [feed], "and the find given up on does not close it");

    // One poll at a time, so an older answer never lands after a newer one; and one left behind says nothing.
    const slowLog = Promise.withResolvers<unknown>();
    feedLog = () => slowLog.promise;
    timers.fire(10_000);
    await page.settle();
    assertEquals(polls(), 0, "a poll still waiting for its answer has not planned the next");
    await page.go("/table:countries");
    slowLog.reject(new Error("the feed's log never came"));
    await page.settle();
    assert(!page.text().includes("never came"), "the error of a poll left behind is not put on the next sheet");
    assertEquals(polls(), 0, "and it plans no other");

    // A sheet the page makes for itself outranks a find it was waiting on.
    await page.go("/table:plain1");
    await page.go("/table:slow3");
    await page.click(page.all("button").find((b) => b.textContent === "fork"));
    slow3.resolve(table("late cell"));
    await page.settle();
    assertEquals(page.path(), "table:made2", "the fork is open");
    assert(!page.text().includes("late cell"), "and a find that answers after it was made does not draw over it");

    // No handle to write to: said, not dropped.
    await page.go("/table:nobody");
    const cell = page.all("td").find((td) => td.textContent === "plain cell");
    assert(cell, "the last sheet that opened is still drawn");
    for (const type of ["mouseenter", "click", "dblclick"]) await page.fire(cell, type);
    await page.type_(page.all("#new-cell")[0], "typed into nothing");
    assert(page.text().includes("handle to write an edit to"), `the lost edit is said: ${page.text().slice(-300)}`);

    // A portal reconnects when its socket drops, and only while it is open. A
    // browser reports a close() of the page's own as 1005.
    const portal = `/portal:${PORTALS[0]}`;
    await page.go(portal);
    await until(page.settle, "the portal's socket", () => page.sockets.at(-1)!.url.includes("/portal/"));
    const dropped = page.sockets.at(-1)!;
    assert(dropped.url.endsWith(`${portal.replace(":", "/")}/sync`), `the portal's socket, got ${dropped.url}`);
    dropped.onclose?.({ code: 1006 });
    assertEquals(timers.count(1000), 1, "a dropped portal waits to connect again");
    await page.go("/table:countries");
    timers.fire(1000);
    assertEquals(open().filter((url) => url !== dropped.url), [], "and gives up once the page has left it");
    assertEquals(page.sockets.at(-1), dropped, "so nothing connects again");
    await page.go(portal);
    await until(page.settle, "the portal's next socket", () => page.sockets.at(-1) !== dropped);
    const left = page.sockets.at(-1)!;
    await page.go("/table:countries");
    await until(page.settle, "the socket left behind to close", () => left.closed);
    left.onclose?.({ code: 1005 });
    assertEquals(
      [left.closed, timers.count(1000), timers.count(10_000)],
      [true, 0, 0],
      "leaving closes the socket for good, and takes its connection timeout with it",
    );

    // Two runs of one query, answered in the wrong order.
    const drawn = (value: string) => page.all("td").some((td) => td.textContent?.trim() === value);
    const ask = async (code: string) => {
      await page.type_(page.all("#code")[0], code);
      await until(page.settle, `the run of ${code}`, () => ran.includes(code));
    };
    await page.go("/query:q1");
    const older = "select 111 as n";
    gates[older] = Promise.withResolvers();
    await ask(older);
    await ask("select 222 as n");
    await until(page.settle, "the newer answer", () => drawn("222"));
    gates[older].resolve();
    await page.settle();
    assert(drawn("222") && !drawn("111"), "an older run that answers last is dropped");

    // The columns a query is checked against are those of the sheets it read, not
    // of every sheet the page has read.
    await ask("select population from @table:countries");
    await until(page.settle, "the countries", () => page.all("tbody tr").length > 100);
    await ask("select population from @table:plain1");
    await until(page.settle, "the refusal", () => page.text().includes('No column named "population"'));

    const refused = "select nope from @table:countries";
    gates[refused] = Promise.withResolvers();
    await ask(refused);
    await page.go("/table:countries");
    gates[refused].resolve();
    await page.settle();
    assert(!page.text().includes('"nope"'), "a refusal for the sheet just left reaches no banner");
    page.close();
    timers.release();
  },
});

// explain answers a table whose columns are not the query's own, so the page's
// column check has to know to leave it alone -- or every profile would be
// refused for having no column the sheets hold.
Deno.test({
  name: "explain renders its profile in a query sheet without tripping the column check",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const profiled = { type: "query", data: [{ lang: "sql", code: "explain select 1 as n", cols: {} }] };
    const page = await glue("http://localhost/query:profiled1", { docs: { profiled1: profiled } });
    await until(page.settle, "the profile to render its stages", () => page.all("span.sort").length >= 4);
    const headers = page.all("span.sort").map((s) => s.textContent?.replace(/ [▲▼]$/, ""));
    assertEquals(headers.slice(0, 4), ["stage", "rows_in", "rows_out", "ms"]);
    assert(page.text().includes("total"), "the last stage is the whole statement");
    assert(!page.text().includes("No column named"), page.text().slice(0, 300));
    page.close();
  },
});

// `changeDoc` is the other write port, and `applyPatches` behind it is what puts
// a patch into a document. A synced sheet is where to watch: the write goes to
// the handle, and the object the handle holds is the test's own.
Deno.test({
  name: "a column dragged to a new place moves in the document, carrying what is written on it",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    // `width` is the point: Elm's `Col` carries key, name and type and nothing
    // else, so a column rebuilt on the way back would arrive stripped of it.
    // `applyPatches` moves the value the document already holds instead.
    const doc = {
      type: "table",
      data: [
        [
          { name: "a", type: "text", key: "0" },
          { name: "b", type: "text", key: "1" },
          { name: "c", type: "text", key: "2", width: 220 },
        ],
        { "0": "x", "1": "y", "2": "z" },
      ],
    } as { data: [Record<string, unknown>[], Record<string, string>] };
    const page = await glue("http://localhost/table:moved1", { docs: { moved1: doc } });

    // Grab the third column's handle, hover the first, let go.
    await page.fire(page.all("span.grab")[2], "mousedown");
    await page.fire([...page.all("tbody tr")[0].querySelectorAll("td")][0], "mouseenter");
    await page.keyUp();

    assertEquals(
      doc.data[0].map((col) => col.name),
      ["c", "a", "b"],
      "the column moves in the document, not just on screen",
    );
    assertEquals(doc.data[0][0].width, 220, "and arrives with everything that was written on it");
    assertEquals(doc.data[1], { "0": "x", "1": "y", "2": "z" }, "rows are keyed by column, so no cell moves");
    page.close();
  },
});

// A column's check is advice on an edit: the write lands whatever the check says,
// because a socket edit cannot be refused, and the refusal reaches the banner.
Deno.test({
  name: "a cell edit that breaks its column's check lands, and the check's refusal reaches the banner",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const doc = {
      type: "table",
      data: [[{ name: "a", type: "text", key: "0", check: { required: true } }], { "0": "before" }],
    } as { data: [Record<string, unknown>[], Record<string, string>] };
    const page = await glue("http://localhost/table:advised1", { docs: { advised1: doc } });
    const cell = [...page.all("tbody tr")[3].querySelectorAll("td")][0];
    for (const type of ["mouseenter", "click", "dblclick"]) await page.fire(cell, type);
    await page.type_(page.all("#new-cell")[0], "");
    assertEquals(doc.data[1], { "0": "" }, "the edit lands");
    await until(page.settle, "the advice to reach the banner", () => page.text().includes("is required"));
    assert(page.text().includes('Column "a" of @table:advised1 is required'), page.text().slice(0, 300));
    page.close();
  },
});

// Advice reads the document as it stands after the whole batch, so each case is a batch and a table.
Deno.test("editAdvice blames the rows a batch touched, and only those", () => {
  const cols = (...c: Record<string, unknown>[]) => c;
  const unique = cols({ name: "a", type: "text", key: "0", check: { unique: true } });
  const rows = (n: number, at: Record<number, string> = {}) =>
    Array.from({ length: n }, (_, i) => ({ "0": at[i] ?? `v${i}` }));
  const set = (y: number, value: string) => ({ path: [y, "0"], action: "set", value });

  // A 50-row paste where row 40 repeats row 1: the splice blames the repeat.
  const pasted = rows(50, { 39: "v0" });
  const paste = { path: [], action: "splice", value: [1, 0, ...pasted] };
  assert(
    editAdvice("table:t", [unique, ...pasted] as never, [paste])?.includes("unique"),
    "a repeat inside a pasted block is advised",
  );
  assertEquals(
    editAdvice("table:t", [unique, ...rows(5, { 1: "v0" })] as never, [set(2, "v0")]) !== null,
    true,
    "a set repeating a row",
  );

  // Rows the batch never touched are not blamed, even when they already break the rule.
  assertEquals(editAdvice("table:t", [unique, ...rows(3, { 2: "v0" })] as never, [set(3, "v0")]) !== null, true);
  assertEquals(editAdvice("table:t", [unique, ...rows(3, { 2: "v0" })] as never, [set(2, "v1")]), null);

  // Deleting the only row that held a value leaves nothing to blame.
  assertEquals(
    editAdvice("table:t", [unique, ...rows(2)] as never, [{ path: [], action: "splice", value: [3, 1] }]),
    null,
    "a delete past the table",
  );

  // Fill-down over a required column.
  const required = cols({ name: "a", type: "text", key: "0", check: { required: true } });
  const fill = [2, 3, 4].map((y) => set(y, ""));
  assert(
    editAdvice("table:t", [required, ...rows(4, { 1: "", 2: "", 3: "" })] as never, fill)?.includes("is required"),
  );

  // A check nobody can read advises on every edit; it never throws.
  const unreadable = cols({ name: "a", type: "text", key: "0", check: "yes" });
  assert(editAdvice("table:t", [unreadable, ...rows(2)] as never, [set(1, "x")])?.includes("nobody can read"));

  // Two columns of one name: rows are keyed by name, so the twin would answer for the checked column.
  const twins = cols(
    { name: "a", type: "text", key: "0", check: { required: true } },
    { name: "a", type: "text", key: "1" },
  );
  const twinned = [{ "0": "", "1": "filled" }];
  assert(
    editAdvice("table:t", [twins, ...twinned] as never, [set(1, "")]) !== null,
    "a twin must not hide an empty required cell",
  );
});

Deno.test({
  name: "a cell edit reaches the document and comes back to the screen",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const doc = {
      type: "table",
      data: [[{ name: "a", type: "text", key: "0" }], { "0": "before" }],
    } as { data: [Record<string, unknown>[], Record<string, string>] };
    const lineage = {
      data: [
        [{ name: "depends_on", type: "text", key: "depends_on" }],
        { sheet_id: "query:q1", name: "totals", type: "query", depends_on: "table:edited1", columns: "a" },
        { sheet_id: "query:q2", name: "elsewhere", type: "query", depends_on: "table:other", columns: "a" },
      ],
    };
    const page = await glue("http://localhost/table:edited1", {
      docs: { edited1: doc },
      stored: { user: { usr_id: "u1", jwt: "a-token" } },
      respond: (url) => url.endsWith("/library/lineage") ? lineage : { data: [] },
    });
    const heard: unknown[] = [];
    const port = page.app.ports.lineageLoaded as unknown as { send: (v: unknown) => void };
    const send = port.send;
    port.send = (value) => (heard.push(value), send(value));

    const cell = [...page.all("tbody tr")[3].querySelectorAll("td")][0];
    for (const type of ["mouseenter", "click", "dblclick"]) await page.fire(cell, type);
    await page.type_(page.all("#new-cell")[0], "after");

    assertEquals(doc.data[1], { "0": "after" }, "the write lands in the document the handle holds");
    assert(
      page.text().includes("after"),
      `and the document's answer is what renders, got: ${page.text().slice(0, 200)}`,
    );

    // A header rename asks the server who reads this sheet, logged in, and the
    // answer reaches Elm whole and named by the sheet it is about.
    const header = page.all("td").find((td) => td.querySelector("span.sort"));
    assert(header, "the header cell holds the sort span");
    for (const type of ["mouseenter", "click", "dblclick"]) await page.fire(header, type);
    await page.type_(page.all("#new-cell")[0], "renamed");
    await until(page.settle, "the lineage answer to reach Elm", () => heard.length > 0);
    assert(page.asked.some((r) => r.url.endsWith("/library/lineage")), "the rename reads the lineage");
    assertEquals(heard, [{ id: "table:edited1", rows: lineage.data.slice(1) }]);
    assertEquals(doc.data[0][0].name, "a", "the name waits on the answer");
    assert(page.text().includes("totals"), `the warning names the dependent, got: ${page.text().slice(0, 300)}`);

    // The warning traps Tab the same way every modal does.
    const { ownerDocument: pdoc } = page.all("body")[0] as unknown as {
      ownerDocument: {
        activeElement: El | null;
        querySelector: (sel: string) => El | null;
        defaultView: { KeyboardEvent: new (type: string, init: Record<string, unknown>) => unknown };
      };
    };
    const tab = (shiftKey = false) =>
      pdoc.activeElement?.dispatchEvent(
        new pdoc.defaultView.KeyboardEvent("keydown", { key: "Tab", shiftKey, bubbles: true, cancelable: true }),
      );
    const [pfirst, ...prest] = [
      ...pdoc.querySelector('[aria-modal="true"]')!.querySelectorAll("a[href], button, input, select, textarea"),
    ];
    assertEquals(pdoc.activeElement, pfirst, "the warning took focus onto its first control");
    tab(true);
    assertEquals(pdoc.activeElement, prest.at(-1), "Shift+Tab off the first control wraps to the last");
    tab();
    assertEquals(pdoc.activeElement, pfirst, "and Tab off the last wraps to the first");

    await page.click(page.all("div[role='dialog'] button").find((b) => b.textContent === "Rename"));
    assertEquals(doc.data[0][0].name, "renamed", "Rename writes the held name");
    assertEquals(pdoc.querySelector('[aria-modal="true"]'), null, "Rename closes the warning");
    assertEquals(
      pdoc.activeElement,
      pdoc.querySelector("table[role='grid']"),
      "and focus returns to the grid the header sits in, not the document body",
    );
    page.close();
  },
});

// The share panel: what Elm asks for is covered above through `boot`. This is
// the middle -- the requests src/index.html actually makes, and the answer
// finding its way back onto the screen.
Deno.test({
  name: "minting a share link asks the server for one and shows what comes back",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    let listStatus = 200;
    const page = await glue("http://localhost/table:countries#settings", {
      stored: { user: { usr_id: "u1", jwt: "a-token" } },
      respond: (url) => {
        if (url.includes("/link")) return { data: { token: "minted-token" } };
        if (url.includes("/share") && listStatus !== 200) return new Response("the list broke", { status: listStatus });
        if (url.includes("/share"))
          return { data: { members: [{ email: "her@example.com", role: "viewer" }], public: false } };
        return { data: [] };
      },
    });

    await page.click(page.all("button").find((b) => b.textContent?.includes("view-only link")));

    const link = page.asked.find((r) => r.url.endsWith("/library/table:countries/link"));
    assert(link, `expected a link request, got: ${JSON.stringify(page.asked.map((r) => r.url))}`);
    assertEquals(link.method, "POST");
    assertEquals(link.body, {}, "an untouched panel asks for the default link, which is an empty body");
    assert(
      page.asked.some((r) => r.method === "GET" && r.url.endsWith("/library/table:countries/share")),
      "and the member list is read back after, so the panel is not left stale",
    );

    const shown = page.all("input[readonly]").map((el) => (el as unknown as { value: string }).value);
    assert(
      shown.some((v) => v.includes("?share=minted-token")),
      `the server's token should be in the link on screen, got: ${JSON.stringify(shown)}`,
    );
    assert(page.text().includes("her@example.com"), "and the members it answered with are listed");

    // A reader or a buyer holds no share: the list answers 403, and the panel
    // says so in place of the banner. Any other refusal still reaches it.
    const mint = () => page.click(page.all("button").find((b) => b.textContent?.includes("view-only link")));
    const sayings = "You read this sheet without a share";
    listStatus = 403;
    await mint();
    assert(page.text().includes(sayings), `a 403 on the list should say so, got: ${page.text().slice(-300)}`);
    assert(!page.text().includes("shareAction"), "and log no error");
    assert(!page.text().includes("her@example.com"), "and the member list is gone");
    listStatus = 500;
    await mint();
    assert(
      page.text().includes("the list broke"),
      `a 500 still reaches the banner, got: ${page.text().slice(0, 300)}`,
    );
    page.close();
  },
});

Deno.test({
  name: "a share action with nobody logged in says so instead of failing quietly",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const page = await glue("http://localhost/table:countries#settings");
    await page.click(page.all("button").find((b) => b.textContent?.includes("view-only link")));

    assert(page.text().includes("Log in to share"), `expected the reason, got: ${page.text().slice(-300)}`);
    assertEquals(
      page.asked.filter((r) => r.url.includes("/share") || r.url.includes("/link")),
      [],
      "and nothing was asked of the server",
    );

    // The keyboard stays inside the dialog while it is up, and goes back where
    // it came from when it closes. jsdom moves no focus on a Tab of its own, so
    // wherever focus lands is the glue's doing, and it lands synchronously.
    type Focusable = El & { focus: () => void; contains: (el: unknown) => boolean };
    type Event = new (type: string, init: Record<string, unknown>) => unknown;
    const { ownerDocument: doc } = page.all("body")[0] as unknown as {
      ownerDocument: {
        activeElement: El | null;
        querySelector: (sel: string) => Focusable | null;
        defaultView: { KeyboardEvent: Event; MouseEvent: Event };
      };
    };
    const dialog = () => doc.querySelector('[aria-modal="true"]');
    const tab = (shiftKey = false) =>
      doc.activeElement?.dispatchEvent(
        new doc.defaultView.KeyboardEvent("keydown", { key: "Tab", shiftKey, bubbles: true, cancelable: true }),
      );
    const opener = () => page.all('a[href="#settings"]')[0] as Focusable;
    const close = () => page.click(page.all('button[aria-label="close the sheet settings"]')[0]);
    const focused = (el: unknown, what: string) =>
      assert(
        doc.activeElement === el,
        `${what}, got focus on ${(doc.activeElement as unknown as { outerHTML?: string })?.outerHTML?.slice(0, 120)}`,
      );
    const selected = () =>
      page.all("td").flatMap((td, at) => td.getAttribute("aria-selected") === "true" ? [at] : []).join();
    const cell = page.all("td").find((td) => td.textContent === "Norway");
    assert(cell, "the countries sheet draws Norway");
    // A cell selected behind the dialog gives a Tab that leaks something to move.
    for (const type of ["mouseenter", "mousedown", "mouseup"])
      cell.dispatchEvent(new doc.defaultView.MouseEvent(type, { bubbles: type !== "mouseenter" }));

    const [first, ...rest] = [...dialog()!.querySelectorAll("a[href], button, input, select, textarea")];
    focused(first, "the dialog that opened took focus onto its first control");
    tab(true);
    focused(rest.at(-1), "Shift+Tab off the first control wraps to the last");
    tab();
    focused(first, "and Tab off the last wraps to the first");
    tab();
    focused(rest[0], "Tab steps forward inside the dialog");
    await page.settle();
    assertEquals(
      selected(),
      String(page.all("td").indexOf(cell)),
      "the grid behind the dialog never heard a Tab: the clicked cell is still the one selected",
    );

    await close();
    assertEquals(dialog(), null, "the × closes the dialog");
    opener().focus();
    await page.click(opener());
    assert(dialog()?.contains(doc.activeElement), "the link opened the dialog, and focus went inside it");
    await close();
    focused(opener(), "closing it hands focus back to the link that opened it");

    // A hidden input ahead of the first real control once left focus on <body>:
    // a browser never focuses one, and from <body> Tab stepped back onto it.
    (doc as unknown as { body: { insertAdjacentHTML: (at: string, html: string) => void } }).body.insertAdjacentHTML(
      "beforeend",
      '<div role="dialog" aria-modal="true" id="hidden-first"><input type="hidden"><button>ok</button></div>',
    );
    await until(
      page.settle,
      "the glue to take up the new dialog",
      () => doc.querySelector("#hidden-first")?.getAttribute("tabindex") === "-1",
    );
    focused(doc.querySelector("#hidden-first button"), "the button after a hidden input takes focus");
    page.close();
  },
});

// The server refuses a publish over an email address, a phone number, an SSN or
// a card number. The claim that answers it is a second checkbox, and what
// matters is that the publish carries it: a box that ticks and is not sent is a
// publisher who thinks they said something.
Deno.test({
  name: "publishing a sheet carries what the publisher said about personal data",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const page = await glue("http://localhost/table:countries#settings", {
      stored: { user: { usr_id: "u1", jwt: "a-token" } },
      respond: (url) =>
        url.includes("/public")
          ? { data: { public: true } }
          : url.includes("/share")
          ? { data: { members: [], public: false } }
          : { data: [] },
    });
    const tick = async (word: string) => {
      const label = page.all("label").find((l) => l.textContent?.includes(word));
      assert(label, `expected a checkbox labelled "${word}", got: ${page.text().slice(0, 400)}`);
      const input = label.querySelector("input");
      assert(input, `expected an input inside the "${word}" label`);
      // The box is set and the change fired by hand: Elm reads `checked` off the
      // event's target, and a synthetic click is not what put it there.
      (input as unknown as { checked: boolean }).checked = true;
      await page.fire(input, "change");
    };
    const published = () => page.asked.filter((r) => r.url.endsWith("/library/table:countries/public"));

    await tick("private");
    assertEquals(
      published().at(-1)?.body,
      { public: true, personal: false },
      "nobody has claimed anything, and the publish says so rather than leaving the field out",
    );

    await tick("holds personal data");
    assertEquals(published().length, 1, "the claim alone publishes nothing");

    await tick("private");
    assertEquals(
      published().at(-1)?.body,
      { public: true, personal: true },
      "and the next publish carries the claim the publisher made",
    );
    page.close();
  },
});
