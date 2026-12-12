// Explorer
// ========
//
// The explorer: its page, one HTML file, here as one string (a line of the
// page on each line or more), and the routes that only the page uses,
// which it adds to the node's door (Http's EXTRA) as the program starts.
// The node builds and runs without this file.
//
//   GET  /                 the page
//   GET  /i, /e/ADDR       /info and /entry, as JSON
//   GET  /b/HASH           a block, with its Txs and why each failed
//   GET  /blocks?from=H    32 blocks of the best line, from height H down
//   GET  /book?from=N      32 files of the Book, from the one of entry N
//   GET  /pool?from=K      32 of the Txs that wait, from the K-th

#define HTTP_DOOR

static const char EXPLORER[] =
  "<!doctype html>\n"
  "<html lang=\"en\">\n"
  "<head>\n"
  "<meta charset=\"utf-8\">\n"
  "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
  "\n"
  "<title>Kindelia explorer</title>\n"
  "<style>\n"
  "  html { overflow-y: scroll; }\n"
  "  body { font: 14px/1.5 system-ui, sans-serif; margin: 0; color: #222; b"
  "ackground: #fafafa; }\n"
  "  header { background: #fff; border-bottom: 1px solid #ddd; }\n"
  "  nav { max-width: 1100px; margin: 0 auto; padding: 10px 20px; display: "
  "flex; gap: 18px; align-items: center; flex-wrap: wrap; }\n"
  "  nav b { font-size: 17px; }\n"
  "  nav a.here { color: #222; text-decoration: underline; }\n"
  "  nav input { flex: 1; min-width: 260px; padding: 6px 8px; font: 13px ui"
  "-monospace, monospace; }\n"
  "  main { max-width: 1100px; margin: 0 auto; padding: 16px 20px 60px; }\n"
  "  a { color: #06c; text-decoration: none; }\n"
  "  a:hover { text-decoration: underline; }\n"
  "  h2 { font-size: 16px; margin: 22px 0 8px; }\n"
  "  table { border-collapse: collapse; width: 100%; background: #fff; }\n"
  "  th, td { text-align: left; padding: 5px 10px; border-bottom: 1px solid"
  " #eee; vertical-align: top; font-variant-numeric: tabular-nums; }\n"
  "  th { color: #666; font-weight: 500; white-space: nowrap; }\n"
  "  .mono, pre, td a { font-family: ui-monospace, Menlo, monospace; font-s"
  "ize: 12.5px; }\n"
  "  .mono, .kv td { overflow-wrap: anywhere; }\n"
  "  td a { white-space: nowrap; }\n"
  "  .kv td a { white-space: normal; }\n"
  "  pre { background: #fff; border: 1px solid #e4e4e4; padding: 10px; marg"
  "in: 6px 0; white-space: pre-wrap; overflow-wrap: anywhere; }\n"
  "  .cards { display: flex; gap: 10px; flex-wrap: wrap; }\n"
  "  .card { background: #fff; border: 1px solid #e4e4e4; padding: 8px 14px"
  "; min-width: 120px; }\n"
  "  .card div { color: #666; font-size: 12px; }\n"
  "  .card span { font-size: 17px; }\n"
  "  .ok { color: #080; } .bad { color: #b00; } .dim { color: #888; }\n"
  "  .kv { table-layout: fixed; }\n"
  "  .kv th { width: 130px; }\n"
  "</style>\n"
  "</head>\n"
  "<body>\n"
  "<header>\n"
  "<nav>\n"
  "  <b><a href=\"#/\">Kindelia</a></b>\n"
  "  <a href=\"#/\">Blocks</a>\n"
  "  <a href=\"#/book\">Book</a>\n"
  "  <a href=\"#/pool\">Pool</a>\n"
  "  <input id=\"find\" placeholder=\"Find: a block's height or hash, a tra"
  "nsaction's hash, an address\">\n"
  "</nav>\n"
  "</header>\n"
  "<main id=\"page\"></main>\n"
  "<script>\n"
  "const page = document.getElementById(\"page\");\n"
  "const get  = path => fetch(path).then(r => r.ok ? r.json() : null).catch"
  "(() => null);\n"
  "const esc  = text => String(text).replace(/[&<>\"]/g, c => ({\"&\":\"&am"
  "p;\",\"<\":\"&lt;\",\">\":\"&gt;\",'\"':\"&quot;\"}[c]));\n"
  "const cut  = hash => hash.slice(0, 10) + \"…\" + hash.slice(-6);\n"
  "const ki   = units => (units / 1e6).toLocaleString(\"en-US\", {minimumFr"
  "actionDigits: 0, maximumFractionDigits: 6}) + \" Ki\";\n"
  "const num  = n => Number(n).toLocaleString(\"en-US\");\n"
  "const many = (n, what) => `${num(n)} ${what}${n == 1 ? \"\" : \"s\"}`;\n"
  "const when = time => new Date(time * 1000).toLocaleString(\"en-US\", {mo"
  "nth: \"short\", day: \"numeric\", year: \"numeric\", hour: \"2-digit\", "
  "minute: \"2-digit\", second: \"2-digit\", hour12: false});\n"
  "const ago  = (time, now) => { const s = Math.max(0, now - time); return "
  "s < 90 ? s + \" s ago\" : s < 5400 ? Math.round(s / 60) + \" min ago\" :"
  " Math.round(s / 3600) + \" h ago\"; };\n"
  "const link = (kind, hash, text) => `<a href=\"#/${kind}/${hash}\">${text"
  " || cut(hash)}</a>`;\n"
  "const mono = text => `<span class=\"mono\">${text}</span>`;\n"
  "const note = text => `<br><span class=\"dim\">${text}</span>`;\n"
  "const rows = pairs => `<table class=\"kv\">` + pairs.map(([k, v]) => `<t"
  "r><th>${k}</th><td>${v}</td></tr>`).join(\"\") + `</table>`;\n"
  "const card = (name, value) => `<div class=\"card\"><div>${name}</div><sp"
  "an>${value}</span></div>`;\n"
  "const entryOf = (number, name) => `<a href=\"#/book/${number}\">@${numbe"
  "r}${name ? \" \" + esc(name) : \"\"}</a>`;\n"
  "\n"
  "// The body that a wallet writes: one action, then Done (kindelia.c).\n"
  "const HEAD = \"S = ⊤ | ⊤;\\nmain : S & @0 & U64 & U64 & @1 → (S & @1) | "
  "(@2 & S) = λ! λ{\\n  -: λ$ λ-x. +(\";\n"
  "const TAIL = \", +$);\\n  +: λ$ λ-x. -(-$, -$);\\n};\\n\";\n"
  "// The numbers of a list as a wallet writes it: +(n, +(n, -$)).\n"
  "const nums = text => [...text.matchAll(/\\+\\((0x[0-9a-f]+|\\d+),/g)].ma"
  "p(m => BigInt(m[1]));\n"
  "// The 8 bytes of a number, the low one first.\n"
  "const bytes = n => Array.from({length: 8}, (_, i) => Number(n >> BigInt("
  "8 * i) & 255n));\n"
  "const hex = four => four.flatMap(bytes).map(b => b.toString(16).padStart"
  "(2, \"0\")).join(\"\");\n"
  "const withArgs = argm => argm.length ? `, with the number${argm.length ="
  "= 1 ? \"\" : \"s\"} ${argm.join(\", \")}` : \"\";\n"
  "// A list as a wallet writes it: a call's numbers, +(n, +(n, -$)), and a\n"
  "// file's, +(0xn,+(0xn,-$)). A body whose list is written otherwise is\n"
  "// none that a wallet writes: what nums skips of it would go unsaid.\n"
  "const listOf = argm => argm.map(n => `+(${n}, `).join(\"\") + \"-$\" + \")\""
  ".repeat(argm.length);\n"
  "const fileOf = argm => argm.map(n => `+(0x${n.toString(16)},`).join(\"\") +"
  " \"-$\" + \")\".repeat(argm.length);\n"
  "\n"
  "// What a body does, in words, if it is one that a wallet writes: it pay"
  "s\n"
  "// an address, calls a contract (a Send with numbers, or with no coin),"
  "\n"
  "// makes a contract, or adds a file. `brief` leaves the file's text out."
  "\n"
  "function action(body, brief) {\n"
  "  if (!body.startsWith(HEAD) || !body.endsWith(TAIL)) return null;\n"
  "  const actn = body.slice(HEAD.length, body.length - TAIL.length);\n"
  "  const send = actn.match(/^\\+\\+-\\(\\((\\d+), (\\d+), (\\d+), (\\d+)"
  "\\), (\\d+), (.*)\\)$/s);\n"
  "  const inst = actn.match(/^\\+-\\((\\d+), (\\d+), (\\d+), (.*)\\)$/s);"
  "\n"
  "  if (send) {\n"
  "    const to   = link(\"entry\", hex(send.slice(1, 5).map(BigInt)));\n"
  "    const coin = Number(send[5]);\n"
  "    const argm = nums(send[6]);\n"
  "    if (send[6] != listOf(argm)) return null;\n"
  "    if (coin && !argm.length) return `Send ${ki(coin)} to ${to}`;\n"
  "    return `Call ${to}${coin ? \", sending \" + ki(coin) : \"\"}${withAr"
  "gs(argm)}`;\n"
  "  }\n"
  "  if (inst && inst[4] != listOf(nums(inst[4]))) return null;\n"
  "  if (inst) return `Make a contract of main ${entryOf(inst[1])} and init"
  " ${entryOf(inst[2])}, salt ${inst[3]}${withArgs(nums(inst[4]))}`;\n"
  "  if (actn != \"-\" + fileOf(nums(actn))) return null;\n"
  "  if (brief) return \"Add a file to the Book\";\n"
  "  const text = new TextDecoder().decode(new Uint8Array(nums(actn).flatMa"
  "p(bytes))).replace(/\\0+$/, \"\");\n"
  "  return `Add a file to the Book<details><summary>the file</summary><pre"
  ">${esc(text)}</pre></details>`;\n"
  "}\n"
  "\n"
  "// What became of a Tx's body.\n"
  "\n"
  "function blockRows(blocks, now) {\n"
  "  return `<table><tr><th>Height</th><th>Hash</th><th>Age</th><th>Miner</"
  "th><th>Txs</th><th>Bytes</th><th>Difficulty</th></tr>` +\n"
  "    blocks.map(b => `<tr><td>${link(\"block\", b.height, num(b.height))}"
  "</td><td>${link(\"block\", b.hash)}</td>` +\n"
  "      `<td>${ago(b.time, now)}</td><td>${link(\"entry\", b.mine)}</td><t"
  "d>${b.count}</td><td>${num(b.bytes)}</td><td>${num(b.difficulty)}</td></"
  "tr>`).join(\"\") + `</table>`;\n"
  "}\n"
  "\n"
  "function txHtml(t, open) {\n"
  "  return rows([\n"
  "    [\"Transaction\", mono(t.hash)],\n"
  "    [\"From\", link(\"entry\", t.from, t.from)],\n"
  "    [\"What it does\", action(t.body) || \"Runs a program of its own (be"
  "low)\"],\n"
  "    ...(t.used === undefined ? [] : [[\"In the next block\", t.used ? \""
  "yes\" : \"not yet\"]]),\n"
  "    [\"Fee\", ki(t.fees) + note(\"paid to the block's miner, whatever th"
  "e result\")],\n"
  "    [\"Work limit\", `${num(t.work)} interactions` + note(\"the most com"
  "puting its program may take\")],\n"
  "    [\"Size limit\", `${num(t.size)} bytes` + note(`the most it may add "
  "to the chain: its own ${num(t.bytes)} bytes, and 16 per cell of state`)]"
  ",\n"
  "    [\"Next key\", mono(t.next) + note(\"a key signs once: this one sign"
  "s the account's next transaction\")],\n"
  "    [\"Program\", `<details ${open ? \"open\" : \"\"}><summary>the NanoB"
  "end program that ran</summary><pre>${esc(t.body)}</pre></details>`],\n"
  "  ]);\n"
  "}\n"
  "\n"
  "async function home(from) {\n"
  "  const info = await get(\"/i\");\n"
  "  if (!info) { page.innerHTML = \"<p>The node does not answer.</p>\"; re"
  "turn; }\n"
  "  const best = info.hash ? await get(\"/b/\" + info.hash) : null;\n"
  "  const top  = best ? best.height : 0;\n"
  "  const list = best ? await get(\"/blocks?from=\" + (from === undefined "
  "? top : from)) || [] : [];\n"
  "  const last = list.length ? list[list.length - 1].height : 0;\n"
  "  page.innerHTML = `<div class=\"cards\">` +\n"
  "    card(\"Height\", best ? num(best.height) : \"no block yet\") +\n"
  "    card(\"Last block\", best ? ago(best.time, info.clock) : \"-\") +\n"
  "    card(\"Difficulty\", best ? num(best.difficulty) : \"-\") +\n"
  "    card(\"Reward\", best ? ki(best.reward) : \"-\") +\n"
  "    card(\"Book entries\", num(info.book)) +\n"
  "    card(\"Pool\", many(info.pool, \"tx\")) +\n"
  "    card(\"Peers\", info.peers) +\n"
  "    card(\"Mining to\", info.mining ? link(\"entry\", info.mine) : \"off"
  "\") +\n"
  "    `</div><p class=\"dim\">Network ${info.start}:${info.level}, started"
  " ${when(info.start)}. A block is due every second: block N, N seconds af"
  "ter the start.</p>` +\n"
  "    `<h2>${from === undefined || !list.length ? \"Last blocks\" : `Block"
  "s ${num(list[0].height)} to ${num(last)}`}</h2>` + blockRows(list, info."
  "clock) +\n"
  "    `<p>` + (from === undefined ? \"\" : `<a href=\"#/\">newest</a> &ens"
  "p; `) + (last > 0 ? `<a href=\"#/blocks/${last - 1}\">older</a>` : \"\")"
  " + `</p>`;\n"
  "}\n"
  "\n"
  "async function at(height) {\n"
  "  const list = await get(\"/blocks?from=\" + height) || [];\n"
  "  return list.length && list[0].height == height ? list[0].hash : \"\";"
  "\n"
  "}\n"
  "\n"
  "async function block(name) {\n"
  "  const hash = /^[0-9]{1,63}$/.test(name) ? await at(name) : name;\n"
  "  const b = hash && await get(\"/b/\" + hash);\n"
  "  if (!b) { page.innerHTML = none(name); return; }\n"
  "  const next = b.line && await at(b.height + 1);\n"
  "  page.innerHTML = `<h2>Block ${num(b.height)}</h2>` + rows([\n"
  "    [\"Hash\", mono(b.hash)],\n"
  "    [\"Previous block\", b.height ? link(\"block\", b.prev, b.prev) : \""
  "none: this is the first block\"],\n"
  "    ...(next ? [[\"Next block\", link(\"block\", next, next)]] : []),\n"
  "    [\"Status\", b.bad ? `<span class=\"bad\">not valid</span>` : b.line"
  " ? `<span class=\"ok\">in the chain</span>` : `<span class=\"dim\">valid"
  " work, but another block won its height</span>`],\n"
  "    [\"Time\", when(b.time)],\n"
  "    [\"Miner\", link(\"entry\", b.mine, b.mine)],\n"
  "    [\"Reward\", ki(b.reward) + \", and its transactions' fees\"],\n"
  "    [\"Difficulty\", num(b.difficulty) + note(\"the hashes it takes, on "
  "average, to find such a block\")],\n"
  "    [\"Nonce\", b.nonc + note(\"the number its miner found, that gives t"
  "he block a hash low enough\")],\n"
  "    [\"Bytes\", num(b.bytes)],\n"
  "  ]) + `<h2>${many(b.count, \"transaction\")}</h2>` + b.txns.map(t => tx"
  "Html(t, false)).join(\"<br>\");\n"
  "}\n"
  "\n"
  "async function entry(name) {\n"
  "  const e = await get(\"/e/\" + name);\n"
  "  if (!e) { page.innerHTML = none(name); return; }\n"
  "  if (e.kind == \"none\") {\n"
  "    page.innerHTML = `<h2>Address</h2>` + rows([[\"Address\", mono(e.add"
  "r)], [\"Status\", \"nothing here yet: an account is made when it first r"
  "eceives coin\"]]);\n"
  "  } else if (e.kind == \"account\") {\n"
  "    page.innerHTML = `<h2>Account</h2>` + rows([[\"Address\", mono(e.add"
  "r)], [\"Coin\", ki(e.coin)],\n"
  "      [\"Key\", mono(e.key) + note(`the key of its next signature${e.key"
  " == e.addr ? \" (it has not signed yet)\" : \"\"}`)]]);\n"
  "  } else {\n"
  "    const file = (await get(\"/book?from=\" + e.main) || [])[0];\n"
  "    page.innerHTML = `<h2>Contract</h2>` + rows([[\"Address\", mono(e.ad"
  "dr)], [\"Coin\", ki(e.coin)],\n"
  "      [\"Main\", entryOf(e.main, file && file.names[e.main - file.from])"
  " + note(\"the function of the Book that runs when the contract is called"
  "\")],\n"
  "      [\"State size\", `${many(e.cells, \"cell\")} (${num(16 * e.cells)}"
  " bytes)`],\n"
  "      [\"State\", `<pre>${esc(e.stat)}</pre>`]]);\n"
  "  }\n"
  "}\n"
  "\n"
  "// A list comes 32 items a page (the node's lists do): the links to the"
  "\n"
  "// first page, if this is not it, and to the next, if there is one.\n"
  "const pages = (kind, first, next) => `<p>` + (first ? \"\" : `<a href=\""
  "#/${kind}\">first</a> &ensp; `) + (next === undefined ? \"\" : `<a href="
  "\"#/${kind}/${next}\">more</a>`) + `</p>`;\n"
  "\n"
  "// The Book, from the file that holds the entry of a number on.\n"
  "async function book(number) {\n"
  "  const files = await get(\"/book?from=\" + number) || [];\n"
  "  const last  = files[files.length - 1];\n"
  "  page.innerHTML = `<h2>The Book</h2><p class=\"dim\">Every definition e"
  "ver added, file by file, each under the next number. A program names one"
  " as @N.</p>` +\n"
  "    files.map(f => `<h2>${f.names.map((name, i) => `@${f.from + i} ${esc"
  "(name)}`).join(\" &ensp; \")}</h2><pre>${esc(f.text)}</pre>`).join(\"\")"
  " +\n"
  "    pages(\"book\", !number, files.length == 32 ? last.from + last.size "
  ": undefined);\n"
  "}\n"
  "\n"
  "// The Txs that wait, from the one of a number on.\n"
  "async function pool(from) {\n"
  "  const info = await get(\"/i\") || {pool: 0};\n"
  "  const list = await get(\"/pool?from=\" + from) || [];\n"
  "  page.innerHTML = `<h2>${many(info.pool, \"transaction\")} waiting</h2>"
  "<p class=\"dim\">Transactions that this node knows and no block holds ye"
  "t.</p>` + list.map(t => txHtml(t, false)).join(\"<br>\") +\n"
  "    pages(\"pool\", !from, from + 32 < info.pool ? from + 32 : undefined"
  ");\n"
  "}\n"
  "\n"
  "// Shown when a block, a transaction or an address is not found.\n"
  "function none(text) {\n"
  "  return `<h2>Not found</h2><p>This node has nothing under \"${esc(text)"
  "}\". The box above takes a block's height or hash, a transaction's hash "
  "(the node looks in its pool and in the last 4,096 blocks), or an address"
  ": 64 hex digits.</p>`;\n"
  "}\n"
  "\n"
  "function route() {\n"
  "  const [, kind, name] = location.hash.split(\"/\");\n"
  "  const view = {block: \"\", blocks: \"\"}[kind] ?? kind ?? \"\";\n"
  "  for (const a of document.querySelectorAll(\"nav > a\")) a.className = "
  "a.getAttribute(\"href\") == \"#/\" + view ? \"here\" : \"\";\n"
  "  clearTimeout(route.timer);\n"
  "  if (kind == \"block\") block(name);\n"
  "  else if (kind == \"blocks\") home(Number(name));\n"
  "  else if (kind == \"entry\") entry(name);\n"
  "  else if (kind == \"book\") book(Number(name) || 0);\n"
  "  else if (kind == \"pool\") pool(Number(name) || 0);\n"
  "  else if (kind == \"none\") page.innerHTML = none(decodeURIComponent(na"
  "me));\n"
  "  else home();\n"
  "  if (!kind || kind == \"pool\") route.timer = setTimeout(route, 2000);"
  "\n"
  "}\n"
  "\n"
  "document.getElementById(\"find\").addEventListener(\"keydown\", async ev"
  "ent => {\n"
  "  const text = event.target.value.trim();\n"
  "  if (event.key != \"Enter\" || !text) return;\n"
  "  if (/^[0-9]{1,18}$/.test(text)) location.hash = \"#/block/\" + text;\n"
  "  else if (!/^[0-9a-fA-F]{64}$/.test(text)) location.hash = \"#/none/\" "
  "+ encodeURIComponent(text);\n"
  "  else if (await get(\"/b/\" + text)) location.hash = \"#/block/\" + tex"
  "t;\n"
  "  else location.hash = \"#/entry/\" + text;\n"
  "  event.target.value = \"\";\n"
  "});\n"
  "addEventListener(\"hashchange\", () => { scrollTo(0, 0); route(); });\n"
  "route();\n"
  "</script>\n"
  "</body>\n"
  "</html>\n";

// Show
// ----

// The cell of the heap that v refers to.
static inline Val* val_at(Val v) {
  return HEAP + 2 * val_loc(v);
}

// The chain that the box v holds.
static inline Val val_rest(Val v) {
  return val_at(v)[0];
}

// Prints v of type t. FLOW holds what is left to print, the next on top:
// under its type, the second part of a pair whose first is being printed,
// and NIL, the end of a pair. U, the sum shown before T, guesses the next,
// looked up if wrong: a number's digits alternate two sums. A U64 is shown
// in decimal. The text goes in SHOW, as far as it has room.
static char* SHOW;
static u64   SHOW_LEN;
static u64   SHOW_MAX;

static void show_put(char c) {
  if (SHOW_LEN < SHOW_MAX) {
    SHOW[SHOW_LEN++] = c;
  }
}

static void val_show(Val v, u32 t) {
  Val*  sp = FLOW;
  Type* U  = TYPES;
  for (;;) {
    if (SHOW_LEN >= SHOW_MAX) {
      return;
    }
    Type* T = &TYPES[t];
    if (T->tag == SUM) {
      do {
        v = val_boxed(v) ? val_rest(v) : v;
        t = v & 1 ? T->b : T->a;
        show_put("-+"[v & 1]);
        v = val_peel(v);
        v = TYPES[t].tag == U64 ? val_at(v)[0] : v;
        Type* S = T;
        T = U;
        U = S;
      } while (t == T - TYPES);
      continue;
    }
    if (T->tag == AND) {
      Val* cell = val_at(v);
      show_put('(');
      *sp++ = NIL;
      *sp++ = cell[1];
      *sp++ = T->b;
      v = cell[0];
      t = T->a;
      continue;
    }
    if (T->tag == U64) {
      char digits[24];
      snprintf(digits, sizeof digits, "%llu", v);
      for (char* d = digits; *d; d++) {
        show_put(*d);
      }
    } else {
      show_put('$');
    }
    for (;;) {
      if (sp == FLOW) {
        return;
      }
      t = (u32)*--sp;
      if (t != NIL) {
        v = *--sp;
        show_put(',');
        break;
      }
      show_put(')');
    }
  }
}

// The text of v, of type t, in the `room` bytes at text: cut if longer.
static void val_text(Val v, u32 t, char* text, u64 room) {
  SHOW     = text;
  SHOW_LEN = 0;
  SHOW_MAX = room - 1;
  val_show(v, t);
  text[SHOW_LEN] = 0;
}

// Types
// -----

// What answers the requests that start with `line`, given what follows
// the line, or a POST's body: 0 if it finds nothing.
typedef struct {
  const char* line;
  u32 (*serve)(Node* n, Bytes* b, const char* name);
} Route;

// Globals
// -------

// The door's connections, and the number of the accept that made each.
static Conn CONNS[16];
static u64  BORN[16];

// Http
// ----

// An answer of the node is lines of `name value`.

// The Book's entry n, its file reached with no count of work (the
// explorer is no Tx, and what it reaches the next Tx forgets).
static u32 explorer_def(u64 n, Def* d) {
  book_new();
  FUEL = ~(u64)0;
  return book_def(n, d);
}

// The type of the states of the main numbered `main`.
static u32 explorer_stat(u64 main) {
  Def d;
  return explorer_def(main, &d) ? TYPES[d.arg].a : TYPE_UNIT;
}

static u32 http_info(Node* n, Bytes* b, const char* name) {
  Chain* c = &n->chain;
  bytes_print(b, "start %llu\nlevel %u\nclock %llu\nblocks %u\nbook %llu\n",
              START, LEVEL, time_now(), c->size, book_len());
  bytes_print(b, "pool %u\npeers %u\nmining %u\nmine %s\n", n->pool_size,
              n->net.size, n->mining, hash_text(n->mine));
  if (c->best != NOWHERE) {
    Link* l = &c->links[c->best];
    bytes_print(b, "height %llu\nhash %s\n", l->height, hash_text(l->hash));
  }
  return 1;
}

// A block's bytes, in hex.
static u32 http_block(Node* n, Bytes* b, const char* name) {
  Chain* c     = &n->chain;
  Hash   hash;
  u32    place = hash_read(name, &hash) ? chain_find(c, hash) : NOWHERE;
  if (place == NOWHERE) {
    return 0;
  }
  Reader r   = chain_bytes(c, c->links[place].lies);
  char*  hex = malloc(2 * r.size + 1);
  hex_show(r.data, r.size, hex);
  bytes_print(b, "bytes ");
  bytes_push(b, hex, 2 * r.size);
  bytes_print(b, "\n");
  free(hex);
  return 1;
}

// An account (its coin and key) or a contract (its coin, main and state).
static u32 http_entry(Node* n, Bytes* b, const char* name) {
  static char text[1 << 16];
  Hash  addr;
  Entry e = {0};
  if (!hash_read(name, &addr)) {
    return 0;
  }
  e = state_get(chain_root(&n->chain), addr);
  bytes_print(b, "kind %s\ncoin %llu\n", e.kind == USER ? "account"
              : e.kind == CONT ? "contract" : "none", e.coin);
  if (e.kind == USER) {
    bytes_print(b, "key %s\n", hash_text(e.key));
  } else if (e.kind == CONT) {
    val_text(e.stat, explorer_stat(e.main), text, sizeof text);
    bytes_print(b, "main %llu\nstat ", e.main);
    bytes_push(b, text, strlen(text));
    bytes_print(b, "\n");
  }
  return 1;
}

static u32 http_post(Node* n, Bytes* b, const char* hex) {
  u64 size = strlen(hex);
  u8* data = malloc(size / 2 + 1);
  u32 ok   = size % 2 == 0 && hex_read(hex, data, size / 2);
  if (!ok) {
    snprintf(n->why, sizeof n->why, "not hex");
  }
  ok = ok && node_tx(n, data, size / 2, NULL);
  bytes_print(b, "ok %u\nhash %s\nwhy %s\n", ok,
              hash_text(hash_of(data, size / 2)), n->why);
  free(data);
  return 1;
}

static const Route ROUTES[] = {
  {"GET /info ",   http_info},
  {"GET /block/",  http_block},
  {"GET /entry/",  http_entry},
  {"POST /tx ",    http_post},
  {NULL,           NULL},
};

// The explorer's own routes (EXPLORE), below.
static const Route* EXTRA;

// The route of a request in a table, or the table's end.
static const Route* http_route(const Route* r, const char* text) {
  while (r->line && strncmp(text, r->line, strlen(r->line))) {
    r++;
  }
  return r;
}

static void http_answer(Node* n, Conn* c) {
  Bytes        out  = {0};
  char*        text = (char*)c->in.data;
  char*        name = strstr(text, "\r\n\r\n") + 4;
  const Route* r    = http_route(ROUTES, text);
  r = r->line ? r : http_route(EXTRA, text);
  if (r->line && *text == 'G') {
    name = text + strlen(r->line);
    name[strcspn(name, " \r")] = 0;
  }
  u32 ok = r->line && r->serve(n, &out, name);
  if (!ok) {
    bytes_print(&out, "why not found\n");
  }
  u32 page = out.size && *out.data == '<';
  bytes_print(&c->out,
              "HTTP/1.1 %s\r\nContent-Type: %s; charset=utf-8\r\n"
              "Content-Length: %llu\r\nConnection: close\r\n\r\n",
              ok ? "200 OK" : "404 Not Found",
              page ? "text/html" : "text/plain", out.size);
  bytes_push(&c->out, out.data, out.size);
  bytes_free(&out);
}

// Whether a request is whole: its head, and the body that it says.
static u32 http_whole(const char* text, u64 size) {
  char* body = strstr(text, "\r\n\r\n");
  char* len  = strcasestr(text, "Content-Length:");
  if (!body) {
    return 0;
  }
  u64 need = (u64)(body + 4 - text);
  need += len && len < body ? strtoull(len + 15, NULL, 10) : 0;
  return size >= need;
}

// Opens the door on a port, of this machine alone unless `open`.
static void http_init(Node* n, u32 port, u32 open) {
  n->http = conn_listen(port, open);
  printf("explorer http://127.0.0.1:%u/\n", port);
  for (u32 i = 0; i < 16; i++) {
    CONNS[i].sock = -1;
  }
}

// Adds the door and its connections to the sets that the loop waits on:
// to read a request, or to write an answer.
static void http_wait(Node* n, fd_set* reads, fd_set* writes, int* top) {
  FD_SET(n->http, reads);
  *top = *top > n->http ? *top : n->http;
  for (u32 i = 0; i < 16; i++) {
    conn_wait(&CONNS[i], !CONNS[i].out.size, reads, writes, top);
  }
}

// After the wait: reads, answers and writes what is ready; closes a
// connection that is answered, ended or sent too much; takes a new one in
// a free place, else in that of the one accepted longest ago. So 16 held
// connections, silent or trickling, are put out by the next 16 that come,
// and a fresh one is never the first put out. No timer closes one.
static void http_serve(Node* n, fd_set* reads, fd_set* writes) {
  static u64 born;
  u32        at = 0;
  for (u32 i = 0; i < 16; i++) {
    Conn* c   = &CONNS[i];
    u32   end = 0;
    if (c->sock >= 0 && FD_ISSET(c->sock, writes)) {
      end = !conn_write(c) || !c->out.size;
    } else if (c->sock >= 0 && FD_ISSET(c->sock, reads)) {
      end = !conn_read(c, 1 << 16) || c->in.size == 1 << 16;
      bytes_push(&c->in, "", 1);
      c->in.size--;
      if (!end && http_whole((char*)c->in.data, c->in.size)) {
        http_answer(n, c);
      }
    }
    if (end) {
      conn_shut(c);
    }
    at = CONNS[at].sock < 0 ? at
       : c->sock < 0 || BORN[i] < BORN[at] ? i : at;
  }
  int sock = FD_ISSET(n->http, reads) ? accept(n->http, NULL, NULL) : -1;
  if (sock >= 0) {
    conn_shut(&CONNS[at]);
    CONNS[at] = conn_make(sock);
    BORN[at]  = ++born;
  }
}

// The most items of a list's answer: `?from=K` names the first.
#define HTTP_PAGE 32

// Pushes text as the inside of a JSON string.
static void bytes_quote(Bytes* b, const char* text, u64 size) {
  for (u64 i = 0; i < size; i++) {
    u8 c = (u8)text[i];
    if (c == '"' || c == '\\') {
      bytes_print(b, "\\%c", c);
    } else if (c < 32) {
      bytes_print(b, "\\u%04x", c);
    } else {
      bytes_push(b, &c, 1);
    }
  }
}

// Pushes `"name":"text",`.
static void json_text(Bytes* b, const char* name, const char* text, u64 size) {
  bytes_print(b, "\"%s\":\"", name);
  bytes_quote(b, text, size);
  bytes_print(b, "\",");
}

// Ends an object or a list: its last comma becomes the bracket.
static void json_close(Bytes* b, char bracket) {
  if (b->size && b->data[b->size - 1] == ',') {
    b->size--;
  }
  bytes_push(b, &bracket, 1);
}

// Pushes `"names":[..],`: those of the Tx's `size` entries from `from`.
static void json_names(Bytes* b, u32 from, u32 size) {
  bytes_print(b, "\"names\":[");
  for (u32 i = from; i < from + size; i++) {
    bytes_print(b, "\"");
    bytes_quote(b, BOOK[i].name, BOOK[i].size);
    bytes_print(b, "\",");
  }
  json_close(b, ']');
  bytes_print(b, ",");
}

// An entry: a contract with its state.
static void json_entry(Bytes* b, Hash addr, Entry e) {
  static char text[1 << 16];
  bytes_print(b, "{\"addr\":\"%s\",\"coin\":%llu,", hash_text(addr), e.coin);
  if (e.kind == USER) {
    bytes_print(b, "\"kind\":\"account\",\"key\":\"%s\"", hash_text(e.key));
  } else if (e.kind == CONT) {
    u32 stat = explorer_stat(e.main);
    val_text(e.stat, stat, text, sizeof text);
    bytes_print(b, "\"kind\":\"contract\",\"main\":%llu,", e.main);
    json_text(b, "stat", text, strlen(text));
  } else {
    bytes_print(b, "\"kind\":\"none\"");
  }
  json_close(b, '}');
}


// A Tx.
static void json_tx(Bytes* b, const Tx* tx) {
  bytes_print(b, "{\"hash\":\"%s\",\"from\":\"%s\",\"next\":\"%s\",",
              hash_text(tx->hash), hash_text(tx->from), hash_text(tx->next));
  bytes_print(b, "\"fees\":%llu,\"work\":%llu,\"size\":%llu,\"bytes\":%llu,",
              tx->fees, tx->work, tx->size, tx_bytes(tx));
  json_text(b, "body", (const char*)tx->body, tx->body_size);
  json_close(b, '}');
}

// A block; `whole`: with its Txs.
static void json_block(Bytes* b, Chain* c, u32 place, u32 whole) {
  Link* l    = &c->links[place];
  Block full = chain_block(c, place);
  u64   time = l->prev == NOWHERE ? START : c->links[l->prev].time;
  Diff  diff = diff_at(l->height, time);
  u32   line = c->best != NOWHERE && l->height <= c->links[c->best].height
            && c->line[l->height] == place;
  bytes_print(b, "{\"height\":%llu,\"hash\":\"%s\",\"prev\":\"%s\",",
              l->height, hash_text(l->hash), hash_text(full.prev));
  bytes_print(b, "\"time\":%llu,\"nonc\":\"%llu\",", l->time, full.nonc);
  bytes_print(b, "\"mine\":\"%s\",\"count\":%llu,",
              hash_text(full.mine), full.count);
  bytes_print(b, "\"bytes\":%llu,\"difficulty\":%.0f,\"reward\":%llu,",
              full.size, (double)diff_work(diff), block_reward(l->height));
  bytes_print(b, "\"bad\":%u,\"line\":%u,", l->bad, line);
  if (whole) {
    bytes_print(b, "\"txns\":[");
    for (u64 i = 0; i < full.count; i++) {
      json_tx(b, &full.txns[i]);
      bytes_print(b, ",");
    }
    json_close(b, ']');
  }
  json_close(b, '}');
  block_free(&full);
}


static u32 http_page(Node* n, Bytes* b, const char* name) {
  bytes_push(b, EXPLORER, sizeof(EXPLORER) - 1);
  return 1;
}

// The K of a list's `?from=K`: `none` if the request has none.
static u64 http_from(const char* name, u64 none) {
  return strncmp(name, "?from=", 6) ? none : strtoull(name + 6, NULL, 10);
}

static u32 http_blocks(Node* n, Bytes* b, const char* name) {
  Chain* c    = &n->chain;
  u64    top  = node_height(n);
  u64    from = http_from(name, top - 1) + 1;
  from = from < top ? from : top;
  bytes_print(b, "[");
  for (u32 i = 0; i < HTTP_PAGE && from; i++) {
    json_block(b, c, c->line[--from], 0);
    bytes_print(b, ",");
  }
  json_close(b, ']');
  return 1;
}

// What /info says, and the entry, as JSON.
static u32 http_i(Node* n, Bytes* b, const char* name) {
  Chain* c = &n->chain;
  bytes_print(b, "{\"start\":%llu,\"level\":%u,\"clock\":%llu,",
              START, LEVEL, time_now());
  bytes_print(b, "\"blocks\":%u,\"book\":%llu,\"pool\":%u,\"peers\":%u,",
              c->size, book_len(), n->pool_size, n->net.size);
  bytes_print(b, "\"mining\":%u,\"mine\":\"%s\",", n->mining,
              hash_text(n->mine));
  if (c->best != NOWHERE) {
    bytes_print(b, "\"hash\":\"%s\",", hash_text(c->links[c->best].hash));
  }
  json_close(b, '}');
  return 1;
}

static u32 http_e(Node* n, Bytes* b, const char* name) {
  Hash addr;
  if (!hash_read(name, &addr)) {
    return 0;
  }
  json_entry(b, addr, state_get(chain_root(&n->chain), addr));
  return 1;
}

static u32 http_b(Node* n, Bytes* b, const char* name) {
  Hash hash;
  u32  place = hash_read(name, &hash) ? chain_find(&n->chain, hash) : NOWHERE;
  if (place == NOWHERE) {
    return 0;
  }
  json_block(b, &n->chain, place, 1);
  return 1;
}

static u32 http_book(Node* n, Bytes* b, const char* name) {
  u64 at = http_from(name, 0);
  Def d;
  bytes_print(b, "[");
  for (u32 k = 0; k < HTTP_PAGE && at < book_len(); k++) {
    // the genesis's file, or the last that reaching `at` reached: its own
    Reach       f    = {0, BASE.book, 0};
    const char* text = GENESIS;
    if (at >= BASE.book) {
      if (!explorer_def(at, &d)) {
        break;
      }
      f    = REACHED[REACHED_LEN - 1];
      text = (const char*)TEXTS + (ENTRIES[f.from - BASE.book] >> 16) + 8;
    }
    bytes_print(b, "{\"from\":%llu,\"size\":%u,", f.from, f.len);
    json_names(b, f.book, f.len);
    json_text(b, "text", text, strlen(text));
    json_close(b, '}');
    bytes_print(b, ",");
    at = f.from + f.len;
  }
  json_close(b, ']');
  return 1;
}

static u32 http_pool(Node* n, Bytes* b, const char* name) {
  u64 from = http_from(name, 0);
  bytes_print(b, "[");
  for (u64 i = from; i < n->pool_size && i < from + HTTP_PAGE; i++) {
    json_tx(b, &n->pool[i].tx);
    b->size--;
    bytes_print(b, ",\"used\":%u},", n->pool[i].used);
  }
  json_close(b, ']');
  return 1;
}

static const Route EXPLORE[] = {
  {"GET / ",      http_page},
  {"GET /i ",     http_i},
  {"GET /e/",     http_e},
  {"GET /b/",     http_b},
  {"GET /blocks", http_blocks},
  {"GET /book",   http_book},
  {"GET /pool",   http_pool},
  {NULL,          NULL},
};

__attribute__((constructor)) static void explorer_add(void) {
  EXTRA = EXPLORE;
}
