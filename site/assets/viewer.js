// Page of the data viewer. The form writes a query, DuckDB runs it in the reader's
// browser. Whole files are loaded, only those a query needs, see filesFor() in
// viewer-sql.js. The address holds the choices, so every page can link to its numbers:
//   #by=publisher&show=agreements&year=2025&country=DE
//   &mark=articles&row.publisher=Wiley   points out a number
//   &list=articles&row.publisher=Wiley   lists the articles behind a number
//   &back=who&at=countries/DE/           the way back to a chapter, see wayBack()
import { colour } from './sql-colours.js';
import { startFields } from './fields.js';
import { journalBits, startChoices } from './choices.js';
import { about, aboutNumber, canCountBy, columnsOf, countSql, definitions, filesFor, listParts, listSql, snippets, tableFile } from './viewer-sql.js';
// Links from before 2026-12-28 name the columns "…_agreement" and "…_other"
const newName = (column) => column.replace(/^(hybrid_open|fully_open|hybrid_closed)_(agreement|other)$/, (_, part, end) => `${part}_${end === 'other' ? 'not_' : ''}eligible`);

const $ = (id) => document.getElementById(id);
const config = JSON.parse($('viewer-config').textContent);
const base = new URL('../figures/viewer/', location.href).href;
const local = (file) => new URL(`duckdb/${file}`, import.meta.url).href;
const ROWS_AT_ONCE = 200, DUCKDB_BYTES = 7e6;
const ASK_FIRST = 45e6; // a link that needs more waits for "Run query"
// A list with more rows than this does not fit into the memory of a browser tab, at least
// not on every computer. Of a longer one, only the first rows are kept
const LONG_LIST = 1e6, FIRST_ROWS = 10000;
const FIELDS = ['by', 'show', 'year', 'access', 'publisher', 'issn', 'country', 'institution', 'agreement'];
const num = (x, digits = 0) => x.toLocaleString('en-US', { maximumFractionDigits: digits });
const mb = (bytes) => (bytes < 1e6 ? 'less than 1 MB' : `${num(bytes / 1e6)} MB`);
const resultPane = document.querySelector('#result .oa-pane-body'); // the list of fields has a pane, too
const say = (text) => { $('status').textContent = text; };
const unzip = async (response) => {
  const file = await response.blob(), [a, b] = new Uint8Array(await file.slice(0, 2).arrayBuffer());
  return a === 0x1f && b === 0x8b ? file.stream().pipeThrough(new DecompressionStream('gzip')) : file.stream();
};

// ---- Form ---------------------------------------------------------------------------

// The lists of the form offer only what has articles together with the other choices
const LISTS = ['year', 'access', 'publisher', 'country'];
const full = Object.fromEntries(LISTS.map((f) => [f, [...$(`f-${f}`).options]]));
const offer = (f, options) => { const field = $(`f-${f}`), v = field.value; field.replaceChildren(...options); field.value = v; };
const country = (x) => full.country.find((o) => o.value && (o.value === x || o.dataset.code === x));
const listed = (list, text) => list.find((x) => x.label === text || x.id === text);
const packed = async (name) => JSON.parse(await new Response(await unzip(await fetch(new URL(`../figures/${name}`, location.href)))).text());
let journals = null; // { byIssn, all: [{ id, label, hay }] }, loaded when the field is used
const loadJournals = () => (journals ??= (async () => {
  const J = await packed('journals.json.gz');
  const all = J.i.map((id, k) => ({ id, name: J.t[k], label: `${J.t[k]}, ${id}`, hay: `${J.t[k]} ${id} ${J.o[k]}`.toLowerCase(), publisher: J.pubs[J.p[k]], bits: journalBits(J.v[k]), k }));
  return { all, byIssn: new Map(all.flatMap((x, k) => [x.id, ...J.o[k].split(' ')].filter(Boolean).map((issn) => [issn, x]))) };
})().catch(() => { journals = null; return { all: [], byIssn: new Map() }; }));
// Journals of each agreement, loaded once both fields are in use: ID -> set of positions
let agreed = null, agreedNow = null;
const loadAgreed = () => (agreed ??= packed('journals-agreements.json.gz').then((A) => {
  agreedNow = new Map(A.id.map((id, k) => [id, new Set(A.v[k].flatMap((x) => (x ? x.split(';').map((y) => parseInt(y, 10)) : [])))]));
}, () => { agreed = null; }));
let lists = { institutions: [], agreements: [] }, choices = null;
let journal = null; // the chosen one: { publisher, bits, agreements }
async function readJournal() {
  const issn = picks().issn, x = issn ? (await loadJournals()).byIssn.get(issn) : null;
  if (x) await loadAgreed();
  journal = x ? { publisher: x.publisher, bits: x.bits, agreements: agreedNow && new Set([...agreedNow].filter(([, set]) => set.has(x.k)).map(([id]) => id)) } : null;
}
const fits = (p) => !choices || choices.fits(p, journal);
function widen() { for (const f of LISTS) offer(f, full[f]); }
let offered = {}; // what the lists under the text fields were drawn for
function narrow() {
  const p = picks(), openapc = p.show === 'openapc';
  for (const f of LISTS) offer(f, full[f].filter((o) => !o.value || (openapc && f === 'country' && !config.openapc.includes(o.value) ? false : o.value === p[f] || fits({ ...p, [f]: o.value }))));
  const draw = (name, key, some) => {
    if (offered[name] === key) return;
    offered[name] = key;
    $(`${name}-list`).replaceChildren(...some().map((o) => new Option(o.label)));
  };
  draw('agreement', JSON.stringify([p.publisher, p.issn, p.country, p.institution, p.year, p.access, p.show]), () => {
    // first those of the chosen publisher, then those that had a journal of it before it moved
    const some = lists.agreements.filter((x) => fits({ ...p, agreement: x.id }) && (!openapc || compared(x.id))), own = (x) => x.label.includes(p.publisher);
    return [...some.filter(own), ...some.filter((x) => !own(x))];
  });
  // (hospitals and institutes, with "u:", are not in the tables of OpenAPC)
  draw('institution', JSON.stringify([p.country, p.agreement, openapc]), () => lists.institutions.filter((x) => !(openapc && x.id.startsWith('u:')) && (!choices || choices.placed({ ...p, institution: x.id }))));
  $('clear').hidden = !FILTERS.some((f) => $(`f-${f}`).value.trim());
}
// The latest choice counts: what has no articles together with it is taken back. For a
// year without articles, the last complete one is taken, else the latest with articles. Gives a note for the reader
const FILTERS = ['access', 'agreement', 'institution', 'issn', 'country', 'publisher'];
let notice = '';
function settle(changed) {
  if (picks().bad.length || fits(picks())) return '';
  const names = [], text = (f) => { const x = $(`f-${f}`); return x.options ? x.selectedOptions[0].textContent : x.value; };
  const without = (p, f) => ({ ...p, [f]: '' }), before = $('f-year').value;
  const year = (p) => [String(config.y1), ...full.year.map((o) => o.value)].find((y) => y && fits({ ...p, year: y })) ?? '';
  if (changed !== 'year' && before && fits(without(picks(), 'year'))) { $('f-year').value = year(picks()); return `No articles in ${before} for this choice, so the year is now ${$('f-year').value}.`; }
  const may = FILTERS.filter((f) => f !== changed && $(`f-${f}`).value.trim());
  const one = may.find((f) => { const j = journal; if (f === 'issn') journal = null; const ok = fits(without(picks(), f)); journal = j; return ok; });
  for (const f of one ? [one] : may) {
    names.push(text(f)); $(`f-${f}`).value = '';
    if (f === 'issn') journal = null;
    if (fits(picks())) break;
  }
  if (!fits(picks()) && changed !== 'year' && before) $('f-year').value = year(picks());
  return names.length ? `Removed, because there are no articles together with your choice: ${names.join(' | ')}.` : '';
}

// The choices as countSql() takes them; `bad`: a field with a text that is not in its list
function picks() {
  const p = Object.fromEntries(FIELDS.map((f) => [f, $(`f-${f}`).value.trim()])), bad = [];
  if (p.institution) {
    const hit = listed(lists.institutions, p.institution), id = hit?.id ?? /(?:^|\/|\s)((?:u:)?0[a-z0-9]{8})$/.exec(p.institution)?.[1];
    // "u:" is only for institutions that count with a larger one, all of them in the list
    if (id) { p.institution = hit ? id : id.replace('u:', ''); p.institutionName = hit?.label; } else bad.push('institution');
  }
  if (p.agreement) {
    const id = listed(lists.agreements, p.agreement)?.id ?? (/^[a-z]+\d{4}\w+(\|[a-z]+\d{4}\w+)*$/.test(p.agreement) ? p.agreement : '');
    if (id) p.agreement = id; else bad.push('agreement');
  }
  if (p.issn) {
    const id = /(\d{4}-\d{3}[\dX])$/i.exec(p.issn)?.[1].toUpperCase();
    if (id) { p.journal = p.issn.length > 9 ? p.issn.slice(0, -11) : undefined; p.issn = id; } else bad.push('issn');
  }
  for (const f of ['issn', 'institution', 'agreement']) $(`f-${f}`).setAttribute('aria-invalid', bad.includes(f));
  return { ...p, bad };
}
// OpenAPC has fewer choices: countries with articles there, or an agreement that has a page and
// then its institutions
const compared = (agreement) => agreement.split('|').some((id) => config.openapc_agreements.includes(id));
const notOffered = (p) => (p.show !== 'openapc' ? [] : p.agreement ? ['country'] : ['institution']);
function limits() {
  const openapc = $('f-show').value === 'openapc', { agreement, institution, bad } = picks();
  if (openapc && agreement && !bad.includes('agreement') && !compared(agreement)) $('f-agreement').value = '';
  if (openapc && institution.startsWith('u:')) $('f-institution').value = '';
  const p = picks();
  for (const o of $('f-by').options) o.disabled = !canCountBy(o.value, p);
  if ($('f-by').selectedOptions[0].disabled) $('f-by').value = 'year';
  if (openapc && !config.openapc.includes($('f-country').value)) $('f-country').value = '';
  // (the lists are complete here, see widen())
  for (const f of ['country', 'institution']) { const off = notOffered(p).includes(f); $(`f-${f}`).disabled = off; if (off) $(`f-${f}`).value = ''; }
}
const fields = startFields();
function setSql(sql) { $('sql').value = sql; colour(sql, $('sql-colours')); fields(); origin(); }
const written = () => countSql(picks());
// The line above the query says who wrote it: the boxes, or the reader. The boxes cannot read a
// query, so they are off while it is the reader's own. Nothing typed is lost: `mine` keeps it
let mine = '';
const byReader = () => { const sql = $('sql').value; return !same(sql, written()) && !(behind?.form && same(sql, behind.sql)); };
function origin() {
  const own = byReader(), off = notOffered(picks());
  for (const f of FIELDS) $(`f-${f}`).disabled = own || off.includes(f);
  $('clear').disabled = own;
  const text = own ? 'Your own SQL. The boxes above are off.' : 'Written by the boxes above. Change it here to go further.';
  if ($('origin-text').textContent !== text) $('origin-text').textContent = text; // else read out at every key
  $('use-boxes').hidden = !own;
  $('use-mine').hidden = own || !mine;
}

// ---- Address ------------------------------------------------------------------------

let backTo = null, marked = null; // { column, row }
let behind = null; // the list of articles of a number: { column, row, sql, title, form }, `form`: counted by the form
// Anyone can write a link with a query (#sql=…). It runs by itself only if the reader ran it
// before, which the history remembers (`ran`), or came from a page of this site, such as
// the tutorial. Any other waits for "Run query"
let fromLink = false, first = true;
const site = new URL('../', location.href).href;
function ranBefore(at) {
  const known = !at.has('sql') || location.hash === $('example').hash || (first && document.referrer.startsWith(site));
  first = false;
  return history.state?.ran ?? known;
}
const same = (a, b) => a.trim().replace(/;\s*$/, '') === b.trim().replace(/;\s*$/, '');
function address() {
  const p = picks(), at = new URLSearchParams();
  for (const f of FIELDS) if (p[f] && !p.bad.includes(f)) at.set(f, f === 'country' ? country(p[f])?.dataset.code ?? p[f] : p[f]);
  const point = (x, word) => { at.set(word, x.column); for (const [k, v] of Object.entries(x.row)) at.set(`row.${k}`, v); };
  if (behind?.form && same($('sql').value, behind.sql)) point(behind, 'list');
  else if (!same($('sql').value, countSql(p))) at.set('sql', $('sql').value);
  else if (marked) point(marked, 'mark');
  return `#${at}`;
}
// Links from other pages name the chapter they come from (&back=who&at=countries/DE/) and
// what was typed or chosen there, so that the reader finds it as it was
const CHAPTERS = ['open', 'licences', 'who', 'metadata', 'publishers', 'countries', 'income', 'agreements', 'map', 'journals', 'institutions', 'articles', 'openapc'];
function wayBack(at) {
  if (!CHAPTERS.includes(at.get('back'))) {
    const from = at.size && document.referrer.startsWith(location.origin) && new URL(document.referrer).pathname.replace(/index\.html$/, '');
    if (!from) return null;
    if (from === new URL('../', location.href).pathname) return '../';
    const page = /\/((?:journals|(?:countries|publishers|agreements)(?:\/[A-Za-z-]+)?)\/)$/.exec(from);
    return page ? `../${page[1]}` : null;
  }
  const keep = new URLSearchParams();
  if (/^\d{4}$/.test(at.get('since') ?? '')) keep.set('since', at.get('since'));
  if (/^-?\w{1,12}$/.test(at.get('sort') ?? '')) keep.set('sort', at.get('sort'));
  if (/^(?:25|100)$/.test(at.get('size') ?? '')) keep.set('size', at.get('size'));
  if (/^\d{1,3}$/.test(at.get('page') ?? '')) keep.set('page', at.get('page'));
  for (const [k, n] of [['find', 80], ['pub', 120]]) if (at.get(k)) keep.set(k, at.get(k).slice(0, n));
  const page = /^(?:countries\/(?:[A-Z]{2}\/)?|publishers\/(?:[a-z-]+\/)?|journals\/|agreements\/(?:[a-z-]+\/)?)$/.test(at.get('at') ?? '') ? at.get('at') : ''; // the overview is the start page
  // filters of the Journals page and of the articles of an agreement, and the year of a table
  for (const [k, v] of at) if (/^j\.\w+$/.test(k)) keep.set(k.slice(2), v.slice(0, 120));
  return `../${page}${keep.size ? `?${keep}` : ''}#${at.get('back')}`;
}
const backText = (to) => (/^\.\.\/(?:[?#]|$)/.test(to) ? '← Back to the overview' : to.startsWith('../journals/') ? '← Back to the journals'
  : /^\.\.\/countries\/[A-Z]/.test(to) ? '← Back to the country page' : to.startsWith('../countries/') ? '← Back to all countries'
  : /^\.\.\/publishers\/[a-z]/.test(to) ? '← Back to the publisher page' : to.startsWith('../publishers/') ? '← Back to all publishers'
  : /^\.\.\/agreements\/[a-z]/.test(to) ? '← Back to the agreement page' : '← Back to the agreements');

async function arrive() {
  const at = new URLSearchParams(location.hash.slice(1)), ran = ranBefore(at);
  // the address keeps the way back only on arrival, after that it is in the history
  backTo = (at.has('back') ? null : history.state?.back) ?? wayBack(at);
  const phone = $('phone-back');
  phone.hidden = !backTo;
  if (backTo) { phone.href = backTo; phone.textContent = backText(backTo); }
  const row = Object.fromEntries([...at].filter(([k]) => k.startsWith('row.')).map(([k, v]) => [k.slice(4), v]));
  marked = at.get('mark') ? { column: newName(at.get('mark')), row } : null;
  widen();
  if ([...at.keys()].length) for (const f of FIELDS) {
    const field = $(`f-${f}`), v = at.get(f) ?? '';
    if (f === 'country') field.value = country(v)?.value ?? '';
    else if (field.options) { if ([...field.options].some((o) => o.value === v)) field.value = v; } else field.value = (listed(lists[`${f}s`] ?? [], v) ?? listed(lists[`${f}s`] ?? [], v.replace(/^u:/, '')))?.label ?? v.slice(0, 200);
  }
  if ($('f-issn').value) $('f-issn').value = (await loadJournals()).byIssn.get($('f-issn').value)?.label ?? $('f-issn').value;
  limits();
  notice = '';
  await readJournal();
  narrow();
  behind = at.get('list') ? toList(written(), at.get('list'), row, true) : history.state?.behind ?? null;
  setSql(at.get('sql') ?? (at.get('list') && behind?.sql) ?? written());
  fromLink = !ran;
  history.replaceState({ ...history.state, back: backTo, ran }, '', address());
  lastBy = $('f-by').value;
  if (!$('query-form').getClientRects().length) return; // on a phone there is only the note
  if (fromLink || toLoad() > ASK_FIRST) { stop(); shown = null; state('empty'); $('guide').hidden = true; } else run();
}

// ---- DuckDB -------------------------------------------------------------------------

let engine = null, abort = new AbortController();
const loaded = new Map(); // name of a file -> promise
const ready = new Set();
const start = () => (engine ??= (async () => {
  if (!('DecompressionStream' in window)) throw new Error('Please update your browser to run queries here. The tables below can still be downloaded.');
  const [duckdb, wasm] = await Promise.all([import(local('duckdb.mjs')), fetch(local('duckdb-eh.wasm.gz')).then(async (r) => {
    if (!r.ok) throw new Error(`DuckDB could not be loaded (${r.status}).`);
    return new Response(await unzip(r), { headers: { 'content-type': 'application/wasm' } }).blob();
  })]);
  const worker = new Worker(local('duckdb-browser-eh.worker.js')), url = URL.createObjectURL(wasm);
  const db = new duckdb.AsyncDuckDB(new duckdb.VoidLogger(), worker);
  await db.instantiate(url);
  URL.revokeObjectURL(url);
  const conn = await db.connect();
  // Add-ons come from this site too, never from duckdb.org. Only Parquet is there
  await conn.query(`SET custom_extension_repository = '${local('').replace(/\/$/, '')}'`);
  ready.add('duckdb');
  return { db, conn, worker };
})().catch((e) => { engine = null; throw e; }));
let progress = null; // { done, total } in bytes
const load = (name) => {
  if (!loaded.has(name)) loaded.set(name, (async () => {
    const response = await fetch(base + name, { signal: abort.signal });
    if (!response.ok) throw new Error(`${name} could not be loaded (${response.status}).`);
    const chunks = [];
    for (const reader = response.body.getReader(); ;) {
      const { done, value } = await reader.read();
      if (done) break;
      chunks.push(value);
      if (progress) { progress.done += value.length; card(); }
    }
    await (await start()).db.registerFileBuffer(name, new Uint8Array(await new Blob(chunks).arrayBuffer()));
    ready.add(name);
  })().catch((e) => { loaded.delete(name); throw e; }));
  return loaded.get(name);
};
// The heading of a result: what the form counts, the number whose articles are listed, or
// that the reader wrote the query
function titleOf(sql) {
  const p = picks();
  if (behind && same(sql, behind.sql)) return behind.title;
  if (same(sql, countSql(p))) return about(p).replace(/^(.* by year.*), all years$/, '$1');
  return p.bad.length ? 'Result' : 'Your query';
}
// The files of a query. A complete file also answers a query that needs a smaller one
function needs(sql) {
  const f = filesFor(sql, config.years), names = f.years.map((y) => (ready.has(`articles-${y}.parquet`) ? `articles-${y}.parquet` : `${f.kind}-${y}.parquet`));
  return { ...f, names, files: [...names, ...f.tables.map(tableFile)] };
}
const toLoad = () => needs($('sql').value).files.filter((f) => !ready.has(f)).reduce((s, f) => s + (config.sizes[f] ?? 0), 0) + (ready.has('duckdb') ? 0 : DUCKDB_BYTES);

// ---- Run ----------------------------------------------------------------------------

let turn = 0, shown = null, querying = false;
function state(next) {
  if (!next) return $('result').dataset.state;
  $('title').textContent = ['done', 'old'].includes(next) && shown ? shown.title : titleOf($('sql').value);
  $('result').dataset.state = next;
  $('error').hidden = next !== 'error';
  $('download').disabled = next !== 'done';
  $('rows').inert = next !== 'done';
  if (next === 'busy' || next === 'empty') $('count').textContent = '';
  $('run').textContent = next === 'busy' ? 'Stop' : 'Run query';
  card();
}
// In the middle of the result: what is loading, or that the query waits
function card() {
  const now = state(), p = progress?.total ? progress : null, part = p ? Math.min(1, p.done / p.total) : 1;
  $('wait').hidden = !['empty', 'old', 'busy'].includes(now);
  if ($('wait').hidden) return;
  $('wait-button').textContent = now === 'busy' ? 'Stop' : 'Run query';
  $('wait-bar').hidden = now !== 'busy';
  if (now === 'busy') {
    $('wait-text').textContent = part === 1 ? 'Running the query …' : 'Loading the data …';
    if (part === 1) $('wait-bar').removeAttribute('value'); else $('wait-bar').value = part;
    $('wait-size').textContent = part < 1 ? `${num(p.done / 1e6)} of ${num(p.total / 1e6)} MB` : '';
  } else {
    const size = toLoad();
    $('wait-text').textContent = now === 'old' ? 'The query has changed.' : fromLink ? 'This query comes from a link. Read it before you run or copy it.' : 'The result appears here.';
    $('wait-size').textContent = size ? `Loads ${mb(size)}, once` : '';
  }
}
// DuckDB cannot be interrupted here, so a query that still runs is ended with its worker
function stop() {
  turn++;
  abort.abort(); abort = new AbortController();
  if (querying) { engine?.then((e) => e.worker.terminate()); engine = null; loaded.clear(); ready.clear(); querying = false; shown = null; }
}
async function run() {
  stop();
  const mine = turn, sql = $('sql').value.trim().replace(/;\s*$/, ''), title = titleOf(sql), list = !!behind && same(sql, behind.sql), need = needs(sql), size = toLoad();
  progress = { done: 0, total: size };
  state('busy'); say('');
  try {
    const { conn } = await start();
    if (mine !== turn) return;
    progress.done += DUCKDB_BYTES * (size > 0 && !need.files.some((f) => ready.has(f)));
    await Promise.all(need.files.map(load));
    if (mine !== turn) return;
    progress = null; card();
    querying = true;
    const began = performance.now();
    for (const x of definitions(need, (f) => f, need.names)) await conn.query(x);
    const parts = need.kind === 'articles' ? listParts(sql) : null;
    const all = parts && Number((await conn.query(`SELECT count(*) AS n FROM (\n${parts.body}\n)`)).toArray()[0].n), cut = all > LONG_LIST ? { ...parts, all } : null;
    if (cut) await conn.query(firstRows(cut)); else await conn.query(`CREATE OR REPLACE TEMP TABLE result AS FROM (\n${sql}\n)`);
    const columns = (await conn.query('DESCRIBE result')).toArray().map((r) => ({ name: r.column_name, type: r.column_type }));
    const total = Number((await conn.query('SELECT count(*) AS n FROM result')).toArray()[0].n);
    const next = { sql, title, list, columns, total, cut, sort: null, links: columnsOf(sql) };
    // the number to point out has to be among the rows on screen
    next.rows = await part(next, 0, marked ? Math.min(total, 2000) : ROWS_AT_ONCE);
    if (mine !== turn) return;
    querying = false; shown = next;
    state('done'); show(); pointOut();
    say(`${num((performance.now() - began) / 1000, 1)} seconds`);
  } catch (e) { if (mine === turn) failed(e); }
}
function failed(e) {
  progress = null;
  const text = String(e.message ?? e), addOn = /Extension Autoloading Error[^']*'(\w+)'/.exec(text)?.[1];
  const memory = /out of memory|allocation fail|out of bounds/i.test(text);
  if (memory) { querying = true; stop(); } // the next query starts with a new DuckDB
  querying = false;
  $('error').textContent = addOn ? `This query needs the DuckDB add-on “${addOn}”, which this page does not include. Copy the query and run it in DuckDB, R or Python.`
    : memory ? 'The result is too large for the browser. Narrow it down, or copy the query and run it in DuckDB, R or Python.' : text;
  state('error'); say('The query did not run.'); $('guide').hidden = true;
}
const firstRows = ({ body, order }) => `CREATE OR REPLACE TEMP TABLE result AS FROM (\n${body}\n) ${order} LIMIT ${FIRST_ROWS}`;

const quoted = (name) => `"${name.replaceAll('"', '""')}"`;
async function part({ columns, sort }, from, n = ROWS_AT_ONCE) {
  const text = columns.map((c, i) => `${quoted(c.name)}::VARCHAR AS c${i}`).join(', ');
  const order = sort ? `${quoted(sort.name)} ${sort.up ? 'ASC' : 'DESC'} NULLS LAST, rowid` : 'rowid';
  const rows = await (await start()).conn.query(`SELECT ${text} FROM result ORDER BY ${order} LIMIT ${n} OFFSET ${from}`);
  return rows.toArray().map((r) => columns.map((c, i) => r[`c${i}`]));
}

// ---- Result -------------------------------------------------------------------------

const isNumeric = (c) => /INT|DOUBLE|FLOAT|DECIMAL/.test(c.type) && !/\[\]$/.test(c.type);
function show() {
  const head = document.createElement('tr');
  for (const c of shown.columns) {
    const th = document.createElement('th'), button = document.createElement('button'), known = config.colours[c.name];
    th.scope = 'col'; button.type = 'button';
    if (known) { th.style.setProperty('--part', known.colour); button.title = known.name; }
    button.setAttribute('aria-description', known ? `${known.name}. Sortable` : 'Sortable');
    c.name.split(/(?<=_)/).forEach((x, k) => button.append(...(k ? [document.createElement('wbr')] : []), x));
    button.addEventListener('click', async () => {
      const now = shown, mine = turn;
      if (now.sorting) return;
      now.sort = { name: c.name, up: now.sort?.name === c.name ? !now.sort.up : !isNumeric(c) };
      try {
        // of a list that was cut, the first rows are others in every order
        if (now.cut) {
          now.sorting = querying = true; say('Sorting …');
          await (await start()).conn.query(firstRows({ body: now.cut.body, order: `ORDER BY ${quoted(c.name)} ${now.sort.up ? 'ASC' : 'DESC'} NULLS LAST` }));
        }
        const rows = await part(now, 0);
        if (mine !== turn) return;
        if (now.cut) { now.sorting = querying = false; say(''); }
        if (now !== shown || state() !== 'done') return;
        now.rows = rows; show();
      } catch (e) { if (mine === turn) failed(e); }
    });
    if (shown.sort?.name === c.name) th.setAttribute('aria-sort', shown.sort.up ? 'ascending' : 'descending');
    th.classList.toggle('num', isNumeric(c));
    th.append(button); head.append(th);
  }
  $('rows').tHead.replaceChildren(head);
  $('rows').tBodies[0].replaceChildren(...shown.rows.map(tableRow));
  const many = (n) => `${num(n)} ${shown.list ? 'article' : 'row'}${n === 1 ? '' : 's'}`;
  $('count').textContent = shown.cut ? `${many(shown.cut.all)}, the first ${num(shown.total)} listed` : many(shown.total);
  $('download').textContent = shown.cut ? `Download first ${num(shown.total)}` : 'Download CSV';
  $('none').hidden = shown.total > 0;
  $('none').textContent = shown.title === 'Your query' ? 'The query has no rows.' : 'No articles for these choices.';
  resultPane.scrollTo(0, 0);
  guide();
  near.disconnect(); near.observe($('more'));
}
// Shares in percent as on the pages, with half to even as pct() in R. The exact value is in the
// tooltip and in the CSV file
const percent = (v) => { const x = 100 * v, f = Math.floor(x); return `${+(x - f).toFixed(9) === 0.5 ? f + (f % 2) : Math.round(x)}%`; };
function tableRow(values) {
  const tr = document.createElement('tr'), row = Object.fromEntries(shown.columns.map((c, i) => [c.name, values[i]]));
  shown.columns.forEach((c, i) => {
    const td = document.createElement('td'), v = values[i], numeric = isNumeric(c);
    if (numeric) td.className = 'num'; else if (/^(issn_l|institution_id)$/.test(c.name)) td.className = 'id';
    const share = numeric && /^share_/.test(c.name) && v >= 0 && v <= 1 && v !== null;
    if (share) td.title = v;
    const text = v === null ? '–' : share ? percent(v) : numeric && !/year/i.test(c.name) ? num(Number(v), 4) : c.type.endsWith('[]') ? v.replace(/^\[|\]$/g, '') : v;
    if (numeric && Number(v) > 0 && shown.links?.cols.some((x) => x.name === c.name && x.count)) {
      const button = document.createElement('button');
      button.type = 'button'; button.textContent = text;
      button.setAttribute('aria-label', `${text}, list these articles`);
      button.addEventListener('click', () => list(row, c.name));
      td.append(button);
    } else if (/^doi$/i.test(c.name) && v) {
      const a = document.createElement('a');
      a.href = `https://doi.org/${encodeURI(v)}`; a.textContent = v; td.append(a);
    } else td.textContent = text;
    tr.append(td);
  });
  return tr;
}
// The articles of a number. `row` holds texts, an empty one stands for a missing value
function toList(sql, column, row, form) {
  const query = listSql(sql, Object.fromEntries((columnsOf(sql)?.cols ?? []).filter((x) => x.key).map((x) => [x.name, row[x.name] || null])), column);
  return query && { column, row, sql: query, form,
    // of a query the reader wrote only the row is known, not its filters
    title: form ? aboutNumber(column, row, config.colours, picks()) : `Your query: ${[column, ...Object.values(row)].filter(Boolean).join(', ')}` };
}
// A number was selected: its articles. The way back points out the number
function list(row, column) {
  const form = same(shown.sql, written()), at = Object.fromEntries(shown.links.cols.filter((x) => x.key).map((x) => [x.name, row[x.name] ?? '']));
  behind = null; marked = { column, row: at };
  if (form) history.replaceState(history.state, '', address());
  behind = toList(shown.sql, column, at, form);
  setSql(behind.sql);
  history.pushState({ back: backTo, ran: true, list: true, behind }, '', address());
  marked = null;
  run();
}
function pointOut() {
  if (!marked) return;
  const at = (name) => shown.columns.findIndex((c) => c.name === name);
  const r = shown.rows.findIndex((v) => Object.entries(marked.row).every(([k, x]) => at(k) < 0 || (v[at(k)] ?? '') === x));
  const tr = $('rows').tBodies[0].rows[r], td = tr?.cells[at(marked.column)];
  if (!td) return;
  tr.classList.add('marked'); td.classList.add('marked');
  // scroll only the table, not the page
  const box = resultPane.getBoundingClientRect(), cell = td.getBoundingClientRect();
  resultPane.scrollTop += cell.top - box.top - resultPane.clientHeight / 2;
  if (cell.right > box.right) resultPane.scrollLeft += cell.right - box.right + 12;
}
// The line above a result: the ways back, to the numbers and to the page the reader came
// from, and that numbers lead to articles
function guide() {
  const line = $('guide'), link = (text, href, click) => { const a = document.createElement('a'); a.textContent = text; a.href = href; if (click) a.addEventListener('click', (e) => { e.preventDefault(); click(); }); return a; };
  const own = !same(shown.sql, written()), articles = shown.columns.some((c) => c.name === 'doi');
  line.replaceChildren();
  if (notice) { const b = document.createElement('span'); b.className = 'oa-notice-line'; b.setAttribute('role', 'status'); b.textContent = notice; line.append(b); }
  if (own && shown.list) line.append(link('← Back to the numbers', '#', () => { if (history.state?.list) return history.back(); marked = shown.list && behind.form ? { column: behind.column, row: behind.row } : null; setSql(written()); go(); }));
  if (backTo) line.append(link(backText(backTo), backTo));
  if (shown.total && shown.links?.cols.some((x) => x.count)) line.append('Select a number to list its articles.');
  else if (own && !articles && shown.columns.some(isNumeric)) line.append('Numbers lead to their articles if the query counts with count(*) and GROUP BY, without subqueries.');
  if (shown.cut) line.append('For all rows, copy the query and run it in DuckDB, R or Python.');
  line.hidden = !line.childNodes.length;
}
const near = new IntersectionObserver(async (seen) => {
  const now = shown;
  if (!seen.some((x) => x.isIntersecting) || !now || now.more || now.sorting || state() !== 'done' || now.rows.length >= now.total) return;
  now.more = true;
  const { sort } = now, rows = await part(now, now.rows.length);
  now.more = false;
  if (now !== shown || now.sorting || sort !== now.sort || state() !== 'done') return;
  now.rows.push(...rows); $('rows').tBodies[0].append(...rows.map(tableRow));
  near.disconnect(); near.observe($('more'));
}, { root: resultPane, rootMargin: '0px 0px 1200px 0px' });

async function download() {
  const { db, conn } = await start();
  await conn.query("COPY result TO 'result.csv' (HEADER)");
  const a = document.createElement('a');
  a.href = URL.createObjectURL(new Blob([await db.copyFileToBuffer('result.csv')], { type: 'text/csv' }));
  a.download = `hoad-${config.date}.csv`; a.click();
  await db.dropFile('result.csv');
  setTimeout(() => URL.revokeObjectURL(a.href), 1000);
}

// ---- Wiring -------------------------------------------------------------------------

let lastBy = 'publisher';
window.viewerStarted = true; // else the page says that the form could not be loaded
function go() { fromLink = false; history.pushState({ back: backTo, ran: true }, '', address()); run(); }
let turns = 0;
async function changed(field) {
  const mine = ++turns;
  marked = null;
  widen();
  limits();
  // a count by year needs all years, the others start with the last complete one
  const by = $('f-by').value;
  if (by !== lastBy) { if (by === 'year') $('f-year').value = ''; else if (lastBy === 'year' && !$('f-year').value) $('f-year').value = String(config.y1); }
  lastBy = by;
  await readJournal();
  if (mine !== turns) return; // another choice meanwhile
  notice = settle(field);
  narrow();
  const { bad } = picks();
  if (bad.length) { stop(); state(shown ? 'old' : 'empty'); say(`Choose ${{ issn: 'a journal', institution: 'an institution', agreement: 'an agreement' }[bad[0]]} from the list, or type its ${{ issn: 'ISSN', institution: 'ROR ID', agreement: 'ID' }[bad[0]]}.`); return; }
  setSql(written());
  go();
}
$('query-form').addEventListener('change', (e) => { if (e.target.id !== 'sql') changed(e.target.id.replace('f-', '')); });
$('clear').addEventListener('click', () => { for (const f of FILTERS) $(`f-${f}`).value = ''; changed('clear'); $('f-publisher').focus(); });
$('query-form').addEventListener('submit', (e) => { e.preventDefault(); if (state() === 'busy') halt(); else go(); });
$('wait-button').addEventListener('click', () => (state() === 'busy' ? halt() : go()));
function halt() { stop(); progress = null; state(shown ? 'old' : 'empty'); say('Stopped.'); }
$('sql').addEventListener('input', () => {
  colour($('sql').value, $('sql-colours'));
  origin();
  if (shown && ['done', 'old'].includes(state())) { const now = same($('sql').value, shown.sql); state(now ? 'done' : 'old'); say(''); }
});
$('sql').addEventListener('keydown', (e) => { if (e.key === 'Enter' && (e.ctrlKey || e.metaKey)) { e.preventDefault(); go(); } });
$('use-boxes').addEventListener('click', () => { mine = $('sql').value; setSql(written()); changed('boxes'); $('f-by').focus(); });
$('use-mine').addEventListener('click', () => { setSql(mine); go(); $('sql').focus(); });
$('download').addEventListener('click', download);
$('example').addEventListener('click', () => scrollTo(0, 0)); // the example in "Fields" runs at the top
// 17,000 journals: the list under the field has only those that fit what was typed and
// the publisher and agreement
$('f-issn').addEventListener('focus', () => { loadJournals(); if ($('f-agreement').value) loadAgreed(); });
$('f-issn').addEventListener('input', async () => {
  const text = $('f-issn').value.trim().toLowerCase(), words = text.split(/\s+/);
  const p = picks(), sets = p.agreement ? (await loadAgreed(), p.agreement.split('|').map((id) => agreedNow?.get(id)).filter(Boolean)) : [];
  const hits = text.length < 2 ? [] : (await loadJournals()).all.filter((x) => words.every((w) => x.hay.includes(w)) && (!p.publisher || x.publisher === p.publisher) && (!sets.length || sets.some((s) => s.has(x.k))));
  if (text !== $('f-issn').value.trim().toLowerCase()) return;
  hits.sort((a, b) => b.name.toLowerCase().startsWith(text) - a.name.toLowerCase().startsWith(text) || a.name.length - b.name.length);
  $('issn-list').replaceChildren(...hits.slice(0, 40).map((x) => new Option(x.label)));
});
for (const b of document.querySelectorAll('[data-copy]')) b.addEventListener('click', async () => {
  const sql = $('sql').value.trim(), f = filesFor(sql, config.years);
  let text = 'Copied';
  try { await navigator.clipboard.writeText(snippets[b.dataset.copy](definitions(f, (x) => base + x), sql)); } catch { text = 'Copy failed'; }
  $('copy-tip').textContent = text;
  setTimeout(() => { $('copy-tip').textContent = ''; }, 2000);
});
addEventListener('popstate', arrive);
// The address holds the query, so the chapter menu scrolls without changing it
document.addEventListener('click', (e) => {
  const link = e.target.closest?.('.oa-pagenav a');
  if (!link || e.ctrlKey || e.metaKey || e.shiftKey) return;
  e.preventDefault();
  if (link.hash === '#top') scrollTo(0, 0); else document.getElementById(link.hash.slice(1)).scrollIntoView();
});
Promise.all(['lists', 'choices'].map((f) => fetch(`${base}${f}.json`).then((r) => r.json()).catch(() => null))).then(([x, c]) => {
  if (x) lists = x;
  if (x && c) choices = startChoices(c, x);
}).finally(() => { $('run').disabled = $('wait-button').disabled = false; arrive(); });
