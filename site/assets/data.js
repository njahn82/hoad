// Query form of the data viewer. DuckDB runs in the reader's browser; it is
// loaded on the first run only.
import { addCharts, behindName, isBehind, isIssn, questions, rorId, snippets } from './data-questions.js';
import { colour } from './sql-colours.js';

// DuckDB and its Parquet reader are served with this site, see duckdb/README.md
const local = (file) => new URL(`duckdb/${file}`, import.meta.url).href;
const DUCKDB = { module: local('duckdb.mjs'), worker: local('duckdb-browser-eh.worker.js'), wasm: local('duckdb-eh.wasm.gz'), mb: 7 };
const WHOLE_FILE_MB = 50; // larger files are read in pieces instead
const ROWS_AT_ONCE = 200; // more follow while scrolling

const $ = (id) => document.getElementById(id);
const config = JSON.parse($('query-config').textContent);
const urls = { release: config.release, y0: config.y0, y1: config.year, figures: new URL('../figures/', location.href).href };
addCharts(config.charts);
const num = (x, digits = 0) => x.toLocaleString('en-US', { maximumFractionDigits: digits });
const megabytes = (bytes) => (bytes < 1e5 ? 'less than 0.1 MB' : `about ${num(bytes / 1e6, 1)} MB`);

// ---- Question and fields ------------------------------------------------------

const current = () => questions.find((x) => x.id === $('question').value);
const countryOf = (code) => [...$('f-country').options].find((o) => o.value === code)?.textContent ?? code;
const optionOf = (list, text) => list.find((x) => x.label === text.trim() || x.id === text.trim());

function picks() {
  const country = $('f-country');
  return {
    publisher: $('f-publisher').value,
    all_publisher: $('f-all_publisher').value,
    country: country.value,
    country_name: country.selectedOptions[0]?.textContent ?? '',
    page_country: $('f-page_country').value,
    ror: rorId($('f-ror').value) || undefined,
    agreement: optionOf(config.agreements, $('f-agreement').value)?.id,
    issn: isIssn($('f-issn').value.trim().toUpperCase()) ? $('f-issn').value.trim().toUpperCase() : undefined,
    page_publisher: $('f-page_publisher').value,
    page_publisher_name: $('f-page_publisher').selectedOptions[0]?.textContent ?? '',
    page_agreement: $('f-page_agreement').value,
    page_agreement_name: $('f-page_agreement').selectedOptions[0]?.textContent ?? '',
    year: Number($('f-year').value),
    compare: $('f-compare').value,
    behind,
    country_of: countryOf,
  };
}

// Where a link from the overview came from (&back=open), with the start year,
// search and order of its table, for the way back
let backTo = null;
let marked = null; // the number to point out: { column, row: { column: value } }
let behind = null; // the number whose articles are listed: { part, year, publisher, country, issn, ror, type, from }

// true if the choices made a query
function showQuestion({ write = true } = {}) {
  const x = current();
  $('question').querySelector('[value=behind]').hidden = x.id !== 'behind';
  for (const el of document.querySelectorAll('[data-field]')) el.hidden = !x.fields.includes(el.dataset.field);
  if (!write) return false;
  const p = picks();
  const bad = x.fields.includes('agreement') && !p.agreement;
  $('f-agreement').setAttribute('aria-invalid', bad);
  $('agreement-hint').hidden = !bad;
  const noIssn = x.fields.includes('issn') && !p.issn;
  $('f-issn').setAttribute('aria-invalid', noIssn);
  $('issn-hint').hidden = !noIssn;
  const noRor = x.fields.includes('ror') && !p.ror;
  $('f-ror').setAttribute('aria-invalid', noRor);
  $('ror-hint').hidden = !noRor;
  if (bad || noIssn || noRor) return false;
  $('sql').value = x.sql(p, urls);
  const query = new URLSearchParams({ question: x.id });
  for (const f of x.fields) if (p[f]) query.set(f, p[f]);
  if (x.id === 'behind') for (const [k, v] of Object.entries(behind)) if (v) query.set(k, v);
  const address = '#' + query; // without the mark, so it names the result
  history.replaceState(null, '', address + (marked ? markLink(marked) : ''));
  // Numbers we already have: those of the charts, or of an earlier query
  const known = earlier.get(address) ?? (x.chart && { ...x.chart, total: x.chart.rows.length, chart: true });
  if (known) {
    present({ ...known, sql: $('sql').value, from: address, behind: x.behind });
    say(known.chart ? 'As shown in the chart' : '');
  } else guide();
  here = address;
  note();
  return true;
}
let here = '';

// A mark is part of the link: &mark=share_open&row.publisher=Elsevier
const markLink = ({ column, row }) => '&' + new URLSearchParams({ mark: column, ...Object.fromEntries(Object.entries(row).map(([k, v]) => [`row.${k}`, v])) });
const markIn = (query) => (query.get('mark')
  ? { column: query.get('mark'), row: Object.fromEntries([...query].filter(([k]) => k.startsWith('row.')).map(([k, v]) => [k.slice(4), v])) }
  : null);
function pointOut({ columns, rows }) {
  if (!marked) return;
  const at = (name) => columns.findIndex((c) => c.name === name);
  const r = rows.findIndex((values) => Object.entries(marked.row).every(([k, v]) => at(k) >= 0 && values[at(k)] === v));
  const tr = $('rows').tBodies[0].rows[r];
  const td = tr?.cells[at(marked.column)];
  if (!td) return;
  tr.classList.add('marked');
  td.classList.add('marked');
  // scroll only the table, not the page
  const pane = document.querySelector('.oa-pane-body');
  pane.scrollTop += tr.getBoundingClientRect().top - pane.getBoundingClientRect().top - pane.clientHeight / 2;
}

// Downloads needed for the query as it stands, without those already loaded
const toLoad = () => filesIn($('sql').value).filter((u) => !loaded.has(u))
  .reduce((s, u) => s + (config.sizes[u.replace(urls.release, '').replace(urls.figures, 'figures/')] ?? 0), 0) + (engine ? 0 : DUCKDB.mb * 1e6);
function note() {
  colour($('sql').value, $('sql-colours'));
  const size = toLoad();
  // The table on screen no longer belongs to the query
  const same = $('sql').value === shownSql;
  if (state() === 'done' && !same) state('old');
  else if (state() === 'old' && same) { state('done'); say(''); }
  $('size').textContent = size ? `Downloads ${megabytes(size)}` : 'No download needed';
  card();
}

// The card in the middle of the result: what is loading and how far it is, or that
// the query waits for Run query
let progress = null; // { done, total } in bytes; total 0: nothing left to load
function card() {
  const now = state(), size = toLoad();
  $('wait').hidden = !['empty', 'old', 'busy'].includes(now);
  $('wait-button').textContent = now === 'busy' ? 'Stop' : 'Run query';
  $('wait-bar').hidden = now !== 'busy';
  if (now === 'busy') {
    const p = progress?.total ? progress : null, part = p ? Math.min(1, p.done / p.total) : 1;
    $('wait-text').textContent = part === 1 ? 'Running the query …' : ['behind', 'articles'].includes(current().id) ? 'Loading the articles …' : 'Loading the data …';
    if (part === 1) $('wait-bar').removeAttribute('value'); else $('wait-bar').value = part;
    $('wait-size').textContent = p && part < 1 ? `${num(p.done / 1e6)} of ${num(p.total / 1e6)} MB` : '';
  } else {
    $('wait-text').textContent = now === 'old' ? 'The query has changed.' : 'The result appears here.';
    $('wait-size').textContent = size ? `Downloads ${megabytes(size)}` : '';
  }
}

function fromLink() {
  const query = new URLSearchParams(location.hash.slice(1));
  const b = Object.fromEntries(['part', 'year', 'publisher', 'country', 'issn', 'ror', 'type', 'from'].map((k) => [k, query.get(k) ?? '']));
  if (!b.from.startsWith('#question=')) b.from = ''; // only links within this page
  behind = isBehind(b) ? b : null;
  if (BACK.includes(query.get('back'))) {
    const keep = new URLSearchParams();
    if (/^\d{4}$/.test(query.get('since') ?? '')) keep.set('since', query.get('since'));
    if (query.get('find')) keep.set('find', query.get('find').slice(0, 80));
    if (query.get('sort') === 'change') keep.set('sort', 'change');
    if (/^\d{1,3}$/.test(query.get('page') ?? '')) keep.set('page', query.get('page'));
    if (query.get('pub')) keep.set('pub', query.get('pub').slice(0, 120));
    if (['income', 'countries'].includes(query.get('tab'))) keep.set('tab', query.get('tab'));
    if (query.get('wfind')) keep.set('wfind', query.get('wfind').slice(0, 80));
    // &at=countries/DE/ for a page other than the overview
    const at = /^(?:countries\/(?:[A-Z]{2}\/)?|publishers\/(?:[a-z-]+\/)?|journals\/|agreements\/(?:[a-z-]+\/)?)$/.test(query.get('at') ?? '') ? query.get('at') : 'overview/';
    // the Journals page gets its choices back as they were: j.pub, j.year, …
    if (at === 'journals/') for (const [k, v] of query) if (/^j\.\w+$/.test(k)) keep.set(k.slice(2), v.slice(0, 120));
    backTo = `../${at}${keep.size ? '?' + keep : ''}#${query.get('back')}`;
  }
  const clicked = query.has('back'); // from a link on another page; the address loses it below
  marked = markIn(query);
  if (query.get('question') === 'behind' && !behind) query.delete('question');
  if (questions.some((x) => x.id === query.get('question'))) $('question').value = query.get('question');
  if (isIssn(query.get('issn') ?? '')) $('f-issn').value = query.get('issn');
  if (rorId(query.get('ror') ?? '')) $('f-ror').value = query.get('ror');
  for (const f of ['publisher', 'all_publisher', 'country', 'page_country', 'page_publisher', 'page_agreement', 'year', 'compare']) {
    const v = query.get(f);
    if (v && [...$('f-' + f).options].some((o) => o.value === v)) $('f-' + f).value = v;
  }
  const agreement = config.agreements.find((x) => x.id === query.get('agreement'));
  if (agreement) $('f-agreement').value = agreement.label;
  return showQuestion() && clicked;
}

// ---- DuckDB ---------------------------------------------------------------------

let engine = null; // { db, conn, worker }
const loaded = new Map(); // address -> name of the file inside DuckDB

// DuckDB is stored compressed, because not every host compresses a 36 MB file.
// Checks the first bytes, as some servers unpack .gz files on the way.
async function unpack(url) {
  const response = await fetch(url);
  if (!response.ok) throw new Error(`DuckDB could not be loaded (${response.status}).`);
  const file = await response.blob();
  const [a, b] = new Uint8Array(await file.slice(0, 2).arrayBuffer());
  const plainFile = a === 0x1f && b === 0x8b ? file.stream().pipeThrough(new DecompressionStream('gzip')) : file.stream();
  return new Response(plainFile, { headers: { 'content-type': 'application/wasm' } }).blob();
}

async function start() {
  if (engine) return engine;
  say('Loading DuckDB …');
  if (!('DecompressionStream' in window)) throw new Error('Please update your browser to run queries here. The tables below can still be downloaded.');
  const [duckdb, wasm] = await Promise.all([import(DUCKDB.module), unpack(DUCKDB.wasm)]);
  const address = URL.createObjectURL(wasm);
  const worker = new Worker(DUCKDB.worker);
  const db = new duckdb.AsyncDuckDB(new duckdb.VoidLogger(), worker);
  await db.instantiate(address);
  URL.revokeObjectURL(address);
  const conn = await db.connect();
  // Add-ons come from this site too, never from duckdb.org. Only Parquet is there.
  await conn.query(`SET custom_extension_repository = '${local('').replace(/\/$/, '')}'`);
  engine = { db, worker, conn };
  if (progress) progress.done += DUCKDB.mb * 1e6;
  return engine;
}

// hf:// addresses do not work in the browser; https ones work everywhere
const plain = (sql) => sql.replace(/hf:\/\/datasets\/([^/']+\/[^/@']+)(?:@([^/']+))?\//g, (_, repo, rev) => `https://huggingface.co/datasets/${repo}/resolve/${rev ?? 'main'}/`);
const filesIn = (sql) => [...new Set([...plain(sql).matchAll(/'(https?:\/\/[^'*\s]+\.(?:parquet|csv))'/g)].map((m) => m[1]))];

// Whole files are several times faster here than reading them in pieces
async function load(url, signal) {
  if (loaded.has(url)) return;
  const file = url.split('/').pop();
  say(`Loading ${file} …`);
  const response = await fetch(url, { signal });
  if (!response.ok) throw new Error(`${file} could not be loaded (${response.status}).`);
  if (Number(response.headers.get('content-length')) > WHOLE_FILE_MB * 1e6) {
    await response.body?.cancel();
    say(`${file} is large and is read in pieces. This can take a while …`);
    return;
  }
  const chunks = [];
  const mine = progress;
  for (const reader = response.body.getReader(); ;) {
    const { done, value } = await reader.read();
    if (done) break;
    chunks.push(value);
    mine.done += value.length;
    if (mine === progress) card();
  }
  const name = `f${loaded.size}_${file}`;
  await engine.db.registerFileBuffer(name, new Uint8Array(await new Blob(chunks).arrayBuffer()));
  loaded.set(url, name);
}

// ---- Run ------------------------------------------------------------------------

let running = null; // { stop, ended }
let shownSql = ''; // the query that produced the table on screen
let shown = null; // its result: { columns, rows so far, total, table in DuckDB, sort, from, behind }
const earlier = new Map(); // complete results by address, for the way back
// empty, busy, done, old (query changed since) or error; the styles follow it
function state(next) {
  if (!next) return $('result').dataset.state;
  $('result').dataset.state = next;
  $('error').hidden = next !== 'error';
  $('download').disabled = next !== 'done';
  $('rows').inert = next !== 'done';
  if (next === 'done') watch();
  if (next === 'old') say('Query changed. Run it to update.');
  if (next === 'empty' || next === 'error') $('count').textContent = '';
  card();
}
// Both panes fit the window; scroll only if they are partly outside it
function reveal() {
  const box = $('result').getBoundingClientRect();
  if (box.top >= 0 && box.bottom <= innerHeight) return;
  $('result').scrollIntoView({ block: box.height > innerHeight ? 'start' : 'nearest', behavior: matchMedia('(prefers-reduced-motion: reduce)').matches ? 'auto' : 'smooth' });
}
const say = (text) => { $('status').textContent = text; };

async function run() {
  if (running) return running.stop();
  const abort = new AbortController();
  let end;
  const stopped = new Promise((_, reject) => {
    running = { stop: () => { abort.abort(); reject(new DOMException('', 'AbortError')); }, ended: new Promise((resolve) => { end = resolve; }) };
  });
  progress = { done: 0, total: toLoad() };
  $('run').textContent = 'Stop';
  state('busy');
  $('count').textContent = '';
  reveal();
  const ran = $('sql').value;
  const x = current();
  const asked = { sql: ran, from: here, behind: ran === x.sql(picks(), urls) ? x.behind : null };
  const began = performance.now();
  try {
    const result = { ...(await Promise.race([query(abort.signal), stopped])), ...asked };
    present(result);
    if (asked.behind && complete(result)) earlier.set(asked.from, result);
    const seconds = (performance.now() - began) / 1000;
    say(seconds < 0.1 ? 'Done.' : `Done in ${num(seconds, 1)} seconds.`);
  } catch (e) {
    if (e.name === 'AbortError') {
      // DuckDB cannot be interrupted here, so it starts afresh next time
      engine?.worker.terminate();
      engine = null;
      loaded.clear();
      if (state() === 'busy') {
        // Bring back the numbers that were there, if they belong to this query
        if (shown?.sql === $('sql').value && complete(shown)) present(shown);
        else { state('empty'); guide(); }
        say('Stopped.');
      }
    } else {
      say('The query did not run.');
      const text = String(e.message ?? e);
      const addOn = /Extension Autoloading Error[^']*'(\w+)'/.exec(text)?.[1];
      $('error').textContent = addOn
        ? `This query needs the DuckDB add-on “${addOn}”, which this page does not include. Copy the query and run it in DuckDB, R or Python.`
        : text;
      state('error');
      guide();
    }
  }
  running = null;
  $('run').textContent = 'Run query';
  note();
  end();
}

// Another question was chosen: stop what is running, then start the new one if it
// was clicked, or if it needs nothing from outside this site. Everything else waits
// for Run query, as it loads data from Hugging Face. On a phone the form is hidden.
let turns = 0;
async function next(clicked) {
  const turn = ++turns;
  while (running) { const { stop, ended } = running; stop(); await ended; }
  if (turn !== turns || state() === 'done' || !$('query-form').getClientRects().length) return;
  if (clicked || filesIn($('sql').value).every((u) => u.startsWith(urls.figures) || loaded.has(u))) run();
}

async function query(signal) {
  let sql = plain($('sql').value).trim().replace(/;\s*$/, '');
  const { conn } = await start();
  if (signal.aborted) return;
  for (const url of filesIn(sql)) {
    await load(url, signal);
    if (signal.aborted) return;
    if (loaded.has(url)) sql = sql.replaceAll(`'${url}'`, `'${loaded.get(url)}'`);
  }
  say('Running …');
  await conn.query(`CREATE OR REPLACE TEMP TABLE result AS FROM (\n${sql}\n)`);
  const columns = (await conn.query('DESCRIBE result')).toArray().map((r) => ({ name: r.column_name, type: r.column_type }));
  const total = Number((await conn.query('SELECT count(*) AS n FROM result')).toArray()[0].n);
  return { columns, rows: await part({ columns, table: 'result' }, 0), total, table: 'result' };
}

// The whole result stays in DuckDB; the table gets it in parts
const quoted = (name) => `"${name.replaceAll('"', '""')}"`;
async function part({ columns, table }, from) {
  const text = columns.map((c, i) => `${quoted(c.name)}::VARCHAR AS c${i}`).join(', ');
  const rows = await engine.conn.query(`SELECT ${text} FROM ${table} WHERE rowid >= ${from} AND rowid < ${from + ROWS_AT_ONCE} ORDER BY rowid`);
  return rows.toArray().map((r) => columns.map((c, i) => r[`c${i}`]));
}
const complete = (result) => result.rows.length === result.total;

let working = false; // loading a part or sorting
async function more() {
  const result = shown;
  if (working || !result || complete(result) || !engine || !['done', 'old'].includes(state())) return;
  working = true;
  try {
    const rows = await part(result, result.rows.length);
    // meanwhile another query may have started
    if (shown !== result || !['done', 'old'].includes(state())) return;
    result.rows.push(...rows);
    $('rows').tBodies[0].append(...rows.map((r) => tableRow(result, r)));
  } finally { working = false; }
  watch();
}
// Calls more() when the end of the table comes near
const near = new IntersectionObserver((seen) => { if (seen.some((x) => x.isIntersecting)) more(); }, { root: document.querySelector('.oa-pane-body'), rootMargin: '0px 0px 1200px 0px' });
function watch() { near.disconnect(); near.observe($('more')); }

// Sorts the whole result, not only the rows on screen
const collator = new Intl.Collator('en', { numeric: true, sensitivity: 'base' });
async function sortBy(button) {
  const result = shown;
  if (working || state() !== 'done') return;
  const th = button.closest('th');
  const i = th.cellIndex;
  const { name } = result.columns[i];
  const direction = th.getAttribute('aria-sort') === 'ascending' ? 'descending' : 'ascending';
  const body = $('rows').tBodies[0];
  if (complete(result)) {
    const turn = direction === 'ascending' ? 1 : -1;
    const compare = isNumeric(result.columns[i]) ? (a, b) => a - b : collator.compare;
    const order = result.rows.map((r, k) => k).sort((a, b) => {
      const [x, y] = [result.rows[a][i], result.rows[b][i]];
      return x === null || y === null ? (x === null) - (y === null) : turn * compare(x, y);
    });
    const trs = [...body.rows];
    result.rows = order.map((k) => result.rows[k]);
    body.append(...order.map((k) => trs[k]));
  } else {
    working = true;
    say('Sorting …');
    try {
      await engine.conn.query(`CREATE OR REPLACE TEMP TABLE sorted AS SELECT * FROM result ORDER BY ${quoted(name)} ${direction === 'ascending' ? 'ASC' : 'DESC'} NULLS LAST`);
      const rows = await part({ columns: result.columns, table: 'sorted' }, 0);
      if (shown !== result || state() !== 'done') return;
      Object.assign(result, { table: 'sorted', rows });
      body.replaceChildren(...rows.map((r) => tableRow(result, r)));
    } finally { working = false; }
  }
  result.sort = { i, direction };
  markSort(result);
  document.querySelector('.oa-pane-body').scrollTop = 0;
  say(`Sorted by ${name}, ${direction}.`);
  watch();
}
function markSort({ sort }) {
  [...$('rows').tHead.rows[0].cells].forEach((th, i) => {
    if (sort?.i === i) th.setAttribute('aria-sort', sort.direction); else th.removeAttribute('aria-sort');
  });
}

function present(result) {
  shown = result;
  shownSql = result.sql;
  show(result);
  state('done');
  guide();
}

// Where the charts are on the overview
const CHAPTER = { 'chart-open': 'open', 'chart-licences': 'licences', 'chart-publishers': 'open', 'chart-countries': 'who', 'chart-metadata': 'metadata' };
const BACK = [...new Set([...Object.values(CHAPTER), 'publishers', 'countries', 'agreements', 'map', 'journals', 'institutions', 'articles', 'openapc'])];

// The line above a result: how to get to the articles, and back
function guide() {
  const x = current();
  const line = $('guide');
  line.replaceChildren();
  if (x.id === 'behind') {
    const back = document.createElement('a');
    back.href = behind.from || '#question=chart-open';
    back.textContent = '← Back to the numbers';
    line.append(back, behindName(behind, countryOf));
  } else if (shown && shown.sql === $('sql').value) {
    // the way back also for results without numbers that lead to articles
    if (shown.behind && x.chart && !(backTo && !backTo.startsWith('../overview/'))) {
      const back = document.createElement('a');
      back.href = `../overview/#${CHAPTER[x.id]}`;
      back.textContent = '← Back to the chart';
      line.append(back);
    } else if (backTo) {
      const back = document.createElement('a');
      back.href = backTo;
      back.textContent = backTo.startsWith('../overview/') ? '← Back to the overview' : '← Back to the country page';
      if (backTo.startsWith('../journals/')) back.textContent = '← Back to the journals';
      if (backTo.startsWith('../countries/#') || backTo.startsWith('../countries/?')) back.textContent = '← Back to all countries';
      if (backTo.startsWith('../publishers/')) back.textContent = /^\.\.\/publishers\/[a-z]/.test(backTo) ? '← Back to the publisher page' : '← Back to all publishers';
      if (backTo.startsWith('../agreements/')) back.textContent = /^\.\.\/agreements\/[a-z]/.test(backTo) ? '← Back to the agreement page' : '← Back to the agreements';
      line.append(back);
    }
    if (shown.behind) line.append('Select a number to list its articles.');
  }
  line.hidden = !line.childNodes.length || (['empty', 'error'].includes(state()) && x.id !== 'behind');
}

// A number was selected: write the query for its articles and run it. Lists by
// country need two article files of 30 to 45 MB; the card shows the progress.
function list(target, mark) {
  const from = shown.from + markLink(mark);
  history.replaceState(null, '', from); // the way back points out this number
  history.pushState(null, '', '#' + new URLSearchParams({ question: 'behind', ...target, from }));
  fromLink();
  next(true);
}

const isNumeric = (c) => /INT|DOUBLE|FLOAT|DECIMAL/.test(c.type);

function show(result) {
  const { columns, rows, total } = result;
  const head = document.createElement('tr');
  columns.forEach((c) => {
    const th = document.createElement('th');
    th.scope = 'col';
    // long names may break after an underscore
    const button = document.createElement('button');
    button.type = 'button';
    const part = config.colours[c.name];
    if (part) { th.style.setProperty('--part', part.colour); button.title = part.name; }
    button.setAttribute('aria-description', part ? `${part.name}. Sortable` : 'Sortable');
    c.name.split(/(?<=_)/).forEach((part, k) => button.append(...(k ? [document.createElement('wbr')] : []), part));
    button.addEventListener('click', () => sortBy(button));
    th.append(button);
    th.classList.toggle('num', isNumeric(c));
    head.append(th);
  });
  $('rows').tHead.replaceChildren(head);
  $('rows').tBodies[0].replaceChildren(...rows.map((r) => tableRow(result, r)));
  markSort(result);
  $('count').textContent = `${num(total)} ${total === 1 ? 'row' : 'rows'}, ${columns.length} ${columns.length === 1 ? 'column' : 'columns'}`;
  $('result').querySelector('.oa-pane-body').scrollTo(0, 0);
  pointOut(result);
}

function tableRow({ columns, behind: open }, values) {
  const row = Object.fromEntries(columns.map((c, i) => [c.name, values[i]]));
  const tr = document.createElement('tr');
  columns.forEach((c, i) => {
    const td = document.createElement('td');
    const value = values[i];
    const to = open?.(row, c.name, config.year);
    if (value === null) td.textContent = '–';
    else if (isNumeric(c)) {
      td.className = 'num';
      const text = /year/i.test(c.name) ? value : num(Number(value), 4);
      if (to) {
        const button = document.createElement('button');
        button.type = 'button';
        button.textContent = text;
        button.setAttribute('aria-label', `${text}, list: ${behindName(to, countryOf)}`);
        button.addEventListener('click', () => list(to, { column: c.name, row: Object.fromEntries(columns.filter((x) => x.name === 'pub_year' || !isNumeric(x)).map((x) => [x.name, row[x.name]])) }));
        td.append(button);
      } else td.textContent = text;
    } else if (/^doi$/i.test(c.name)) {
      const a = document.createElement('a');
      a.href = 'https://doi.org/' + encodeURI(value);
      a.textContent = value;
      td.append(a);
    } else td.textContent = value;
    tr.append(td);
  });
  return tr;
}

// Complete tables are written from what is on screen, longer ones by DuckDB
const csvCell = (v) => (v === null ? '' : /[",\n\r]/.test(v) ? `"${v.replaceAll('"', '""')}"` : v);
async function download() {
  let bytes;
  if (complete(shown)) {
    bytes = [shown.columns.map((c) => c.name), ...shown.rows].map((r) => r.map(csvCell).join(',') + '\n').join('');
  } else {
    const { db, conn } = engine;
    await conn.query(`COPY ${shown.table} TO 'result.csv' (HEADER)`);
    bytes = await db.copyFileToBuffer('result.csv');
    await db.dropFile('result.csv');
  }
  const a = document.createElement('a');
  a.href = URL.createObjectURL(new Blob([bytes], { type: 'text/csv' }));
  a.download = `hoad-${current().id}-${config.date}.csv`;
  a.click();
  setTimeout(() => URL.revokeObjectURL(a.href), 1000);
}

// ---- Copy: one function for `command` events and the click fallback --------------

let copied = ''; let timer;
async function copy(format) {
  let message;
  try {
    await navigator.clipboard.writeText(snippets[format](plain($('sql').value).trim()));
    message = 'Copied';
  } catch { message = 'Copy failed'; }
  if (message === copied) message += ' '; // otherwise VoiceOver skips a repeated message
  copied = message;
  clearTimeout(timer);
  $('copy-tip').textContent = '';
  requestAnimationFrame(() => { $('copy-tip').textContent = message; });
  timer = setTimeout(() => { $('copy-tip').textContent = ''; }, 2000);
}
if ('CommandEvent' in window) {
  document.addEventListener('command', (e) => { if (e.command.startsWith('--copy-')) copy(e.command.slice(7)); }, true);
} else {
  document.addEventListener('click', (e) => {
    const button = e.target.closest('button[command^="--copy-"]');
    if (button) copy(button.getAttribute('command').slice(7));
  });
}

// ---- Wiring ------------------------------------------------------------------------

$('query-form').addEventListener('submit', (e) => { e.preventDefault(); run(); });
$('query-form').addEventListener('change', (e) => { if (e.target.id !== 'sql') { marked = null; if (showQuestion()) next(false); } });
$('wait-button').addEventListener('click', run);
$('sql').addEventListener('input', () => { note(); guide(); });
$('sql').addEventListener('keydown', (e) => {
  if (e.key === 'Enter' && (e.ctrlKey || e.metaKey) && !running) { e.preventDefault(); run(); }
});
$('download').addEventListener('click', download);
// Arriving from a link (a publisher in the overview table, say): run the query at
// once, if the chart has not already given the numbers. A reloaded or shared address
// runs only if it needs just the files of this site.
function arrive() {
  if (!location.hash.includes('question=')) return;
  const clicked = fromLink();
  if ($('sql').value) next(clicked);
}
addEventListener('hashchange', arrive);
$('run').disabled = $('wait-button').disabled = false;
if (location.hash.includes('question=')) arrive(); else fromLink();
