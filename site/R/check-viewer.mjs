// Runs the queries of the data viewer and compares them with the tables behind the
// charts, which figures.R counts another way: both must agree. Then, for some numbers of
// each query, the list of articles must be exactly as long as the number.
// Run from the project root, after viewer.R: node site/R/check-viewer.mjs [part] [parts]
// `parts` splits the comparisons, to run them side by side
import { spawnSync } from 'node:child_process';
import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { columnsOf, countSql, definitions, listSql, VIEWS } from '../assets/viewer-sql.js';
import { ACCESS, startChoices } from '../assets/choices.js';
import { files as skill, folder } from './skill.mjs';

const F = 'site/figures/', [part = 0, parts = 1] = process.argv.slice(2).map(Number);
const years = readdirSync(`${F}viewer`).map((f) => /^counts-(\d+)/.exec(f)?.[1]).filter(Boolean).map(Number);
const y1 = Number(/y1 <- (\d+)/.exec(readFileSync('site/R/settings.R', 'utf8'))[1]), some = [years[0], y1, years.at(-1)];
const csv = (name) => `read_csv('${F}${name}.csv', nullstr = '', sample_size = -1)`, parquet = (name) => `'${F}${name}.parquet'`;
const rows = (name) => { const [head, ...lines] = readFileSync(`site/R/${name}.csv`, 'utf8').trim().split('\n').map((l) => l.trim().split(/,(?=(?:[^"]*"[^"]*")*[^"]*$)/).map((x) => x.replace(/^"|"$/g, ''))); return lines.map((l) => Object.fromEntries(head.map((h, i) => [h, l[i]]))); };
const countryName = (cc) => new RegExp(`^${cc},([^,]+),${y1},`, 'm').exec(readFileSync(`${F}open-access-by-country.csv`, 'utf8'))[1];

// p: choices of the form, table: what to compare with, key: column of the table for the rows
// only: the columns to compare, if the table has fewer
const checks = [], add = (p, table, key, where = '', only = null) => checks.push({ p, table, key, where, only });
const type = { 'hybrid open access': 'hybrid', 'fully open access': 'fully open' };
add({ by: 'year', show: 'agreements' }, csv('open-access-by-year'), 'pub_year');
for (const access of Object.keys(type)) add({ by: 'year', show: 'licences', access }, csv('licences-by-year'), 'pub_year', `journal_type = '${type[access]}'`);
for (const year of years) {
  const at = `pub_year = ${year}`;
  add({ by: 'publisher', show: 'agreements', year }, csv('open-access-by-publisher'), 'publisher', at);
  add({ by: 'country', show: 'agreements', year }, csv('open-access-by-country'), 'country', at);
  // the tables of the overview and of the pages Countries and Publishers
  add({ by: 'publisher', show: 'access', year }, csv('open-access-by-publisher'), 'publisher', at);
  add({ by: 'country', show: 'access', year }, csv('open-access-by-country'), 'country', at);
  add({ by: 'publisher', show: 'metadata', year }, csv('metadata-by-publisher'), 'publisher', `${at} AND cc_licensed > 0`);
  add({ by: 'country', show: 'metadata', year }, csv('metadata-by-country'), 'country', at);
  add({ by: 'publisher', show: 'openapc', year }, csv('openapc-by-publisher'), 'publisher', at);
}
for (const year of some) {
  add({ by: 'journal', show: 'agreements', year }, parquet('open-access-by-journal'), 'issn_l', `pub_year = ${year}`);
  add({ by: 'journal', show: 'access', year }, parquet('open-access-by-journal'), 'issn_l', `pub_year = ${year}`);
  for (const access of Object.keys(type)) for (const by of ['publisher', 'country']) add({ by, show: 'licences', year, access }, csv(`licences-by-${by}`), by, `pub_year = ${year} AND journal_type = '${type[access]}'`);
}
for (const { country_code: cc } of rows('country-pages')) {
  const country = countryName(cc);
  // the tables of the page: the reader can choose every year
  for (const year of years) {
    const at = `pub_year = ${year}`;
    add({ by: 'publisher', show: 'access', country, year }, csv(`${cc}/open-access-by-publisher`), 'publisher', at);
    add({ by: 'journal', show: 'access', country, year }, parquet(`${cc}/open-access-by-journal`), 'issn_l', at);
    add({ by: 'institution', show: 'access', country, year }, csv(`${cc}/open-access-by-institution`), 'ror', `${at} AND ror LIKE 'http%'`);
  }
  add({ by: 'year', show: 'agreements', country }, csv('open-access-by-country'), 'pub_year', `country_code = '${cc}'`);
  for (const year of some) {
    const at = `pub_year = ${year}`;
    add({ by: 'publisher', show: 'agreements', country, year }, csv(`${cc}/open-access-by-publisher`), 'publisher', at);
    add({ by: 'journal', show: 'agreements', country, year }, parquet(`${cc}/open-access-by-journal`), 'issn_l', at);
    add({ by: 'institution', show: 'agreements', country, year }, csv(`${cc}/open-access-by-institution`), 'ror', `${at} AND ror LIKE 'http%'`);
    add({ by: 'publisher', show: 'metadata', country, year }, csv(`${cc}/metadata-by-publisher`), 'publisher', at);
  }
  add({ by: 'agreement', show: 'access' }, csv(`${cc}/agreements`), 'agreement_id', 'articles > 0', ['articles']);
  for (const year of years) add({ by: 'publisher', show: 'openapc', country, year }, csv(`${cc}/openapc-by-publisher`), 'publisher', `pub_year = ${year}`);
}
for (const { page, publisher } of rows('publisher-pages')) {
  const at = `pub_year = ${y1}`, dir = `publishers/${page}`;
  // no comparison with OpenAPC for a publisher without any agreement
  if (existsSync(`${F}${dir}/openapc-by-year.csv`)) {
    add({ by: 'year', show: 'openapc', publisher }, csv(`${dir}/openapc-by-year`), 'pub_year');
    for (const year of years) add({ by: 'country', show: 'openapc', publisher, year }, csv(`${dir}/openapc-by-country`), 'country', `pub_year = ${year}`);
  }
  for (const year of years) {
    const then = `pub_year = ${year}`;
    add({ by: 'country', show: 'access', publisher, year }, csv(`${dir}/open-access-by-country`), 'country', then);
    add({ by: 'journal', show: 'access', publisher, year }, parquet('open-access-by-journal'), 'issn_l', `${then} AND publisher = '${publisher}'`);
    add({ by: 'institution', show: 'access', publisher, year }, parquet(`${dir}/open-access-by-institution`), 'ror', `${then} AND ror IS NOT NULL`);
  }
  add({ by: 'country', show: 'agreements', publisher, year: y1 }, csv(`publishers/${page}/open-access-by-country`), 'country', at);
  add({ by: 'journal', show: 'metadata', publisher, year: y1 }, parquet('metadata-by-journal'), 'issn_l', `${at} AND publisher = '${publisher}'`);
  add({ by: 'agreement', show: 'access' }, csv(`publishers/${page}/agreements`), 'agreement_id', 'articles > 0', ['articles']);
}
for (const { page, agreements } of rows('agreement-pages')) {
  // each year belongs to one agreement of the page, and the reader can choose every year of the tables
  const terms = readFileSync(`${F}agreements/${page}/articles-by-year.csv`, 'utf8').trim().split('\n').slice(1).map((l) => l.split(','));
  for (const [agreement, year] of terms) {
    add({ by: 'journal', show: 'access', agreement, year }, csv(`agreements/${page}/open-access-by-journal`), 'issn_l', `pub_year = ${year}`);
    add({ by: 'institution', show: 'access', agreement, year }, csv(`agreements/${page}/open-access-by-institution`), 'ror', `pub_year = ${year}`);
    add({ by: 'institution', show: 'openapc', agreement: agreements, year }, csv(`agreements/${page}/openapc-by-institution`), 'ror', `pub_year = ${year} AND ror IS NOT NULL`);
  }
  add({ by: 'year', show: 'openapc', agreement: agreements }, csv(`agreements/${page}/openapc-by-year`), 'pub_year');
  // open access, licences and metadata of all years, as linked from the page. The first are also
  // the darker parts of the first chart, see check-totals.R
  add({ by: 'year', show: 'access', agreement: agreements }, csv(`agreements/${page}/articles-by-year`), 'pub_year');
  add({ by: 'year', show: 'licences', agreement: agreements }, `(SELECT pub_year, sum(open_access) AS open_access, sum(cc_by) AS cc_by, sum(cc_by_nc_nd) AS cc_by_nc_nd, sum(no_licence) AS no_licence FROM ${csv(`agreements/${page}/licences-by-year`)} GROUP BY pub_year)`, 'pub_year');
  add({ by: 'year', show: 'metadata', agreement: agreements }, csv(`agreements/${page}/metadata-by-year`), 'pub_year', 'cc_licensed > 0');
}
// a hospital or institute in the list of the form has articles, else a link to it finds none
if (part === 0) {
  const ids = JSON.parse(readFileSync(`${F}viewer/lists.json`, 'utf8')).institutions.filter((x) => x.id.startsWith('u:')).map((x) => x.id.slice(2));
  const found = new Set(spawnSync('duckdb', ['-no-agent', '-csv', '-noheader'], { input: `SELECT DISTINCT unnest(unit_ids) FROM '${F}viewer/places-*.parquet';`, encoding: 'utf8' }).stdout.split(/\s+/)), none = ids.filter((id) => !found.has(id));
  if (none.length) { console.error(`In the list of institutions, but without articles: ${none.join(', ')}`); process.exitCode = 1; }
}
// the agent skill has the views and queries of the viewer, see skill.mjs
for (const [name, text] of Object.entries(skill)) if (readFileSync(folder + name, 'utf8') !== text) { console.error(`${folder}${name} is out of date: run node site/R/skill.mjs`); process.exitCode = 1; }
// names of the columns in the tables, where they differ
const SAME = { in_openapc: 'in_openapc_agreement + in_openapc_apc', hybrid_open: 'hybrid_open_eligible + hybrid_open_not_eligible', fully_open: 'fully_open_eligible + fully_open_not_eligible', subscription: 'hybrid_closed_eligible + hybrid_closed_not_eligible', eligible_est: 'hybrid_open_eligible + fully_open_eligible + hybrid_closed_eligible' };
const KEY = { pub_year: 'year', ror: "'https://ror.org/' || institution_id" };

const setup = `SET memory_limit = '3GB'; SET threads = ${parts > 1 ? 2 : 4};
${definitions({ kind: 'articles', years, tables: ['institutions', 'agreement_names', 'openapc', 'openapc_agreements'], views: Object.keys(VIEWS) }, (f) => `${F}viewer/${f}`).join('\n')}`;
function run(sql) {
  const r = spawnSync('duckdb', ['-no-agent', '-jsonlines', '-bail'], { input: setup + sql, encoding: 'utf8', maxBuffer: 1 << 30 });
  if (r.status !== 0) throw new Error(r.stderr.slice(0, 2000));
  return r.stdout.split('\n').filter(Boolean).map((l) => JSON.parse(l));
}
const mine = checks.filter((_, i) => i % parts === part), queries = mine.map((c) => countSql(c.p));
const compare = mine.map(({ p, table, key, where, only }, i) => {
  const cols = columnsOf(queries[i]).cols.filter((c) => c.count).map((c) => c.name), fixed = p.agreement && p.show !== 'openapc' ? { hybrid_open: 'hybrid_open_eligible', fully_open: 'fully_open_eligible', subscription: 'hybrid_closed_eligible', eligible_est: 'articles' } : SAME;
  const has = p.show === 'licences' ? cols.filter((c) => c !== 'other_cc') : p.show !== 'access' || p.agreement || /by-(journal|institution)/.test(table) ? cols : cols.filter((c) => c !== 'repository_only');
  const some = only ?? has;
  return `CREATE TEMP TABLE r${i} AS ${queries[i].replace(/;$/, '')};
SELECT 'table' AS what, ${i} AS i, count(*) AS n, count(*) FILTER (${some.map((c) => `coalesce(a.${c}, 0) <> coalesce(b.${c}, 0)`).join(' OR ')}) AS bad,
  sum(abs(coalesce(a.${some[0]}, 0) - coalesce(b.${some[0]}, 0))) AS off, any_value(b.k) FILTER (${some.map((c) => `coalesce(a.${c}, 0) <> coalesce(b.${c}, 0)`).join(' OR ')}) AS example
FROM (SELECT ${KEY[key] ?? key} AS k, * FROM r${i}) a ${p.by === 'institution' || only ? 'RIGHT' : 'FULL'} JOIN (SELECT ${key} AS k, ${some.map((c) => `${fixed[c] ?? c} AS ${c}`).join(', ')} FROM ${table}${where ? ` WHERE ${where}` : ''}) b ON a.k = b.k;
SELECT 'row' AS what, ${i} AS i, * FROM (SELECT * EXCLUDE (n), n FROM (SELECT *, row_number() OVER () AS n, count(*) OVER () AS all_rows FROM r${i}) WHERE n = 1 OR n = all_rows // 2);`;
}).join('\n');
const out = run(compare), problems = [];
for (const r of out.filter((x) => x.what === 'table')) if (r.bad || (!r.n && mine[r.i].p.show !== 'openapc' && !/publishers\//.test(mine[r.i].table))) problems.push(`${JSON.stringify(mine[r.i].p)}: ${r.bad} of ${r.n} rows differ, by ${r.off} in the first number, e.g. ${r.example}`);
const lists = [];
for (const r of out.filter((x) => x.what === 'row')) {
  const row = Object.fromEntries(Object.entries(r).map(([k, v]) => [k, v === null ? null : String(v)]));
  for (const c of columnsOf(queries[r.i]).cols.filter((x) => x.count)) if (mine[r.i].p.year || r.n === 1) lists.push({ number: r[c.name], name: c.name, sql: listSql(queries[r.i], row, c.name), p: mine[r.i].p });
}
// a tenth of the lists is enough here, each kind of query has several
const sample = lists.filter((_, i) => i % 7 === 0);
for (const r of run(sample.map((l, i) => `SELECT ${i} AS i, count(*) AS n, count(DISTINCT doi) AS d FROM (${l.sql.replace(/ORDER BY journal, doi;$/, '')});`).join('\n'))) {
  const l = sample[r.i];
  if (r.n !== l.number || r.d !== r.n) problems.push(`${JSON.stringify(l.p)}, ${l.name}: the number is ${l.number}, the list has ${r.n} articles`);
}
// The lists of the form: a choice they offer has articles, one they leave out has none. A
// country can be left out and have a few, of authors with a second address there
const D = JSON.parse(readFileSync(`${F}viewer/choices.json`, 'utf8')), { fits } = startChoices(D, JSON.parse(readFileSync(`${F}viewer/lists.json`, 'utf8')));
const pick = (list, i) => list[(i * 7919) % list.length], tries = [];
for (let i = 0; i < 160; i++) {
  const agreement = i % 4 ? pick(D.ids, i) : '', rows = agreement ? D.agreements[D.ids.indexOf(agreement)] : D.all, [x, c, bits] = pick(rows.split(';'), i + 3).split(' ').map(Number);
  // every other one as in the list, the others with any publisher, year and access type
  const [year, access] = pick(D.years.flatMap((y, k) => ACCESS.flatMap((a, m) => (bits & (1 << (3 * k + m)) ? [[y, a]] : []))), i);
  tries.push({ by: 'year', show: i % 5 ? 'access' : 'licences', agreement, publisher: i % 2 ? D.publishers[x] : pick(D.publishers, i), country: D.countries[c] ?? '', year: i % 2 ? year : pick(D.years, i), access: i % 2 ? access : pick(['', ...ACCESS], i >> 1) });
}
const asked = tries.filter((_, i) => i % parts === part), offered = asked.filter((p) => fits(p)).length;
for (const { i, n } of run(asked.map((p, i) => `SELECT ${i} AS i, coalesce(sum(${p.show === 'licences' ? 'open_access' : 'articles'}), 0)::INT AS n FROM (${countSql(p).replace(/;$/, '')});`).join('\n')))
  if (fits(asked[i]) ? !n : n && !(asked[i].country && asked[i].agreement)) problems.push(`${JSON.stringify(asked[i])}: ${n} articles, but the form ${n ? 'leaves it out' : 'offers it'}`);
console.log(`${offered} choices with and ${asked.length - offered} without articles compared with the lists of the form`);
console.log(`${mine.length} tables and ${sample.length} lists of articles compared with the data viewer`);
if (problems.length) { console.error(`${problems.length} problems:\n${problems.slice(0, 40).join('\n')}`); process.exit(1); }
