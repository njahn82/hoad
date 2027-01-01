// Queries of the data viewer. One table, `articles`, with one row per article, and
// views of it with one row per article and country, institution or agreement.
//   countSql(p)            the query the form writes: counts by one column
//   listSql(sql, row, col) the articles behind a number: read from the query itself, so
//                          it also works after the reader has changed the query
//   filesFor(sql, years)   which years and which kind of file a query needs
// site/R/check-viewer.mjs runs these queries against the tables of the charts.

export const q = (text) => `'${String(text).replaceAll("'", "''")}'`;

// What the form can count by. `from`: the view for columns with several values per article
export const BY = {
  year: { label: 'Year', select: ['year'], order: 'year' },
  publisher: { label: 'Publisher', select: ['publisher'] },
  journal: { label: 'Journal', select: ['journal', 'issn_l', 'publisher'] },
  country: { label: 'Country', select: ['country'], from: 'article_countries', note: 'An article counts once for each country of its first author' },
  institution: { label: 'Institution', select: ['institution', 'institution_id'], from: 'article_institutions', note: 'An article counts once for each institution of its first author' },
  agreement: { label: 'Agreement', select: ['agreement', 'agreement_id', 'period'], from: 'article_agreements', note: 'An article can be eligible under several agreements' },
};

const n = (condition, name) => `count(*) FILTER (${condition}) AS ${name}`;
const share = (condition, name) => `round(avg((${condition})::INT), 4) AS ${name}`;
const hybrid = "access = 'hybrid open access'", full = "access = 'fully open access'", closed = "access = 'subscription'";
// `eligible`: how an eligible article is recognised, see countSql()
export const SHOW = {
  access: { label: 'Open access', select: (eligible) => ['count(*) AS articles', n(hybrid, 'hybrid_open'), n(full, 'fully_open'), n(closed, 'subscription'),
    share("access <> 'subscription'", 'share_open'), n(eligible, 'eligible_est'), n(`${closed} AND in_repository`, 'repository_only')] },
  agreements: { label: 'Open access and agreements', select: (eligible) => ['count(*) AS articles',
    ...[[hybrid, 'hybrid_open'], [full, 'fully_open'], [closed, 'hybrid_closed']].flatMap(([x, name]) => [n(`${x} AND ${eligible}`, `${name}_eligible`), n(`${x} AND NOT ${eligible}`, `${name}_not_eligible`)]),
    share("access <> 'subscription'", 'share_open')] },
  licences: { label: 'Licences', where: "access <> 'subscription'", select: () => ['count(*) AS open_access', n("licence = 'CC BY'", 'cc_by'), n("licence NOT IN ('CC BY', 'CC BY-NC-ND')", 'other_cc'), n("licence = 'CC BY-NC-ND'", 'cc_by_nc_nd'),
    n('licence IS NULL', 'no_licence'), share("coalesce(licence = 'CC BY', false)", 'share_cc_by')] },
  metadata: { label: 'Open metadata', where: 'licence IS NOT NULL', select: () => ['count(*) AS cc_licensed', n('has_affiliation', 'with_affiliation'), n('has_orcid', 'with_orcid'), n('has_funder', 'with_funder'), n('has_abstract', 'with_abstract')] },
  openapc: { label: 'OpenAPC', select: () => [n('eligible_open', 'eligible_open'), n('eligible_open AND reported IS NOT NULL', 'in_openapc'), n("eligible_open AND reported = 'under an agreement'", 'in_openapc_agreement'), n("eligible_open AND reported = 'with a charge'", 'in_openapc_apc'),
    n('eligible_open AND reported IS NULL', 'not_in_openapc'), n('NOT eligible_open', 'only_in_openapc')] },
};

// OpenAPC has two tables: `openapc` by country, and `openapc_agreements` by institution for the
// agreements that have a page. So the form counts by institution only with an agreement
export const canCountBy = (by, p) => p.show !== 'openapc' || ['year', 'publisher', 'journal', p.agreement ? 'institution' : 'country'].includes(by);
const countedBy = (p) => BY[canCountBy(p.by, p) ? p.by : 'year'];

// Most lists have one entry. DuckDB 1.1 in the browser unfolds lists row by row, so the
// first entry is read directly and only the others are unfolded. Same result, but faster
const unfold = (list, name) => `SELECT *, ${list}[1] AS ${name} FROM articles WHERE len(${list}) > 0
  UNION ALL SELECT *, unnest(${list}[2:]) AS ${name} FROM articles WHERE len(${list}) > 1`;
export const VIEWS = {
  article_countries: unfold('countries', 'country'),
  article_institutions: `SELECT * FROM (${unfold('institution_ids', 'institution_id')}) JOIN institutions USING (institution_id)`, // adds institution and country
  // through which institution an article is eligible under which agreement
  article_participants: `SELECT * FROM (SELECT * EXCLUDE (pair), split_part(pair, ':', 1) AS agreement_id, split_part(pair, ':', 2) AS institution_id FROM (${unfold('eligible_through', 'pair')})) JOIN institutions USING (institution_id)`,
  article_agreements: `SELECT * FROM (${unfold('agreements', 'agreement_id')}) JOIN agreement_names USING (agreement_id)`,
};
// Small tables, by the name of their file
const TABLES = { institutions: 'institutions', agreement_names: 'agreements', openapc: 'openapc', openapc_agreements: 'openapc-agreements' };

// The label of an institution ends with its country, which a title may name already
const institutionOf = (p) => (p.country ? p.institutionName?.replace(`, ${p.country}`, '') : p.institutionName) ?? p.institution?.replace(/^u:/, '');
// What a query counts, in words: "Open access by publisher, Germany, 2025"
export function about(p) {
  return [`${SHOW[p.show].label} by ${countedBy(p).label.toLowerCase()}`, p.publisher, p.journal ?? p.issn, p.country, institutionOf(p), p.agreement?.replaceAll('|', ' and '), p.access, p.year || 'all years'].filter(Boolean).join(', ');
}
// The number in column `name` of a row, in words: "Hybrid, eligible (est.), Germany, 2025".
// `names`: columns with a name in the charts, `p`: the choices of the form
const NAMES = {
  hybrid_open: 'Hybrid open access', fully_open: 'Fully open access', subscription: 'Subscription', eligible_est: 'Eligible (est.)', repository_only: 'Repository only',
  open_access: 'Open access', cc_licensed: 'CC-licensed', with_affiliation: 'With affiliations', with_orcid: 'With ORCID iDs', with_funder: 'With funders', with_abstract: 'With abstract',
  eligible_open: 'Open access, eligible (est.)', in_openapc: 'In OpenAPC', in_openapc_agreement: 'In OpenAPC, under an agreement', in_openapc_apc: 'In OpenAPC, with a charge', not_in_openapc: 'Not in OpenAPC', only_in_openapc: 'Only in OpenAPC',
};
export function aboutNumber(name, row, names, p) {
  const both = (...x) => [...new Set(x.filter(Boolean))].join(' and '), first = (x) => x[0].toUpperCase() + x.slice(1);
  const inRow = row.institution ?? row.institution_id, chosen = institutionOf(p);
  const all = name === 'articles', what = all ? (p.access ? first(p.access) : 'All articles') : names[name]?.name ?? NAMES[name] ?? name;
  return [what, !all && p.access, both(row.publisher, p.publisher), row.journal ?? row.issn_l ?? p.journal ?? p.issn, both(row.country, p.country),
    both(inRow, chosen?.startsWith(inRow) ? '' : chosen), row.agreement_id ? both(row.agreement ?? row.agreement_id) : p.agreement?.replaceAll('|', ' and '),
    row.year ?? (p.year || 'all years')].filter(Boolean).join(', ');
}

// `p`: by, show and the filters year, publisher, issn, country, institution (a ROR ID, with
// "u:" before it for one that counts with a larger one), agreement (IDs, "|" between), access
export function countSql(p) {
  if (p.show === 'openapc') return openapcSql(p);
  const show = SHOW[p.show], by = countedBy(p);
  const unit = p.institution?.startsWith('u:'), ror = p.institution?.replace(/^u:/, ''), agreements = p.agreement ? p.agreement.split('|') : [];
  // by country, an article is eligible where the participating institution is
  const eligible = by === BY.country ? 'list_contains(eligible_countries, country)' : p.country ? `list_contains(eligible_countries, ${q(p.country)})` : 'eligible';
  const participants = by === BY.institution && agreements.length;
  const inCrossref = by === BY.institution || by === BY.agreement || ror || agreements.length;
  const where = [p.year && `year = ${Number(p.year)}`, p.publisher && `publisher = ${q(p.publisher)}`, p.issn && `issn_l = ${q(p.issn)}`,
    p.country && `list_contains(countries, ${q(p.country)})`,
    ror && `list_contains(${unit ? 'unit_ids' : 'institution_ids'}, ${q(ror)})`,
    participants ? isOneOf(agreements) : agreements.length > 1 ? `list_has_any(agreements, [${agreements.map(q).join(', ')}])` : agreements.length && `list_contains(agreements, ${q(agreements[0])})`,
    by === BY.institution && p.country && `country = ${q(p.country)}`,
    p.access && `access = ${q(p.access)}`, show.where, inCrossref && 'in_crossref'].filter(Boolean);
  const notes = [participants ? 'An article counts once for each participating institution of its first author' : by.note, by === BY.institution && p.country && `Only institutions in ${p.country}`, inCrossref && 'Only articles with a record in Crossref, as in all tables by institution and agreement'].filter(Boolean);
  return queryText(p, notes, by, show.select(eligible), participants ? 'article_participants' : by.from ?? 'articles', where);
}
const isOneOf = (agreements) => `agreement_id ${agreements.length > 1 ? `IN (${agreements.map(q).join(', ')})` : `= ${q(agreements[0])}`}`;
function openapcSql(p) {
  const by = countedBy(p), table = p.agreement ? 'openapc_agreements' : 'openapc';
  // both tables have several rows for an article: one per country, or one per institution
  const rows = p.agreement ? (p.institution ? `institution_id = ${q(p.institution)}` : by !== BY.institution && 'one_per_article')
    : p.country ? `country = ${q(p.country)}` : by === BY.country ? 'country IS NOT NULL' : 'one_per_article';
  const where = [p.year && `year = ${Number(p.year)}`, p.publisher && `publisher = ${q(p.publisher)}`, p.issn && `issn_l = ${q(p.issn)}`,
    p.agreement && isOneOf(p.agreement.split('|')), rows, p.access && `access = ${q(p.access)}`].filter(Boolean);
  const notes = [by === BY.institution ? 'An article counts once for each of its institutions' : by.note].filter(Boolean);
  return queryText(p, notes, by, SHOW.openapc.select(), table, where);
}
function queryText(p, notes, by, numbers, table, where) {
  const { select } = by;
  return `${[about(p), ...notes].map((x) => `-- ${x}`).join('\n')}
SELECT
  ${[...select, ...numbers].join(',\n  ')}
FROM ${table}${where.length ? `\nWHERE ${where.join('\n  AND ')}` : ''}
GROUP BY ${select.join(', ')}
ORDER BY ${by.order ?? `${/AS (\w+)$/.exec(numbers[0])[1]} DESC, ${select[0]}`};`;
}

// ---- Reading a query ---------------------------------------------------------------

// The query without comments, and copies of the same length to find the clauses of the
// outer query: `flat` without texts, `outer` also without what is in brackets
function outline(sql) {
  const text = sql.replace(/'(?:[^']|'')*'|--[^\n]*|\/\*[^]*?\*\//g, (m) => (m[0] === "'" ? m : ' '));
  const flat = text.replace(/'(?:[^']|'')*'/g, (m) => '#'.repeat(m.length));
  let depth = 0, outer = '';
  for (const c of flat) { if (/[)\]]/.test(c)) depth--; outer += depth > 0 ? (c === ',' || /\w/.test(c) ? '#' : c) : c; if (/[([]/.test(c)) depth++; }
  return { text, flat, outer };
}
// { select, from, where, group } of a plain query on one of the tables, else null
export function clauses(sql) {
  const { text, outer } = outline(sql.trim().replace(/;\s*$/, ''));
  if ((outer.match(/\bselect\b/gi) ?? []).length !== 1 || /\b(with|union|intersect|except|having|qualify|distinct|limit|sample|tablesample|left|right|full|asof)\b/i.test(outer)) return null;
  const at = (word) => { const m = new RegExp(`\\b${word}\\b`, 'i').exec(outer); return m ? { from: m.index, to: m.index + m[0].length } : null; };
  const select = at('select'), from = at('from'), where = at('where'), group = at('group\\s+by'), order = at('order\\s+by');
  if (!select || !from || !/^\s*(articles|article_(countries|institutions|participants|agreements)|openapc|openapc_agreements)\b/i.test(text.slice(from.to))) return null;
  const end = (...next) => next.find(Boolean)?.from ?? text.length;
  return {
    select: split(text.slice(select.to, from.from), outer.slice(select.to, from.from)),
    from: text.slice(from.to, end(where, group, order)).trim(),
    where: where ? text.slice(where.to, end(group, order)).trim() : '',
    group: group ? split(text.slice(group.to, end(order)), outer.slice(group.to, end(order))) : [],
  };
}
// A query that lists articles, as { body, order }, so that a long list can be counted and
// cut without sorting all of it. null: the query counts, so its result is short
export function listParts(sql) {
  const bare = sql.trim().replace(/;\s*$/, ''), { text, flat, outer } = outline(bare);
  if (/\bgroup\s+by\b/i.test(flat)) return null;
  const order = clauses(bare) && /\border\s+by\b/i.exec(outer);
  return order ? { body: text.slice(0, order.index), order: text.slice(order.index) } : { body: text, order: '' };
}
function split(text, outer) {
  const out = []; let last = 0;
  [...outer, ','].forEach((c, i) => { if (c === ',') { out.push(text.slice(last, i).trim()); last = i + 1; } });
  return out;
}

// For each column of the result: a number with its condition, or the value it stands for
export function columnsOf(sql) {
  const c = clauses(sql);
  if (!c || !c.group.length) return null;
  const cols = c.select.map((item) => {
    const m = /^([^]*?)\s+AS\s+"?(\w+)"?$/i.exec(item), expr = (m ? m[1] : item).trim(), name = m ? m[2] : item.replace(/^\w+\./, '');
    const count = /^count\(\s*\*\s*\)(?:\s*FILTER\s*\(\s*(?:WHERE\b)?([^]*)\))?$/i.exec(expr);
    if (count) return { name, count: true, condition: (count[1] ?? '').trim() };
    const all = c.group.length === 1 && /^all$/i.test(c.group[0]), aggregate = /\b(avg|sum|min|max|count|median|mode|any_value|round)\s*\(/i.test(expr);
    return { name, key: !aggregate && (all || c.group.includes(expr) || c.group.includes(name)), expr };
  });
  // every group must be a column of the result, else a row does not say what it counts
  const groups = c.group.every((g) => /^all$/i.test(g) || cols.some((x) => x.key && (x.expr === g || x.name === g)));
  return groups ? { clauses: c, cols } : null;
}

const LIST = ['doi', 'journal', 'publisher', 'year', 'access', 'licence', 'agreements'];
// The articles behind the number in column `name` of a row (an object of texts or null)
export function listSql(sql, row, name) {
  const found = columnsOf(sql), col = found?.cols.find((x) => x.name === name && x.count);
  if (!col) return null;
  const either = (x) => (/\bor\b/i.test(outline(x).outer) ? `(${x})` : x);
  const keys = found.cols.filter((x) => x.key).map((x) => (row[x.name] === null ? `${x.expr} IS NULL` : /^year$/i.test(x.expr) ? `${x.expr} = ${Number(row[x.name])}` : `${x.expr} = ${q(row[x.name])}`));
  const where = [found.clauses.where && either(found.clauses.where), ...keys, col.condition && either(col.condition)].filter(Boolean);
  const has = found.cols.filter((x) => /^has_\w+$/.test(x.condition ?? '')).map((x) => x.condition);
  const list = /^openapc/i.test(found.clauses.from) ? ['doi', 'journal', 'publisher', 'year', 'access', 'eligible_open', 'reported'] : [...LIST, ...has];
  return `-- The articles behind the number: ${name}, ${found.cols.filter((x) => x.key).map((x) => row[x.name] ?? 'none').join(', ')}
SELECT
  ${list.join(',\n  ')}
FROM ${found.clauses.from}
WHERE ${[...new Set(where)].join('\n  AND ')}
ORDER BY journal, doi;`;
}

// Which files the query needs. Only a year in the outer WHERE, joined with AND, leaves
// out other years; when in doubt all years and all columns are read
export function filesFor(sql, years) {
  const { flat } = outline(sql), has = (x) => new RegExp(`\\b(${x})\\b`, 'i').test(flat);
  const views = Object.keys(VIEWS).filter(has);
  const tables = Object.keys(TABLES).filter((t) => has(t) || views.some((v) => new RegExp(`\\b${t}\\b`).test(VIEWS[v])));
  if (!has('articles') && !views.length) return { kind: null, years: [], views, tables };
  const whole = has('doi') || /(\bselect|,)\s*(\w+\.)?\*/i.test(flat) || /\bcolumns\s*\(/i.test(flat) || /^\s*(describe|summarize|from)\b/i.test(flat);
  const places = has('institution_ids?|unit_ids|eligible_through|article_institutions|article_participants'), kind = whole || (places && has('journal|issn_l')) ? 'articles' : places ? 'places' : 'counts';
  // LIMIT at the end cuts the result, it does not change the years
  const where = clauses(sql.replace(/\blimit\s+\d+\s*;?\s*$/i, ''))?.where ?? '', at = outline(where).outer;
  let some = years;
  if (where && !/\bor\b/i.test(at)) {
    const one = /(?:^|\band)\s*year\s*=\s*(\d{4})\s*(?=\band\b|$)/i.exec(at), range = /(?:^|\band)\s*year\s+between\s+(\d{4})\s+and\s+(\d{4})\s*(?=\band\b|$)/i.exec(at);
    if (one) some = years.filter((y) => y === +one[1]); else if (range) some = years.filter((y) => y >= +range[1] && y <= +range[2]);
    if (!some.length) some = years.slice(-1); // no such year: the empty result needs one file
  }
  return { kind, years: some, views, tables };
}
export const tableFile = (t) => `${TABLES[t]}.parquet`;

// What has to be defined before the query. `file` gives the address of a file
export function definitions(f, file, names = f.years.map((y) => `${f.kind}-${y}.parquet`)) {
  return [...(names.length ? [`CREATE OR REPLACE VIEW articles AS SELECT * FROM read_parquet([\n${names.map((x) => `  '${file(x)}'`).join(',\n')}\n], union_by_name = true);`] : []),
    ...f.tables.map((t) => `CREATE OR REPLACE VIEW ${t} AS SELECT * FROM read_parquet('${file(tableFile(t))}');`),
    ...f.views.map((v) => `CREATE OR REPLACE VIEW ${v} AS ${VIEWS[v]};`)];
}
// The same query for DuckDB, R and Python. In R and Python it is a text within the code, and
// nothing in the query may end this text: R takes more dashes for that, Python another form
function rText(sql) {
  let dashes = '---';
  while (sql.includes(`)${dashes}"`)) dashes += '-';
  return `r"${dashes}(${sql})${dashes}"`;
}
const pythonText = (sql) => (sql.includes('"""') ? JSON.stringify(sql) : `r"""${sql}"""`);
export const snippets = {
  sql: (before, sql) => `${before.join('\n')}\n\n${sql}\n`,
  r: (before, sql) => `library(duckdb)\n\ncon <- dbConnect(duckdb())\n${before.map((x) => `dbExecute(con, ${rText(x)})\n`).join('')}result <- dbGetQuery(con, ${rText(`\n${sql}\n`)})\ndbDisconnect(con)\n`,
  python: (before, sql) => `import duckdb\n\nduckdb.sql(${pythonText(`\n${before.join('\n')}\n`)})\nresult = duckdb.sql(${pythonText(`\n${sql}\n`)}).df()\n`,
};
