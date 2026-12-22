// Starter questions of the data viewer. Each one writes a query that also runs
// in DuckDB on a computer, so it uses full https addresses.
//   id      used in links: data.html#question=id&publisher=Wiley
//   fields  what the reader picks: publisher, all_publisher, country, agreement, year, compare
//   behind  for a number in the result: what to list behind it, or null
// The questions chart-* show the files in sql/, which also draw the overview.
// Titles and groups are in data.qmd.

const q = (text) => `'${String(text).replaceAll("'", "''")}'`;
const research = "work_type IN ('article', 'review')";

export const questions = [
  {
    id: 'publisher', fields: ['all_publisher'],
    sql: (p, u) => p.all_publisher
      ? `-- Open and closed articles per year at ${p.all_publisher}
SELECT *
FROM '${u.figures}open-access-by-publisher.csv'
WHERE publisher = ${q(p.all_publisher)}
ORDER BY pub_year;`
      : `-- Open and closed articles per year, all publishers together
SELECT *
FROM '${u.figures}open-access-by-year.csv'
ORDER BY pub_year;`,
  },
  {
    id: 'country', fields: ['country'],
    sql: (p, u) => `-- Open and closed articles per year with a first author in ${p.country_name}
SELECT *
FROM '${u.figures}open-access-by-country.csv'
WHERE country_code = ${q(p.country)}
ORDER BY pub_year;`,
  },
  {
    id: 'compare', fields: ['compare', 'year'],
    sql: (p, u) => {
      const col = p.compare === 'countries' ? 'country' : 'publisher';
      return `-- Open access share and the part covered by agreements, ${p.year}
SELECT
  ${col},
  articles,
  share_open,
  round((hybrid_open_agreement + fully_open_agreement)
    / nullif(share_open * articles, 0), 3) AS share_of_open_via_agreement
FROM '${u.figures}open-access-by-${col}.csv'
WHERE pub_year = ${p.year} AND articles >= 100
ORDER BY articles DESC;`;
    },
  },
  {
    id: 'licences', fields: ['all_publisher'],
    sql: (p, u) => `-- Articles by Creative Commons licence, ${p.all_publisher || 'all publishers'}
SELECT *
FROM '${u.figures}licences-by-${p.all_publisher ? 'publisher' : 'year'}.csv'${p.all_publisher ? `\nWHERE publisher = ${q(p.all_publisher)}` : ''}
ORDER BY journal_type, pub_year;`,
  },
  {
    id: 'metadata', fields: ['year'],
    sql: (p, u) => `-- Share of CC-licensed articles with this information in Crossref, ${p.year}
SELECT
  publisher,
  cc_licensed,
  round(with_orcid / cc_licensed, 3)       AS share_orcid,
  round(with_funder / cc_licensed, 3)      AS share_funder,
  round(with_abstract / cc_licensed, 3)    AS share_abstract,
  round(with_affiliation / cc_licensed, 3) AS share_affiliation
FROM '${u.figures}metadata-by-publisher.csv'
WHERE pub_year = ${p.year} AND cc_licensed > 0
ORDER BY cc_licensed DESC;`,
  },
  {
    id: 'articles', fields: ['agreement', 'year'],
    sql: (p, u) => `-- Articles covered by ${p.agreement} in ${p.year}, by first author
SELECT DISTINCT
  a.doi,
  j.title AS journal,
  a.oa_model AS journal_type,
  a.is_oa AS is_open,
  a.cc_license
FROM '${u.release}agreement_articles/agreement_articles_${p.year}.parquet' a
JOIN '${u.release}journals.parquet' j USING (issn_l)
WHERE a.agreement_id = ${q(p.agreement)}
  AND a.author_role = 'first'
  AND a.${research}
ORDER BY journal, doi;`,
  },
  {
    id: 'institutions', fields: ['agreement', 'year'],
    sql: (p, u) => `-- Hybrid articles per institution under ${p.agreement} in ${p.year}, by first author
SELECT
  i.inst_name AS institution,
  a.ror,
  sum(a.articles) AS hybrid_articles,
  sum(a.articles_oa) AS open_articles,
  round(sum(a.articles_oa) / sum(a.articles), 3) AS share_open
FROM '${u.release}agreement_institution_year.parquet' a
LEFT JOIN '${u.release}agreement_institutions.parquet' i USING (agreement_id, ror)
WHERE a.agreement_id = ${q(p.agreement)}
  AND a.pub_year = ${p.year}
  AND a.oa_model = 'hybrid'
  AND a.author_role = 'first'
  AND a.${research}
GROUP BY ALL
ORDER BY hybrid_articles DESC;`,
  },
  {
    id: 'journals', fields: ['publisher', 'year'],
    sql: (p, u) => `-- Hybrid journals of ${p.publisher} by closed articles, ${p.year}
SELECT
  j.title AS journal,
  jy.issn_l,
  sum(jy.articles) AS articles,
  sum(jy.articles) - sum(jy.articles_oa) AS closed_articles,
  round(sum(jy.articles_oa) / sum(jy.articles), 3) AS share_open
FROM '${u.release}journal_year.parquet' jy
JOIN '${u.release}journals.parquet' j USING (issn_l)
WHERE j.publisher = ${q(p.publisher)}
  AND jy.pub_year = ${p.year}
  AND jy.oa_model = 'hybrid'
  AND jy.${research}
GROUP BY ALL
ORDER BY closed_articles DESC;`,
  },
  {
    id: 'country-publishers', fields: ['country', 'year'],
    sql: (p, u) => `-- Publishers of articles with a first author in ${p.country_name}, ${p.year}
SELECT
  j.publisher,
  sum(c.articles) AS articles,
  sum(c.articles) - sum(c.articles_oa) AS closed_articles,
  round(sum(c.articles_oa) / sum(c.articles), 3) AS share_open
FROM '${u.release}journal_year_country.parquet' c
JOIN '${u.release}journals.parquet' j USING (issn_l)
WHERE c.country_code = ${q(p.country)}
  AND c.pub_year = ${p.year}
  AND c.${research}
GROUP BY ALL
ORDER BY articles DESC;`,
  },
];

// ---- From a number to its articles ------------------------------------------------

const licence = { cc_by: 'CC BY', cc_by_sa: 'CC BY-SA', cc_by_nd: 'CC BY-ND', cc_by_nc: 'CC BY-NC', cc_by_nc_sa: 'CC BY-NC-SA', cc_by_nc_nd: 'CC BY-NC-ND' };
const hybrid = "y.oa_model = 'hybrid'";
// Each number: its name, and either the filter on agreement matches or on all articles
const parts = {
  hybrid_open_agreement: { name: 'open access in hybrid journals, listed in an agreement', matched: "a.oa_model = 'hybrid' AND a.is_oa" },
  fully_open_agreement: { name: 'in fully open access journals, listed in an agreement', matched: "a.oa_model = 'full_oa'" },
  hybrid_closed_agreement: { name: 'subscription articles in hybrid journals, listed in an agreement', matched: "a.oa_model = 'hybrid' AND NOT a.is_oa" },
  hybrid_open_other: { name: 'open access in hybrid journals, not listed', where: `${hybrid} AND a.cc_license IS NOT NULL`, unmatched: true },
  fully_open_other: { name: 'in fully open access journals, not listed', where: "y.oa_model = 'full_oa'", unmatched: true },
  hybrid_closed_other: { name: 'subscription articles in hybrid journals, not listed', where: `${hybrid} AND a.cc_license IS NULL`, unmatched: true },
  articles: { name: 'all articles' },
  cc_licensed: { name: 'with a Creative Commons licence', where: 'a.cc_license IS NOT NULL' },
  other_cc: { name: 'with another Creative Commons licence', where: "a.cc_license NOT IN ('CC BY', 'CC BY-NC-ND')" },
  ...Object.fromEntries(Object.entries(licence).map(([k, v]) => [k, { name: `with a ${v} licence`, where: `a.cc_license = '${v}'` }])),
  ...Object.fromEntries(Object.entries({ with_orcid: 'ORCID iD', with_funder: 'funder', with_abstract: 'abstract', with_affiliation: 'affiliation' })
    .map(([k, v]) => [k, { name: `with a CC licence and ${v} in Crossref`, where: `a.cc_license IS NOT NULL AND a.${k.replace('with', 'has')}` }])),
};

// The release has no country for single articles. Only agreement matches can be
// listed by country; the total leads to journals instead.
const target = (row, column, year) => (parts[column] && Number(row[column]) > 0 && !(row.country_code && !parts[column].matched && column !== 'articles')
  ? { part: column, year: row.pub_year ?? String(year), publisher: row.publisher ?? '', country: row.country_code ?? '', type: row.journal_type?.replace('fully open', 'full_oa') ?? '' }
  : null);
for (const id of ['publisher', 'country', 'licences']) questions.find((x) => x.id === id).behind = target;

const scope = (u) => `scope AS (
  -- publishers with at least 5% of their articles in hybrid journals
  SELECT publisher
  FROM '${u.release}journal_year.parquet' y
  JOIN '${u.release}journals.parquet' j USING (issn_l)
  WHERE ${research}
    AND pub_year BETWEEN 2019 AND 2025
  GROUP BY publisher
  HAVING coalesce(sum(articles) FILTER (y.oa_model = 'hybrid'), 0)
    >= 0.05 * sum(articles)
)`;

export const behindName = (b, country) => [b.publisher || country(b.country), b.year, { hybrid: 'hybrid journals', full_oa: 'fully open journals' }[b.type], b.country && b.part === 'articles' ? 'all articles by journal' : parts[b.part].name].filter(Boolean).join(', ');
export const isBehind = (b) => Object.hasOwn(parts, b.part ?? '') && /^\d{4}$/.test(b.year);

function behindSql(b, u, country) {
  const part = parts[b.part];
  const head = `-- ${b.country && b.part === 'articles' ? 'Journals' : 'Articles'} behind the number: ${behindName(b, country)}`;
  const inScope = b.publisher ? '' : 'SEMI JOIN scope USING (publisher)\n';
  const withScope = b.publisher ? '' : `WITH ${scope(u)}\n`;
  const publisher = b.publisher ? `\n  AND j.publisher = ${q(b.publisher)}` : '';
  if (b.country && b.part === 'articles') return `${head}
-- The release has no country for single articles, so this lists journals
${withScope}SELECT
  j.title AS journal,
  j.publisher,
  y.oa_model AS journal_type,
  sum(y.articles)::INT AS articles,
  sum(y.articles_oa)::INT AS open_articles
FROM '${u.release}journal_year_country.parquet' y
JOIN '${u.release}journals.parquet' j USING (issn_l)
${inScope}WHERE y.country_code = ${q(b.country)}
  AND y.pub_year = ${b.year}
  AND y.${research}
GROUP BY ALL
ORDER BY articles DESC, journal;`;
  if (part.matched) return `${head}${b.country ? '\n-- Agreements count for the country of their consortium. The list can be longer than\n-- the number, because the chart never shows more than the country\'s own articles.' : ''}
${withScope}SELECT
  a.doi,
  j.title AS journal,${b.publisher ? '' : '\n  j.publisher,'}
  a.cc_license,
  string_agg(DISTINCT a.agreement_id, ', ') AS agreements
FROM '${u.release}agreement_articles/agreement_articles_${b.year}.parquet' a
JOIN '${u.release}journals.parquet' j USING (issn_l)
${b.country ? `JOIN '${u.figures}agreement-countries.csv' c USING (agreement_id)\n` : ''}${inScope}WHERE a.author_role = 'first'
  AND a.${research}
  AND ${part.matched}${publisher}${b.country ? `\n  AND c.country_code = ${q(b.country)}` : ''}
GROUP BY ALL
ORDER BY journal, doi;`;
  return `${head}
${withScope}SELECT
  a.doi,
  j.title AS journal,${b.publisher ? '' : '\n  j.publisher,'}
  y.oa_model AS journal_type,
  a.cc_license${b.part.startsWith('with_') ? ',\n  a.has_orcid,\n  a.has_funder,\n  a.has_abstract,\n  a.has_affiliation' : ''}
FROM '${u.release}articles/articles_${b.year}.parquet' a
JOIN '${u.release}journals.parquet' j USING (issn_l)
JOIN (
  -- the journal type in that year
  SELECT DISTINCT issn_l, oa_model
  FROM '${u.release}journal_year.parquet'
  WHERE pub_year = ${b.year}
) y USING (issn_l)
${inScope}${part.unmatched ? `ANTI JOIN (
  -- articles covered by an agreement
  SELECT doi
  FROM '${u.release}agreement_articles/agreement_articles_${b.year}.parquet'
  WHERE author_role = 'first'
) g USING (doi)\n` : ''}WHERE a.${research}${part.where ? `\n  AND ${part.where}` : ''}${publisher}${b.type ? `\n  AND y.oa_model = ${q(b.type)}` : ''}
ORDER BY journal, doi;`;
}
questions.push({ id: 'behind', fields: [], sql: (p, u) => behindSql(p.behind, u, p.country_of) });

// Queries of the overview's charts, read from sql/ when the page is built
export function addCharts(charts) {
  for (const [id, chart] of Object.entries(charts)) {
    questions.push({ id: `chart-${id}`, fields: [], chart, behind: target,
      sql: (p, u) => chart.sql.trim().replaceAll('{release}', u.release).replaceAll('{figures}', u.figures) });
  }
}

// The same query for other tools. R raw strings may not contain )---"
export const snippets = {
  sql: (sql) => sql,
  r: (sql) => `library(duckdb)\n\ncon <- dbConnect(duckdb())\nresult <- dbGetQuery(con, r"---(\n${sql}\n)---")\ndbDisconnect(con)\n`,
  python: (sql) => `import duckdb\n\nresult = duckdb.sql(r"""\n${sql}\n""").df()\n`,
};
