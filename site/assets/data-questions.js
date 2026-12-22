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
    id: 'country-licences', fields: ['country'],
    sql: (p, u) => `-- Articles by Creative Commons licence with a first author in ${p.country_name}
SELECT *
FROM '${u.figures}licences-by-country.csv'
WHERE country_code = ${q(p.country)}
ORDER BY journal_type, pub_year;`,
  },
  {
    id: 'country-metadata', fields: ['country'],
    sql: (p, u) => `-- CC-licensed articles with a first author in ${p.country_name},
-- and how many have this information in Crossref
SELECT *
FROM '${u.figures}metadata-by-country.csv'
WHERE country_code = ${q(p.country)}
ORDER BY pub_year;`,
  },
  {
    id: 'journal-table', fields: ['all_publisher', 'year'],
    sql: (p, u) => `-- Open access by journal, ${p.all_publisher || 'all publishers'}, ${p.year}
SELECT *
FROM '${u.figures}open-access-by-journal.parquet'
WHERE pub_year = ${p.year}${p.all_publisher ? `\n  AND publisher = ${q(p.all_publisher)}` : ''}
ORDER BY articles DESC, title;`,
  },
  {
    id: 'journal', fields: ['issn'],
    sql: (p, u) => `-- Open access per year in the journal with the ISSN ${p.issn}
SELECT *
FROM '${u.figures}open-access-by-journal.parquet'
WHERE issn_l = ${q(p.issn)}
ORDER BY pub_year;`,
  },
  {
    id: 'country-publisher', fields: ['page_country', 'all_publisher'],
    sql: (p, u) => `-- Open access at ${p.all_publisher || 'all publishers'}, articles with a first author in ${p.country_of(p.page_country)}
SELECT *
FROM '${u.figures}${p.page_country}/open-access-by-publisher.csv'${p.all_publisher ? `\nWHERE publisher = ${q(p.all_publisher)}` : ''}
ORDER BY publisher, pub_year;`,
  },
  {
    id: 'country-openapc', fields: ['page_country', 'all_publisher'],
    sql: (p, u) => `-- Eligible open access articles and those that institutions in ${p.country_of(p.page_country)}
-- have reported to OpenAPC, ${p.all_publisher || 'all publishers'}
SELECT ${p.all_publisher ? '*' : `pub_year,
  sum(eligible_open) AS eligible_open,
  sum(in_openapc_agreement) AS in_openapc_agreement,
  sum(in_openapc_apc) AS in_openapc_apc,
  sum(not_in_openapc) AS not_in_openapc,
  sum(only_in_openapc) AS only_in_openapc`}
FROM '${u.figures}${p.page_country}/openapc-by-publisher.csv'
${p.all_publisher ? `WHERE publisher = ${q(p.all_publisher)}` : 'GROUP BY pub_year'}
ORDER BY pub_year;`,
  },
  {
    id: 'country-journals', fields: ['page_country', 'year'],
    sql: (p, u) => `-- Open access by journal, articles with a first author in ${p.country_of(p.page_country)}, ${p.year}
SELECT *
FROM '${u.figures}${p.page_country}/open-access-by-journal.parquet'
WHERE pub_year = ${p.year}
ORDER BY articles DESC, title;`,
  },
  {
    id: 'country-journal', fields: ['page_country', 'issn'],
    sql: (p, u) => `-- Open access per year in the journal with the ISSN ${p.issn},
-- articles with a first author in ${p.country_of(p.page_country)}
SELECT *
FROM '${u.figures}${p.page_country}/open-access-by-journal.parquet'
WHERE issn_l = ${q(p.issn)}
ORDER BY pub_year;`,
  },
  {
    id: 'country-institutions', fields: ['page_country', 'year'],
    sql: (p, u) => `-- Open access by institution of the first author in ${p.country_of(p.page_country)}, ${p.year}${p.page_country === 'DE' ? `,
-- institutions and sectors as coded by the Kompetenznetzwerk Bibliometrie (KB)` : ''}
SELECT *
FROM '${u.figures}${p.page_country}/open-access-by-institution.csv'
WHERE pub_year = ${p.year}
ORDER BY articles DESC, institution;`,
  },
  {
    id: 'institution', fields: ['page_country', 'ror'],
    sql: (p, u) => `-- Open access per year at the institution with the ROR ID ${p.ror}
SELECT *
FROM '${u.figures}${p.page_country}/open-access-by-institution.csv'
WHERE ror = ${q(`https://ror.org/${p.ror}`)}
  -- a university hospital or an institute: the institution it belongs to
  OR kb_id = (
    SELECT kb_group_id
    FROM '${u.figures}kb-institutions.csv'
    WHERE ror = ${q(`https://ror.org/${p.ror}`)}
  )
ORDER BY pub_year;`,
  },
  {
    id: 'institution-parts', fields: ['page_country', 'ror', 'year'],
    sql: (p, u) => `-- Open access with and without the university hospital, or by institute, ${p.year}
SELECT *
FROM '${u.figures}${p.page_country}/open-access-by-institution-part.csv'
WHERE pub_year = ${p.year}
  AND kb_id = (
    SELECT kb_group_id
    FROM '${u.figures}kb-institutions.csv'
    WHERE ror = ${q(`https://ror.org/${p.ror}`)}
  )
ORDER BY articles DESC;`,
  },
  // Publishers with a page of their own: their tables by country and institution
  {
    id: 'publisher-countries', fields: ['page_publisher', 'year'],
    sql: (p, u) => `-- Open access at ${p.page_publisher_name} by country of the first author, ${p.year}
SELECT *
FROM '${u.figures}publishers/${p.page_publisher}/open-access-by-country.csv'
WHERE pub_year = ${p.year}
ORDER BY articles DESC, country;`,
  },
  {
    id: 'publisher-country', fields: ['page_publisher', 'country'],
    sql: (p, u) => `-- Open access per year at ${p.page_publisher_name}, articles with a first author in ${p.country_name}
SELECT *
FROM '${u.figures}publishers/${p.page_publisher}/open-access-by-country.csv'
WHERE country_code = ${q(p.country)}
ORDER BY pub_year;`,
  },
  {
    id: 'publisher-institutions', fields: ['page_publisher', 'year'],
    sql: (p, u) => `-- Open access at ${p.page_publisher_name} by institution of the first author, ${p.year}
SELECT *
FROM '${u.figures}publishers/${p.page_publisher}/open-access-by-institution.csv'
WHERE pub_year = ${p.year}
ORDER BY articles DESC, institution;`,
  },
  {
    id: 'publisher-institution', fields: ['page_publisher', 'ror'],
    sql: (p, u) => `-- Open access per year at ${p.page_publisher_name},
-- first authors at the institution with the ROR ID ${p.ror}
SELECT *
FROM '${u.figures}publishers/${p.page_publisher}/open-access-by-institution.csv'
WHERE ror = ${q(`https://ror.org/${p.ror}`)}
ORDER BY pub_year;`,
  },
  {
    id: 'publisher-metadata', fields: ['page_publisher', 'year'],
    sql: (p, u) => `-- CC-licensed articles at ${p.page_publisher_name} by country of the first author, ${p.year},
-- and how many have this information in Crossref
SELECT *
FROM '${u.figures}publishers/${p.page_publisher}/metadata-by-country.csv'
WHERE pub_year = ${p.year}
ORDER BY cc_licensed DESC, country;`,
  },
  {
    id: 'compare', fields: ['compare', 'year'],
    sql: (p, u) => {
      const col = p.compare === 'countries' ? 'country' : 'publisher';
      return `-- Open access share and the part eligible under agreements (est.), ${p.year}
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
  // Agreements with a page of their own: the tables behind it
  ...[['agreement-years', 'articles-by-year.csv', 'Articles eligible under the agreements per year (est.)', []],
    ['agreement-institutions', 'open-access-by-institution.csv', 'Articles eligible under the agreement by institution (est.)', ['year']],
    ['agreement-journals', 'open-access-by-journal.csv', 'Articles eligible under the agreement by journal (est.)', ['year']],
    ['agreement-articles', 'articles.parquet', 'Articles eligible under the agreement (est.)', ['year']]].map(([id, file, title, fields]) => ({
    id, fields: ['page_agreement', ...fields],
    sql: (p, u) => `-- ${title}, ${p.page_agreement_name}${fields.length ? `, ${p.year}` : ''}
SELECT *
FROM '${u.figures}agreements/${p.page_agreement}/${file}'${fields.length ? `\nWHERE pub_year = ${p.year}` : ''}
ORDER BY ${id === 'agreement-articles' ? 'journal, doi' : fields.length ? 'articles DESC' : 'pub_year'};`,
  })),
  {
    id: 'articles', fields: ['agreement', 'year'],
    sql: (p, u) => `-- Articles eligible under ${p.agreement} in ${p.year} (est.): first author at a
-- participating institution, journal listed in the agreement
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
  hybrid_open_agreement: { name: 'open access in hybrid journals, eligible under an agreement (est.)', matched: "a.oa_model = 'hybrid' AND a.is_oa", where: `${hybrid} AND a.cc_license IS NOT NULL` },
  fully_open_agreement: { name: 'in fully open access journals, eligible under an agreement (est.)', matched: "a.oa_model = 'full_oa'", where: "y.oa_model = 'full_oa'" },
  hybrid_closed_agreement: { name: 'subscription articles in hybrid journals, eligible under an agreement (est.)', matched: "a.oa_model = 'hybrid' AND NOT a.is_oa", where: `${hybrid} AND a.cc_license IS NULL` },
  hybrid_open_other: { name: 'open access in hybrid journals, no agreement found', where: `${hybrid} AND a.cc_license IS NOT NULL`, unmatched: true },
  fully_open_other: { name: 'in fully open access journals, no agreement found', where: "y.oa_model = 'full_oa'", unmatched: true },
  hybrid_closed_other: { name: 'subscription articles in hybrid journals, no agreement found', where: `${hybrid} AND a.cc_license IS NULL`, unmatched: true },
  repository_only: { name: 'subscription articles, open access only in a repository', where: `${hybrid} AND a.cc_license IS NULL AND a.oa_status = 'green'` },
  articles: { name: 'all articles' },
  cc_licensed: { name: 'with a Creative Commons licence', where: 'a.cc_license IS NOT NULL' },
  other_cc: { name: 'with another Creative Commons licence', where: "a.cc_license NOT IN ('CC BY', 'CC BY-NC-ND')" },
  ...Object.fromEntries(Object.entries(licence).map(([k, v]) => [k, { name: `with a ${v} licence`, where: `a.cc_license = '${v}'` }])),
  ...Object.fromEntries(Object.entries({ with_orcid: 'ORCID iD', with_funder: 'funder', with_abstract: 'abstract', with_affiliation: 'affiliation' })
    .map(([k, v]) => [k, { name: `with a CC licence and ${v} in Crossref`, where: `a.cc_license IS NOT NULL AND a.${k.replace('with', 'has')}` }])),
};

// 01y9bpm73 from https://ror.org/01y9bpm73; empty if it is no ROR ID
export const rorId = (x) => /^(?:https:\/\/ror\.org\/)?(0[a-z0-9]{8})$/.exec(x.trim().toLowerCase())?.[1] ?? '';

// an institution without a KB code and a name has no ROR ID, and no list behind it
const target = (row, column, year) => (parts[column] && Number(row[column]) > 0 && !('sector' in row && !row.ror)
  ? { part: column, year: row.pub_year ?? String(year), publisher: row.publisher ?? '', country: row.country_code ?? '', issn: row.issn_l ?? '', ror: rorId(row.ror ?? ''), type: row.issn_l ? '' : row.journal_type?.replace('fully open', 'full_oa') ?? '' }
  : null);
for (const id of ['publisher', 'country', 'country-licences', 'country-metadata', 'licences', 'journal-table', 'journal', 'country-publisher', 'country-journals', 'country-journal', 'country-institutions', 'institution',
  'publisher-countries', 'publisher-country', 'publisher-institutions', 'publisher-institution', 'publisher-metadata']) questions.find((x) => x.id === id).behind = target;

const scope = (u) => `scope AS (
  -- publishers with at least 5% of their articles in hybrid journals
  SELECT publisher
  FROM '${u.release}journal_year.parquet' y
  JOIN '${u.release}journals.parquet' j USING (issn_l)
  WHERE ${research}
    AND pub_year BETWEEN ${u.y0} AND ${u.y1}
  GROUP BY publisher
  HAVING coalesce(sum(articles) FILTER (y.oa_model = 'hybrid'), 0)
    >= 0.05 * sum(articles)
)`;

export const behindName = (b, country) => [b.issn ? `ISSN ${b.issn}` : b.ror ? `ROR ${b.ror}` : b.publisher || country(b.country), b.ror ? b.publisher : '', (b.issn || b.publisher) && b.country ? country(b.country) : '', b.year, { hybrid: 'hybrid journals', full_oa: 'fully open journals' }[b.type], parts[b.part].name].filter(Boolean).join(', ');
export const isIssn = (x) => /^\d{4}-\d{3}[\dX]$/.test(x);
export const isBehind = (b) => Object.hasOwn(parts, b.part ?? '') && /^\d{4}$/.test(b.year) && (!b.issn || isIssn(b.issn)) && (!b.ror || (rorId(b.ror) && (b.country || b.publisher)));

// On a country page: all ROR IDs the KB counts with this institution
const kbRors = (ror, u) => `(ror = ${q(`https://ror.org/${ror}`)} OR ror IN (
      -- the university hospital or the institutes that count with it
      SELECT ror
      FROM '${u.figures}kb-institutions.csv'
      WHERE kb_group_id = (
        SELECT kb_group_id
        FROM '${u.figures}kb-institutions.csv'
        WHERE ror = ${q(`https://ror.org/${ror}`)}
      )
    ))`;
function behindSql(b, u, country) {
  const part = parts[b.part];
  const head = `-- Articles behind the number: ${behindName(b, country)}`;
  const inScope = b.publisher || b.issn ? '' : 'SEMI JOIN scope USING (publisher)\n';
  const withScope = b.publisher || b.issn ? '' : `WITH ${scope(u)}\n`;
  const publisher = b.issn ? `\n  AND a.issn_l = ${q(b.issn)}` : b.publisher ? `\n  AND j.publisher = ${q(b.publisher)}` : '';
  // journals of a country and institutions are counted article by article, so these
  // lists are exactly as long as the number
  const exact = b.ror || (b.issn && b.country);
  const agreements = part.matched ? 'SEMI' : part.unmatched ? 'ANTI' : '';
  if (part.matched && !exact) return `${head}${b.country ? '\n-- Agreements count for the country of their consortium. The list can be longer than\n-- the number, because the chart never shows more than the country\'s own articles.' : ''}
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
  return `${head}${b.ror ? '\n-- Only articles with a record in Crossref, as in the table' : ''}${b.country && part.unmatched && !exact ? '\n-- The list can be longer than the number: agreement articles count for the country\n-- of the consortium, also if the first author is in another country.' : ''}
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
${inScope}${b.country || b.ror ? `SEMI JOIN (
  -- first authors ${b.ror ? 'at this institution' : `in ${country(b.country)}`}
  SELECT doi
  FROM '${u.release}article_first_authors/article_first_authors_${b.year}.parquet'
  WHERE ${[b.country && `country_code = ${q(b.country)}`, b.ror && (b.country ? kbRors(b.ror, u) : `ror = ${q(`https://ror.org/${b.ror}`)}`)].filter(Boolean).join('\n    AND ')}
) f USING (doi)\n` : ''}${agreements ? `${agreements} JOIN (
  -- articles eligible under an agreement${b.country ? ' of this country' : ''}
  SELECT doi
  FROM '${u.release}agreement_articles/agreement_articles_${b.year}.parquet'${b.country ? `\n  JOIN '${u.figures}agreement-countries.csv' USING (agreement_id)` : ''}
  WHERE author_role = 'first'${b.country ? `\n    AND country_code = ${q(b.country)}` : ''}
) g USING (doi)\n` : ''}WHERE a.${research}${b.ror ? '\n  AND a.is_in_crossref' : ''}${part.where ? `\n  AND ${part.where}` : ''}${publisher}${b.type ? `\n  AND y.oa_model = ${q(b.type)}` : ''}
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
