-- The articles of the year {year}, one row per article, in three files
CREATE TEMP TABLE t AS
WITH authors AS (
  SELECT
    doi,
    list_sort(list(DISTINCT country) FILTER (country IS NOT NULL)) AS countries,
    list_sort(list(DISTINCT institution_id) FILTER (institution_id IS NOT NULL)) AS institution_ids,
    list_sort(list(DISTINCT unit_id) FILTER (unit_id IS NOT NULL)) AS unit_ids
  FROM first_authors
  WHERE pub_year = {year}
  GROUP BY doi
), matches AS (
  SELECT
    doi,
    list_sort(list(DISTINCT agreement_id)) AS agreements,
    list_sort(list(DISTINCT agreement_id || ':' || short(coalesce(kb.top, a.ror)))) AS eligible_through
  FROM 'my_data/agreement_articles/agreement_articles_{year}.parquet' a
  LEFT JOIN kb USING (ror)
  WHERE author_role = 'first'
  GROUP BY doi
), eligible AS (
  SELECT doi, list_sort(list(country)) AS eligible_countries
  FROM 'my_data/eligible_countries.parquet'
  JOIN names USING (country_code)
  WHERE pub_year = {year}
  GROUP BY doi
), models AS (
  SELECT DISTINCT issn_l, oa_model
  FROM 'my_data/journal_year.parquet'
  WHERE pub_year = {year}
)
SELECT
  {year}::SMALLINT AS year,
  a.doi,
  coalesce(
    replace(trim(regexp_replace(j.title, '\s+', ' ', 'g')), '&amp;', '&'),
    j.issn_l
  ) AS journal,
  j.issn_l,
  j.publisher,
  CASE
    WHEN models.oa_model = 'full_oa' THEN 'fully open access'
    WHEN a.cc_license IS NOT NULL THEN 'hybrid open access'
    ELSE 'subscription'
  END AS access,
  a.cc_license AS licence,
  coalesce(a.oa_status = 'green', false) AS in_repository,
  matches.agreements IS NOT NULL AS eligible,
  coalesce(matches.agreements, []) AS agreements,
  coalesce(eligible.eligible_countries, []) AS eligible_countries,
  coalesce(authors.countries, []) AS countries,
  coalesce(authors.institution_ids, []) AS institution_ids,
  coalesce(authors.unit_ids, []) AS unit_ids,
  coalesce(matches.eligible_through, []) AS eligible_through,
  coalesce(a.has_affiliation, false) AS has_affiliation,
  coalesce(a.has_orcid, false) AS has_orcid,
  coalesce(a.has_funder, false) AS has_funder,
  coalesce(a.has_abstract, false) AS has_abstract,
  a.is_in_crossref AS in_crossref
FROM 'my_data/articles/articles_{year}.parquet' a
JOIN 'my_data/journals.parquet' j USING (issn_l)
JOIN models USING (issn_l)
SEMI JOIN publishers USING (publisher)
LEFT JOIN authors USING (doi)
LEFT JOIN matches USING (doi)
LEFT JOIN eligible USING (doi)
WHERE a.work_type IN ('article', 'review');

-- Sorted so that equal values stand together, which makes the files small
COPY (
  FROM t
  ORDER BY publisher, issn_l, access, doi
) TO '{out}/articles-{year}.parquet'
  (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 19, ROW_GROUP_SIZE 3000000);
COPY (
  SELECT * EXCLUDE (doi, institution_ids, unit_ids, eligible_through)
  FROM t
  ORDER BY publisher, issn_l, access, licence, eligible, agreements, countries
) TO '{out}/counts-{year}.parquet'
  (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 19, ROW_GROUP_SIZE 3000000);
COPY (
  SELECT * EXCLUDE (doi, journal, issn_l)
  FROM t
  ORDER BY institution_ids, publisher, access, licence
) TO '{out}/places-{year}.parquet'
  (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 19, ROW_GROUP_SIZE 3000000);
