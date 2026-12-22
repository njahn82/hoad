-- Chart: Which metadata are in Crossref?
-- Articles with a Creative Commons licence in {y1}, and how many of them
-- have this information in Crossref, by publisher
WITH scope AS (
  -- publishers with at least 5% of their articles in hybrid journals
  SELECT publisher
  FROM '{release}journal_year.parquet' y
  JOIN '{release}journals.parquet' j USING (issn_l)
  WHERE work_type IN ('article', 'review')
    AND pub_year BETWEEN {y0} AND {y1}
  GROUP BY publisher
  HAVING coalesce(sum(articles) FILTER (y.oa_model = 'hybrid'), 0)
    >= 0.05 * sum(articles)
)
SELECT
  publisher,
  count(*)::INT AS cc_licensed,
  count(*) FILTER (has_orcid)::INT AS with_orcid,
  count(*) FILTER (has_funder)::INT AS with_funder,
  count(*) FILTER (has_abstract)::INT AS with_abstract,
  count(*) FILTER (has_affiliation)::INT AS with_affiliation
FROM '{release}articles/articles_{y1}.parquet' a
JOIN '{release}journals.parquet' j USING (issn_l)
SEMI JOIN scope USING (publisher)
WHERE cc_license IS NOT NULL
  AND work_type IN ('article', 'review')
GROUP BY publisher
ORDER BY cc_licensed DESC, publisher;
