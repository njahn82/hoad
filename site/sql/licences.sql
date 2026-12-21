-- Chart: Under which licences?
-- Articles with a Creative Commons licence in Crossref, by journal type and year
WITH scope AS (
  -- publishers with at least 5% of their articles in hybrid journals
  SELECT publisher
  FROM '{release}journal_year.parquet' y
  JOIN '{release}journals.parquet' j USING (issn_l)
  WHERE work_type IN ('article', 'review')
    AND pub_year BETWEEN 2019 AND 2025
  GROUP BY publisher
  HAVING coalesce(sum(articles) FILTER (y.oa_model = 'hybrid'), 0)
    >= 0.05 * sum(articles)
)
SELECT
  l.oa_model AS journal_type,
  pub_year,
  sum(articles) FILTER (cc_license = 'CC BY')::INT AS cc_by,
  sum(articles) FILTER (cc_license NOT IN ('CC BY', 'CC BY-NC-ND'))::INT AS other_cc,
  sum(articles) FILTER (cc_license = 'CC BY-NC-ND')::INT AS cc_by_nc_nd,
  sum(articles)::INT AS cc_licensed,
  round(cc_by / cc_licensed, 4) AS share_cc_by
FROM '{release}journal_year_license.parquet' l
JOIN '{release}journals.parquet' j USING (issn_l)
SEMI JOIN scope USING (publisher)
WHERE cc_license IS NOT NULL
  AND l.oa_model IS NOT NULL
  AND work_type IN ('article', 'review')
  AND pub_year BETWEEN 2019 AND 2025
GROUP BY ALL
ORDER BY journal_type DESC, pub_year;
