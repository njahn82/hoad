-- Chart: How do countries differ?
-- Open access and subscription articles per country of the first author in 2025.
-- An article counts once for each country, so do not add countries up.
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
), totals AS (
  -- an article is open if its journal is fully open, or if the journal is
  -- hybrid and the article has a Creative Commons licence in Crossref
  SELECT
    country_code,
    coalesce(sum(articles) FILTER (y.oa_model = 'full_oa'), 0)::INT AS full_oa,
    coalesce(sum(articles_oa) FILTER (y.oa_model = 'hybrid'), 0)::INT AS hybrid_open,
    coalesce(sum(articles - articles_oa) FILTER (y.oa_model = 'hybrid'), 0)::INT AS hybrid_closed
  FROM '{release}journal_year_country.parquet' y
  JOIN '{release}journals.parquet' j USING (issn_l)
  SEMI JOIN scope USING (publisher)
  WHERE work_type IN ('article', 'review')
    AND pub_year = 2025
  GROUP BY ALL
), matched AS (
  -- articles eligible under agreements, for the country of the consortium
  SELECT DISTINCT doi, c.country_code, a.oa_model, a.is_oa
  FROM '{release}agreement_articles/agreement_articles_2025.parquet' a
  JOIN '{figures}agreement-countries.csv' c USING (agreement_id)
  JOIN '{release}journals.parquet' j USING (issn_l)
  SEMI JOIN scope USING (publisher)
  WHERE author_role = 'first'
    AND work_type IN ('article', 'review')
), covered AS (
  SELECT
    country_code,
    count(*) FILTER (oa_model = 'full_oa')::INT AS full_agr,
    count(*) FILTER (oa_model = 'hybrid' AND is_oa)::INT AS agr,
    count(*) FILTER (oa_model = 'hybrid' AND NOT is_oa)::INT AS cov
  FROM matched
  GROUP BY ALL
)
SELECT
  country_code,
  least(agr, hybrid_open)                  AS hybrid_open_agreement,
  hybrid_open - least(agr, hybrid_open)    AS hybrid_open_other,
  least(full_agr, full_oa)                 AS fully_open_agreement,
  full_oa - least(full_agr, full_oa)       AS fully_open_other,
  least(cov, hybrid_closed)                AS hybrid_closed_agreement,
  hybrid_closed - least(cov, hybrid_closed) AS hybrid_closed_other,
  full_oa + hybrid_open + hybrid_closed    AS articles,
  round((full_oa + hybrid_open) / articles, 4) AS share_open
FROM (
  SELECT country_code, full_oa, hybrid_open, hybrid_closed, coalesce(full_agr, 0) AS full_agr,
    coalesce(agr, 0) AS agr, coalesce(cov, 0) AS cov
  FROM totals LEFT JOIN covered USING (country_code)
)
WHERE articles >= 100
  AND country_code IS NOT NULL
ORDER BY articles DESC, country_code;
