-- Chart: How many articles are open access?
-- Open access and subscription articles per year, eligible under an agreement (est.) or not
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
    pub_year,
    coalesce(sum(articles) FILTER (y.oa_model = 'full_oa'), 0)::INT AS full_oa,
    coalesce(sum(articles_oa) FILTER (y.oa_model = 'hybrid'), 0)::INT AS hybrid_open,
    coalesce(sum(articles - articles_oa) FILTER (y.oa_model = 'hybrid'), 0)::INT AS hybrid_closed
  FROM '{release}journal_year.parquet' y
  JOIN '{release}journals.parquet' j USING (issn_l)
  SEMI JOIN scope USING (publisher)
  WHERE work_type IN ('article', 'review')
    AND pub_year BETWEEN 2019 AND 2025
  GROUP BY ALL
), matched AS (
  -- first author's institution and journal were in an agreement that year
  SELECT DISTINCT doi, a.pub_year, a.oa_model, a.is_oa
  FROM read_parquet([
    '{release}agreement_articles/agreement_articles_2019.parquet',
    '{release}agreement_articles/agreement_articles_2020.parquet',
    '{release}agreement_articles/agreement_articles_2021.parquet',
    '{release}agreement_articles/agreement_articles_2022.parquet',
    '{release}agreement_articles/agreement_articles_2023.parquet',
    '{release}agreement_articles/agreement_articles_2024.parquet',
    '{release}agreement_articles/agreement_articles_2025.parquet'
  ]) a
  JOIN '{release}journals.parquet' j USING (issn_l)
  SEMI JOIN scope USING (publisher)
  WHERE author_role = 'first'
    AND work_type IN ('article', 'review')
), covered AS (
  SELECT
    pub_year,
    count(*) FILTER (oa_model = 'full_oa')::INT AS full_agr,
    count(*) FILTER (oa_model = 'hybrid' AND is_oa)::INT AS agr,
    count(*) FILTER (oa_model = 'hybrid' AND NOT is_oa)::INT AS cov
  FROM matched
  GROUP BY ALL
)
SELECT
  pub_year,
  least(agr, hybrid_open)                  AS hybrid_open_agreement,
  hybrid_open - least(agr, hybrid_open)    AS hybrid_open_other,
  least(full_agr, full_oa)                 AS fully_open_agreement,
  full_oa - least(full_agr, full_oa)       AS fully_open_other,
  least(cov, hybrid_closed)                AS hybrid_closed_agreement,
  hybrid_closed - least(cov, hybrid_closed) AS hybrid_closed_other,
  full_oa + hybrid_open + hybrid_closed    AS articles,
  round((full_oa + hybrid_open) / articles, 4) AS share_open
FROM (
  SELECT pub_year, full_oa, hybrid_open, hybrid_closed, coalesce(full_agr, 0) AS full_agr,
    coalesce(agr, 0) AS agr, coalesce(cov, 0) AS cov
  FROM totals LEFT JOIN covered USING (pub_year)
)
ORDER BY pub_year;
