-- What the other two files of the data viewer need, for the years {from} to {to}
SET memory_limit = '3GB';
SET threads = {threads};

CREATE MACRO short(x) AS replace(x, 'https://ror.org/', '');

CREATE TEMP TABLE publishers AS
  SELECT DISTINCT publisher FROM 'site/figures/open-access-by-publisher.csv';
CREATE TEMP TABLE names AS
  FROM read_csv('{countries_file}', nullstr = '', all_varchar = true);
CREATE TEMP TABLE known AS
  FROM read_csv('{periods_file}', nullstr = '', all_varchar = true);

-- German institutions as on the Germany page: a university counts with its hospital, Max
-- Planck and Fraunhofer with their institutes (KB). `top`: the ROR ID they count with
CREATE TEMP TABLE page AS
  SELECT kb_id, any_value(ror) AS top, any_value(institution) AS institution
  FROM read_csv('site/figures/DE/open-access-by-institution.csv', all_varchar = true)
  WHERE ror LIKE 'http%' AND kb_id IS NOT NULL
  GROUP BY kb_id;
CREATE TEMP TABLE kb AS
  SELECT k.ror, k.kb_unit, p.top, count(*) OVER (PARTITION BY k.kb_group_id) > 1 AS has_units
  FROM read_csv('site/figures/kb-institutions.csv', all_varchar = true) k
  JOIN page p ON p.kb_id = k.kb_group_id;

-- `unit_id`: the ROR ID the author gave, for German institutions with units
CREATE TEMP TABLE first_authors AS
  SELECT DISTINCT
    doi,
    pub_year,
    country,
    short(CASE WHEN country_code = 'DE' THEN coalesce(kb.top, f.ror) ELSE f.ror END) AS institution_id,
    CASE WHEN country_code = 'DE' AND has_units THEN short(f.ror) END AS unit_id
  FROM 'my_data/article_first_authors/*.parquet' f
  LEFT JOIN kb USING (ror)
  LEFT JOIN names USING (country_code)
  WHERE pub_year BETWEEN {from} AND {to};
