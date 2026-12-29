-- In which countries an article is eligible, see data.R
SET memory_limit = '6GB';

CREATE TEMP TABLE matched AS
  SELECT DISTINCT doi, pub_year, ror
  FROM 'my_data/agreement_articles/*.parquet'
  WHERE author_role = 'first' AND pub_year BETWEEN {from} AND {to};

CREATE TEMP TABLE first_authors AS
  SELECT DISTINCT doi, pub_year, ror, country_code
  FROM 'my_data/article_first_authors/*.parquet'
  WHERE country_code IS NOT NULL;

-- the country where an institution has most of its articles
CREATE TEMP TABLE home AS
  SELECT ror, country_code AS home
  FROM (
    SELECT ror, country_code, count(*) AS n
    FROM first_authors
    WHERE ror IS NOT NULL
    GROUP BY ALL
  )
  QUALIFY row_number() OVER (PARTITION BY ror ORDER BY n DESC, country_code) = 1;

COPY (
  SELECT DISTINCT doi, m.pub_year, f.country_code
  FROM matched m
  LEFT JOIN home USING (ror)
  JOIN first_authors f USING (doi, pub_year)
  WHERE f.ror = m.ror OR f.country_code = home.home
  ORDER BY m.pub_year, f.country_code, doi
) TO '{file}' (FORMAT parquet, COMPRESSION zstd);
