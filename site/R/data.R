# Downloads the data release named in settings.R to my_data/ (about 900 MB), or nothing
# if it is already there. Run from the project root: Rscript site/R/data.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
jnanalytics::jn_download("my_data", release = data_release)
jnanalytics::jn_download("my_data", release = data_release, tables = c("articles", "article_first_authors"))
# Tables that are not in the release yet, see data/README.md
for (file in list.files("data", "parquet$")) if (!file.exists(file.path("my_data",
  file))) file.copy(file.path("data", file), "my_data")

# Eligible articles by country: the country of the participating institution counts, not
# that of the consortium, as New Zealand takes part in agreements of the Australian CAUL.
# The next release counts by the same rule (`articles_eligible` in journal_year_country).
# An article matched through a parent or child of the first author's institution counts
# if the author is in the country where that institution has most of its articles.
# Counted again after every download, which writes jn_release.json
eligible_file <- "my_data/eligible_countries.parquet"
if (!file.exists(eligible_file) || file.mtime(eligible_file) < file.mtime("my_data/jn_release.json")) {
  sql <- tempfile(fileext = ".sql")
  write_lines(sprintf("
SET memory_limit = '6GB';
CREATE TEMP TABLE m AS SELECT DISTINCT doi, pub_year, ror FROM 'my_data/agreement_articles/*.parquet' WHERE author_role = 'first' AND pub_year BETWEEN %d AND %d;
CREATE TEMP TABLE f AS SELECT DISTINCT doi, pub_year, ror, country_code FROM 'my_data/article_first_authors/*.parquet' WHERE country_code IS NOT NULL;
CREATE TEMP TABLE home AS
  SELECT ror, country_code AS home FROM (SELECT ror, country_code, count(*) AS n FROM f WHERE ror IS NOT NULL GROUP BY ALL)
  QUALIFY row_number() OVER (PARTITION BY ror ORDER BY n DESC, country_code) = 1;
COPY (
  SELECT DISTINCT doi, m.pub_year, f.country_code
  FROM m LEFT JOIN home USING (ror) JOIN f USING (doi, pub_year)
  WHERE f.ror = m.ror OR f.country_code = home.home
  ORDER BY m.pub_year, f.country_code, doi
) TO 'my_data/eligible_countries.parquet' (FORMAT parquet, COMPRESSION zstd);", y0, y2), sql)
  if (system2("duckdb", c("-no-agent", "-bail"), stdin = sql) != 0) {
    unlink("my_data/eligible_countries.parquet"); stop("Eligible articles by country were not counted") }
  message("eligible_countries: ", round(file.size("my_data/eligible_countries.parquet") / 1e6), " MB")
}
