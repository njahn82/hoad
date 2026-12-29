# The tables of the data viewer: one row per article, in site/figures/viewer/. All of its
# numbers are counted from them, and check-viewer.mjs compares these with the charts.
#   articles-<year>.parquet  all columns
#   counts-<year>.parquet    without DOI and institutions
#   places-<year>.parquet    without DOI and journal, sorted by institution
#   institutions.parquet     names of the institutions
#   agreements.parquet       names, publishers and periods of the agreements
#   openapc.parquet          eligible open access articles and those in OpenAPC (ODbL)
#   lists.json               institutions and agreements to pick from in the form
#   choices.json             which choices have articles together, see assets/choices.js
# The browser loads only the years and the kind of file a query needs. In the long run
# the article table belongs in the data release (jn_analytics).
# Run from the project root, after figures.R: Rscript site/R/viewer.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
out <- "site/figures/viewer"
names_only <- "names" %in% commandArgs(TRUE)  # keeps the tables per year
if (!names_only) unlink(out, recursive = TRUE)
dir.create(out, recursive = TRUE, showWarnings = FALSE)
tmp <- function(d, name) { f <- file.path(tempdir(), paste0(name, ".csv")); write_csv(d, f, na = ""); f }
fig <- function(name) read_csv(file.path("site/figures", name), na = "", show_col_types = FALSE)

countries <- tibble(country_code = c(na.omit(countrycode::codelist$iso2c), "XK")) |> mutate(country = country_name(country_code))
# One period per agreement, as on the country pages where they have a better one
known <- map(country_pages$country_code, \(cc) { d <- fig(file.path(cc, "agreements.csv"))
  if (!"dates" %in% names(d)) d$dates <- TRUE; filter(d, lists, dates) }) |> bind_rows() |>
  distinct(agreement_id, .keep_all = TRUE) |> transmute(agreement_id, known_period = paste(start_date, "to", end_date))

setup <- function(from, to, threads) sprintf("
SET memory_limit = '3GB'; SET threads = %d;
CREATE TEMP TABLE publishers AS SELECT DISTINCT publisher FROM 'site/figures/open-access-by-publisher.csv';
CREATE TEMP TABLE names AS FROM read_csv('%s', nullstr = '', all_varchar = true);
CREATE TEMP TABLE known AS FROM read_csv('%s', nullstr = '', all_varchar = true);
CREATE MACRO short(x) AS replace(x, 'https://ror.org/', '');
-- German institutions as on the Germany page: a university counts with its hospital, Max
-- Planck and Fraunhofer with their institutes (KB). `units`: their own ROR IDs
CREATE TEMP TABLE page AS SELECT kb_id, any_value(ror) AS top, any_value(institution) AS institution
  FROM read_csv('site/figures/DE/open-access-by-institution.csv', all_varchar = true) WHERE ror LIKE 'http%%' AND kb_id IS NOT NULL GROUP BY kb_id;
CREATE TEMP TABLE kb AS SELECT k.ror, k.kb_unit, p.top, count(*) OVER (PARTITION BY k.kb_group_id) > 1 AS has_units
  FROM read_csv('site/figures/kb-institutions.csv', all_varchar = true) k JOIN page p ON p.kb_id = k.kb_group_id;
CREATE TEMP TABLE first_authors AS
  SELECT DISTINCT doi, pub_year, country, short(CASE WHEN country_code = 'DE' THEN coalesce(kb.top, f.ror) ELSE f.ror END) AS institution_id,
    CASE WHEN country_code = 'DE' AND has_units THEN short(f.ror) END AS unit_id
  FROM 'my_data/article_first_authors/*.parquet' f LEFT JOIN kb USING (ror) LEFT JOIN names USING (country_code) WHERE pub_year BETWEEN %d AND %d;
", threads, countries_file, known_file, from, to)
countries_file <- tmp(countries, "countries"); known_file <- tmp(known, "known")

per_year <- function(y) str_replace_all("
CREATE OR REPLACE TEMP TABLE t AS
WITH f AS (
  SELECT doi, list_sort(list(DISTINCT country) FILTER (country IS NOT NULL)) AS countries,
    list_sort(list(DISTINCT institution_id) FILTER (institution_id IS NOT NULL)) AS institution_ids,
    list_sort(list(DISTINCT unit_id) FILTER (unit_id IS NOT NULL)) AS unit_ids
  FROM first_authors WHERE pub_year = {y} GROUP BY doi
), g AS (
  SELECT doi, list_sort(list(DISTINCT agreement_id)) AS agreements,
    list_sort(list(DISTINCT agreement_id || ':' || short(coalesce(kb.top, a.ror)))) AS eligible_through
  FROM 'my_data/agreement_articles/agreement_articles_{y}.parquet' a LEFT JOIN kb USING (ror) WHERE author_role = 'first' GROUP BY doi
), e AS (
  SELECT doi, list_sort(list(country)) AS eligible_countries
  FROM 'my_data/eligible_countries.parquet' JOIN names USING (country_code) WHERE pub_year = {y} GROUP BY doi
)
SELECT {y}::SMALLINT AS year, a.doi, coalesce(replace(trim(regexp_replace(j.title, '\\s+', ' ', 'g')), '&amp;', '&'), j.issn_l) AS journal, j.issn_l, j.publisher,
  CASE WHEN y.oa_model = 'full_oa' THEN 'fully open access' WHEN a.cc_license IS NOT NULL THEN 'hybrid open access' ELSE 'subscription' END AS access,
  a.cc_license AS licence, coalesce(a.oa_status = 'green', false) AS in_repository,
  g.agreements IS NOT NULL AS eligible, coalesce(g.agreements, []) AS agreements, coalesce(e.eligible_countries, []) AS eligible_countries,
  coalesce(f.countries, []) AS countries, coalesce(f.institution_ids, []) AS institution_ids, coalesce(f.unit_ids, []) AS unit_ids, coalesce(g.eligible_through, []) AS eligible_through,
  coalesce(a.has_affiliation, false) AS has_affiliation, coalesce(a.has_orcid, false) AS has_orcid, coalesce(a.has_funder, false) AS has_funder,
  coalesce(a.has_abstract, false) AS has_abstract, a.is_in_crossref AS in_crossref
FROM 'my_data/articles/articles_{y}.parquet' a JOIN 'my_data/journals.parquet' j USING (issn_l)
JOIN (SELECT DISTINCT issn_l, oa_model FROM 'my_data/journal_year.parquet' WHERE pub_year = {y}) y USING (issn_l)
SEMI JOIN publishers USING (publisher) LEFT JOIN f USING (doi) LEFT JOIN g USING (doi) LEFT JOIN e USING (doi)
WHERE a.work_type IN ('article', 'review');
COPY (FROM t ORDER BY publisher, issn_l, access, doi) TO '{out}/articles-{y}.parquet' (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 19, ROW_GROUP_SIZE 3000000);
COPY (SELECT * EXCLUDE (doi, institution_ids, unit_ids, eligible_through) FROM t ORDER BY publisher, issn_l, access, licence, eligible, agreements, countries) TO '{out}/counts-{y}.parquet' (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 19, ROW_GROUP_SIZE 3000000);
COPY (SELECT * EXCLUDE (doi, journal, issn_l) FROM t ORDER BY institution_ids, publisher, access, licence) TO '{out}/places-{y}.parquet' (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 19, ROW_GROUP_SIZE 3000000);
", c("\\{y\\}" = as.character(y), "\\{out\\}" = out))

small <- str_replace_all("
-- the name in OpenAlex, or else on an agreement list, and the most frequent country.
-- `part_of`: for the IDs in unit_ids, the institution they are counted with
CREATE TEMP TABLE listed AS SELECT short(ror) AS id, coalesce(any_value(i.name), min(a.inst_name)) AS name
  FROM 'my_data/institutions.parquet' i FULL JOIN 'my_data/agreement_institutions.parquet' a USING (ror) GROUP BY 1;
COPY (
  WITH used AS (SELECT DISTINCT unnest(list_concat(institution_ids, [split_part(x, ':', 2) FOR x IN eligible_through])) AS institution_id FROM '{out}/places-*.parquet'),
  place AS (SELECT institution_id, country FROM (SELECT institution_id, country, count(*) AS n FROM first_authors GROUP BY ALL) QUALIFY row_number() OVER (PARTITION BY institution_id ORDER BY n DESC, country) = 1),
  unit AS (SELECT short(ror) AS institution_id, any_value(kb_unit) AS name, any_value(short(top)) AS part_of FROM kb
    WHERE has_units AND ror <> top AND short(ror) IN (SELECT unnest(unit_ids) FROM '{out}/places-*.parquet') GROUP BY 1)
  SELECT institution_id, coalesce(page.institution, unit.name, listed.name, 'ROR ' || institution_id) AS institution, CASE WHEN part_of IS NULL THEN country ELSE 'Germany' END AS country, part_of
  FROM (FROM used UNION SELECT institution_id FROM unit) LEFT JOIN unit USING (institution_id) LEFT JOIN page ON short(top) = institution_id LEFT JOIN listed ON id = institution_id LEFT JOIN place USING (institution_id) ORDER BY institution, institution_id
) TO '{out}/institutions.parquet' (FORMAT parquet, COMPRESSION zstd);
CREATE TEMP TABLE a AS
  SELECT agreement_id, coalesce(any_value(agreement_name), agreement_id) AS agreement, any_value(publisher) AS publisher,
    coalesce(any_value(known_period), any_value(CASE WHEN NOT is_period_inferred THEN start_date || ' to ' || end_date END)) AS period
  FROM 'my_data/agreements.parquet' LEFT JOIN known USING (agreement_id) GROUP BY 1;
COPY (SELECT DISTINCT agreement_id, coalesce(agreement, agreement_id) AS agreement, period
  FROM (SELECT DISTINCT unnest(agreements) AS agreement_id FROM '{out}/counts-*.parquet') LEFT JOIN a USING (agreement_id) ORDER BY 1) TO '{out}/agreements.parquet' (FORMAT parquet, COMPRESSION zstd);
-- eligible open access articles of a country, and those that its institutions reported
COPY (
  WITH o AS (SELECT doi, country, CASE WHEN agreement IS NULL THEN 'with a charge' ELSE 'under an agreement' END AS reported FROM 'my_data/openapc.parquet' JOIN names USING (country_code) WHERE country IN ({openapc})),
  x AS (SELECT doi, year, journal, issn_l, publisher, access, eligible_countries FROM '{out}/articles-*.parquet'),
  e AS (SELECT * EXCLUDE (eligible_countries), unnest(eligible_countries) AS country FROM x WHERE access <> 'subscription')
  SELECT coalesce(e.country, o.country) AS country, x.year, x.publisher, x.journal, x.issn_l, x.doi, x.access, e.doi IS NOT NULL AS eligible_open, o.reported
  FROM (SELECT * FROM e WHERE country IN ({openapc})) e FULL JOIN o USING (doi, country) JOIN x ON x.doi = coalesce(e.doi, o.doi)
  WHERE e.doi IS NOT NULL OR o.reported = 'under an agreement' ORDER BY ALL
) TO '{out}/openapc.parquet' (FORMAT parquet, COMPRESSION zstd, COMPRESSION_LEVEL 19);
-- to pick from in the form: institutions with 20 or more articles in the last complete year,
-- and the hospitals and institutes in unit_ids. One abroad, as the Max Planck Institute for
-- Psycholinguistics, counts as an institution of its own
COPY (
  WITH n AS (SELECT id, count(*) AS n FROM (SELECT unnest(institution_ids) AS id FROM '{out}/places-{y1}.parquet' WHERE in_crossref) GROUP BY 1)
  SELECT id, institution || ', ' || country AS label, NULL AS kind FROM n JOIN '{out}/institutions.parquet' ON institution_id = id WHERE n >= 20 AND NOT starts_with(institution, 'ROR ')
  UNION ALL
  SELECT 'u:' || short(kb.ror), CASE WHEN kb_unit IS NULL THEN coalesce(listed.name, page.institution) || ', only ROR ' || short(kb.ror) ELSE kb_unit || ', Germany, ROR ' || short(kb.ror) END, 'unit'
  FROM kb JOIN page USING (top) LEFT JOIN listed ON id = short(kb.ror) WHERE has_units AND short(kb.ror) IN (SELECT unnest(unit_ids) FROM '{out}/places-*.parquet')
  ORDER BY label
) TO '{lists}/institutions.json' (ARRAY true);
COPY (
  SELECT agreement_id AS id, left(agreement, 80) || ', ' || agreement_id AS label FROM '{out}/agreements.parquet' ORDER BY label
) TO '{lists}/agreements.json' (ARRAY true);
-- Which choices of the form have articles together. `m`: a bit per year and access type.
-- A country fits an agreement if one of its institutions takes part, not if an author from
-- a participating institution abroad has a second address there
CREATE TEMP TABLE x AS SELECT publisher, countries, agreements, eligible_through, unit_ids, in_crossref,
  1::BIGINT << ((year - {y0}) * 3 + CASE access WHEN 'hybrid open access' THEN 0 WHEN 'fully open access' THEN 1 ELSE 2 END) AS m FROM '{out}/places-*.parquet';
CREATE TEMP TABLE through AS SELECT DISTINCT split_part(pair, ':', 1) AS a, split_part(pair, ':', 2) AS id, unit_ids FROM (SELECT unnest(eligible_through) AS pair, unit_ids FROM x WHERE in_crossref);
COPY (
  SELECT '' AS a, publisher, c, bit_or(m) AS m FROM (SELECT publisher, unnest(list_append(countries, '')) AS c, m FROM x) GROUP BY ALL
  UNION ALL
  SELECT a, publisher, c, bit_or(m) FROM (SELECT a, publisher, unnest(list_append(countries, '')) AS c, m FROM (SELECT unnest(agreements) AS a, publisher, countries, m FROM x WHERE in_crossref))
    WHERE c = '' OR (a, c) IN (SELECT (a, country) FROM through JOIN '{out}/institutions.parquet' ON id = institution_id) GROUP BY ALL
  ORDER BY a, publisher, c
) TO '{lists}/together.csv';
COPY (
  SELECT DISTINCT a, id FROM through UNION
  SELECT DISTINCT a, 'u:' || u.institution_id FROM (SELECT a, id, unnest(unit_ids) AS unit FROM through) JOIN '{out}/institutions.parquet' u ON u.institution_id = unit AND part_of = id ORDER BY ALL
) TO '{lists}/taking_part.csv';
", c("\\{out\\}" = out, "\\{y0\\}" = as.character(y0), "\\{y1\\}" = as.character(y1), "\\{lists\\}" = tempdir(),
     "\\{openapc\\}" = paste0("'", country_name(country_pages$country_code[country_pages$openapc]), "'", collapse = ", ")))

run <- function(...) { sql <- tempfile(fileext = ".sql"); write_lines(c(...), sql)
  system2("duckdb", c("-no-agent", "-bail"), stdin = sql) }
# four years at a time, as the strong compression uses one core per file
done <- if (names_only) 0 else parallel::mclapply(years, \(y) run(setup(y, y, 2), per_year(y)), mc.cores = 4,
  mc.preschedule = FALSE)
if (any(done != 0) || run(setup(y0, y2, 4), small) != 0) stop("The tables of the data viewer were not written")
# Consecutive agreements that share a page can be picked together
read_list <- \(name) jsonlite::fromJSON(file.path(tempdir(), paste0(name, ".json")))
together <- agreement_pages |> filter(str_detect(agreements, fixed("|"))) |>
  transmute(id = agreements, label = sprintf("%s and %s, %s", consortium, publisher,
    str_replace_all(agreements, fixed("|"), " and ")))
lists <- list(institutions = select(read_list("institutions"), id, label), agreements = bind_rows(together, read_list("agreements")))
write_lines(jsonlite::toJSON(lists), file.path(out, "lists.json"))
# Positions in these lists, counted from 0. `all` and `agreements`: "publisher country bits",
# where the country -1 stands for any. `institutions`: those that take part in an agreement
stopifnot(length(years) <= 10)  # the bits of a year and access type have to fit into 32
read_pairs <- \(name) read_csv(file.path(tempdir(), paste0(name, ".csv")), na = character(), show_col_types = FALSE)
pairs <- read_pairs("together"); ids <- setdiff(sort(unique(pairs$a)), "")
of <- list(publishers = sort(unique(pairs$publisher)), countries = setdiff(sort(unique(pairs$c)), ""))
rows <- pairs |> summarise(.by = a, v = paste(match(publisher, of$publishers) - 1, coalesce(match(c, of$countries), 0) - 1, m, collapse = ";")) |> deframe()
part <- read_pairs("taking_part") |> mutate(at = match(id, lists$institutions$id) - 1) |> drop_na(at) |>
  summarise(.by = a, v = paste(at, collapse = " ")) |> deframe()
write_lines(jsonlite::toJSON(c(list(years = years), of, list(all = jsonlite::unbox(rows[[1]]), ids = ids, agreements = unname(rows[ids]),
  institutions = unname(coalesce(part[ids], ""))))), file.path(out, "choices.json"))
walk(list.files(out, full.names = TRUE), \(f) message(basename(f), ": ", round(file.size(f) / 1e6, 2), " MB"))
