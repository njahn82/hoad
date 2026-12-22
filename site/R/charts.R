# Runs the SQL behind each chart of the overview . The overview draws
# these results, and the data viewer shows the same SQL, so they cannot differ.
#   site/sql/<chart>.sql  ->  site/figures/chart-<chart>.csv
# Run from the project root, after figures.R: Rscript site/R/charts.R
# Needs the DuckDB command line tool (duckdb.org).

suppressPackageStartupMessages(library(tidyverse))
fig <- function(name) file.path("site/figures", paste0(name, ".csv"))
read_fig <- function(name) read_csv(fig(name), na = "", show_col_types = FALSE)
src <- jnanalytics::jn_source("my_data")

# Country of each consortium: from the release, else from the registry
registry <- read_csv("site/R/registry-countries.csv", show_col_types = FALSE) |>
  transmute(agreement_id, cc = countrycode::countrycode(country_name, "country.name", "iso2c", warn = FALSE))
jnanalytics::jn_tbl(src, "agreements") |> distinct(agreement_id, country) |> collect() |>
  left_join(registry, by = "agreement_id") |> transmute(agreement_id, country_code = coalesce(country, cc)) |>
  filter(!is.na(country_code)) |> arrange(agreement_id) |> write_csv(fig("agreement-countries"))

for (file in list.files("site/sql", "sql$", full.names = TRUE)) {
  name <- paste0("chart-", tools::file_path_sans_ext(basename(file)))
  sql <- read_file(file) |> str_replace_all(fixed("{release}"), "my_data/") |> str_replace_all(fixed("{figures}"), "site/figures/")
  query <- tempfile(fileext = ".sql"); write_file(sql, query)
  if (system2("duckdb", c("-no-agent", "-csv", "-bail"), stdin = query, stdout = fig(name)) != 0) stop(file, " did not run")
  message(name, ": ", nrow(read_fig(name)), " rows")
}

# figures.R counts the same with the jnanalytics package: both must agree
agree <- function(chart, table, by) {
  a <- read_fig(chart); b <- read_fig(table)
  if (!"pub_year" %in% by) b <- filter(b, pub_year == max(pub_year))
  if ("journal_type" %in% by) b <- mutate(b, journal_type = recode(journal_type, `fully open` = "full_oa"))
  same <- setdiff(intersect(names(a), names(b)), c(by, "pub_year"))
  b <- semi_join(b, a, by = by)
  stopifnot(nrow(a) == nrow(b))
  both <- inner_join(a, b, by = by, suffix = c(".a", ".b"))
  for (v in same) if (any(abs(both[[paste0(v, ".a")]] - both[[paste0(v, ".b")]]) > 1e-3)) stop(chart, " and ", table, " differ in ", v)
}
agree("chart-open", "open-access-by-year", "pub_year")
agree("chart-licences", "licences-by-year", c("pub_year", "journal_type"))
agree("chart-publishers", "open-access-by-publisher", "publisher")
agree("chart-countries", "open-access-by-country", "country_code")
agree("chart-metadata", "metadata-by-publisher", "publisher")
message("The charts agree with the tables of figures.R")
