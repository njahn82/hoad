# Keeps the key figures of a data release in data/releases/<release>/, so that the page
# "Changes" can compare the newest release with the one before. Run once per release,
# after data.R, from the project root: Rscript site/R/release.R
# For another release: Rscript site/R/release.R <folder with its tables> <release>

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
args <- commandArgs(TRUE)
from <- if (length(args)) args[1] else "my_data"
name <- if (length(args) > 1) args[2] else data_release
src <- jnanalytics::jn_source(from)
source("site/R/scope.R")
source("site/R/indicators.R")

out <- file.path("data", "releases", name)
dir.create(out, showWarnings = FALSE, recursive = TRUE)
table_of <- \(file) arrow::read_parquet(file.path(from, paste0(file, ".parquet")))

table_of("release") |>
  select(crossref = crossref_snapshot, openalex = openalex_snapshot, jct = jct_snapshot) |>
  mutate(across(everything(), as.character)) |>
  write_csv(file.path(out, "sources.csv"))

jn_oa(src, by = c("publisher", "pub_year", "oa_model")) |>
  filter(pub_year %in% years) |>
  collect() |>
  summarise(
    .by = c(publisher, pub_year),
    open_access = sum(articles[oa_model == "full_oa"]) + sum(articles_oa[oa_model == "hybrid"]),
    articles = sum(articles)
  ) |>
  filter(articles > 0) |>
  relocate(articles, .before = open_access) |>
  arrange(publisher, pub_year) |>
  write_csv(file.path(out, "articles.csv"))

listed <- \(file, id, as) {
  table_of(file) |> distinct(agreement_id, .data[[id]]) |> count(agreement_id, name = as)
}

table_of("agreements") |>
  filter(publisher %in% in_scope) |>
  left_join(listed("agreement_institutions", "ror", "institutions"), by = "agreement_id") |>
  left_join(listed("agreement_journals", "issn_l", "journals"), by = "agreement_id") |>
  select(
    agreement_id,
    publisher,
    country,
    consortium = lead_institution,
    start_date,
    end_date,
    institutions,
    journals
  ) |>
  arrange(agreement_id) |>
  write_csv(file.path(out, "agreements.csv"), na = "")

message(out, ": ", paste(list.files(out), collapse = ", "))
