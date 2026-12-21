# One small table per chart, written to site/figures/ . The overview
# and the country page read these files, so a chart and its download cannot differ.
# Run from the project root: Rscript site/R/figures.R
# Meant to run once per data release, e.g. in the CI/CD workflow.

suppressPackageStartupMessages({ library(jnanalytics); library(tidyverse); library(htmltools) })
src <- jn_source("my_data")  # reads the release as it is, no download
years <- 2019:2025
y1 <- max(years)
source("R/scope.R")
source("R/portfolio.R")
country_fill <- read_csv("site/R/registry-countries.csv", show_col_types = FALSE) |>
  transmute(agreement_id, cc = countrycode::countrycode(country_name, "country.name", "iso2c", warn = FALSE))

out <- "site/figures"
dir.create(out, showWarnings = FALSE)
save <- function(d, name) { write_csv(d, file.path(out, paste0(name, ".csv")), na = ""); message(name, ": ", nrow(d), " rows") }

# ---- Agreement coverage: first author and journal in an agreement that year ----
journal_pub <- jn_tbl(src, "journals") |> filter(publisher %in% in_scope) |> distinct(issn_l, publisher)
agr_cc <- jn_tbl(src, "agreements") |> distinct(agreement_id, country) |> collect() |>
  left_join(country_fill, by = "agreement_id") |> transmute(agreement_id, country_code = coalesce(country, cc))
matched <- jn_tbl(src, "agreement_articles") |>
  filter(author_role == "first", work_type %in% c("article", "review"), pub_year %in% !!years) |>
  inner_join(journal_pub, by = "issn_l")
# An article in several agreements counts once per group
covered <- function(by, d = matched) d |>
  distinct(across(all_of(c("doi", by, "oa_model", "is_oa")))) |>
  group_by(across(all_of(by))) |>
  summarise(full_agr = sum(if_else(oa_model == "full_oa", 1L, 0L), na.rm = TRUE),
            agr = sum(if_else(oa_model == "hybrid" & is_oa, 1L, 0L), na.rm = TRUE),
            cov = sum(if_else(oa_model == "hybrid" & !is_oa, 1L, 0L), na.rm = TRUE), .groups = "drop") |>
  collect() |> mutate(across(c(full_agr, agr, cov), as.integer))

# Six parts per group. The totals and the agreement matches are counted
# separately, so in small groups the matches are capped at the total.
parts <- function(counts, cover, by) counts |>
  summarise(.by = all_of(by), full = sum(articles[oa_model == "full_oa"]), open = sum(articles_oa[oa_model == "hybrid"]),
            closed = sum(articles[oa_model == "hybrid"]) - open) |>
  left_join(cover, by = by) |>
  mutate(across(c(full_agr, agr, cov), ~ coalesce(.x, 0L)),
         agr = pmin(agr, open), cov = pmin(cov, closed), full_agr = pmin(full_agr, full)) |>
  transmute(across(all_of(by)), hybrid_open_agreement = agr, hybrid_open_other = open - agr,
            fully_open_agreement = full_agr, fully_open_other = full - full_agr,
            hybrid_closed_agreement = cov, hybrid_closed_other = closed - cov,
            articles = full + open + closed, share_open = round((full + open) / articles, 4)) |>
  arrange(across(all_of(by)))

by_year <- jn_oa(src, by = c("pub_year", "oa_model")) |> filter(pub_year %in% years) |> collect()
# Publishers left out of the scope, named under the overview's title
save(publisher_scope |> filter(hybrid_share < hybrid_min) |> arrange(publisher) |> mutate(hybrid_share = round(hybrid_share, 4)), "publishers-left-out")
save(parts(by_year, covered("pub_year"), "pub_year"), "open-access-by-year")

by_pub <- jn_oa(src, by = c("pub_year", "publisher", "oa_model")) |> filter(pub_year %in% years) |> collect()
save(parts(by_pub, covered(c("publisher", "pub_year")), c("publisher", "pub_year")), "open-access-by-publisher")

# Countries: first author's country; agreement matches by the consortium's country
by_cc <- jn_oa(src, by = c("pub_year", "country_code", "oa_model")) |> filter(pub_year %in% years, !is.na(country_code)) |> collect()
cc_cover <- matched |> distinct(doi, pub_year, agreement_id, oa_model, is_oa) |> collect() |>
  inner_join(filter(agr_cc, !is.na(country_code)), by = "agreement_id") |> distinct(doi, pub_year, country_code, oa_model, is_oa) |>
  summarise(.by = c(country_code, pub_year), full_agr = sum(oa_model == "full_oa"), agr = sum(oa_model == "hybrid" & is_oa), cov = sum(oa_model == "hybrid" & !is_oa))
save(parts(by_cc, cc_cover, c("country_code", "pub_year")) |> mutate(country = country_name(country_code), .after = country_code), "open-access-by-country")

# ---- Licences: articles with a CC licence in Crossref ---------------------------
lic_cols <- c(`CC BY` = "cc_by", `CC BY-SA` = "cc_by_sa", `CC BY-ND` = "cc_by_nd", `CC BY-NC` = "cc_by_nc", `CC BY-NC-SA` = "cc_by_nc_sa", `CC BY-NC-ND` = "cc_by_nc_nd")
lic <- jn_licenses(src, by = c("pub_year", "publisher", "oa_model")) |> filter(pub_year %in% years, !is.na(cc_license), !is.na(oa_model)) |> collect()
stopifnot(all(lic$cc_license %in% names(lic_cols)))
licences <- function(by) lic |> summarise(.by = all_of(c(by, "cc_license")), n = sum(articles)) |>
  mutate(cc_license = factor(lic_cols[cc_license], lic_cols)) |>
  pivot_wider(names_from = cc_license, values_from = n, values_fill = 0, names_sort = TRUE) |>
  mutate(cc_licensed = rowSums(pick(any_of(unname(lic_cols)))), share_cc_by = round(cc_by / cc_licensed, 4)) |>
  rename(journal_type = oa_model) |> mutate(journal_type = recode(journal_type, full_oa = "fully open")) |>
  arrange(across(any_of(c("publisher", "pub_year", "journal_type"))))
save(licences(c("pub_year", "oa_model")), "licences-by-year")
save(licences(c("publisher", "pub_year", "oa_model")), "licences-by-publisher")
lic <- jn_licenses(src, by = c("pub_year", "country_code", "oa_model")) |> filter(pub_year %in% years, !is.na(cc_license), !is.na(oa_model), !is.na(country_code)) |> collect()
save(licences(c("country_code", "pub_year", "oa_model")) |> mutate(country = country_name(country_code), .after = country_code) |> arrange(country_code, pub_year, journal_type), "licences-by-country")

# ---- Open metadata in Crossref: articles with a CC licence, by publisher --------
meta <- jn_tbl(src, "articles") |>
  filter(pub_year %in% !!years, work_type %in% c("article", "review"), !is.na(cc_license)) |>
  inner_join(journal_pub, by = "issn_l") |> group_by(publisher, pub_year) |>
  summarise(cc_licensed = n(), across(c(has_affiliation, has_orcid, has_funder, has_abstract), ~ sum(as.integer(.x), na.rm = TRUE)), .groups = "drop") |>
  collect() |> rename_with(~ sub("^has_", "with_", .x))
gap <- jn_oa(src, by = c("pub_year", "publisher"), oa_model = "hybrid") |> filter(pub_year %in% years) |> collect() |>
  transmute(publisher, pub_year, hybrid_articles = articles, hybrid_open_crossref = articles_oa, hybrid_open_openalex = articles_oa_openalex)
save(full_join(meta, gap, by = c("publisher", "pub_year")) |> mutate(across(where(is.numeric), ~ as.integer(coalesce(.x, 0)))) |> arrange(publisher, pub_year), "metadata-by-publisher")

# CC licence in Crossref and open access in OpenAlex, all journals of a publisher
lic_cr_ox <- function(by) jn_tbl(src, "journal_year") |>
  filter(pub_year %in% !!years, work_type %in% c("article", "review")) |>
  inner_join(journal_pub, by = "issn_l") |> group_by(across(all_of(by))) |>
  summarise(articles = sum(articles), cc_crossref = sum(articles_with_cc_license), open_openalex = sum(articles_oa_openalex), .groups = "drop") |>
  collect() |> mutate(across(where(is.numeric), as.integer)) |> arrange(across(all_of(by)))
save(lic_cr_ox(c("publisher", "pub_year")), "licences-crossref-openalex")

# The same for all articles in Crossref, open and closed: the release has no
# country for single articles, so the CC-licensed ones cannot be picked out
meta_all <- function(by) jn_metadata(src, by = by) |> filter(pub_year %in% years) |> collect() |>
  select(all_of(by), articles_in_crossref, with_affiliation = articles_with_affiliation, with_orcid = articles_with_orcid,
         with_funder = articles_with_funder, with_abstract = articles_with_abstract) |> arrange(across(all_of(by)))
save(meta_all("pub_year"), "metadata-by-year")
save(meta_all(c("country_code", "pub_year")) |> filter(!is.na(country_code)) |> mutate(country = country_name(country_code), .after = country_code), "metadata-by-country")

# ---- What the columns mean --------------------------------------------------------
release <- jsonlite::fromJSON("my_data/jn_release.json")
rel <- unlist(release)[grepl("^20\\d\\d-\\d\\d-\\d\\d$", unlist(release))][1]
writeLines(c(
  "# Tables behind the charts ", "",
  sprintf("Data release %s, CC0. Research articles and reviews, %d to %d, at the %d publishers whose hybrid journals account for at least %d%% of their articles.",
          coalesce(rel, "2026-11-18"), min(years), y1, length(in_scope), round(hybrid_min * 100)), "",
  "| Column | Meaning |", "|---|---|",
  "| `hybrid_open_agreement`, `hybrid_open_other` | Articles in hybrid journals with a CC licence in Crossref, with and without a matching agreement |",
  "| `fully_open_agreement`, `fully_open_other` | Articles in fully open journals, with and without a matching agreement |",
  "| `hybrid_closed_agreement`, `hybrid_closed_other` | Other articles in hybrid journals, with and without a matching agreement |",
  "| `share_open` | Open articles divided by all articles |",
  "| `cc_by` to `cc_by_nc_nd`, `cc_licensed` | Articles by CC licence in Crossref. Fully open articles without one are not included |",
  "| `with_affiliation`, `with_orcid`, `with_funder`, `with_abstract` | Articles with this information in Crossref, for at least one author or funder. By publisher: of the articles in `cc_licensed`. By year and by country: of `articles_in_crossref`, open and closed |",
  "| `hybrid_share` | In `publishers-left-out.csv`: share of the publisher's articles in hybrid journals, 2019 to 2025 |",
  "| `hybrid_open_crossref`, `hybrid_open_openalex` | Open articles in hybrid journals by CC licence in Crossref, and according to OpenAlex |",
  "| `cc_crossref`, `open_openalex` | In `licences-crossref-openalex.csv`: articles in all journals of the publisher with a CC licence in Crossref, and open access at the publisher according to OpenAlex |", "",
  "`chart-*.csv` are the numbers behind the charts of the overview. The SQL that produces them is in `sql/`, see `R/charts.R`. `agreement-countries.csv` has the country of each consortium, from the release or the OA Forward Registry.", "",
  "Matching agreement: the first author's institution and the journal were listed in an agreement that year.", "",
  "Add up counts first, then compute shares. Do not add up countries: an article counts once for each country of its first author. In the country table, agreements count for the country of their consortium."),
  file.path(out, "README.md"))
