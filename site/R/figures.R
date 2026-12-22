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

country_pages <- "DE"  # as in components.R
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

# The same by country of the first author. article_first_authors is not among the
# default tables of jn_download(): jn_download(tables = "article_first_authors")
meta_country <- jn_tbl(src, "articles") |>
  filter(pub_year %in% !!years, work_type %in% c("article", "review"), !is.na(cc_license)) |>
  select(doi, issn_l, has_affiliation, has_orcid, has_funder, has_abstract) |> inner_join(journal_pub, by = "issn_l") |>
  inner_join(jn_tbl(src, "article_first_authors") |> filter(pub_year %in% !!years, !is.na(country_code)) |> distinct(doi, pub_year, country_code), by = "doi") |>
  group_by(publisher, country_code, pub_year) |>
  summarise(cc_licensed = n(), across(c(has_affiliation, has_orcid, has_funder, has_abstract), ~ sum(as.integer(.x), na.rm = TRUE)), .groups = "drop") |>
  collect() |> rename_with(~ sub("^has_", "with_", .x)) |> mutate(across(where(is.numeric), as.integer))
save(meta_country |> summarise(.by = c(country_code, pub_year), across(cc_licensed:with_abstract, sum)) |> arrange(country_code, pub_year) |>
       mutate(country = country_name(country_code), .after = country_code), "metadata-by-country")

# All articles in Crossref, open access and subscription
meta_all <- function(by) jn_metadata(src, by = by) |> filter(pub_year %in% years) |> collect() |>
  select(all_of(by), articles_in_crossref, with_affiliation = articles_with_affiliation, with_orcid = articles_with_orcid,
         with_funder = articles_with_funder, with_abstract = articles_with_abstract) |> arrange(across(all_of(by)))
save(meta_all("pub_year"), "metadata-by-year")

# ---- Journals: the same six parts per journal and year -------------------------
# As Parquet, because the CSV would have more than 10 MB. `repository_only`:
# subscription articles whose only free copy is in a repository (OpenAlex: green).
# They stay in subscription and are not part of share_open.
jy <- c("issn_l", "pub_year")
by_journal <- jn_oa(src, by = c(jy, "oa_model")) |> filter(pub_year %in% years, articles > 0) |> collect()
stopifnot(!anyNA(by_journal$oa_model), !anyDuplicated(by_journal[jy]))
green <- jn_tbl(src, "articles") |>
  filter(pub_year %in% !!years, work_type %in% c("article", "review"), is.na(cc_license), oa_status == "green") |>
  count(issn_l, pub_year, name = "repository_only") |> collect()
titles <- jn_tbl(src, "journals") |> distinct(issn_l, title, publisher) |> filter(publisher %in% in_scope) |> collect() |>
  mutate(title = coalesce(str_replace_all(str_squish(title), fixed("&amp;"), "&"), issn_l))
journals <- parts(by_journal, covered(jy), jy) |>
  left_join(select(by_journal, all_of(jy), journal_type = oa_model), by = jy) |> left_join(green, by = jy) |> inner_join(titles, by = "issn_l") |>
  mutate(repository_only = as.integer(if_else(journal_type == "hybrid", coalesce(repository_only, 0L), 0L)),
         journal_type = recode(journal_type, full_oa = "fully open"), across(hybrid_open_agreement:articles, as.integer), pub_year = as.integer(pub_year)) |>
  select(title, issn_l, publisher, pub_year, journal_type, hybrid_open_agreement:articles, share_open, repository_only) |> arrange(issn_l, pub_year)
stopifnot(nrow(journals) == nrow(by_journal), journals$repository_only <= journals$hybrid_closed_agreement + journals$hybrid_closed_other)
arrow::write_parquet(journals, file.path(out, "open-access-by-journal.parquet"), compression = "zstd")
message("open-access-by-journal: ", nrow(journals), " rows")

# The same numbers for the table of the Journals page, packed small: one string per
# journal with the years separated by ";". Fully open: "f" and the articles.
# Hybrid: articles, open access, listed open access, listed subscription, repository only
pack <- function(x, name) { con <- gzfile(file.path(out, name), "wb", compression = 9); writeLines(jsonlite::toJSON(x, auto_unbox = TRUE), con, sep = ""); close(con); message(name, ": ", round(file.size(file.path(out, name)) / 1e6, 2), " MB") }
packed <- journals |> transmute(issn_l, pub_year, v = if_else(journal_type == "hybrid",
    paste(articles, hybrid_open_agreement + hybrid_open_other, hybrid_open_agreement, hybrid_closed_agreement, repository_only, sep = ","),
    paste0("f", articles, ",", fully_open_agreement))) |>
  complete(issn_l, pub_year = years, fill = list(v = "")) |> arrange(issn_l, pub_year) |> summarise(.by = issn_l, v = paste(v, collapse = ";")) |>
  inner_join(titles, by = "issn_l")
other_issns <- jn_tbl(src, "journal_issns") |> collect() |> filter(issn != issn_l) |> summarise(.by = issn_l, issns = paste(sort(issn), collapse = " "))
packed <- packed |> left_join(other_issns, by = "issn_l") |> arrange(issn_l)
pub_names <- sort(unique(packed$publisher))
pack(list(years = years, pubs = pub_names, t = packed$title, i = packed$issn_l, o = coalesce(packed$issns, ""), p = match(packed$publisher, pub_names) - 1L, v = packed$v), "journals.json.gz")

# Per agreement, year and journal: articles by first authors at participating
# institutions, and how many are open access. Loaded when the reader picks one
agr_journals <- jn_tbl(src, "agreement_journal_year") |>
  filter(author_role == "first", work_type %in% c("article", "review"), pub_year %in% !!years) |>
  group_by(agreement_id, issn_l, pub_year) |> summarise(n = sum(articles), oa = sum(articles_oa), .groups = "drop") |> collect() |>
  mutate(j = match(issn_l, packed$issn_l) - 1L) |> filter(!is.na(j), n > 0)
agr_names <- jn_tbl(src, "agreements") |> distinct(agreement_id, agreement_name) |> collect()
agr_packed <- agr_journals |> arrange(agreement_id, pub_year, j) |>
  summarise(.by = c(agreement_id, pub_year), v = paste(j, n, oa, sep = ",", collapse = ";")) |>
  complete(agreement_id, pub_year = years, fill = list(v = "")) |> arrange(agreement_id, pub_year) |> summarise(.by = agreement_id, v = list(v)) |>
  left_join(agr_journals |> mutate(p = packed$publisher[j + 1]) |> summarise(.by = agreement_id, p = list(match(unique(p), pub_names) - 1L)), by = "agreement_id") |>
  left_join(agr_names, by = "agreement_id") |> arrange(agreement_name, desc(agreement_id))
pack(list(id = agr_packed$agreement_id, name = agr_packed$agreement_name, p = lapply(agr_packed$p, I), v = agr_packed$v), "journals-agreements.json.gz")

# ---- Country pages: the same tables by publisher, for the countries with a page --
# One folder per country, e.g. figures/DE/. For the agreements, registry-<CC>.csv
# lists by hand the entries of the current registry which the release does not have
# or has with inferred dates; without it, renewals would look like missing records.
short_consortium <- function(x) case_when(
  str_detect(x, "DEAL") ~ "DEAL", str_detect(x, regex("^hebis", ignore_case = TRUE)) ~ "hebis",
  str_detect(x, regex("^german (academic|library) consortium", ignore_case = TRUE)) ~ "German Academic Consortium",
  str_detect(x, "Max Planck") ~ "Max Planck Digital Library", str_detect(x, "^TIB") ~ "TIB",
  str_detect(x, "^ZBW") ~ "ZBW", str_detect(x, "^ZB MED") ~ "ZB MED",
  str_detect(x, "^Friedrich-Althoff") ~ "Friedrich-Althoff-Konsortium", str_detect(x, "^Fraunhofer") ~ "Fraunhofer",
  # one spelling per institution, so that a renewal is found: without what follows a comma or stands in brackets
  TRUE ~ x |> str_remove(" \\(.*\\)$") |> str_remove(",.*$") |> str_replace("Universitaet", "Universität") |> str_replace("Duesseldorf", "Düsseldorf"))
same_publisher <- c("De Gruyter Brill" = "Walter de Gruyter", "Taylor & Francis" = "Taylor and Francis")
for (cc in country_pages) {
  dir.create(file.path(out, cc), showWarnings = FALSE)
  keys <- c("publisher", "pub_year")
  oa <- jn_oa(src, by = c("pub_year", "country_code", "publisher", "oa_model")) |> filter(pub_year %in% years, country_code == cc) |> collect()
  ids <- agr_cc$agreement_id[agr_cc$country_code %in% cc]
  save(parts(oa, covered(keys, filter(matched, agreement_id %in% !!ids)), keys), file.path(cc, "open-access-by-publisher"))

  lic <- jn_licenses(src, by = c("pub_year", "country_code", "publisher", "oa_model")) |> filter(pub_year %in% years, country_code == cc, !is.na(cc_license), !is.na(oa_model)) |> collect()
  save(licences(c("publisher", "pub_year", "oa_model")), file.path(cc, "licences-by-publisher"))
  save(meta_country |> filter(country_code == cc) |> select(-country_code) |> arrange(publisher, pub_year), file.path(cc, "metadata-by-publisher"))

  # One row per agreement: dates from the registry where the list has them
  reg_file <- sprintf("site/R/registry-%s.csv", cc)
  reg <- if (file.exists(reg_file)) read_csv(reg_file, show_col_types = FALSE) else
    tibble(agreement_id = character(), publisher = character(), consortium = character(), start_date = as.Date(character()), end_date = as.Date(character()), in_data = logical())
  agr <- jn_tbl(src, "agreements") |> collect() |> filter(agreement_id %in% ids)
  gone <- setdiff(reg$agreement_id[reg$in_data], ids)
  if (length(gone)) stop("In registry-", cc, ".csv, but not among the country's agreements: ", paste(gone, collapse = ", "))
  counts <- filter(matched, agreement_id %in% !!ids) |> distinct(agreement_id, ror, doi, oa_model, is_oa) |> collect() |>
    summarise(.by = agreement_id, institutions = n_distinct(ror), articles = n_distinct(doi), open_access = n_distinct(doi[is_oa]))
  save(bind_rows(
    agr |> left_join(select(reg, agreement_id, consortium, s = start_date, e = end_date), by = "agreement_id") |>
      transmute(agreement_id, publisher, consortium = coalesce(lead_institution, consortium), start_date = coalesce(s, start_date), end_date = coalesce(e, end_date), lists = TRUE),
    reg |> filter(!in_data) |> transmute(agreement_id, publisher = recode(publisher, !!!same_publisher), consortium, start_date, end_date, lists = FALSE)) |>
    filter(publisher %in% in_scope) |> mutate(consortium = short_consortium(consortium)) |>
    left_join(counts, by = "agreement_id") |> arrange(publisher, consortium, start_date), file.path(cc, "agreements"))
}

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
  "| `with_affiliation`, `with_orcid`, `with_funder`, `with_abstract` | Articles with this information in Crossref, for at least one author or funder. By publisher and by country: of the articles in `cc_licensed`. By year: of `articles_in_crossref`, open and closed |",
  "| `hybrid_share` | In `publishers-left-out.csv`: share of the publisher's articles in hybrid journals, 2019 to 2025 |",
  "| `hybrid_open_crossref`, `hybrid_open_openalex` | Open articles in hybrid journals by CC licence in Crossref, and according to OpenAlex |",
  "| `repository_only`, `journal_type` | In `open-access-by-journal.parquet`: subscription articles whose only free copy is in a repository according to OpenAlex, also counted in `hybrid_closed_*` and not in `share_open`; type of the journal in that year |",
  "| `institutions`, `articles`, `open_access`, `lists` | In `agreements.csv` of a country: participating institutions with first-author articles, these articles in the years above, those of them that are open access, and whether the release has the agreement's journal and institution lists |",
  "| `cc_crossref`, `open_openalex` | In `licences-crossref-openalex.csv`: articles in all journals of the publisher with a CC licence in Crossref, and open access at the publisher according to OpenAlex |", "",
  "Folders such as `DE/` have the tables of a country page: articles with a first author in that country, by publisher.", "",
  "`journals.json.gz` and `journals-agreements.json.gz` hold the numbers of the Journals page in a packed form. Use `open-access-by-journal.parquet` instead.", "",
  "`chart-*.csv` are the numbers behind the charts of the overview. The SQL that produces them is in `sql/`, see `R/charts.R`. `agreement-countries.csv` has the country of each consortium, from the release or the OA Forward Registry.", "",
  "Matching agreement: the first author's institution and the journal were listed in an agreement that year.", "",
  "Add up counts first, then compute shares. Do not add up countries: an article counts once for each country of its first author. In the country table, agreements count for the country of their consortium."),
  file.path(out, "README.md"))
