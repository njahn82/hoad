# One small table per chart, written to site/figures/. The pages read these files, so a
# chart and its download cannot differ. Run once per data release and after a change to
# the lists of pages, from the project root: Rscript site/R/figures.R

suppressPackageStartupMessages({ library(jnanalytics); library(tidyverse); library(htmltools) })
source("site/R/settings.R")
source("site/R/indicators.R")  # how everything is counted
src <- jn_source("my_data")  # reads the release as it is, no download
source("site/R/scope.R")
# Where the release has no country. The Australian consortium CAUL also covers New Zealand and
# counts under Australia, as in the release
country_fill <- read_csv("site/R/registry-countries.csv", show_col_types = FALSE) |>
  transmute(agreement_id, cc = countrycode::countrycode(country_name, "country.name", "iso2c", warn = FALSE))
out <- "site/figures"
dir.create(out, showWarnings = FALSE)
# Tables of pages that are no longer listed
unlink(setdiff(list.dirs(out, recursive = FALSE),
  file.path(out, c(country_pages$country_code, "publishers", "agreements", "viewer"))), recursive = TRUE)
unlink(setdiff(list.dirs(file.path(out, c("publishers", "agreements")), recursive = FALSE),
  file.path(out, c(file.path("publishers", publisher_pages$page),
    file.path("agreements", agreement_pages$page)))), recursive = TRUE)
save <- function(d, name) { write_csv(d, file.path(out, paste0(name, ".csv")), na = ""); message(name, ": ", nrow(d), " rows") }

# ---- Agreement coverage: first author and journal in an agreement that year ----
journal_pub <- jn_tbl(src, "journals") |> filter(publisher %in% in_scope) |> distinct(issn_l, publisher)
# The first lines of the pages say so, see publishers_covered in components/common.R
stopifnot(all(in_scope %in% (jn_tbl(src, "agreements") |> distinct(publisher) |> pull())))
agr_cc <- jn_tbl(src, "agreements") |> distinct(agreement_id, country) |> collect() |>
  left_join(country_fill, by = "agreement_id") |> transmute(agreement_id, country_code = coalesce(country, cc))
matched <- jn_tbl(src, "agreement_articles") |>
  filter(author_role == "first", work_type %in% c("article", "review"), pub_year %in% !!years) |>
  inner_join(journal_pub, by = "issn_l")
# Tables by institution and agreement leave out articles without a record in Crossref
no_record <- jn_tbl(src, "articles") |> filter(pub_year %in% !!years, !is_in_crossref) |> distinct(doi) |>
  collect() |> arrow::arrow_table()
# In which countries an article is eligible, see data.R: the country of the
# participating institution, not of the consortium
eligible_cc <- arrow::open_dataset("my_data/eligible_countries.parquet") |> select(doi, country_code)

by_year <- jn_oa(src, by = c("pub_year", "oa_model")) |> filter(pub_year %in% years) |> collect()
# Publishers left out of the scope, named under the overview's title
save(publisher_scope |> filter(hybrid_share < hybrid_min) |> arrange(publisher) |>
  mutate(hybrid_share = round(hybrid_share, 4)), "publishers-left-out")
save(parts(by_year, covered("pub_year"), "pub_year"), "open-access-by-year")

by_pub <- jn_oa(src, by = c("pub_year", "publisher", "oa_model")) |> filter(pub_year %in% years) |> collect()
save(parts(by_pub, covered(c("publisher", "pub_year")), c("publisher", "pub_year")), "open-access-by-publisher")

# Countries: the first author's country, for eligible articles that of the participating
# institution, which is the same
by_cc <- jn_oa(src, by = c("pub_year", "country_code", "oa_model")) |>
  filter(pub_year %in% years, !is.na(country_code)) |> collect()
cc_cover <- matched |> distinct(doi, pub_year, publisher, oa_model, is_oa) |> inner_join(eligible_cc, by = "doi") |>
  count(publisher, country_code, pub_year, oa_model, is_oa) |> collect() |>
  summarise(.by = c(publisher, country_code, pub_year), full_agr = sum(n[oa_model == "full_oa"]),
    agr = sum(n[oa_model == "hybrid" & is_oa]), cov = sum(n[oa_model == "hybrid" & !is_oa]))
cc_cover_all <- cc_cover |> summarise(.by = c(country_code, pub_year), across(c(full_agr, agr, cov), sum))
save(agr_cc |> filter(!is.na(country_code)) |> arrange(agreement_id), "agreement-countries")
save(parts(by_cc, cc_cover_all, c("country_code", "pub_year")) |>
  mutate(country = country_name(country_code), .after = country_code), "open-access-by-country")

# ---- Licences of open access articles, see licences() ----------------------------
lic <- jn_licenses(src, by = c("pub_year", "publisher", "oa_model")) |> filter(pub_year %in% years) |> open_only() |> collect()
save(licences(lic, "pub_year"), "licences-by-year")
save(licences(lic, c("publisher", "pub_year")), "licences-by-publisher")
lic <- jn_licenses(src, by = c("pub_year", "country_code", "oa_model")) |>
  filter(pub_year %in% years, !is.na(country_code)) |> open_only() |> collect()
save(licences(lic, c("country_code", "pub_year")) |>
  mutate(country = country_name(country_code), .after = country_code) |>
  arrange(country_code, pub_year, journal_type), "licences-by-country")

# ---- Open metadata in Crossref: articles with a CC licence, by publisher --------
# How many of these articles have each kind of information in Crossref
count_metadata <- function(d, by) d |> group_by(across(all_of(by))) |>
  summarise(cc_licensed = n(), across(c(has_affiliation, has_orcid, has_funder, has_abstract),
    ~ sum(as.integer(.x), na.rm = TRUE)), .groups = "drop") |>
  collect() |> rename_with(~ sub("^has_", "with_", .x)) |> mutate(across(where(is.numeric), as.integer))
cc_licensed <- jn_tbl(src, "articles") |>
  filter(pub_year %in% !!years, work_type %in% c("article", "review"), !is.na(cc_license)) |>
  select(doi, issn_l, pub_year, has_affiliation, has_orcid, has_funder, has_abstract) |>
  inner_join(journal_pub, by = "issn_l")
meta <- count_metadata(cc_licensed, c("publisher", "pub_year"))
save(by_pub |> filter(articles > 0) |> distinct(publisher, pub_year) |> left_join(meta, by = c("publisher", "pub_year")) |>
  mutate(across(where(is.numeric), ~ as.integer(coalesce(.x, 0)))) |> arrange(publisher, pub_year), "metadata-by-publisher")

# Open access in hybrid journals by CC licence in Crossref and by status hybrid in OpenAlex
save(jn_tbl(src, "articles") |> filter(pub_year %in% !!years, work_type %in% c("article", "review")) |>
  select(doi, issn_l, pub_year, cc_license, oa_status) |>
  inner_join(journal_pub, by = "issn_l") |> semi_join(jn_tbl(src, "journal_year") |>
    filter(oa_model == "hybrid") |> distinct(issn_l, pub_year), by = c("issn_l", "pub_year")) |>
  two_sources(c("publisher", "pub_year")), "licences-crossref-openalex")

# Open metadata by country of the first author. article_first_authors is not among the
# default tables of jn_download(): jn_download(tables = "article_first_authors")
# Year by year, because the first authors of all years need 6 GB of memory
meta_country <- map(years, \(y) filter(cc_licensed, pub_year == y) |>
  inner_join(jn_tbl(src, "article_first_authors") |> filter(pub_year == y, !is.na(country_code)) |>
    distinct(doi, country_code), by = "doi") |>
  count_metadata(c("publisher", "country_code", "pub_year"))) |> bind_rows()
save(meta_country |> summarise(.by = c(country_code, pub_year), across(cc_licensed:with_abstract, sum)) |>
  arrange(country_code, pub_year) |>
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
# Journals that changed from hybrid to fully open access in the years covered, and since when.
# Only marked: in the years before, their articles count as in any hybrid journal
flips <- by_journal |> arrange(issn_l, pub_year) |>
  mutate(.by = issn_l, was_hybrid = cumsum(oa_model == "hybrid") > 0, later_full = rev(cumall(rev(oa_model == "full_oa")))) |>
  filter(was_hybrid, later_full) |> summarise(.by = issn_l, fully_open_since = as.integer(min(pub_year)))
journals <- parts(by_journal, covered(jy), jy) |>
  left_join(select(by_journal, all_of(jy), journal_type = oa_model), by = jy) |> left_join(green, by = jy) |>
  inner_join(titles, by = "issn_l") |>
  mutate(repository_only = as.integer(if_else(journal_type == "hybrid", coalesce(repository_only, 0L), 0L)),
         journal_type = recode(journal_type, full_oa = "fully open"),
         across(hybrid_open_eligible:articles, as.integer), pub_year = as.integer(pub_year)) |>
  left_join(flips, by = "issn_l") |>
  select(title, issn_l, publisher, pub_year, journal_type, hybrid_open_eligible:articles, share_open,
    repository_only, fully_open_since) |> arrange(issn_l, pub_year)
stopifnot(nrow(journals) == nrow(by_journal), journals$repository_only <= journals$hybrid_closed_eligible +
  journals$hybrid_closed_not_eligible)
arrow::write_parquet(journals, file.path(out, "open-access-by-journal.parquet"), compression = "zstd")
message("open-access-by-journal: ", nrow(journals), " rows")
# Open metadata by journal, for the publisher pages: a publisher can act on its journals
meta_journal <- count_metadata(filter(cc_licensed, publisher %in% !!publisher_pages$publisher),
  c("issn_l", "pub_year")) |> inner_join(titles, by = "issn_l") |>
  select(title, issn_l, publisher, pub_year, cc_licensed:with_abstract) |> arrange(issn_l, pub_year)
arrow::write_parquet(meta_journal, file.path(out, "metadata-by-journal.parquet"), compression = "zstd")
message("metadata-by-journal: ", nrow(meta_journal), " rows")

# The same numbers for the table of the Journals page, packed small: one string per
# journal with the years separated by ";". Fully open: "f" and the articles.
# Hybrid: articles, open access, listed open access, listed subscription, repository only
since <- function(issn) coalesce(flips$fully_open_since[match(issn, flips$issn_l)], 0L)  # 0: did not change
pack <- function(x, name) { con <- gzfile(file.path(out, name), "wb", compression = 9)
  writeLines(jsonlite::toJSON(x, auto_unbox = TRUE), con, sep = ""); close(con)
  message(name, ": ", round(file.size(file.path(out, name)) / 1e6, 2), " MB") }
packed <- journals |> transmute(issn_l, pub_year, v = if_else(journal_type == "hybrid",
    paste(articles, hybrid_open_eligible + hybrid_open_not_eligible, hybrid_open_eligible,
      hybrid_closed_eligible, repository_only, sep = ","),
    paste0("f", articles, ",", fully_open_eligible))) |>
  complete(issn_l, pub_year = years, fill = list(v = "")) |> arrange(issn_l, pub_year) |>
  summarise(.by = issn_l, v = paste(v, collapse = ";")) |>
  inner_join(titles, by = "issn_l")
other_issns <- jn_tbl(src, "journal_issns") |> collect() |> filter(issn != issn_l) |>
  summarise(.by = issn_l, issns = paste(sort(issn), collapse = " "))
packed <- packed |> left_join(other_issns, by = "issn_l") |> arrange(issn_l)
pub_names <- sort(unique(packed$publisher))
pack(list(years = years, pubs = pub_names, t = packed$title, i = packed$issn_l,
  o = coalesce(packed$issns, ""), p = match(packed$publisher, pub_names) - 1L, since = since(packed$issn_l),
  v = packed$v), "journals.json.gz")

# Per agreement, year and journal: articles by first authors at participating
# institutions, and how many are open access. Loaded when the reader picks one
agr_journals <- jn_tbl(src, "agreement_journal_year") |>
  filter(author_role == "first", work_type %in% c("article", "review"), pub_year %in% !!years) |>
  group_by(agreement_id, issn_l, pub_year) |> summarise(n = sum(articles), oa = sum(articles_oa),
    .groups = "drop") |> collect() |>
  mutate(j = match(issn_l, packed$issn_l) - 1L) |> filter(!is.na(j), n > 0)
agr_names <- jn_tbl(src, "agreements") |> distinct(agreement_id, agreement_name) |> collect()
agr_packed <- agr_journals |> arrange(agreement_id, pub_year, j) |>
  summarise(.by = c(agreement_id, pub_year), v = paste(j, n, oa, sep = ",", collapse = ";")) |>
  complete(agreement_id, pub_year = years, fill = list(v = "")) |> arrange(agreement_id, pub_year) |>
  summarise(.by = agreement_id, v = list(v)) |>
  left_join(agr_journals |> mutate(p = packed$publisher[j + 1]) |>
    summarise(.by = agreement_id, p = list(match(sort(unique(p)), pub_names) - 1L)), by = "agreement_id") |>
  left_join(agr_names, by = "agreement_id") |> arrange(agreement_name, desc(agreement_id))
pack(list(id = agr_packed$agreement_id, name = agr_packed$agreement_name, p = lapply(agr_packed$p, I),
  v = agr_packed$v), "journals-agreements.json.gz")

# Institutions listed in each agreement, with or without articles
agr_i <- jn_tbl(src, "agreement_institutions") |> distinct(agreement_id, ror) |> collect()
listed_n <- count(agr_i, agreement_id, name = "institutions")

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
  TRUE ~ x |> str_remove(" \\(.*\\)$") |> str_remove(",.*$") |> str_replace("Universitaet", "Universität") |> 
    str_replace("Duesseldorf", "Düsseldorf"))
same_publisher <- c("De Gruyter Brill" = "Walter de Gruyter", "Taylor & Francis" = "Taylor and Francis")
# One name per ROR ID, from OpenAlex, for all institutions of first authors: table
# `institutions` of jnanalytics. The names in the agreement lists differ from list to
# list and cover few institutions. Here they only help the search: `other_words` has the
# words of these and of other names in OpenAlex. A handful of IDs are in neither source
all_names <- local({
  words <- \(d) d |> mutate(word = str_split(str_to_lower(text), "[^[:alnum:]]+")) |> select(ror, word) |>
    unnest(word) |> filter(str_length(word) > 1) |> distinct()
  oa <- arrow::read_parquet("my_data/institutions.parquet") |> mutate(other_names = lapply(other_names, as.character))
  lists <- jn_tbl(src, "agreement_institutions") |> distinct(ror, inst_name) |> collect() |> filter(!is.na(inst_name))
  rest <- lists |> filter(!ror %in% oa$ror) |> arrange(ror, inst_name) |> distinct(ror, .keep_all = TRUE) |>
    transmute(ror, institution = str_squish(inst_name))
  named <- bind_rows(transmute(oa, ror, institution = name), rest)
  other <- bind_rows(oa |> select(ror, text = other_names) |> unnest(text), rename(lists, text = inst_name)) |> words() |>
    anti_join(words(rename(named, text = institution)), by = c("ror", "word")) |>
    summarise(.by = ror, other_words = paste(word, collapse = " "))
  left_join(named, other, by = "ror") |> mutate(other_words = coalesce(other_words, ""))
})
institution_names <- function(rors) tibble(ror = unique(na.omit(rors))) |> left_join(all_names, by = "ror") |>
  mutate(institution = coalesce(institution, paste("ROR", str_remove(ror, "https://ror.org/"))),
    other_words = coalesce(other_words, ""))
# Institutions in Germany as coded by the Kompetenznetzwerk Bibliometrie (KB), table
# kb_institutions of jnanalytics. Top level: a university with its hospital, Max
# Planck and Fraunhofer with their institutes. `part`: the hospital or institute
kb <- arrow::read_parquet("my_data/kb_institutions.parquet")
save(select(kb, ror, kb_group_id, kb_group, kb_unit, kb_sectors), "kb-institutions")
sector_names <- c(uni = "University", mpg = "Max Planck", fhg = "Fraunhofer", hgf = "Helmholtz",
  wgl = "Leibniz", fh = "University of applied sciences", khmh = "Art or music college",
  hosp = "Hospital", `res-b` = "Federal research", `res-l` = "State research", akad = "Academy of sciences",
  com = "Company", pub = "Public authority", ev = "Association",
  int = "International organisation", foreign = "Foreign organisation", virt = "Research network",
  prax = "Practice or laboratory", sfdfg = "Other research", aif = "Industrial research", priv = "Private", sonst = "Other")
stopifnot(all(na.omit(unlist(str_split(kb$kb_sectors, fixed("|")))) %in% names(sector_names)))
sector_label <- function(x) map_chr(str_split(x, fixed("|")), \(s) if (anyNA(s)) "NA" else {
  s <- if (all(s %in% c("sfdfg", "aif"))) s else setdiff(s, c("sfdfg", "aif"))  # marks next to a sector
  paste(sector_names[names(sector_names) %in% s], collapse = " | ")
})
no_hospital <- "Without university hospital"
no_institute <- "NA (no institute given)"
# One row per ROR ID. `id`: ROR ID of the top level. Institutions the KB does not have
# keep their name in OpenAlex, with the sector NA. `named`: institution_names()
kb_places <- function(named, size) {
  top <- kb |> filter(is.na(kb_unit)) |> left_join(size, by = "ror") |>
    arrange(kb_group_id, desc(coalesce(n, 0L)), ror) |> distinct(kb_group_id, .keep_all = TRUE)
  coded <- kb |> left_join(select(top, kb_group_id, id = ror, top_sectors = kb_sectors), by = "kb_group_id") |>
    mutate(id = coalesce(id, ror)) |> left_join(named, by = "ror") |>
    transmute(ror, id, kb_id = kb_group_id, words = str_squish(paste(coalesce(institution, ""), coalesce(other_words, ""))),
      institution = kb_group, sector = sector_label(coalesce(top_sectors, kb_sectors)), part = kb_unit)
  bind_rows(coded, named |> filter(!ror %in% kb$ror) |>
    transmute(ror, id = ror, kb_id = NA_character_, institution, sector = "NA", part = NA_character_, words = other_words))
}
# Germany as coded by the KB; elsewhere one row per ROR ID, without sectors and parts
places_in <- function(cc, named, size) if (cc == "DE") kb_places(named, size) else
  named |> transmute(ror, id = ror, kb_id = NA_character_, institution, sector = "NA", part = NA_character_, words = other_words)
no_name <- "NA (no institution in OpenAlex)"  # one row for all articles without a ROR ID
# One row per top level, `words` for the search
top_levels <- function(places) places |> summarise(.by = c(id, kb_id, institution, sector),
  words = paste(unique(words[is.na(part)]), collapse = " "))
# One row per article, top level and part. An article with the hospital is not counted
# as "without", also if its author names the university as well
article_places <- function(first, places) {
  d <- first |> inner_join(places, by = "ror") |> distinct(doi, id, part)
  split <- unique(places$id[!is.na(places$part)])
  society <- unique(places$id[places$sector %in% c("Max Planck", "Fraunhofer")])
  d |> mutate(.by = c(doi, id), keep = !is.na(part) | all(is.na(part))) |> filter(keep) |> select(-keep) |>
    mutate(part = case_when(!is.na(part) ~ part, id %in% intersect(split, society) ~ no_institute, id %in% split ~ no_hospital))
}
# Parts for the page: per top level a list of name, years and words for the search
pack_parts <- function(rows, ids, places) {
  words <- places |> filter(!is.na(part)) |> summarise(.by = c(id, part), words = paste(unique(words), collapse = " "))
  rows |> separate_wider_delim(id, "\t", names = c("id", "part")) |> left_join(words, by = c("id", "part")) |>
    mutate(words = coalesce(words, "")) |>
    arrange(id, part) |> summarise(.by = id, u = list(pmap(list(part, v, words), \(p, v, w) c(p, v, w)))) |>
    (\(d) lapply(ids, \(x) { k <- match(x, d$id); if (is.na(k)) list() else d$u[[k]] }))()
}
# The packed file of a table by institution. `p`: its rows, with a country on publisher pages,
# `parts`: those of the German hospitals and institutes, NULL in other countries
pack_institutions <- function(p, parts, places, file) {
  x <- list(years = years, t = p$institution, i = str_remove(p$id, "https://ror.org/"), o = p$words, v = p$v)
  if ("country" %in% names(p)) {
    x$countries <- sort(unique(p$country)); x$c <- match(p$country, x$countries) - 1L
  }
  if (!is.null(parts)) {
    x$sectors <- sort(unique(p$sector)); x$s <- match(p$sector, x$sectors) - 1L
    x$u <- pack_parts(parts, p$id, places)
  }
  pack(x, file)
}
# Articles one by one, with what is needed to count them. `d`: the matches to agreements,
# `only`: the articles to count. They are picked before the joins, which saves memory
one_by_one <- function(d, only = NULL, in_years = years) jn_tbl(src, "articles") |>
  filter(pub_year %in% !!in_years, work_type %in% c("article", "review")) |>
  select(doi, issn_l, pub_year, cc_license, oa_status, is_in_crossref, with_affiliation = has_affiliation,
    with_orcid = has_orcid, with_funder = has_funder, with_abstract = has_abstract) |>
  (\(a) if (is.null(only)) a else semi_join(a, only, by = "doi"))() |>
  inner_join(journal_pub, by = "issn_l") |>
  inner_join(jn_tbl(src, "journal_year") |> distinct(issn_l, pub_year, oa_model), by = c("issn_l", "pub_year")) |>
  left_join(d |> distinct(doi) |> mutate(listed = 1L), by = "doi") |>
  mutate(listed = coalesce(listed, 0L), hybrid = if_else(oa_model == "hybrid", 1L, 0L), cc = if_else(is.na(cc_license), 0L, 1L),
         green = if_else(oa_status == "green", 1L, 0L, missing = 0L))
# One string per row of the page's table, years separated by ";":
# articles, hybrid open access, fully open access, listed, repository only
by_row <- function(d, id) d |>
  transmute(id = .data[[id]], pub_year, v = paste(articles, hybrid_open_eligible + hybrid_open_not_eligible,
    fully_open_eligible + fully_open_not_eligible,
    hybrid_open_eligible + fully_open_eligible + hybrid_closed_eligible, repository_only, sep = ",")) |>
  mutate(v = str_remove(v, "(,0)+$")) |> complete(id, pub_year = years, fill = list(v = "")) |>
  arrange(id, pub_year) |> summarise(.by = id, v = paste(v, collapse = ";"))
openapc <- arrow::read_parquet("my_data/openapc.parquet")
# An agreement ID ends with a code of the consortium, e.g. els2026caul. New entries have
# no name and country yet; the code finds those of its other agreements
consortium_code <- function(id) str_remove(str_extract(id, "(?<=20\\d\\d).*$"), "\\d$")
codes <- jn_tbl(src, "agreements") |> collect() |> left_join(agr_cc, by = "agreement_id") |>
  mutate(code = consortium_code(agreement_id)) |> arrange(desc(start_date)) |>
  summarise(.by = code, code_name = first(na.omit(lead_institution)),
    code_country = if (n_distinct(country_code, na.rm = TRUE) == 1) first(na.omit(country_code)) else NA)
# Eligible open access articles and those that institutions in the same country have
# reported to OpenAPC, matched by DOI, one row per article and country. Only in OpenAPC
# (`eligible` FALSE): reported under an agreement, in the journals of these pages, but not
# in the estimate. Also for countries where nobody reports: it shows what the estimate adds
reported <- openapc |> transmute(country_code, doi, how = if_else(is.na(agreement), "apc", "agreement"),
  reported_id = agreement, by_ror = ror) |>
  arrange(country_code, doi, how) |> distinct(country_code, doi, .keep_all = TRUE)
# Searched once, for all pages
reported_articles <- jn_tbl(src, "articles") |>
  filter(work_type %in% c("article", "review"), pub_year %in% !!years) |> select(doi, issn_l, pub_year) |>
  semi_join(arrow::arrow_table(doi = unique(reported$doi)), by = "doi") |>
  inner_join(journal_pub, by = "issn_l") |> distinct(doi, publisher, pub_year) |> collect()
only_reported <- function(reported, open_eligible) reported_articles |>
  inner_join(reported, by = "doi", relationship = "one-to-many") |> anti_join(open_eligible, by = c("country_code", "doi"))
openapc_all <- local({
  open_eligible <- matched |> filter(oa_model == "full_oa" | is_oa) |> distinct(doi, publisher, pub_year) |>
    left_join(distinct(eligible_cc), by = "doi") |> collect() |>
    left_join(reported, by = c("country_code", "doi"), na_matches = "never") |>
    # without a known country, a report from any country counts
    left_join(reported |> arrange(how) |> distinct(doi, .keep_all = TRUE) |> select(doi, any_how = how), by = "doi") |>
    mutate(how = if_else(is.na(country_code), any_how, how)) |> select(-any_how)
  only <- only_reported(filter(reported, how == "agreement"), open_eligible)
  stopifnot(!anyDuplicated(open_eligible[c("country_code", "doi")]), !anyDuplicated(only[c("country_code", "doi")]))
  bind_rows(mutate(open_eligible, eligible = TRUE), mutate(only, eligible = FALSE)) |>
    select(country_code, doi, publisher, pub_year, eligible, how)
})
openapc_table <- function(d, by) d |>
  summarise(.by = all_of(by), eligible_open = sum(eligible),
    in_openapc_agreement = sum(eligible & how %in% "agreement"), in_openapc_apc = sum(eligible & how %in% "apc"),
    not_in_openapc = sum(eligible & is.na(how)), only_in_openapc = sum(!eligible)) |> arrange(across(all_of(by)))
# All countries together: an article with authors in two countries counts once. Those
# without a known country are only in these totals
openapc_once <- function(d) d |> arrange(doi, !eligible, is.na(how), how) |> distinct(doi, .keep_all = TRUE)
save(openapc_once(openapc_all) |> openapc_table(c("publisher", "pub_year")), "openapc-by-publisher")
first_authors <- function(cc) jn_tbl(src, "article_first_authors") |>
  filter(country_code == cc, pub_year %in% !!years) |> distinct(doi, ror) |> compute()
sizes <- list()  # articles per ROR ID; the largest one stands for the institution on all pages
for (cc in country_pages$country_code) {
  dir.create(file.path(out, cc), showWarnings = FALSE)
  keys <- c("publisher", "pub_year")
  oa <- jn_oa(src, by = c("pub_year", "country_code", "publisher", "oa_model")) |>
    filter(pub_year %in% years, country_code == cc) |> collect()
  ids <- agr_cc$agreement_id[agr_cc$country_code %in% cc]
  by_publisher <- parts(oa, filter(cc_cover, country_code == cc) |> select(-country_code), keys)
  eligible_here <- semi_join(matched, filter(eligible_cc, country_code == cc), by = "doi")
  save(by_publisher |> mutate(country_code = cc, .before = 1), file.path(cc, "open-access-by-publisher"))

  lic <- jn_licenses(src, by = c("pub_year", "country_code", "publisher", "oa_model")) |>
    filter(pub_year %in% years, country_code == cc) |> open_only() |> collect()
  save(licences(lic, c("publisher", "pub_year")), file.path(cc, "licences-by-publisher"))
  save(meta_country |> filter(country_code == cc) |> select(-country_code) |> arrange(publisher, pub_year),
    file.path(cc, "metadata-by-publisher"))

  # One row per agreement: dates from the registry where the list has them
  reg_file <- sprintf("site/R/registry-%s.csv", cc)
  reg <- if (file.exists(reg_file)) read_csv(reg_file, show_col_types = FALSE) else
    tibble(agreement_id = character(), publisher = character(), consortium = character(),
      start_date = as.Date(character()), end_date = as.Date(character()), in_data = logical())
  agr <- jn_tbl(src, "agreements") |> collect() |> filter(agreement_id %in% ids)
  gone <- setdiff(reg$agreement_id[reg$in_data], ids)
  if (length(gone)) stop("In registry-", cc, ".csv, but not among the country's agreements: ", paste(gone, collapse = ", "))
  counts <- filter(matched, agreement_id %in% !!ids) |> anti_join(no_record, by = "doi") |>
    distinct(agreement_id, ror, doi, oa_model, is_oa) |> collect() |>
    summarise(.by = agreement_id, articles = n_distinct(doi), open_access = n_distinct(doi[is_oa]))
  agr <- if (file.exists(reg_file)) agr |>
    left_join(select(reg, agreement_id, consortium, s = start_date, e = end_date), by = "agreement_id") |>
      transmute(agreement_id, publisher, consortium = coalesce(lead_institution, consortium),
        start_date = coalesce(s, start_date), end_date = coalesce(e, end_date), lists = TRUE)
    # without a registry list, `dates` says if the release has more than the year in the ID
    else agr |> mutate(code = consortium_code(agreement_id)) |> left_join(codes, by = "code") |>
      transmute(agreement_id, publisher,
        consortium = str_squish(coalesce(lead_institution, code_name, toupper(code))), start_date, end_date,
        lists = TRUE, dates = !is_period_inferred)
  save(bind_rows(agr,
    reg |> filter(!in_data) |> transmute(agreement_id, publisher = recode(publisher, !!!same_publisher),
      consortium, start_date, end_date, lists = FALSE)) |>
    filter(publisher %in% in_scope) |> mutate(consortium = short_consortium(consortium)) |>
    left_join(listed_n, by = "agreement_id") |> left_join(counts, by = "agreement_id") |>
    arrange(publisher, consortium, start_date), file.path(cc, "agreements"))

  save(filter(openapc_all, country_code == cc) |> openapc_table(keys), file.path(cc, "openapc-by-publisher"))

  # By journal and by institution, counted article by article: first author in the
  # country, listed if one of its institutions there takes part in an agreement
  first_here <- first_authors(cc)
  own_articles <- one_by_one(eligible_here, first_here) |> compute()
  own_journals <- six(own_articles, c("issn_l", "pub_year")) |> mutate(country_code = cc) |> inner_join(titles, by = "issn_l") |>
    mutate(journal_type = if_else(fully_open_eligible + fully_open_not_eligible > 0, "fully open", "hybrid")) |>
    select(country_code, title, issn_l, publisher, pub_year, journal_type, hybrid_open_eligible:articles,
      share_open, repository_only) |> arrange(issn_l, pub_year)
  stopifnot(!anyDuplicated(own_journals[c("issn_l", "pub_year")]), sum(own_journals$articles) == sum(oa$articles),
    sum(own_journals$hybrid_open_eligible) == sum(by_publisher$hybrid_open_eligible),
    sum(own_journals$hybrid_closed_eligible) == sum(by_publisher$hybrid_closed_eligible))
  arrow::write_parquet(own_journals, file.path(out, cc, "open-access-by-journal.parquet"), compression = "zstd")
  message(cc, "/open-access-by-journal: ", nrow(own_journals), " rows")
  p <- by_row(own_journals, "issn_l") |> inner_join(titles, by = c(id = "issn_l")) |>
    left_join(rename(other_issns, id = issn_l), by = "id")
  own_pubs <- sort(unique(p$publisher))
  pack(list(years = years, pubs = own_pubs, t = p$title, i = p$id, o = coalesce(p$issns, ""),
    p = match(p$publisher, own_pubs) - 1L, since = since(p$id), v = p$v), file.path(cc, "journals.json.gz"))

  # Institutions, see places_in(). Articles without a record in Crossref are left out:
  # most of them are repository copies counted as articles, which would lower the
  # share of some institutions by up to 40 points
  one <- own_articles |> filter(is_in_crossref) |> select(doi, pub_year, hybrid, cc, listed, green) |> collect()
  first <- first_here |> collect() |> filter(doi %in% one$doi)
  sizes[[cc]] <- count(first, ror)
  places <- places_in(cc, institution_names(first$ror), sizes[[cc]])
  at_place <- article_places(first, places)
  tops <- top_levels(places)
  stopifnot(!anyDuplicated(tops$id))
  counted <- bind_rows(distinct(at_place, doi, id), tibble(doi = setdiff(one$doi, at_place$doi), id = ""))
  own_inst <- inner_join(one, counted, by = "doi", relationship = "one-to-many") |> six(c("id", "pub_year")) |>
    left_join(tops, by = "id") |> mutate(country_code = cc, institution = coalesce(institution, no_name),
      sector = coalesce(sector, "NA")) |>
    select(country_code, institution, sector, kb_id, ror = id, pub_year, hybrid_open_eligible:articles,
      share_open, repository_only) |> arrange(institution, ror, pub_year)
  save(own_inst, file.path(cc, "open-access-by-institution"))
  own_parts <- inner_join(one, filter(at_place, !is.na(part)), by = "doi", relationship = "one-to-many") |>
    six(c("id", "part", "pub_year"))
  save(own_parts |> left_join(tops, by = "id") |> mutate(country_code = cc) |>
    select(country_code, institution, part, sector, kb_id, ror = id, pub_year, hybrid_open_eligible:articles,
      share_open, repository_only) |> arrange(institution, part, pub_year), file.path(cc, "open-access-by-institution-part"))
  p <- by_row(own_inst, "ror") |> left_join(tops, by = "id") |>
    mutate(institution = coalesce(institution, no_name), sector = coalesce(sector, "NA"),
      words = coalesce(words, "")) |> arrange(institution)
  parts_of <- if (cc == "DE") by_row(mutate(own_parts, key = paste(id, part, sep = "\t")), "key")
  pack_institutions(p, parts_of, places, file.path(cc, "institutions.json.gz"))
  if (cc == "DE") german <- list(places = places, tops = tops, parts = filter(at_place, !is.na(part)))
}

# ---- Publisher pages: the same tables by country ------------------------------------
# One folder per publisher, e.g. figures/publishers/elsevier/. Totals, licences and
# metadata of a publisher are in the tables of the overview, its journals in
# open-access-by-journal.parquet
agr_pub <- jn_tbl(src, "agreements") |> collect() |> filter(publisher %in% publisher_pages$publisher) |>
  left_join(agr_cc, by = "agreement_id") |> mutate(code = consortium_code(agreement_id))
country_agreements <- map(country_pages$country_code, \(cc) {
  d <- read_csv(file.path(out, cc, "agreements.csv"), show_col_types = FALSE)
  if (!"dates" %in% names(d)) d$dates <- TRUE
  mutate(d, country_code = cc)
}) |> bind_rows()
# Country and consortium of agreements that are not in the table of a country. `d`: from
# `agreements` with country_code and code
with_consortium <- function(d) d |> left_join(codes, by = "code") |>
  mutate(country_code = coalesce(country_code, code_country)) |>
  arrange(start_date) |> mutate(.by = c(country_code, code),
    consortium = str_squish(coalesce(last(na.omit(lead_institution)), first(code_name), toupper(first(code))))) |>
  mutate(dates = !is_period_inferred, lists = TRUE)
# The large tables are read once, for all publishers with a page
keys <- c("country_code", "pub_year")
oa_pages <- jn_oa(src, by = c("pub_year", "country_code", "publisher", "oa_model")) |>
  filter(pub_year %in% years, publisher %in% publisher_pages$publisher, !is.na(country_code)) |> collect()
lic_pages <- jn_licenses(src, by = c("pub_year", "country_code", "publisher", "oa_model")) |>
  filter(pub_year %in% years, publisher %in% publisher_pages$publisher, !is.na(country_code)) |> open_only() |> collect()
in_agreement <- filter(matched, agreement_id %in% !!agr_pub$agreement_id) |> anti_join(no_record, by = "doi")
counts_pages <- listed_n |>
  left_join(in_agreement |> distinct(agreement_id, doi) |> count(agreement_id, name = "articles") |>
    collect(), by = "agreement_id") |>
  left_join(in_agreement |> filter(is_oa) |> distinct(agreement_id, doi) |>
    count(agreement_id, name = "open_access") |> collect(), by = "agreement_id") |>
  mutate(open_access = coalesce(open_access, 0L))
# Institutions. In Germany as on its page: a university counts with its hospital, Max Planck and
# Fraunhofer with their institutes. Elsewhere one row per ROR ID, as in the data viewer
top_level <- german$places |> filter(id != ror) |> distinct(ror, top = id) |> arrow::arrow_table()
first_of <- jn_tbl(src, "article_first_authors") |> filter(pub_year %in% !!years, !is.na(ror)) |>
  left_join(top_level, by = "ror") |>
  mutate(id = if_else(country_code == "DE" & !is.na(top), top, ror, missing = ror))
where_pages <- first_of |> filter(!is.na(country_code)) |> count(id, country_code) |> collect() |>
  arrange(id, desc(n), country_code) |> distinct(id, .keep_all = TRUE) |> transmute(id, country = country_name(country_code))
counted_pages <- map(years, \(y) {
  of_year <- one_by_one(filter(matched, pub_year == y), in_years = y) |>
    filter(is_in_crossref, publisher %in% !!publisher_pages$publisher) |> compute()
  list(institutions = of_year |> left_join(first_of |> filter(pub_year == y) |> distinct(doi, id), by = "doi") |>
      six(c("publisher", "id", "pub_year")),
    parts = of_year |> inner_join(arrow::arrow_table(german$parts), by = "doi") |>
      six(c("publisher", "id", "part", "pub_year")))
})
inst_pages <- map(counted_pages, "institutions") |> bind_rows()
part_pages <- map(counted_pages, "parts") |> bind_rows()
# Names as in the KB for Germany, from OpenAlex for all others
names_pages <- institution_names(inst_pages$id) |> select(id = ror, institution, words = other_words) |>
  mutate(sector = "NA") |> rows_update(select(german$tops, id, institution, words, sector), by = "id", unmatched = "ignore") |>
  left_join(where_pages, by = "id") |>
  bind_rows(tibble(id = NA, institution = no_name, words = "", sector = "NA")) |> mutate(country = coalesce(country, "NA"))
for (k in seq_len(nrow(publisher_pages))) {
  pub <- publisher_pages$publisher[k]; dir <- file.path("publishers", publisher_pages$page[k])
  dir.create(file.path(out, dir), showWarnings = FALSE, recursive = TRUE)
  named <- \(d) d |> mutate(publisher = pub, country = country_name(country_code), .before = 1) |>
    relocate(country, .after = country_code)

  oa <- filter(oa_pages, publisher == pub) |> select(-publisher)
  cover <- filter(cc_cover, publisher == pub) |> select(-publisher)
  save(parts(oa, cover, keys) |> named(), file.path(dir, "open-access-by-country"))

  save(licences(filter(lic_pages, publisher == pub), keys) |> arrange(country_code, pub_year, journal_type) |>
    named(), file.path(dir, "licences-by-country"))

  # OpenAPC, by country; by year an article with authors in two countries counts once
  apc <- filter(openapc_all, publisher == pub)
  if (any(apc$eligible)) {
    save(openapc_table(filter(apc, !is.na(country_code)), keys) |> named(), file.path(dir, "openapc-by-country"))
    save(openapc_once(apc) |> openapc_table("pub_year"), file.path(dir, "openapc-by-year"))
  }

  # Agreements worldwide. Countries with a page: as there
  checked <- filter(country_agreements, publisher == pub)
  mine <- filter(agr_pub, publisher == pub)
  rest <- with_consortium(mine) |> filter(!country_code %in% country_pages$country_code) |> left_join(counts_pages, by = "agreement_id") |>
    select(agreement_id, publisher, country_code, consortium, start_date, end_date, dates, lists, institutions, articles, open_access)
  save(bind_rows(checked, rest) |> mutate(country = if_else(is.na(country_code), NA, country_name(country_code))) |>
    select(agreement_id, publisher, country_code, country, consortium, start_date, end_date, dates, lists,
      institutions, articles, open_access) |> arrange(country, consortium, start_date), file.path(dir, "agreements"))

  # Journals: the rows of open-access-by-journal.parquet, packed as for a country
  own_journals <- filter(journals, publisher == pub)
  p <- by_row(own_journals, "issn_l") |> inner_join(titles, by = c(id = "issn_l")) |>
    left_join(rename(other_issns, id = issn_l), by = "id")
  pack(list(years = years, pubs = I(pub), t = p$title, i = p$id, o = coalesce(p$issns, ""),
    p = rep(0L, nrow(p)), since = since(p$id), v = p$v), file.path(dir, "journals.json.gz"))

  # Open metadata by journal, for those with CC-licensed articles in the last complete year. One
  # string per journal, years separated by ";": CC-licensed articles, then those with each of `vars`
  vars <- c("with_orcid", "with_funder", "with_abstract", "with_affiliation")
  p <- meta_journal |> filter(publisher == pub) |> filter(issn_l %in% issn_l[pub_year == y1]) |>
    unite("v", all_of(c("cc_licensed", vars)), sep = ",") |> select(id = issn_l, pub_year, v) |>
    complete(id, pub_year = years, fill = list(v = "")) |> arrange(id, pub_year) |>
    summarise(.by = id, v = paste(v, collapse = ";")) |> inner_join(titles, by = c(id = "issn_l")) |>
    left_join(rename(other_issns, id = issn_l), by = "id")
  pack(list(years = years, vars = vars, t = p$title, i = p$id, o = coalesce(p$issns, ""), v = p$v), file.path(dir, "metadata.json.gz"))

  # All institutions, each with the country OpenAlex gives most often. Listed: matched
  # to any agreement. The page shows those with articles in the last complete year
  own_inst <- filter(inst_pages, publisher == pub) |> left_join(names_pages, by = "id") |>
    select(publisher, institution, ror = id, country, pub_year, hybrid_open_eligible:articles, share_open,
      repository_only) |> arrange(institution, ror, pub_year)
  arrow::write_parquet(own_inst, file.path(out, dir, "open-access-by-institution.parquet"), compression = "zstd")
  message(dir, "/open-access-by-institution: ", nrow(own_inst), " rows")
  p <- own_inst |> filter(ror %in% ror[pub_year == y1]) |> mutate(ror = coalesce(ror, "")) |> by_row("ror") |>
    inner_join(mutate(names_pages, id = coalesce(id, "")), by = "id") |> arrange(institution)
  own_parts <- filter(part_pages, publisher == pub, id %in% p$id) |> mutate(key = paste(id, part, sep = "\t"))
  pack_institutions(p, by_row(own_parts, "key"), german$places, file.path(dir, "institutions.json.gz"))
}

# ---- Agreement pages: one per consortium and publisher ------------------------------
# Consecutive agreements of the same consortium and publisher share a page, so the
# years run through. One folder per page, e.g. figures/agreements/deal-elsevier/.
# Only articles with a record in Crossref; the others should not be in the release,
# see issue 1 in jn_analytics, data-raw/data_issues.md
agr_all <- jn_tbl(src, "agreements") |> collect() |> mutate(consortium = short_consortium(coalesce(lead_institution, "")))
agr_j <- jn_tbl(src, "agreement_journals") |> distinct(agreement_id, issn_l) |> collect()
only_crossref <- function(d) semi_join(d, by = "doi", jn_tbl(src, "articles") |>
  filter(pub_year %in% !!years, is_in_crossref) |> select(doi) |>
  semi_join(arrow::arrow_table(doi = unique(d$doi)), by = "doi") |> collect())
# What the Crossref records of the CC-licensed articles in these agreements have
crossref_has <- jn_tbl(src, "articles") |> filter(pub_year %in% !!years, is_in_crossref, !is.na(cc_license)) |>
  select(doi, with_affiliation = has_affiliation, with_orcid = has_orcid, with_funder = has_funder,
    with_abstract = has_abstract) |>
  semi_join(matched |> filter(agreement_id %in%
    !!unlist(str_split(agreement_pages$agreements, fixed("|")))) |> distinct(doi), by = "doi") |>
  collect() |> mutate(across(starts_with("with_"), ~ as.integer(coalesce(.x, FALSE))))
home_of <- ""  # articles and first authors of a country, kept while its agreements follow each other
for (k in seq_len(nrow(agreement_pages))) {
  pg <- agreement_pages[k, ]; dir <- file.path("agreements", pg$page)
  dir.create(file.path(out, dir), showWarnings = FALSE, recursive = TRUE)
  home <- pg$country_code
  if (home != home_of) {
    home_of <- home
    page_ids <- unlist(str_split(agreement_pages$agreements[agreement_pages$country_code == home], fixed("|")))
    of_pages <- filter(matched, agreement_id %in% !!page_ids)
    first_all <- collect(first_authors(home))
    # Some listed institutions are in another country, e.g. a university in New Zealand
    listed_rors <- na.omit(unique(agr_i$ror[agr_i$agreement_id %in% page_ids]))
    first_listed <- jn_tbl(src, "article_first_authors") |>
      filter(pub_year %in% !!years, ror %in% !!listed_rors) |> distinct(doi, ror) |> collect()
    all_dois <- unique(c(first_all$doi, first_listed$doi, pull(distinct(of_pages, doi), as_vector = TRUE)))
    all_home <- one_by_one(of_pages, arrow::arrow_table(doi = all_dois)) |>
      filter(publisher %in% !!unique(agreement_pages$publisher) | listed == 1L) |>
      select(doi, issn_l, pub_year, publisher, oa_model, cc_license, hybrid, cc, starts_with("with_")) |> collect()
  }
  ids <- str_split_1(pg$agreements, fixed("|"))
  run <- agr_all |> filter(agreement_id %in% ids) |> arrange(start_date)
  if (!setequal(run$agreement_id, ids) || any(run$publisher != pg$publisher)) stop("agreement-pages.csv, ",
    pg$page, ": an ID is not in the release, or not an agreement with ", pg$publisher)
  more <- filter(agr_all, publisher == pg$publisher, consortium %in% run$consortium, !agreement_id %in% ids)
  if (nrow(more)) message(pg$page, ": the same consortium also has ", paste(more$agreement_id, collapse = ", "))
  # Each year belongs to one agreement. If they change in mid-year, the one with more days
  when <- tidyr::crossing(agreement_id = run$agreement_id, pub_year = years) |> left_join(run, by = "agreement_id") |>
    mutate(days = as.integer(pmin(end_date, as.Date(sprintf("%d-12-31", pub_year))) - pmax(start_date,
      as.Date(sprintf("%d-01-01", pub_year))))) |>
    filter(days >= 0) |> arrange(pub_year, desc(days), desc(start_date)) |>
    distinct(pub_year, .keep_all = TRUE) |> select(agreement_id, pub_year)
  if (!y1 %in% when$pub_year) stop("agreement-pages.csv, ", pg$page, ": no agreement runs in ", y1)
  # one row per article and institution of the first author
  at <- jn_tbl(src, "agreement_articles") |>
    filter(agreement_id %in% !!run$agreement_id, author_role == "first", work_type %in%
      c("article", "review"), pub_year %in% !!years) |>
    distinct(agreement_id, pub_year, doi, ror, issn_l, oa_model, is_oa, cc_license, oa_status) |> collect() |> only_crossref() |>
    semi_join(when, by = c("agreement_id", "pub_year"))
  art <- distinct(at, agreement_id, pub_year, doi, issn_l, oa_model, is_oa, cc_license, oa_status) |>
    mutate(access = case_when(oa_model == "full_oa" ~ "fully open access", is_oa ~ "hybrid open access", TRUE ~ "subscription"))
  stopifnot(!anyDuplicated(art[c("doi", "pub_year")]))
  save(art |> group_by(agreement_id, pub_year) |> three_parts() |> arrange(pub_year), file.path(dir, "articles-by-year"))
  # Licences and metadata of these articles only, so the page shows how they change under
  # the agreements. One row for each year of the page, also without CC-licensed articles
  lic <- art |> open_only() |> count(agreement_id, pub_year, oa_model, cc_license, name = "articles")
  save(licences(lic, c("agreement_id", "pub_year")) |> arrange(pub_year, journal_type), file.path(dir, "licences-by-year"))
  has <- art |> filter(!is.na(cc_license)) |> distinct(agreement_id, pub_year, doi) |> inner_join(crossref_has, by = "doi")
  stopifnot(nrow(has) == sum(lic$articles[!is.na(lic$cc_license)]))
  save(distinct(art, agreement_id, pub_year) |>
    left_join(has |> summarise(.by = pub_year, cc_licensed = n(), across(starts_with("with_"), sum)), by = "pub_year") |>
    mutate(across(cc_licensed:last_col(), ~ coalesce(.x, 0L))) |> arrange(pub_year), file.path(dir, "metadata-by-year"))

  # Participating institutions, wherever they are, and others in the country: all articles with
  # this publisher, and eligible ones in journals that are now with another publisher.
  # Who takes part comes from jn_analytics alone: the articles it matched, and all others by first
  # authors at an institution on the agreement's list. A second address of an author adds nobody.
  # The lists have no dates: each year has the list of its agreement, years before the first
  # or after the last one that of the nearest
  own_pub <- all_home |> filter(publisher == pg$publisher | doi %in% at$doi)
  nearest <- tibble(pub_year = years, agreement_id = map_chr(years, \(y) when$agreement_id[which.min(abs(when$pub_year - y))]))
  takes_part <- union(at$doi, first_listed |> inner_join(select(own_pub, doi, pub_year), by = "doi") |>
    inner_join(nearest, by = "pub_year") |> semi_join(agr_i, by = c("agreement_id", "ror")) |> pull(doi))
  own_pub <- filter(own_pub, doi %in% c(first_all$doi, takes_part))
  stopifnot(!anyDuplicated(own_pub$doi), at$doi %in% own_pub$doi)
  save(own_pub |> mutate(institutions = if_else(doi %in% takes_part, "participating", "other")) |>
    summarise(.by = c(institutions, pub_year), hybrid_open = sum(hybrid * cc), fully_open = sum(1L - hybrid),
      subscription = sum(hybrid * (1L - cc)), articles = n()) |>
    complete(institutions = c("participating", "other"), pub_year = years,
      fill = list(hybrid_open = 0, fully_open = 0, subscription = 0, articles = 0)) |>
    mutate(share_open = if_else(articles > 0, round((hybrid_open + fully_open) / articles, 4), NA)) |>
    arrange(desc(institutions), pub_year), file.path(dir, "participation-by-year"))
  # Licences and metadata of the participating institutions, also before the first agreement
  part_pub <- filter(own_pub, doi %in% takes_part)
  save(part_pub |> filter(!is.na(cc_license)) |>
    summarise(.by = pub_year, cc_licensed = n(), across(starts_with("with_"), ~ sum(.x, na.rm = TRUE))) |>
    complete(pub_year = years) |> mutate(across(cc_licensed:last_col(), ~ as.integer(coalesce(.x, 0L)))) |>
    arrange(pub_year), file.path(dir, "participation-metadata-by-year"))
  save(part_pub |> open_only() |> count(pub_year, oa_model, cc_license, name = "articles") |> licences("pub_year") |>
    arrange(pub_year, journal_type), file.path(dir, "participation-licences-by-year"))

  # The agreements themselves, and others in the same country with this publisher
  same <- read_csv(file.path(out, home, "agreements.csv"), show_col_types = FALSE) |>  # also those without lists in the release
    filter(publisher == pg$publisher, !agreement_id %in% run$agreement_id) |>
    select(agreement_id, consortium, start_date, end_date) |> arrange(start_date)
  counts <- matched |> filter(agreement_id %in% !!c(run$agreement_id, same$agreement_id)) |> distinct(agreement_id, doi, is_oa) |>
    collect() |> only_crossref() |> summarise(.by = agreement_id, articles = n(), open_access = sum(is_oa))
  save(bind_rows(mutate(run, relation = c("earlier", "current", "later")[2 +
    sign(row_number() - match(when$agreement_id[when$pub_year == y1], agreement_id))]), mutate(same, relation = "other")) |>
    left_join(listed_n, by = "agreement_id") |> left_join(count(agr_j, agreement_id, name = "journals"), by = "agreement_id") |>
    left_join(counts, by = "agreement_id") |>
    select(agreement_id, relation, consortium, start_date, end_date, institutions, journals, articles,
      open_access), file.path(dir, "agreements"))

  # By journal and by institution. Packed as for a country, see by_row(), with 0 for "listed"
  packed_row <- function(d, id) d |>
    transmute(id = .data[[id]], pub_year, v = paste(articles, hybrid_open_eligible, fully_open_eligible, 0,
      repository_only, sep = ",") |> str_remove("(,0)+$")) |>
    complete(id, pub_year = years, fill = list(v = "")) |> arrange(id, pub_year) |>
    summarise(.by = id, v = paste(v, collapse = ";"))
  j <- art |> group_by(issn_l, pub_year) |> three_parts() |> inner_join(titles, by = "issn_l") |>
    mutate(journal_type = if_else(fully_open_eligible > 0, "fully open", "hybrid")) |> left_join(when, by = "pub_year") |>
    select(agreement_id, title, issn_l, publisher, pub_year, journal_type, articles:repository_only) |> arrange(issn_l, pub_year)
  stopifnot(sum(j$articles) == nrow(art))
  save(j, file.path(dir, "open-access-by-journal"))
  p <- packed_row(j, "issn_l") |> inner_join(titles, by = c(id = "issn_l")) |>
    left_join(rename(other_issns, id = issn_l), by = "id")
  own_pubs <- sort(unique(p$publisher))
  pack(list(years = years, pubs = own_pubs, t = p$title, i = p$id, o = coalesce(p$issns, ""),
    p = match(p$publisher, own_pubs) - 1L, since = since(p$id), v = p$v), file.path(dir, "journals.json.gz"))

  # Institutions as on the page of the country. The part comes from all institutions
  # of the first author, also if only the university is on the agreement's list
  all_first <- filter(first_all, doi %in% at$doi)
  places <- places_in(home, institution_names(c(at$ror, all_first$ror)), sizes[[home]])
  tops <- top_levels(places)
  listed_at <- distinct(at, doi, ror) |> inner_join(places, by = "ror") |> distinct(doi, id)
  at_place <- article_places(distinct(bind_rows(all_first, distinct(at, doi, ror))), places) |>
    semi_join(listed_at, by = c("doi", "id"))
  i <- art |> inner_join(distinct(at_place, doi, id), by = "doi", relationship = "many-to-many") |>
    group_by(id, pub_year) |> three_parts() |>
    inner_join(tops, by = "id") |> left_join(when, by = "pub_year") |>
    select(agreement_id, institution, sector, kb_id, ror = id, pub_year, articles:repository_only) |>
    arrange(institution, ror, pub_year)
  save(i, file.path(dir, "open-access-by-institution"))
  own_parts <- art |> inner_join(filter(at_place, !is.na(part)), by = "doi", relationship = "many-to-many") |>
    group_by(id, part, pub_year) |> three_parts()
  save(own_parts |> inner_join(tops, by = "id") |> left_join(when, by = "pub_year") |>
    select(agreement_id, institution, part, sector, kb_id, ror = id, pub_year, articles:repository_only) |>
    arrange(institution, part, pub_year), file.path(dir, "open-access-by-institution-part"))
  p <- packed_row(i, "ror") |> inner_join(tops, by = "id") |> arrange(institution)
  parts_of <- if (home == "DE") packed_row(mutate(own_parts, key = paste(id, part, sep = "\t")), "key")
  pack_institutions(p, parts_of, places, file.path(dir, "institutions.json.gz"))

  # OpenAPC, by institution as above. Only in OpenAPC: reported under an agreement of the page
  open_eligible <- art |> filter(access != "subscription") |> transmute(doi, pub_year, country_code = home) |>
    left_join(reported, by = c("country_code", "doi"))
  only <- only_reported(filter(reported, country_code == home, reported_id %in% ids), open_eligible) |>
    filter(publisher == pg$publisher, pub_year %in% when$pub_year)
  apc <- bind_rows(mutate(open_eligible, eligible = TRUE), mutate(only, eligible = FALSE))
  stopifnot(!anyDuplicated(apc$doi))
  save(openapc_table(apc, "pub_year"), file.path(dir, "openapc-by-year"))
  only_places <- places_in(home, institution_names(only$by_ror), sizes[[home]])
  apc_places <- bind_rows(distinct(at_place, doi, id), only |>
    inner_join(distinct(only_places, ror, id), by = c("by_ror" = "ror")) |> distinct(doi, id))
  apc_names <- bind_rows(tops, top_levels(only_places)) |> distinct(id, .keep_all = TRUE) |> select(id, institution)
  save(apc |> left_join(apc_places, by = "doi", relationship = "one-to-many") |>
    openapc_table(c("id", "pub_year")) |> left_join(apc_names, by = "id") |>
    mutate(institution = coalesce(institution, no_name)) |>
    select(institution, ror = id, pub_year, eligible_open:only_in_openapc) |>
    arrange(institution, ror, pub_year), file.path(dir, "openapc-by-institution"))

  # The articles themselves: all years as Parquet, one packed file per year for the page
  # an article names the institution and, if there is one, the hospital or institute
  inst <- bind_rows(select(tops, ror = id, institution, other_words = words),
    places |> filter(!is.na(part)) |> summarise(.by = part, ror = first(ror),
      other_words = paste(unique(words), collapse = " ")) |> rename(institution = part))
  names_at <- at_place |> inner_join(tops, by = "id") |> arrange(doi, institution, part) |>
    (\(d) bind_rows(transmute(d, doi, k = row_number(), level = 1L, institution, ror = id) |>
      distinct(doi, institution, ror, .keep_all = TRUE),
      transmute(d, doi, k = row_number(), level = 2L, institution = part) |>
      filter(!is.na(institution), !institution %in% c(no_hospital, no_institute)) |>
      left_join(filter(inst, !ror %in% tops$id) |> select(institution, ror), by = "institution")))() |>
    inner_join(distinct(at, doi, pub_year), by = "doi", relationship = "many-to-many") |>
    arrange(doi, k, level, institution, ror) |> select(doi, pub_year, institution, ror)
  stopifnot(!anyNA(names_at$ror), !anyDuplicated(inst$ror))
  list <- art |> inner_join(select(titles, issn_l, title), by = "issn_l") |>
    left_join(summarise(names_at, .by = c(doi, pub_year), institutions = paste(institution, collapse = "; ")),
      by = c("doi", "pub_year")) |>
    arrange(pub_year, title, doi) |> select(agreement_id, pub_year, doi, journal = title, issn_l,
      institutions, access, cc_license)
  stopifnot(nrow(list) == nrow(art), !anyNA(list$institutions))
  arrow::write_parquet(list, file.path(out, dir, "articles.parquet"), compression = "zstd")
  for (y in when$pub_year) {
    d <- filter(list, pub_year == y); n_y <- filter(names_at, pub_year == y)
    here <- distinct(n_y, ror, institution) |> left_join(select(inst, ror, other_words), by = "ror")
    where <- n_y |> mutate(k = match(ror, here$ror) - 1L) |> summarise(.by = doi, k = paste(k, collapse = ","))
    js <- distinct(d, issn_l, journal) |> left_join(other_issns, by = "issn_l"); lic <- sort(unique(d$cc_license))
    pack(list(year = y, id = d$agreement_id[1], inst = here$institution,
      ror = str_remove(here$ror, "https://ror.org/"), words = here$other_words,
      jour = js$journal, issn = js$issn_l, issns = coalesce(js$issns, ""), lic = as.list(lic),
      d = d$doi, j = match(d$issn_l, js$issn_l) - 1L, i = where$k[match(d$doi, where$doi)],
      a = paste(c(`hybrid open access` = "h", `fully open access` = "f", subscription = "s")[d$access],
        collapse = ""), l = coalesce(match(d$cc_license, lic), 0L)), file.path(dir, sprintf("articles-%d.json.gz", y)))
  }
}

# ---- All agreements, for the table of the Agreements page ----------------------------
# One row per publisher, country and consortium, `row`: the page, where there is one. Agreements
# that ended before the first year are left out, as in the tables of the countries
on_page <- agreement_pages |> select(row = page, agreements) |> separate_longer_delim(agreements, "|") |> rename(agreement_id = agreements)
every_agreement <- bind_rows(country_agreements |> select(!c(institutions, articles, open_access)),
    # also those whose country is missing in the release and known only from the code of the consortium
    jn_tbl(src, "agreements") |> collect() |> filter(publisher %in% in_scope) |> anti_join(country_agreements, by = "agreement_id") |>
      left_join(agr_cc, by = "agreement_id") |> mutate(code = consortium_code(agreement_id)) |> with_consortium() |>
      select(agreement_id, publisher, country_code, consortium, start_date, end_date, dates, lists)) |>
  filter(is.na(end_date) | end_date >= as.Date(paste0(y0, "-01-01"))) |> left_join(on_page, by = "agreement_id") |>
  # earlier and later ones that are only in the registry, not in the release, join the row of the page
  mutate(.by = c(publisher, country_code, consortium), row = if_else(lists, row, coalesce(row, first(na.omit(row))))) |>
  mutate(row = coalesce(row, paste(publisher, coalesce(country_code, ""), consortium, sep = " | "))) |>
  left_join(listed_n, by = "agreement_id") |> left_join(count(agr_j, agreement_id, name = "journals"), by = "agreement_id")
stopifnot(!anyDuplicated(every_agreement$agreement_id), on_page$agreement_id %in% every_agreement$agreement_id)
save(every_agreement |> select(row, agreement_id, publisher, country_code, consortium, start_date, end_date, dates, lists,
  institutions, journals) |> arrange(row, start_date), "agreements")
# An article in two agreements of a row counts once. The rows with a page have the numbers of the page
others <- filter(every_agreement, !row %in% agreement_pages$page)
save(bind_rows(
  matched |> filter(agreement_id %in% !!others$agreement_id) |> anti_join(no_record, by = "doi") |>
    distinct(agreement_id, pub_year, doi, oa_model, is_oa, oa_status) |> collect() |>
    inner_join(select(others, agreement_id, row), by = "agreement_id") |> distinct(row, pub_year, doi, oa_model, is_oa, oa_status) |>
    mutate(access = case_when(oa_model == "full_oa" ~ "fully open access", is_oa ~ "hybrid open access", TRUE ~ "subscription")) |>
    group_by(row, pub_year) |> three_parts(),
  map(agreement_pages$page, \(x) read_csv(file.path(out, "agreements", x, "articles-by-year.csv"), show_col_types = FALSE) |>
    mutate(row = x) |> select(!agreement_id)) |> bind_rows()) |> arrange(row, pub_year), "agreements-by-year")

# ---- What the columns mean --------------------------------------------------------
writeLines(c(
  "# Tables behind the charts", "",
  sprintf("Data release %s, CC0. Research articles and reviews, %d to %d, at the %d publishers whose hybrid journals account for at least %d%% of their articles.",
          data_release, y0, y2, length(in_scope), round(hybrid_min * 100)), "",
  "| Column | Meaning |", "|---|---|",
  "| `hybrid_open_eligible`, `hybrid_open_not_eligible` | Articles in hybrid journals with a CC licence in Crossref, eligible under an agreement (est.) or not |",
  "| `fully_open_eligible`, `fully_open_not_eligible` | Articles in fully open journals, eligible under an agreement (est.) or not |",
  "| `hybrid_closed_eligible`, `hybrid_closed_not_eligible` | Other articles in hybrid journals, eligible under an agreement (est.) or not |",
  "| `share_open` | Open articles divided by all articles |",
  "| `cc_by` to `cc_by_nc_nd`, `cc_licensed`, `no_licence`, `open_access` | Open access articles by CC licence in Crossref, all with one, those in fully open access journals without one there, and all together. `share_cc_by` is the share of `open_access` |",
  "| `with_affiliation`, `with_orcid`, `with_funder`, `with_abstract` | Articles with this information in Crossref, for at least one author or funder. By publisher, country and journal: of the articles in `cc_licensed`. By year: of `articles_in_crossref`, open and closed; in the folder of an agreement, of `cc_licensed` |",
  "| `participation-*.csv` | In the folder of an agreement: all articles by participating institutions with the publisher, also those that are not eligible. The other tables there have only the eligible articles |",
  sprintf("| `hybrid_share` | In `publishers-left-out.csv`: share of the publisher's articles in hybrid journals, %d to %d |", y0,
    y1),
  "| `repository_only`, `journal_type`, `fully_open_since` | In `open-access-by-journal.parquet`: subscription articles whose only free copy is in a repository according to OpenAlex, also counted in `hybrid_closed_*` and not in `share_open`; type of the journal in that year; first year as a fully open access journal, if it was hybrid before |",
  "| `repository_only`, `institution`, `ror`, `kb_id`, `sector`, `part` | In the tables by journal and by institution of a country: as above; institution of the first author with its ROR ID, KB ID and sector as coded by the Kompetenznetzwerk Bibliometrie (KB). A university counts with its hospital, Max Planck and Fraunhofer with their institutes; `open-access-by-institution-part.csv` has these parts, `kb-institutions.csv` the ROR IDs behind them. An article with first-author affiliations at several institutions counts once for each. Institutions without a KB code have the sector NA. The names of institutions are those of the KB in Germany and of OpenAlex elsewhere; articles without an institution in OpenAlex share one row without ROR ID. Articles without a record in Crossref are left out by institution |",
  "| `institutions`, `articles`, `open_access`, `lists` | In `agreements.csv` of a country: institutions listed in the agreement, eligible articles by their first authors in the years above, those of them that are open access, and whether the release has the agreement's journal and institution lists |",
  "| `row` | In `agreements.csv` and `agreements-by-year.csv`, the table of the Agreements page: agreements of one consortium and publisher in a country, with the name of their page if they have one |",
  "| `eligible_open`, `in_openapc_agreement`, `in_openapc_apc`, `not_in_openapc` | In `openapc-by-*.csv`, for all articles and for a country, publisher or agreement: open access articles eligible under an agreement, those that an institution in the same country has reported to OpenAPC under an agreement or with an article processing charge, and the others |",
  "| `only_in_openapc` | In the same tables: articles reported to OpenAPC under an agreement, on an agreement page under one of its agreements, in the journals and years of the page, that are not in `eligible_open` |",
  "| `open_crossref`, `open_openalex` | In `licences-crossref-openalex.csv`, of the `articles` in hybrid journals of the publisher: those with a CC licence in Crossref, and those with the status `hybrid` in OpenAlex |",
  "| `relation` | In `agreements/*/agreements.csv`: the current agreement of the page, i.e. in the last year, an earlier or a later one, or another one in the country with the same publisher |",
  "| `institutions` | In `agreements/*/participation-by-year.csv`: `participating` has the eligible articles and all others in the publisher's journals by first authors at institutions on the list of that year's agreement, also in other countries; `other` has the remaining articles from the country. Years before the first agreement use its list |",
  "| `access`, `institutions` | In `agreements/*/articles.parquet`: open access in a hybrid or a fully open access journal, or subscription; institutions of the first author that take part in the agreement |",
  "| `dates` | In `publishers/*/agreements.csv`: FALSE if the release has only the year from the agreement ID, so start and end date are not known |",
  "",
  "Folders such as `agreements/deal-elsevier/` have the tables of an agreement page: articles with a first author at a participating institution, in journals listed in the agreement. Consecutive agreements of one consortium and publisher share a folder. Only articles with a record in Crossref.",
  "",
  "Folders such as `publishers/elsevier/` have the tables of a publisher page: articles in the journals of that publisher, by country and institution of the first author, and its agreements. By institution, an article counts as eligible if it is matched to any agreement. Institutions in Germany are coded as in `DE/`, all others by their ROR ID.",
  "",
  "Folders such as `DE/` have the tables of a country page: articles with a first author in that country, by publisher, journal and institution. An article counts as eligible if a first-author institution in the country takes part in an agreement with the journal.",
  "",
  "`journals.json.gz`, `journals-agreements.json.gz`, `institutions.json.gz` and `articles-<year>.json.gz` hold the numbers of the pages in a packed form. Use `open-access-by-journal`, `open-access-by-institution` and `articles` instead, as CSV or Parquet.",
  "",
  "The files in `viewer/` have one row per article, see `R/viewer.R`. `agreement-countries.csv` has the country of each consortium, from the release or the OA Forward Registry.",
  "",
  "Sources: [OA Forward Registry](https://oaforward.org/community-resources/agreement-registry/) (CC BY 4.0), [Journal Checker Tool](https://journalcheckertool.org/) (CC BY 4.0), [Crossref](https://www.crossref.org/) and [OpenAlex](https://openalex.org/) (CC0), combined and counted for this dashboard.", "",
  "Matching agreement: published during the term of an agreement that lists the first author's institution and the journal.", "",
  "Add up counts first, then compute shares. `openapc-by-*.csv` is made with data from [OpenAPC](https://github.com/OpenAPC/openapc-de), Open Database License 1.0. Do not add up countries: an article counts once for each country of its first author. In the country tables, an article counts as eligible in the country of the participating institution, not of the consortium."),
  file.path(out, "README.md"))
