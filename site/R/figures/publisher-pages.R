# Publisher pages: articles in the journals of a publisher, by country, journal and institution.
# One folder per publisher, e.g. figures/publishers/elsevier/. Totals, licences and metadata of a
# publisher are in the tables of the overview, its journals in open-access-by-journal.parquet.

german <- country_institutions$DE

# ---- By country -------------------------------------------------------------------
write_publisher_countries <- function(name, dir) {
  by <- c("country_code", "pub_year")
  add_names <- function(d) {
    d |>
      mutate(publisher = name, country = country_name(country_code), .before = 1) |>
      relocate(country, .after = country_code)
  }
  oa_by_country |>
    filter(publisher == name) |>
    split_articles(
      eligible_by_country |> filter(publisher == name) |> select(-publisher),
      by = by
    ) |>
    add_names() |>
    write_table(file.path(dir, "open-access-by-country"))
  licences_by_country |>
    filter(publisher == name) |>
    licences(by) |>
    arrange(country_code, pub_year, journal_type) |>
    add_names() |>
    write_table(file.path(dir, "licences-by-country"))

  openapc <- filter(openapc_articles, publisher == name)
  if (any(openapc$eligible)) {
    openapc |>
      filter(!is.na(country_code)) |>
      count_openapc(by) |>
      add_names() |>
      write_table(file.path(dir, "openapc-by-country"))
    openapc |>
      once_per_article() |>
      count_openapc("pub_year") |>
      write_table(file.path(dir, "openapc-by-year"))
  }
}

# ---- Agreements worldwide ---------------------------------------------------------
write_publisher_agreements <- function(name, dir) {
  # countries with a page: as there
  elsewhere <- agreements |>
    filter(publisher == name) |>
    with_consortium() |>
    filter(!country_code %in% country_pages$country_code) |>
    left_join(institutions_listed, by = "agreement_id") |>
    left_join(agreement_articles, by = "agreement_id")
  country_agreements |>
    filter(publisher == name) |>
    bind_rows(elsewhere) |>
    mutate(country = if_else(is.na(country_code), NA, country_name(country_code))) |>
    select(
      agreement_id,
      publisher,
      country_code,
      country,
      consortium,
      start_date,
      end_date,
      dates,
      lists,
      institutions,
      articles,
      open_access
    ) |>
    arrange(country, consortium, start_date) |>
    write_table(file.path(dir, "agreements"))
}

# ---- By journal -------------------------------------------------------------------
write_publisher_journals <- function(name, dir) {
  journals |>
    filter(publisher == name) |>
    pack_years("issn_l") |>
    journal_columns() |>
    write_packed(file.path(dir, "journals"))

  # Open metadata, for journals with CC-licensed articles in the last complete year. A year has
  # the CC-licensed articles, then those with each kind of information
  kinds <- c("with_orcid", "with_funder", "with_abstract", "with_affiliation")
  metadata <- metadata_by_journal |>
    filter(publisher == name) |>
    filter(issn_l %in% issn_l[pub_year == y1]) |>
    unite("v", all_of(c("cc_licensed", kinds)), sep = ",") |>
    select(id = issn_l, pub_year, v) |>
    join_years() |>
    journal_columns()
  write_packed(
    c(list(years = years, vars = kinds), metadata[c("t", "i", "o", "v")]),
    file.path(dir, "metadata")
  )
}

# ---- By institution ---------------------------------------------------------------
# In Germany as on its page: a university counts with its hospital, Max Planck and Fraunhofer with
# their institutes. Elsewhere one row per ROR ID, as in the data viewer
german_top_levels <- german$places |>
  filter(id != ror) |>
  distinct(ror, top_level = id) |>
  arrow::arrow_table()
author_institutions <- jn_tbl(src, "article_first_authors") |>
  filter(pub_year %in% !!years, !is.na(ror)) |>
  left_join(german_top_levels, by = "ror") |>
  mutate(
    id = if_else(country_code == "DE" & !is.na(top_level), top_level, ror, missing = ror)
  )

# The articles of all publishers with a page are counted once. Year by year to save memory.
# Eligible: matched to any agreement
count_by_institution <- function(year) {
  articles <- matched |>
    filter(pub_year == !!year) |>
    read_articles(in_years = year) |>
    filter(is_in_crossref, publisher %in% !!publisher_pages$publisher) |>
    compute()
  at_institution <- author_institutions |> filter(pub_year == !!year) |> distinct(doi, id)
  list(
    institutions = articles |>
      left_join(at_institution, by = "doi") |>
      count_articles(c("publisher", "id", "pub_year")),
    parts = articles |>
      inner_join(arrow::arrow_table(german$article_parts), by = "doi") |>
      count_articles(c("publisher", "id", "part", "pub_year"))
  )
}
counted_by_year <- map(years, count_by_institution)
publisher_institutions <- counted_by_year |> map("institutions") |> bind_rows()
publisher_parts <- counted_by_year |> map("parts") |> bind_rows()

# Each institution with the country OpenAlex gives most often. Names as in the KB for Germany,
# from OpenAlex for all others
institution_countries <- author_institutions |>
  filter(!is.na(country_code)) |>
  count(id, country_code) |>
  collect() |>
  arrange(id, desc(n), country_code) |>
  distinct(id, .keep_all = TRUE) |>
  transmute(id, country = country_name(country_code))
publisher_institution_names <- institution_names(publisher_institutions$id) |>
  select(id = ror, institution, words = other_words) |>
  mutate(sector = "NA") |>
  rows_update(
    select(german$institutions, id, institution, words, sector),
    by = "id",
    unmatched = "ignore"
  ) |>
  left_join(institution_countries, by = "id") |>
  bind_rows(tibble(id = NA, institution = no_institution, words = "", sector = "NA")) |>
  mutate(country = coalesce(country, "NA"))

write_publisher_institutions <- function(name, dir) {
  by_institution <- publisher_institutions |>
    filter(publisher == name) |>
    left_join(publisher_institution_names, by = "id") |>
    select(
      publisher,
      institution,
      ror = id,
      country,
      pub_year,
      hybrid_open_eligible:articles,
      share_open,
      repository_only
    ) |>
    arrange(institution, ror, pub_year)
  write_large_table(by_institution, file.path(dir, "open-access-by-institution"))

  # the page shows those with articles in the last complete year
  rows <- by_institution |>
    filter(ror %in% ror[pub_year == y1]) |>
    mutate(ror = coalesce(ror, "")) |>
    pack_years("ror") |>
    inner_join(mutate(publisher_institution_names, id = coalesce(id, "")), by = "id") |>
    arrange(institution)
  parts <- publisher_parts |>
    filter(publisher == name, id %in% rows$id) |>
    part_key() |>
    pack_years("key")
  write_packed_institutions(rows, parts, german$places, file.path(dir, "institutions"))
}

# ---- All publishers ---------------------------------------------------------------
write_publisher <- function(name, page) {
  dir <- file.path("publishers", page)
  dir.create(file.path(out, dir), showWarnings = FALSE, recursive = TRUE)
  write_publisher_countries(name, dir)
  write_publisher_agreements(name, dir)
  write_publisher_journals(name, dir)
  write_publisher_institutions(name, dir)
}

walk2(publisher_pages$publisher, publisher_pages$page, write_publisher)
