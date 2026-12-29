# Country pages: articles with a first author in the country, by publisher, journal and
# institution. One folder per country, e.g. figures/DE/.

oa_by_country <- jn_oa(src, by = c("pub_year", "country_code", "publisher", "oa_model")) |>
  filter(pub_year %in% years, !is.na(country_code)) |>
  collect()
licences_by_country <- src |>
  jn_licenses(by = c("pub_year", "country_code", "publisher", "oa_model")) |>
  filter(pub_year %in% years, !is.na(country_code)) |>
  open_only() |>
  collect()

# ---- By publisher -----------------------------------------------------------------
write_country_publishers <- function(country) {
  by <- c("publisher", "pub_year")
  oa_by_country |>
    filter(country_code == country) |>
    split_articles(
      eligible_by_country |> filter(country_code == country) |> select(-country_code),
      by = by
    ) |>
    mutate(country_code = country, .before = 1) |>
    write_table(file.path(country, "open-access-by-publisher"))
  licences_by_country |>
    filter(country_code == country) |>
    licences(by) |>
    write_table(file.path(country, "licences-by-publisher"))
  metadata_by_country |>
    filter(country_code == country) |>
    select(-country_code) |>
    arrange(publisher, pub_year) |>
    write_table(file.path(country, "metadata-by-publisher"))
  openapc_articles |>
    filter(country_code == country) |>
    count_openapc(by) |>
    write_table(file.path(country, "openapc-by-publisher"))
}

# ---- Agreements -------------------------------------------------------------------
# registry-<country>.csv lists by hand the entries of the current registry which the release
# does not have or has with inferred dates; without it, renewals would look like missing records.
# NULL for countries without a list
read_registry <- function(country) {
  file <- sprintf("site/R/registry-%s.csv", country)
  if (!file.exists(file)) {
    return(NULL)
  }
  registry <- read_csv(file, show_col_types = FALSE)
  in_country <- agreement_countries$agreement_id[agreement_countries$country_code %in% country]
  gone <- setdiff(registry$agreement_id[registry$in_data], in_country)
  if (length(gone)) {
    stop(file, " has agreements that are not in the country: ", paste(gone, collapse = ", "))
  }
  registry
}

# Publishers with another name in the registry than in the release
registry_publishers <- c(
  "De Gruyter Brill" = "Walter de Gruyter",
  "Taylor & Francis" = "Taylor and Francis"
)

# `lists`: the release has the lists of institutions and journals. `dates`: the release has more
# than the year in the agreement ID; not needed with a registry list
country_agreement_dates <- function(country) {
  in_release <- agreements |>
    semi_join(
      filter(agreement_countries, country_code == country),
      by = "agreement_id"
    )
  registry <- read_registry(country)
  if (is.null(registry)) {
    in_release |>
      mutate(code = consortium_code(agreement_id)) |>
      left_join(consortium_codes, by = "code") |>
      transmute(
        agreement_id,
        publisher,
        consortium = str_squish(coalesce(lead_institution, code_name, toupper(code))),
        start_date,
        end_date,
        lists = TRUE,
        dates = !is_period_inferred
      )
  } else {
    dated <- in_release |>
      left_join(
        select(
          registry,
          agreement_id,
          consortium,
          checked_start = start_date,
          checked_end = end_date
        ),
        by = "agreement_id"
      ) |>
      transmute(
        agreement_id,
        publisher,
        consortium = coalesce(lead_institution, consortium),
        start_date = coalesce(checked_start, start_date),
        end_date = coalesce(checked_end, end_date),
        lists = TRUE
      )
    only_registry <- registry |>
      filter(!in_data) |>
      transmute(
        agreement_id,
        publisher = recode(publisher, !!!registry_publishers),
        consortium,
        start_date,
        end_date,
        lists = FALSE
      )
    bind_rows(dated, only_registry)
  }
}

write_country_agreements <- function(country) {
  country_agreement_dates(country) |>
    filter(publisher %in% in_scope) |>
    mutate(consortium = short_consortium(consortium)) |>
    left_join(institutions_listed, by = "agreement_id") |>
    left_join(agreement_articles, by = "agreement_id") |>
    arrange(publisher, consortium, start_date) |>
    write_table(file.path(country, "agreements"))
}

# Eligible articles of each agreement, and how many of them are open access
agreement_articles <- matched |>
  anti_join(no_record, by = "doi") |>
  distinct(agreement_id, doi, is_oa) |>
  group_by(agreement_id) |>
  summarise(articles = n(), open_access = sum(if_else(is_oa, 1L, 0L, missing = 0L))) |>
  collect()

# ---- By journal -------------------------------------------------------------------
# From here on article by article: eligible if a first-author institution in the country takes
# part in an agreement. `articles`: from read_articles()
write_country_journals <- function(country, articles) {
  by_journal <- articles |>
    count_articles(journal_and_year) |>
    inner_join(journal_titles, by = "issn_l") |>
    mutate(
      country_code = country,
      journal_type = if_else(
        fully_open_eligible + fully_open_not_eligible > 0,
        "fully open",
        "hybrid"
      )
    ) |>
    select(
      country_code,
      title,
      issn_l,
      publisher,
      pub_year,
      journal_type,
      hybrid_open_eligible:articles,
      share_open,
      repository_only
    ) |>
    arrange(issn_l, pub_year)
  # counted another way than the table by publisher, but the same articles
  eligible <- filter(eligible_by_country, country_code == country)
  stopifnot(
    !anyDuplicated(by_journal[journal_and_year]),
    sum(by_journal$articles) == sum(oa_by_country$articles[oa_by_country$country_code == country]),
    sum(by_journal$hybrid_open_eligible) == sum(eligible$hybrid_open_eligible),
    sum(by_journal$hybrid_closed_eligible) == sum(eligible$hybrid_closed_eligible)
  )
  write_large_table(by_journal, file.path(country, "open-access-by-journal"))
  by_journal |>
    pack_years("issn_l") |>
    journal_columns() |>
    write_packed(file.path(country, "journals"))
}

# ---- By institution ---------------------------------------------------------------
# Articles without a record in Crossref are left out: most of them are repository copies counted
# as articles, which would lower the share of some institutions by up to 40 points.
# Returns what the pages of publishers and agreements need to code institutions the same way
write_country_institutions <- function(country, articles, authors) {
  articles <- articles |>
    filter(is_in_crossref) |>
    select(doi, pub_year, hybrid, cc, listed, green) |>
    collect()
  authors <- authors |> collect() |> filter(doi %in% articles$doi)
  sizes <- count(authors, ror)
  places <- places_in(country, institution_names(authors$ror), sizes)
  institutions <- top_levels(places)
  stopifnot(!anyDuplicated(institutions$id))
  at_place <- article_places(authors, places)

  without_institution <- tibble(doi = setdiff(articles$doi, at_place$doi), id = "")
  by_institution <- articles |>
    inner_join(
      bind_rows(distinct(at_place, doi, id), without_institution),
      by = "doi",
      relationship = "one-to-many"
    ) |>
    count_articles(c("id", "pub_year")) |>
    left_join(institutions, by = "id") |>
    mutate(
      country_code = country,
      institution = coalesce(institution, no_institution),
      sector = coalesce(sector, "NA")
    ) |>
    select(
      country_code,
      institution,
      sector,
      kb_id,
      ror = id,
      pub_year,
      hybrid_open_eligible:articles,
      share_open,
      repository_only
    ) |>
    arrange(institution, ror, pub_year)
  write_table(by_institution, file.path(country, "open-access-by-institution"))

  article_parts <- filter(at_place, !is.na(part))
  by_part <- articles |>
    inner_join(article_parts, by = "doi", relationship = "one-to-many") |>
    count_articles(c("id", "part", "pub_year"))
  by_part |>
    left_join(institutions, by = "id") |>
    mutate(country_code = country) |>
    select(
      country_code,
      institution,
      part,
      sector,
      kb_id,
      ror = id,
      pub_year,
      hybrid_open_eligible:articles,
      share_open,
      repository_only
    ) |>
    arrange(institution, part, pub_year) |>
    write_table(file.path(country, "open-access-by-institution-part"))

  rows <- by_institution |>
    pack_years("ror") |>
    left_join(institutions, by = "id") |>
    mutate(
      institution = coalesce(institution, no_institution),
      sector = coalesce(sector, "NA"),
      words = coalesce(words, "")
    ) |>
    arrange(institution)
  parts <- if (country == "DE") pack_years(part_key(by_part), "key")
  write_packed_institutions(rows, parts, places, file.path(country, "institutions"))

  list(
    sizes = sizes,
    places = places,
    institutions = institutions,
    article_parts = article_parts
  )
}

# ---- All countries ----------------------------------------------------------------
write_country <- function(country) {
  dir.create(file.path(out, country), showWarnings = FALSE)
  write_country_publishers(country)
  write_country_agreements(country)
  eligible_here <- semi_join(
    matched,
    filter(eligible_countries, country_code == country),
    by = "doi"
  )
  authors <- first_authors(country)
  articles <- read_articles(eligible_here, only = authors) |> compute()
  write_country_journals(country, articles)
  write_country_institutions(country, articles, authors)
}

# By country code, see the end of write_country_institutions()
country_institutions <- country_pages$country_code |> set_names() |> map(write_country)

# The agreements of all these countries, as on their pages
country_agreements <- country_pages$country_code |>
  map(\(country) {
    d <- read_csv(file.path(out, country, "agreements.csv"), show_col_types = FALSE)
    if (!"dates" %in% names(d)) {
      d$dates <- TRUE
    }
    mutate(d, country_code = country)
  }) |>
  bind_rows()
