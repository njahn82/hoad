# Agreement pages: one per consortium and publisher. Consecutive agreements of the same
# consortium and publisher share a page, so the years run through. One folder per page, e.g.
# figures/agreements/deal-elsevier/.
#
# Two groups of articles are counted here:
# - eligible: matched to an agreement of the page by jn_analytics
# - participating: all articles by first authors at institutions on the agreement's list, in all
#   journals of the publisher and in all years. They show what was not eligible, and the years
#   before the agreement
# Only articles with a record in Crossref; the others should not be in the release, see issue 1
# in jn_analytics, data-raw/data_issues.md

split_ids <- function(ids) unlist(str_split(ids, fixed("|")))

all_page_agreements <- agreements |>
  mutate(consortium = short_consortium(coalesce(lead_institution, "")))

# ---- What a page needs --------------------------------------------------------------
# Articles of all agreements with a page in a country, read once for these pages
read_agreement_country <- function(country) {
  pages <- filter(agreement_pages, country_code == country)
  ids <- split_ids(pages$agreements)
  matches <- filter(matched, agreement_id %in% !!ids)
  # Some listed institutions are in another country, e.g. a university in New Zealand
  listed <- na.omit(unique(
    agreement_institutions$ror[agreement_institutions$agreement_id %in% ids]
  ))
  authors <- collect(first_authors(country))
  authors_listed <- jn_tbl(src, "article_first_authors") |>
    filter(pub_year %in% !!years, ror %in% !!listed) |>
    distinct(doi, ror) |>
    collect()
  dois <- unique(c(
    authors$doi,
    authors_listed$doi,
    pull(distinct(matches, doi), as_vector = TRUE)
  ))
  articles <- read_articles(matches, only = arrow::arrow_table(doi = dois)) |>
    filter(publisher %in% !!unique(pages$publisher) | listed == 1L) |>
    select(
      doi,
      pub_year,
      publisher,
      oa_model,
      cc_license,
      hybrid,
      cc,
      starts_with("with_")
    ) |>
    collect()
  list(
    country = country,
    articles = articles,
    authors = authors, # doi and ror, first authors in the country
    authors_listed = authors_listed # doi and ror, first authors at listed institutions
  )
}

# The agreements of a page, from its row in agreement-pages.csv
page_agreements <- function(page) {
  ids <- split_ids(page$agreements)
  on_page <- all_page_agreements |> filter(agreement_id %in% ids) |> arrange(start_date)
  if (!setequal(on_page$agreement_id, ids) || any(on_page$publisher != page$publisher)) {
    stop(
      "agreement-pages.csv, ",
      page$page,
      ": an ID is not in the release, or not an agreement with ",
      page$publisher
    )
  }
  more <- all_page_agreements |>
    filter(
      publisher == page$publisher,
      consortium %in% on_page$consortium,
      !agreement_id %in% ids
    )
  if (nrow(more)) {
    message(page$page, ": the same consortium also has ", paste(more$agreement_id, collapse = ", "))
  }
  on_page
}

# Each year belongs to one agreement. If they change in mid-year, the one with more days
agreement_of_year <- function(on_page) {
  tidyr::crossing(agreement_id = on_page$agreement_id, pub_year = years) |>
    left_join(on_page, by = "agreement_id") |>
    mutate(
      days = as.integer(
        pmin(end_date, as.Date(sprintf("%d-12-31", pub_year))) -
          pmax(start_date, as.Date(sprintf("%d-01-01", pub_year)))
      )
    ) |>
    filter(days >= 0) |>
    arrange(pub_year, desc(days), desc(start_date)) |>
    distinct(pub_year, .keep_all = TRUE) |>
    select(agreement_id, pub_year)
}

# One row per article and institution of the first author
read_eligible <- function(terms) {
  matched |>
    filter(agreement_id %in% !!unique(terms$agreement_id)) |>
    anti_join(no_record, by = "doi") |>
    distinct(agreement_id, pub_year, doi, ror, issn_l, oa_model, is_oa, cc_license, oa_status) |>
    collect() |>
    semi_join(terms, by = c("agreement_id", "pub_year"))
}

# Articles by participating institutions, wherever they are, and by others in the country: all with
# this publisher, and eligible ones in journals that are now with another publisher.
# Who takes part comes from jn_analytics alone: the articles it matched, and all others by first
# authors at an institution on the agreement's list. A second address of an author adds nobody.
# The lists have no dates: each year has the list of its agreement, years before the first or
# after the last one that of the nearest
find_participating <- function(home, publisher_name, eligible, terms) {
  articles <- home$articles |> filter(publisher == publisher_name | doi %in% eligible$doi)
  lists <- tibble(
    pub_year = years,
    agreement_id = map_chr(years, \(year) {
      terms$agreement_id[which.min(abs(terms$pub_year - year))]
    })
  )
  by_list <- home$authors_listed |>
    inner_join(select(articles, doi, pub_year), by = "doi") |>
    inner_join(lists, by = "pub_year") |>
    semi_join(agreement_institutions, by = c("agreement_id", "ror"))
  articles <- articles |>
    mutate(participating = doi %in% c(eligible$doi, by_list$doi)) |>
    filter(participating | doi %in% home$authors$doi)
  stopifnot(!anyDuplicated(articles$doi), eligible$doi %in% articles$doi)
  articles
}

# ---- By year ------------------------------------------------------------------------
# The same three tables for both groups, so that the page shows how open access, licences and
# metadata change under the agreements and before them
write_eligible_years <- function(eligible, articles, dir) {
  eligible |>
    count_agreement_articles(c("agreement_id", "pub_year")) |>
    arrange(pub_year) |>
    write_table(file.path(dir, "articles-by-year"))
  eligible |>
    open_only() |>
    count(agreement_id, pub_year, oa_model, cc_license, name = "articles") |>
    licences(c("agreement_id", "pub_year")) |>
    arrange(pub_year, journal_type) |>
    write_table(file.path(dir, "licences-by-year"))
  # one row for each year of the page, also without CC-licensed articles
  metadata <- articles |>
    filter(doi %in% eligible$doi) |>
    count_cc_metadata()
  distinct(eligible, agreement_id, pub_year) |>
    left_join(metadata, by = "pub_year") |>
    mutate(across(cc_licensed:last_col(), ~ coalesce(.x, 0L))) |>
    arrange(pub_year) |>
    write_table(file.path(dir, "metadata-by-year"))
}

# The first chart of the page: eligible under the agreement of that year or not
write_participating_years <- function(eligible, articles, dir) {
  articles |>
    mutate(
      institutions = if_else(participating, "participating", "other"),
      listed = as.integer(doi %in% eligible$doi),
      green = 0L
    ) |>
    count_articles(c("institutions", "pub_year")) |>
    select(!repository_only) |>
    complete(
      institutions = c("participating", "other"),
      pub_year = years,
      fill = as.list(setNames(rep(0L, 7), c(part_names, "articles")))
    ) |>
    arrange(desc(institutions), pub_year) |>
    write_table(file.path(dir, "participation-by-year"))

  participating <- filter(articles, participating)
  participating |>
    count_cc_metadata() |>
    complete(pub_year = years) |>
    mutate(across(cc_licensed:last_col(), ~ coalesce(.x, 0L))) |>
    arrange(pub_year) |>
    write_table(file.path(dir, "participation-metadata-by-year"))
  participating |>
    open_only() |>
    count(pub_year, oa_model, cc_license, name = "articles") |>
    licences("pub_year") |>
    arrange(pub_year, journal_type) |>
    write_table(file.path(dir, "participation-licences-by-year"))
}

count_cc_metadata <- function(articles) {
  articles |>
    filter(!is.na(cc_license)) |>
    summarise(
      .by = pub_year,
      cc_licensed = n(),
      across(starts_with("with_"), ~ sum(as.integer(.x), na.rm = TRUE))
    )
}

# ---- Agreements -------------------------------------------------------------------
# Those of the page, and others in the same country with this publisher, also those without
# lists in the release
# "current" is the one that runs in the last complete year, or else the last one before
write_agreement_terms <- function(on_page, page, terms, dir) {
  current <- terms |> filter(pub_year <= y1) |> slice_max(pub_year) |> pull(agreement_id)
  others <- country_agreements |>
    filter(
      country_code == page$country_code,
      publisher == page$publisher,
      !agreement_id %in% on_page$agreement_id
    ) |>
    select(agreement_id, consortium, start_date, end_date) |>
    arrange(start_date) |>
    mutate(relation = "other")
  on_page |>
    mutate(
      position = row_number() - match(current, agreement_id),
      relation = case_when(
        position < 0 ~ "earlier",
        position == 0 ~ "current",
        position > 0 ~ "later"
      )
    ) |>
    bind_rows(others) |>
    left_join(institutions_listed, by = "agreement_id") |>
    left_join(journals_listed, by = "agreement_id") |>
    left_join(agreement_articles, by = "agreement_id") |>
    select(
      agreement_id,
      relation,
      consortium,
      start_date,
      end_date,
      institutions,
      journals,
      articles,
      open_access
    ) |>
    write_table(file.path(dir, "agreements"))
}

# ---- Eligible articles by journal and by institution -----------------------------
write_agreement_journals <- function(eligible, terms, dir) {
  by_journal <- eligible |>
    count_agreement_articles(journal_and_year) |>
    inner_join(journal_titles, by = "issn_l") |>
    mutate(journal_type = if_else(fully_open_eligible > 0, "fully open", "hybrid")) |>
    left_join(terms, by = "pub_year") |>
    select(
      agreement_id,
      title,
      issn_l,
      publisher,
      pub_year,
      journal_type,
      articles:repository_only
    ) |>
    arrange(issn_l, pub_year)
  stopifnot(sum(by_journal$articles) == nrow(eligible))
  write_table(by_journal, file.path(dir, "open-access-by-journal"))
  by_journal |>
    pack_agreement_years("issn_l") |>
    journal_columns() |>
    write_packed(file.path(dir, "journals"))
}

# Institutions as on the page of the country. `authors`: doi and ror of the eligible articles at
# listed institutions, `all_authors`: at all institutions in the country. The part comes from all
# of them, also if only the university is on the agreement's list
place_eligible <- function(authors, all_authors, country) {
  places <- places_in(
    country,
    institution_names(c(authors$ror, all_authors$ror)),
    country_institutions[[country]]$sizes
  )
  listed <- authors |> inner_join(places, by = "ror") |> distinct(doi, id)
  list(
    places = places,
    institutions = top_levels(places),
    articles = distinct(bind_rows(all_authors, authors)) |>
      article_places(places) |>
      semi_join(listed, by = c("doi", "id"))
  )
}

# `at`: from place_eligible()
write_agreement_institutions <- function(eligible, at, terms, country, dir) {
  by_institution <- eligible |>
    inner_join(distinct(at$articles, doi, id), by = "doi", relationship = "many-to-many") |>
    count_agreement_articles(c("id", "pub_year")) |>
    inner_join(at$institutions, by = "id") |>
    left_join(terms, by = "pub_year") |>
    select(
      agreement_id,
      institution,
      sector,
      kb_id,
      ror = id,
      pub_year,
      articles:repository_only
    ) |>
    arrange(institution, ror, pub_year)
  write_table(by_institution, file.path(dir, "open-access-by-institution"))

  by_part <- eligible |>
    inner_join(filter(at$articles, !is.na(part)), by = "doi", relationship = "many-to-many") |>
    count_agreement_articles(c("id", "part", "pub_year"))
  by_part |>
    inner_join(at$institutions, by = "id") |>
    left_join(terms, by = "pub_year") |>
    select(
      agreement_id,
      institution,
      part,
      sector,
      kb_id,
      ror = id,
      pub_year,
      articles:repository_only
    ) |>
    arrange(institution, part, pub_year) |>
    write_table(file.path(dir, "open-access-by-institution-part"))

  rows <- by_institution |>
    pack_agreement_years("ror") |>
    inner_join(at$institutions, by = "id") |>
    arrange(institution)
  parts <- if (country == "DE") pack_agreement_years(part_key(by_part), "key")
  write_packed_institutions(rows, parts, at$places, file.path(dir, "institutions"))
}

# ---- OpenAPC ----------------------------------------------------------------------
# By institution as above. Only in OpenAPC: reported under an agreement of the page
write_agreement_openapc <- function(eligible, at, terms, page, dir) {
  country <- page$country_code
  open_eligible <- eligible |>
    filter(access != "subscription") |>
    transmute(doi, pub_year, country_code = country) |>
    left_join(reported, by = c("country_code", "doi"))
  only <- reported |>
    filter(country_code == country, reported_id %in% split_ids(page$agreements)) |>
    only_reported(open_eligible) |>
    filter(publisher == page$publisher, pub_year %in% terms$pub_year)
  articles <- bind_rows(
    mutate(open_eligible, eligible = TRUE),
    mutate(only, eligible = FALSE)
  )
  stopifnot(!anyDuplicated(articles$doi))
  write_table(count_openapc(articles, "pub_year"), file.path(dir, "openapc-by-year"))

  only_places <- places_in(
    country,
    institution_names(only$by_ror),
    country_institutions[[country]]$sizes
  )
  # an eligible article that is not open access in our data can have its institution from both
  article_institutions <- bind_rows(
    select(at$articles, doi, id),
    only |>
      inner_join(distinct(only_places, ror, id), by = c("by_ror" = "ror")) |>
      select(doi, id)
  ) |>
    distinct()
  names <- bind_rows(at$institutions, top_levels(only_places)) |>
    distinct(id, .keep_all = TRUE) |>
    select(id, institution)
  articles |>
    left_join(article_institutions, by = "doi", relationship = "one-to-many") |>
    count_openapc(c("id", "pub_year")) |>
    left_join(names, by = "id") |>
    mutate(institution = coalesce(institution, no_institution)) |>
    select(institution, ror = id, pub_year, eligible_open:only_in_openapc) |>
    arrange(institution, ror, pub_year) |>
    write_table(file.path(dir, "openapc-by-institution"))
}

# ---- The articles themselves ------------------------------------------------------
# An article names the institution and, if there is one, the hospital or institute. One row per
# article and name, `names`: ror, institution and words for the search
name_article_institutions <- function(at, names) {
  numbered <- at$articles |>
    inner_join(at$institutions, by = "id") |>
    arrange(doi, institution, part) |>
    mutate(position = row_number())
  top_level <- numbered |>
    transmute(doi, position, level = 1L, institution, ror = id) |>
    distinct(doi, institution, ror, .keep_all = TRUE)
  part <- numbered |>
    transmute(doi, position, level = 2L, institution = part) |>
    filter(!is.na(institution), !institution %in% c(no_hospital, no_institute)) |>
    left_join(
      names |> filter(!ror %in% at$institutions$id) |> select(institution, ror),
      by = "institution"
    )
  bind_rows(top_level, part) |>
    arrange(doi, position, level, institution, ror) |>
    select(doi, institution, ror)
}

# All years as Parquet, one packed file per year for the page
write_agreement_articles <- function(eligible, at, dir) {
  names <- bind_rows(
    select(at$institutions, ror = id, institution, words),
    at$places |>
      filter(!is.na(part)) |>
      summarise(.by = part, ror = first(ror), words = paste(unique(words), collapse = " ")) |>
      rename(institution = part)
  )
  article_institutions <- name_article_institutions(at, names)
  stopifnot(!anyNA(article_institutions$ror), !anyDuplicated(names$ror))

  articles <- eligible |>
    inner_join(select(journal_titles, issn_l, title), by = "issn_l") |>
    left_join(
      article_institutions |>
        summarise(.by = doi, institutions = paste(institution, collapse = "; ")),
      by = "doi"
    ) |>
    arrange(pub_year, title, doi) |>
    select(agreement_id, pub_year, doi, journal = title, issn_l, institutions, access, cc_license)
  stopifnot(nrow(articles) == nrow(eligible), !anyNA(articles$institutions))
  write_large_table(articles, file.path(dir, "articles"))

  for (year in unique(articles$pub_year)) {
    articles |>
      filter(pub_year == year) |>
      article_columns(article_institutions, names) |>
      write_packed(file.path(dir, sprintf("articles-%d", year)))
  }
}

# The columns of a packed file, for the articles of one year. Journals, institutions and licences
# stand there once, and the articles have their positions: journals and institutions from 0,
# licences from 1, with 0 for none
article_columns <- function(articles, article_institutions, names) {
  article_institutions <- semi_join(article_institutions, articles, by = "doi")
  institutions <- article_institutions |>
    distinct(ror, institution) |>
    left_join(select(names, ror, words), by = "ror")
  positions <- article_institutions |>
    mutate(position = match(ror, institutions$ror) - 1L) |>
    summarise(.by = doi, positions = paste(position, collapse = ","))
  journals <- articles |> distinct(issn_l, journal) |> left_join(other_issns, by = "issn_l")
  licences <- sort(unique(articles$cc_license))
  access_letters <- c(
    `hybrid open access` = "h",
    `fully open access` = "f",
    subscription = "s"
  )
  list(
    year = jsonlite::unbox(articles$pub_year[1]),
    id = jsonlite::unbox(articles$agreement_id[1]),
    inst = institutions$institution,
    ror = str_remove(institutions$ror, "https://ror.org/"),
    words = institutions$words,
    jour = journals$journal,
    issn = journals$issn_l,
    issns = coalesce(journals$issns, ""),
    lic = licences,
    d = articles$doi,
    j = match(articles$issn_l, journals$issn_l) - 1L,
    i = positions$positions[match(articles$doi, positions$doi)],
    a = jsonlite::unbox(paste(access_letters[articles$access], collapse = "")),
    l = coalesce(match(articles$cc_license, licences), 0L)
  )
}

# ---- All pages --------------------------------------------------------------------
# `page`: a row of agreement-pages.csv, `home`: from read_agreement_country()
write_agreement <- function(page, home) {
  dir <- file.path("agreements", page$page)
  dir.create(file.path(out, dir), showWarnings = FALSE, recursive = TRUE)
  on_page <- page_agreements(page)
  terms <- agreement_of_year(on_page)
  # a page stays when its agreements have ended, to show what comes after
  if (!any(terms$pub_year <= y1)) {
    stop("agreement-pages.csv, ", page$page, ": no agreement until ", y1)
  }

  eligible_authors <- read_eligible(terms)
  eligible <- eligible_authors |>
    select(!ror) |>
    distinct() |>
    mutate(access = access_type(oa_model, is_oa))
  stopifnot(!anyDuplicated(eligible$doi))
  articles <- find_participating(home, page$publisher, eligible, terms)
  at <- place_eligible(
    distinct(eligible_authors, doi, ror),
    filter(home$authors, doi %in% eligible$doi),
    home$country
  )

  write_eligible_years(eligible, articles, dir)
  write_participating_years(eligible, articles, dir)
  write_agreement_terms(on_page, page, terms, dir)
  write_agreement_journals(eligible, terms, dir)
  write_agreement_institutions(eligible, at, terms, home$country, dir)
  write_agreement_openapc(eligible, at, terms, page, dir)
  write_agreement_articles(eligible, at, dir)
}

for (country in unique(agreement_pages$country_code)) {
  home <- read_agreement_country(country)
  pages <- filter(agreement_pages, country_code == country)
  for (k in seq_len(nrow(pages))) {
    write_agreement(pages[k, ], home)
  }
}
