# Compares the chart tables with each other and stops the build if the same number differs
# between two of them, or if parts do not add up to their whole. The definitions are in
# indicators.R; check-viewer.mjs compares the tables with the data viewer.
# Run from the project root after figures.R: Rscript site/R/check-totals.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
source("site/R/indicators.R")

read <- function(name) {
  read_csv(file.path("site/figures", paste0(name, ".csv")), na = "", show_col_types = FALSE)
}

problems <- character()
compared <- 0

# Adds both tables up by the columns `by` and notes the rows where `wrong` holds for one of
# `cols`. A missing row counts as 0
compare <- function(what, a, b, by, cols, wrong, says) {
  add_up <- \(d) d |> summarise(.by = all_of(by), across(all_of(cols), ~ sum(as.numeric(.x))))
  d <- full_join(add_up(a), add_up(b), by = by, suffix = c(".a", ".b")) |>
    mutate(across(where(is.numeric), ~ coalesce(.x, 0)))
  compared <<- compared + nrow(d) * length(cols)
  for (col in cols) {
    in_a <- d[[paste0(col, ".a")]]
    in_b <- d[[paste0(col, ".b")]]
    bad <- which(wrong(in_a, in_b))
    if (length(bad)) {
      problems <<- c(
        problems,
        sprintf(
          "%s, %s: %s in %d of %d rows, e.g. %s: %s and %s",
          what,
          col,
          says,
          length(bad),
          nrow(d),
          paste(map_chr(d[bad[1], by], as.character), collapse = ", "),
          in_a[bad[1]],
          in_b[bad[1]]
        )
      )
    }
  }
}

same <- function(what, a, b, by, cols) {
  compare(what, a, b, by, cols, \(in_a, in_b) in_a != in_b, "not the same")
}

# No value of `a` is larger than that of `b`
at_most <- function(what, a, b, by, cols) {
  compare(what, a, b, by, cols, \(in_a, in_b) in_a > in_b, "too large")
}

# The parts of each row add up to `whole`
adds_up <- function(what, d, parts, whole) {
  compared <<- compared + nrow(d)
  bad <- sum(rowSums(d[parts]) != d[[whole]])
  if (bad) {
    problems <<- c(
      problems,
      sprintf("%s: in %d of %d rows the parts do not add up to %s", what, bad, nrow(d), whole)
    )
  }
}

all_parts <- c(part_names, "articles")

# The open access articles of a table with the six parts
open_of <- function(d) {
  d |>
    mutate(
      open_access = rowSums(pick(all_of(part_names[1:4]))),
      eligible_open = hybrid_open_eligible + fully_open_eligible
    )
}

# ---- All articles: years, publishers and journals ----------------------------------
by_year <- read("open-access-by-year")
by_pub <- read("open-access-by-publisher")
by_cc <- read("open-access-by-country")
journals <- arrow::read_parquet("site/figures/open-access-by-journal.parquet")
for (d in list(by_year, by_pub, by_cc, journals)) {
  adds_up("Publication model", d, part_names, "articles")
}
same("Years and publishers", by_year, by_pub, "pub_year", all_parts)
same("Publishers and journals", by_pub, journals, c("publisher", "pub_year"), all_parts)

# ---- Licences: parts of all open access articles --------------------------------------
lic_year <- read("licences-by-year")
lic_pub <- read("licences-by-publisher")
lic_cc <- read("licences-by-country")
lic_all <- c(unname(licence_columns), "open_access")
for (d in list(lic_year, lic_pub, lic_cc)) {
  adds_up("Licences", d, unname(licence_columns), "open_access")
}
same("Licences of years and publishers", lic_year, lic_pub, c("pub_year", "journal_type"), lic_all)
same("Licences and open access by year", lic_year, open_of(by_year), "pub_year", "open_access")
same(
  "Licences and open access by publisher",
  lic_pub,
  open_of(by_pub),
  c("publisher", "pub_year"),
  "open_access"
)
same(
  "Licences and open access by country",
  lic_cc,
  open_of(by_cc),
  c("country_code", "pub_year"),
  "open_access"
)
if (any(lic_year$no_licence[lic_year$journal_type == "hybrid"] > 0)) {
  problems <- c(problems, "Hybrid open access without a licence")
}

# ---- Open metadata, and Crossref and OpenAlex ------------------------------------------
md_pub <- read("metadata-by-publisher")
sources <- read("licences-crossref-openalex")
same(
  "CC-licensed articles in licences and metadata",
  lic_pub,
  md_pub,
  c("publisher", "pub_year"),
  "cc_licensed"
)
same(
  "Metadata of publishers and journals",
  filter(md_pub, publisher %in% publisher_pages$publisher),
  arrow::read_parquet("site/figures/metadata-by-journal.parquet"),
  c("publisher", "pub_year"),
  c("cc_licensed", "with_affiliation", "with_orcid", "with_funder", "with_abstract")
)
hybrid <- filter(journals, journal_type == "hybrid")
same("Articles in hybrid journals", sources, hybrid, c("publisher", "pub_year"), "articles")
same(
  "CC licences in hybrid journals",
  sources,
  mutate(hybrid, open_crossref = hybrid_open_eligible + hybrid_open_not_eligible),
  c("publisher", "pub_year"),
  "open_crossref"
)

# ---- OpenAPC: the base is the eligible open access articles -----------------------------
apc <- read("openapc-by-publisher")
apc_parts <- c("in_openapc_agreement", "in_openapc_apc", "not_in_openapc")
adds_up("OpenAPC", apc, apc_parts, "eligible_open")
same(
  "OpenAPC and eligible open access",
  apc,
  open_of(by_pub),
  c("publisher", "pub_year"),
  "eligible_open"
)

# ---- Tables in the browser ----------------------------------------------------------------
# The packed files behind the tables have the articles and rows of every year, because the
# reader can choose the year. `folder`: of a country or publisher, `d`: the table for download
same_packed <- function(folder, name, d) {
  file <- file.path("site/figures", folder, paste0(name, ".json.gz"))
  J <- jsonlite::fromJSON(gzfile(file))
  n <- str_split(J$v, fixed(";"), simplify = TRUE) |> str_extract("^\\d+") |> as.numeric()
  n <- matrix(coalesce(n, 0), ncol = length(J$years))
  same(
    paste(folder, name, "in the browser"),
    tibble(pub_year = J$years, articles = colSums(n), rows = colSums(n > 0)),
    filter(d, articles > 0) |> summarise(.by = pub_year, articles = sum(articles), rows = n()),
    "pub_year",
    c("articles", "rows")
  )
}

# ---- Country pages ----------------------------------------------------------------------
in_countries <- map(set_names(country_pages$country_code), \(cc) {
  read(file.path(cc, "open-access-by-publisher"))
})
for (cc in country_pages$country_code) {
  own <- in_countries[[cc]]
  home <- filter(by_cc, country_code == cc)
  same_packed(cc, "institutions", read(file.path(cc, "open-access-by-institution")))
  same_packed(
    cc,
    "journals",
    arrow::read_parquet(file.path("site/figures", cc, "open-access-by-journal.parquet"))
  )
  same(paste(cc, "country and publishers"), home, own, "pub_year", all_parts)
  same(
    paste(cc, "publishers and journals"),
    own,
    arrow::read_parquet(file.path("site/figures", cc, "open-access-by-journal.parquet")),
    c("publisher", "pub_year"),
    all_parts
  )
  same(
    paste(cc, "licences"),
    filter(lic_cc, country_code == cc),
    read(file.path(cc, "licences-by-publisher")),
    c("pub_year", "journal_type"),
    lic_all
  )
}

# ---- Publisher pages ---------------------------------------------------------------------
for (k in seq_len(nrow(publisher_pages))) {
  pub <- publisher_pages$publisher[k]
  at <- \(name) file.path("publishers", publisher_pages$page[k], name)
  own <- read(at("open-access-by-country"))
  same_packed(at(""), "journals", filter(journals, publisher == pub))
  same_packed(
    at(""),
    "institutions",
    arrow::read_parquet(file.path("site/figures", at("open-access-by-institution.parquet")))
  )
  for (cc in intersect(country_pages$country_code, own$country_code)) {
    same(
      paste(pub, "and", cc),
      filter(own, country_code == cc),
      filter(in_countries[[cc]], publisher == pub),
      "pub_year",
      all_parts
    )
  }
  if (file.exists(file.path("site/figures", paste0(at("openapc-by-year"), ".csv")))) {
    once <- read(at("openapc-by-year"))
    adds_up(paste(pub, "OpenAPC"), once, apc_parts, "eligible_open")
    same(
      paste(pub, "OpenAPC"),
      once,
      filter(apc, publisher == pub),
      "pub_year",
      c("eligible_open", apc_parts, "only_in_openapc")
    )
  }
}

# ---- Agreement pages ----------------------------------------------------------------------
# The six parts added up by journal type
by_journal_type <- function(d) {
  mutate(
    d,
    hybrid_open = hybrid_open_eligible + hybrid_open_not_eligible,
    fully_open = fully_open_eligible + fully_open_not_eligible,
    subscription = hybrid_closed_eligible + hybrid_closed_not_eligible
  )
}
for (k in seq_len(nrow(agreement_pages))) {
  pg <- agreement_pages[k, ]
  at <- \(name) file.path("agreements", pg$page, name)
  country <- in_countries[[pg$country_code]] |>
    filter(publisher == pg$publisher) |>
    by_journal_type()
  split <- read(at("participation-by-year"))
  adds_up(paste(pg$page, "institutions"), split, part_names, "articles")
  groups <- by_journal_type(split)
  by_type <- c("hybrid_open", "fully_open", "subscription")
  # Both groups together have all articles from the country, and those by participating
  # institutions elsewhere. All eligible articles are among those of participating institutions
  at_most(
    paste(pg$page, "country and institutions"),
    country,
    groups,
    "pub_year",
    c(by_type, "articles")
  )
  at_most(
    paste(pg$page, "other institutions and country"),
    filter(groups, institutions == "other"),
    country,
    "pub_year",
    c(by_type, "articles")
  )
  # the darker parts of the first chart are the eligible articles of the other chapters
  same(
    paste(pg$page, "eligible and participating"),
    read(at("articles-by-year")),
    filter(split, institutions == "participating"),
    "pub_year",
    part_names[c(1, 3, 5)]
  )
  if (any(filter(split, institutions == "other")[part_names[c(1, 3, 5)]] > 0)) {
    problems <- c(problems, paste(pg$page, "eligible articles at other institutions"))
  }
  same(
    paste(pg$page, "metadata of participating institutions"),
    read(at("participation-metadata-by-year")),
    read(at("participation-licences-by-year")),
    "pub_year",
    "cc_licensed"
  )
  same(
    paste(pg$page, "licences of participating institutions"),
    read(at("participation-licences-by-year")),
    filter(groups, institutions == "participating") |>
      mutate(open_access = hybrid_open + fully_open),
    "pub_year",
    "open_access"
  )
  eligible <- read(at("articles-by-year")) |>
    mutate(open_access = hybrid_open_eligible + fully_open_eligible)
  same(
    paste(pg$page, "licences"),
    read(at("licences-by-year")),
    eligible,
    "pub_year",
    "open_access"
  )
  same(
    paste(pg$page, "metadata"),
    read(at("metadata-by-year")),
    read(at("licences-by-year")),
    "pub_year",
    "cc_licensed"
  )
  same(
    paste(pg$page, "journals"),
    read(at("open-access-by-journal")),
    eligible,
    "pub_year",
    "articles"
  )
  # the agreement itself, as in the tables of its country
  mine <- read(at("agreements")) |>
    filter(relation != "other") |>
    select(agreement_id, institutions)
  there <- read(file.path(pg$country_code, "agreements")) |>
    filter(agreement_id %in% mine$agreement_id) |>
    select(agreement_id, institutions)
  same(
    paste(pg$page, "listed institutions"),
    filter(mine, agreement_id %in% there$agreement_id),
    there,
    "agreement_id",
    "institutions"
  )
}

# ---- Agreements page ----------------------------------------------------------------------
# A row with one agreement has the articles of this agreement on the country page
by_row <- read("agreements-by-year")
adds_up(
  "Agreements page",
  by_row,
  c("hybrid_open_eligible", "fully_open_eligible", "hybrid_closed_eligible"),
  "articles"
)
alone <- read("agreements") |> filter(.by = row, n() == 1)
in_country <- map(country_pages$country_code, \(cc) read(file.path(cc, "agreements"))) |>
  bind_rows() |>
  semi_join(alone, by = "agreement_id")
same(
  "Agreements page and country pages",
  inner_join(by_row, select(alone, row, agreement_id), by = "row") |>
    semi_join(in_country, by = "agreement_id"),
  mutate(in_country, articles = coalesce(as.numeric(articles), 0)),
  "agreement_id",
  "articles"
)

message(scales::comma(compared), " numbers compared between the tables")
if (length(problems)) {
  stop(length(problems), " problems:\n", paste(head(problems, 40), collapse = "\n"), call. = FALSE)
}
