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
# the article table belongs in the data release (jn_analytics). The queries are in sql/.
# Run from the project root, after figures.R: Rscript site/R/viewer.R
# Without the tables per year, which take longest: Rscript site/R/viewer.R names

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
source("site/R/duckdb.R")
out <- "site/figures/viewer"
names_only <- "names" %in% commandArgs(TRUE)
if (!names_only) {
  unlink(out, recursive = TRUE)
}
dir.create(out, recursive = TRUE, showWarnings = FALSE)
lists <- tempdir() # what the queries hand back to this script

# ---- Tables for the queries --------------------------------------------------------
countries <- tibble(country_code = c(na.omit(countrycode::codelist$iso2c), "XK")) |>
  mutate(country = country_name(country_code))

# One period per agreement, as on the country pages where they have a better one
known_periods <- country_pages$country_code |>
  map(\(country) {
    d <- read_csv(
      file.path("site/figures", country, "agreements.csv"),
      na = "",
      show_col_types = FALSE
    )
    if (!"dates" %in% names(d)) {
      d$dates <- TRUE
    }
    filter(d, lists, dates)
  }) |>
  bind_rows() |>
  distinct(agreement_id, .keep_all = TRUE) |>
  transmute(agreement_id, known_period = paste(start_date, "to", end_date))

countries_file <- file.path(lists, "countries.csv")
periods_file <- file.path(lists, "periods.csv")
write_csv(countries, countries_file, na = "")
write_csv(known_periods, periods_file, na = "")

# ---- The files ------------------------------------------------------------------------
write_year <- function(year) {
  run_sql(
    c("viewer-setup", "viewer-year"),
    list(
      from = year,
      to = year,
      year = year,
      threads = 2,
      countries_file = countries_file,
      periods_file = periods_file,
      out = out
    )
  )
}

write_names <- function() {
  with_openapc <- country_pages$country_code[country_pages$openapc]
  run_sql(
    c("viewer-setup", "viewer-names"),
    list(
      from = y0,
      to = y2,
      first_year = y0,
      last_year = y1,
      threads = 4,
      countries_file = countries_file,
      periods_file = periods_file,
      openapc_countries = paste0("'", country_name(with_openapc), "'", collapse = ", "),
      out = out,
      lists = lists
    )
  )
}

# four years at a time, as the strong compression uses one core per file
if (!names_only) {
  written <- parallel::mclapply(years, write_year, mc.cores = 4, mc.preschedule = FALSE)
  if (!all(map_lgl(written, isTRUE))) {
    stop("The tables per year of the data viewer were not written")
  }
}
if (!write_names()) {
  stop("The names for the data viewer were not written")
}

# ---- What the form offers ----------------------------------------------------------------
read_list <- function(name) jsonlite::fromJSON(file.path(lists, paste0(name, ".json")))
read_pairs <- function(name) {
  read_csv(file.path(lists, paste0(name, ".csv")), na = character(), show_col_types = FALSE)
}

# Consecutive agreements that share a page can be picked together
several_agreements <- agreement_pages |>
  filter(str_detect(agreements, fixed("|"))) |>
  transmute(
    id = agreements,
    label = sprintf(
      "%s and %s, %s",
      consortium,
      publisher,
      str_replace_all(agreements, fixed("|"), " and ")
    )
  )
institutions <- select(read_list("institutions"), id, label)
write_lines(
  jsonlite::toJSON(list(
    institutions = institutions,
    agreements = bind_rows(several_agreements, read_list("agreements"))
  )),
  file.path(out, "lists.json")
)

# Positions in lists, counted from 0. `all` and `agreements`: "publisher country bits", where the
# country -1 stands for any. `institutions`: those that take part in an agreement
stopifnot(length(years) <= 10) # the bits of a year and access type have to fit into 32
together <- read_pairs("together")
publishers <- sort(unique(together$publisher))
countries_there <- setdiff(sort(unique(together$c)), "")
agreement_ids <- setdiff(sort(unique(together$a)), "")
packed_choices <- together |>
  summarise(
    .by = a,
    v = paste(
      match(publisher, publishers) - 1,
      coalesce(match(c, countries_there), 0) - 1,
      m,
      collapse = ";"
    )
  ) |>
  deframe()
taking_part <- read_pairs("taking_part") |>
  mutate(position = match(id, institutions$id) - 1) |>
  drop_na(position) |>
  summarise(.by = a, v = paste(position, collapse = " ")) |>
  deframe()
write_lines(
  jsonlite::toJSON(list(
    years = years,
    publishers = publishers,
    countries = countries_there,
    all = jsonlite::unbox(packed_choices[[1]]), # the row without an agreement
    ids = agreement_ids,
    agreements = unname(packed_choices[agreement_ids]),
    institutions = unname(coalesce(taking_part[agreement_ids], ""))
  )),
  file.path(out, "choices.json")
)

walk(list.files(out, full.names = TRUE), \(file) {
  message(basename(file), ": ", round(file.size(file) / 1e6, 2), " MB")
})
