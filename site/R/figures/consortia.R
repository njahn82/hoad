# Names and countries of consortia, and what an agreement lists.

agreements <- jn_tbl(src, "agreements") |> collect()

# Where the release has no country. The Australian consortium CAUL also covers New Zealand and
# counts under Australia, as in the release
missing_countries <- read_csv("site/R/registry-countries.csv", show_col_types = FALSE) |>
  transmute(
    agreement_id,
    added_country = countrycode::countrycode(country_name, "country.name", "iso2c", warn = FALSE)
  )
agreement_countries <- agreements |>
  distinct(agreement_id, country) |>
  left_join(missing_countries, by = "agreement_id") |>
  transmute(agreement_id, country_code = coalesce(country, added_country))
agreement_countries |>
  filter(!is.na(country_code)) |>
  arrange(agreement_id) |>
  write_table("agreement-countries")

# Institutions and journals listed in each agreement, with or without articles
agreement_institutions <- jn_tbl(src, "agreement_institutions") |>
  distinct(agreement_id, ror) |>
  collect()
institutions_listed <- count(agreement_institutions, agreement_id, name = "institutions")
journals_listed <- jn_tbl(src, "agreement_journals") |>
  distinct(agreement_id, issn_l) |>
  collect() |>
  count(agreement_id, name = "journals")

# An agreement ID ends with a code of the consortium, e.g. els2026caul. New entries have no name
# and country yet; the code finds those of its other agreements
consortium_code <- function(id) str_remove(str_extract(id, "(?<=20\\d\\d).*$"), "\\d$")

consortium_codes <- agreements |>
  left_join(agreement_countries, by = "agreement_id") |>
  mutate(code = consortium_code(agreement_id)) |>
  arrange(desc(start_date)) |>
  summarise(
    .by = code,
    code_name = first(na.omit(lead_institution)),
    code_country = if (n_distinct(country_code, na.rm = TRUE) == 1) {
      first(na.omit(country_code))
    } else {
      NA
    }
  )

# Country and consortium of agreements that are not in the table of a country. `dates` is FALSE
# if the release has only the year in the agreement ID
with_consortium <- function(agreements) {
  agreements |>
    left_join(agreement_countries, by = "agreement_id") |>
    mutate(code = consortium_code(agreement_id)) |>
    left_join(consortium_codes, by = "code") |>
    mutate(country_code = coalesce(country_code, code_country)) |>
    arrange(start_date) |>
    mutate(
      .by = c(country_code, code),
      consortium = str_squish(
        coalesce(last(na.omit(lead_institution)), first(code_name), toupper(first(code)))
      )
    ) |>
    mutate(dates = !is_period_inferred, lists = TRUE)
}

# One name for each consortium in the tables of the countries, so that a renewal is found
short_consortium <- function(name) {
  case_when(
    str_detect(name, "DEAL") ~ "DEAL",
    str_detect(name, regex("^hebis", ignore_case = TRUE)) ~ "hebis",
    str_detect(name, regex("^german (academic|library) consortium", ignore_case = TRUE)) ~
      "German Academic Consortium",
    str_detect(name, "Max Planck") ~ "Max Planck Digital Library",
    str_detect(name, "^TIB") ~ "TIB",
    str_detect(name, "^ZBW") ~ "ZBW",
    str_detect(name, "^ZB MED") ~ "ZB MED",
    str_detect(name, "^Friedrich-Althoff") ~ "Friedrich-Althoff-Konsortium",
    str_detect(name, "^Fraunhofer") ~ "Fraunhofer",
    # without what follows a comma or stands in brackets
    TRUE ~ name |>
      str_remove(" \\(.*\\)$") |>
      str_remove(",.*$") |>
      str_replace("Universitaet", "Universität") |>
      str_replace("Duesseldorf", "Düsseldorf")
  )
}
