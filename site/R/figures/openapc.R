# Our estimate and OpenAPC: eligible open access articles, and those that institutions in the
# same country have reported to OpenAPC, matched by DOI.

# One row per article and country. `how`: under an agreement, or with an article processing charge
reported <- arrow::read_parquet("my_data/openapc.parquet") |>
  transmute(
    country_code,
    doi,
    how = if_else(is.na(agreement), "apc", "agreement"),
    reported_id = agreement,
    by_ror = ror
  ) |>
  arrange(country_code, doi, how) |>
  distinct(country_code, doi, .keep_all = TRUE)

# Reported articles in the journals of these pages. Searched once, for all pages
reported_articles <- release_articles() |>
  select(doi, issn_l, pub_year) |>
  semi_join(arrow::arrow_table(doi = unique(reported$doi)), by = "doi") |>
  inner_join(journal_publishers, by = "issn_l") |>
  distinct(doi, publisher, pub_year) |>
  collect()

# Reported, but not in our estimate
only_reported <- function(reported, open_eligible) {
  reported_articles |>
    inner_join(reported, by = "doi", relationship = "one-to-many") |>
    anti_join(open_eligible, by = c("country_code", "doi"))
}

# All articles of the comparison, one row per article and country. `eligible` is FALSE for those
# only in OpenAPC: reported under an agreement, in the journals of these pages, but not in the
# estimate. Also for countries where nobody reports: it shows what the estimate adds
compare_with_openapc <- function() {
  # without a known country, a report from any country counts
  reported_anywhere <- reported |>
    arrange(how) |>
    distinct(doi, .keep_all = TRUE) |>
    select(doi, how_anywhere = how)
  open_eligible <- matched |>
    filter(oa_model == "full_oa" | is_oa) |>
    distinct(doi, publisher, pub_year) |>
    left_join(distinct(eligible_countries), by = "doi") |>
    collect() |>
    left_join(reported, by = c("country_code", "doi"), na_matches = "never") |>
    left_join(reported_anywhere, by = "doi") |>
    mutate(how = if_else(is.na(country_code), how_anywhere, how))
  only <- only_reported(filter(reported, how == "agreement"), open_eligible)
  stopifnot(
    !anyDuplicated(open_eligible[c("country_code", "doi")]),
    !anyDuplicated(only[c("country_code", "doi")])
  )
  bind_rows(mutate(open_eligible, eligible = TRUE), mutate(only, eligible = FALSE)) |>
    select(country_code, doi, publisher, pub_year, eligible, how)
}

openapc_articles <- compare_with_openapc()

# `d`: rows of openapc_articles
count_openapc <- function(d, by) {
  d |>
    summarise(
      .by = all_of(by),
      eligible_open = sum(eligible),
      in_openapc_agreement = sum(eligible & how %in% "agreement"),
      in_openapc_apc = sum(eligible & how %in% "apc"),
      not_in_openapc = sum(eligible & is.na(how)),
      only_in_openapc = sum(!eligible)
    ) |>
    arrange(across(all_of(by)))
}

# For all countries together: an article with authors in two countries counts once. Those
# without a known country are only in these totals
once_per_article <- function(d) {
  d |> arrange(doi, !eligible, is.na(how), how) |> distinct(doi, .keep_all = TRUE)
}

openapc_articles |>
  once_per_article() |>
  count_openapc(c("publisher", "pub_year")) |>
  write_table("openapc-by-publisher")
