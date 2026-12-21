# Shared by all pages and scripts. Needs `src` and `years`, and the
# tidyverse and jnanalytics loaded.

# Scope: publishers that run hybrid journals, to follow how they move to open
# access through hybrid or fully open journals. Publishers whose hybrid journals
# account for less than 5% of their articles in 2019-2025 (fully open
# publishers such as MDPI or PLOS) are left out; most fully open publishers,
# e.g. Frontiers, are not in the OA Forward Registry anyway.
hybrid_min <- 0.05
publisher_scope <- jnanalytics::jn_oa(src, by = c("pub_year", "publisher", "oa_model")) |>
  filter(pub_year %in% years) |>
  summarise(.by = publisher, hybrid_share = sum(articles[oa_model == "hybrid"]) / sum(articles))
in_scope <- publisher_scope$publisher[publisher_scope$hybrid_share >= hybrid_min]
left_out <- publisher_scope |> filter(hybrid_share < hybrid_min) |> arrange(publisher) |> pull(publisher)
scope_issn <- jn_tbl(src, "journals") |>
  filter(publisher %in% in_scope) |>
  distinct(issn_l) |>
  collect() |>
  pull(issn_l)

# The jnanalytics counts, restricted to the publishers in scope: group by
# publisher as well, keep those in scope, add up and recompute the shares.
# These versions mask the package functions for the rest of the document.
in_scope_counts <- function(fun, src, by, keys = by, ...) {
  fun(src, by = union(by, "publisher"), ...) |>
    filter(publisher %in% in_scope) |>
    summarise(.by = all_of(keys), across(where(is.numeric) & !starts_with("share"), sum))
}
jn_oa <- function(src, by = "pub_year", ...) {
  in_scope_counts(jnanalytics::jn_oa, src, by, ...) |>
    mutate(share_oa = articles_oa / articles, share_oa_openalex = articles_oa_openalex / articles)
}
jn_licenses <- function(src, by = "pub_year", ...) {
  in_scope_counts(jnanalytics::jn_licenses, src, by, keys = c(by, "cc_license"), ...) |>
    mutate(.by = all_of(by), share = articles / sum(articles))
}
jn_metadata <- function(src, by = "pub_year", ...) {
  d <- in_scope_counts(jnanalytics::jn_metadata, src, by, ...)
  for (col in grep("^articles_with_", names(d), value = TRUE)) {
    d[[sub("^articles_with_", "share_", col)]] <- d[[col]] / d$articles_in_crossref
  }
  d
}
