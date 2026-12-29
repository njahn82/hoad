# Tables of the data release that several steps use: which articles count, their matches to
# agreements, and in which countries they are eligible.

# Research articles and reviews in the journals of the release. `in_years`: fewer years need
# less memory
release_articles <- function(in_years = years) {
  jn_tbl(src, "articles") |>
    filter(pub_year %in% !!in_years, work_type %in% c("article", "review"))
}

# What Crossref can have about an article, with the names of the columns in our tables
metadata_columns <- c(
  with_affiliation = "has_affiliation",
  with_orcid = "has_orcid",
  with_funder = "has_funder",
  with_abstract = "has_abstract"
)

journal_publishers <- jn_tbl(src, "journals") |>
  filter(publisher %in% in_scope) |>
  distinct(issn_l, publisher)

# The first lines of the pages say so, see publishers_covered in components/common.R
stopifnot(all(in_scope %in% (jn_tbl(src, "agreements") |> distinct(publisher) |> pull())))

# Eligible articles: published during the term of an agreement that lists the first author's
# institution and the journal. jn_analytics decides this, one row per match
matched <- jn_tbl(src, "agreement_articles") |>
  filter(author_role == "first", work_type %in% c("article", "review"), pub_year %in% !!years) |>
  inner_join(journal_publishers, by = "issn_l")

# Tables by institution and agreement leave out articles without a record in Crossref
no_record <- jn_tbl(src, "articles") |>
  filter(pub_year %in% !!years, !is_in_crossref) |>
  distinct(doi) |>
  collect() |>
  arrow::arrow_table()

# In which countries an article is eligible, see data.R: the country of the participating
# institution, not of the consortium
eligible_countries <- arrow::open_dataset("my_data/eligible_countries.parquet") |>
  select(doi, country_code)

# First authors in a country, one row per article and institution
first_authors <- function(country) {
  jn_tbl(src, "article_first_authors") |>
    filter(country_code == !!country, pub_year %in% !!years) |>
    distinct(doi, ror) |>
    compute()
}

# Articles one by one, with what is needed to count them, see count_articles(). `matches`: the
# matches to agreements that make an article eligible, `only`: the articles to count. They are
# picked before the joins, which saves memory
read_articles <- function(matches, only = NULL, in_years = years) {
  articles <- release_articles(in_years) |>
    select(
      doi,
      issn_l,
      pub_year,
      cc_license,
      oa_status,
      is_in_crossref,
      all_of(metadata_columns)
    )
  if (!is.null(only)) {
    articles <- semi_join(articles, only, by = "doi")
  }
  articles |>
    inner_join(journal_publishers, by = "issn_l") |>
    inner_join(
      jn_tbl(src, "journal_year") |> distinct(issn_l, pub_year, oa_model),
      by = c("issn_l", "pub_year")
    ) |>
    left_join(matches |> distinct(doi) |> mutate(listed = 1L), by = "doi") |>
    mutate(
      listed = coalesce(listed, 0L),
      hybrid = if_else(oa_model == "hybrid", 1L, 0L),
      cc = if_else(is.na(cc_license), 0L, 1L),
      green = if_else(oa_status == "green", 1L, 0L, missing = 0L)
    )
}
