# Tables for the whole site: open access, licences and open metadata by year, publisher and
# country.

# ---- Open access ------------------------------------------------------------------
# Publishers left out of the scope, named on the page Methods
publisher_scope |>
  filter(hybrid_share < hybrid_min) |>
  arrange(publisher) |>
  mutate(hybrid_share = round(hybrid_share, 4)) |>
  write_table("publishers-left-out")

jn_oa(src, by = c("pub_year", "oa_model")) |>
  filter(pub_year %in% years) |>
  collect() |>
  split_articles(count_eligible("pub_year"), by = "pub_year") |>
  write_table("open-access-by-year")

oa_by_publisher <- jn_oa(src, by = c("pub_year", "publisher", "oa_model")) |>
  filter(pub_year %in% years) |>
  collect()
oa_by_publisher |>
  split_articles(
    count_eligible(c("publisher", "pub_year")),
    by = c("publisher", "pub_year")
  ) |>
  write_table("open-access-by-publisher")

# Countries: the first author's country, for eligible articles that of the participating
# institution, which is the same
eligible_by_country <- matched |>
  distinct(doi, pub_year, publisher, oa_model, is_oa) |>
  inner_join(eligible_countries, by = "doi") |>
  count(publisher, country_code, pub_year, oa_model, is_oa) |>
  collect() |>
  summarise(
    .by = c(publisher, country_code, pub_year),
    fully_open_eligible = sum(n[oa_model == "full_oa"]),
    hybrid_open_eligible = sum(n[oa_model == "hybrid" & is_oa]),
    hybrid_closed_eligible = sum(n[oa_model == "hybrid" & !is_oa])
  )

jn_oa(src, by = c("pub_year", "country_code", "oa_model")) |>
  filter(pub_year %in% years, !is.na(country_code)) |>
  collect() |>
  split_articles(
    eligible_by_country |>
      summarise(.by = c(country_code, pub_year), across(ends_with("_eligible"), sum)),
    by = c("country_code", "pub_year")
  ) |>
  mutate(country = country_name(country_code), .after = country_code) |>
  write_table("open-access-by-country")

# ---- Licences of open access articles, see licences() -----------------------------
licences_by_publisher <- jn_licenses(src, by = c("pub_year", "publisher", "oa_model")) |>
  filter(pub_year %in% years) |>
  open_only() |>
  collect()
write_table(licences(licences_by_publisher, "pub_year"), "licences-by-year")
write_table(licences(licences_by_publisher, c("publisher", "pub_year")), "licences-by-publisher")

jn_licenses(src, by = c("pub_year", "country_code", "oa_model")) |>
  filter(pub_year %in% years, !is.na(country_code)) |>
  open_only() |>
  collect() |>
  licences(c("country_code", "pub_year")) |>
  mutate(country = country_name(country_code), .after = country_code) |>
  arrange(country_code, pub_year, journal_type) |>
  write_table("licences-by-country")

# Open access in hybrid journals by CC licence in Crossref and by status hybrid in OpenAlex
release_articles() |>
  select(doi, issn_l, pub_year, cc_license, oa_status) |>
  inner_join(journal_publishers, by = "issn_l") |>
  semi_join(
    jn_tbl(src, "journal_year") |>
      filter(oa_model == "hybrid") |>
      distinct(issn_l, pub_year),
    by = c("issn_l", "pub_year")
  ) |>
  compare_licence_sources(c("publisher", "pub_year")) |>
  write_table("licences-crossref-openalex")

# ---- Open metadata in Crossref ----------------------------------------------------
# Articles with a CC licence, and how many of them have each kind of information
cc_licensed <- release_articles() |>
  filter(!is.na(cc_license)) |>
  select(doi, issn_l, pub_year, all_of(metadata_columns)) |>
  inner_join(journal_publishers, by = "issn_l")

count_metadata <- function(d, by) {
  d |>
    group_by(across(all_of(by))) |>
    summarise(
      cc_licensed = n(),
      across(starts_with("with_"), ~ sum(as.integer(.x), na.rm = TRUE)),
      .groups = "drop"
    ) |>
    collect() |>
    mutate(across(where(is.numeric), as.integer))
}

# All publishers and years with articles, also without CC-licensed ones
oa_by_publisher |>
  filter(articles > 0) |>
  distinct(publisher, pub_year) |>
  left_join(
    count_metadata(cc_licensed, c("publisher", "pub_year")),
    by = c("publisher", "pub_year")
  ) |>
  mutate(across(where(is.numeric), ~ as.integer(coalesce(.x, 0)))) |>
  arrange(publisher, pub_year) |>
  write_table("metadata-by-publisher")

# By country of the first author. Year by year, because the first authors of all years need
# 6 GB of memory
metadata_by_country <- years |>
  map(\(year) {
    first_author_countries <- jn_tbl(src, "article_first_authors") |>
      filter(pub_year == !!year, !is.na(country_code)) |>
      distinct(doi, country_code)
    cc_licensed |>
      filter(pub_year == !!year) |>
      inner_join(first_author_countries, by = "doi") |>
      count_metadata(c("publisher", "country_code", "pub_year"))
  }) |>
  bind_rows()
metadata_by_country |>
  summarise(.by = c(country_code, pub_year), across(cc_licensed:with_abstract, sum)) |>
  arrange(country_code, pub_year) |>
  mutate(country = country_name(country_code), .after = country_code) |>
  write_table("metadata-by-country")

# All articles in Crossref, open access and subscription
jn_metadata(src, by = "pub_year") |>
  filter(pub_year %in% years) |>
  collect() |>
  select(
    pub_year,
    articles_in_crossref,
    with_affiliation = articles_with_affiliation,
    with_orcid = articles_with_orcid,
    with_funder = articles_with_funder,
    with_abstract = articles_with_abstract
  ) |>
  arrange(pub_year) |>
  write_table("metadata-by-year")
