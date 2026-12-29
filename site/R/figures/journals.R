# Tables by journal, and the packed files of the page Journals.

journal_and_year <- c("issn_l", "pub_year")
oa_by_journal <- jn_oa(src, by = c(journal_and_year, "oa_model")) |>
  filter(pub_year %in% years, articles > 0) |>
  collect()
stopifnot(!anyNA(oa_by_journal$oa_model), !anyDuplicated(oa_by_journal[journal_and_year]))

journal_titles <- jn_tbl(src, "journals") |>
  distinct(issn_l, title, publisher) |>
  filter(publisher %in% in_scope) |>
  collect() |>
  mutate(title = coalesce(str_replace_all(str_squish(title), fixed("&amp;"), "&"), issn_l))

other_issns <- jn_tbl(src, "journal_issns") |>
  collect() |>
  filter(issn != issn_l) |>
  summarise(.by = issn_l, issns = paste(sort(issn), collapse = " "))

# Journals that changed from hybrid to fully open access in the years covered, and since when.
# Only marked: in the years before, their articles count as in any hybrid journal
changed_journals <- oa_by_journal |>
  arrange(issn_l, pub_year) |>
  mutate(
    .by = issn_l,
    was_hybrid = cumsum(oa_model == "hybrid") > 0,
    stays_open = rev(cumall(rev(oa_model == "full_oa")))
  ) |>
  filter(was_hybrid, stays_open) |>
  summarise(.by = issn_l, fully_open_since = as.integer(min(pub_year)))

# ---- Open access by journal -------------------------------------------------------
# `repository_only`: subscription articles whose only free copy is in a repository (OpenAlex:
# green). They stay in subscription and are not part of share_open
repository_only <- release_articles() |>
  filter(is.na(cc_license), oa_status == "green") |>
  count(issn_l, pub_year, name = "repository_only") |>
  collect()

journals <- oa_by_journal |>
  split_articles(count_eligible(journal_and_year), by = journal_and_year) |>
  left_join(
    select(oa_by_journal, all_of(journal_and_year), journal_type = oa_model),
    by = journal_and_year
  ) |>
  left_join(repository_only, by = journal_and_year) |>
  inner_join(journal_titles, by = "issn_l") |>
  mutate(
    repository_only = if_else(journal_type == "hybrid", coalesce(repository_only, 0L), 0L),
    journal_type = recode(journal_type, full_oa = "fully open"),
    across(c(pub_year, hybrid_open_eligible:articles, repository_only), as.integer)
  ) |>
  left_join(changed_journals, by = "issn_l") |>
  select(
    title,
    issn_l,
    publisher,
    pub_year,
    journal_type,
    hybrid_open_eligible:articles,
    share_open,
    repository_only,
    fully_open_since
  ) |>
  arrange(issn_l, pub_year)
stopifnot(
  nrow(journals) == nrow(oa_by_journal),
  journals$repository_only <= journals$hybrid_closed_eligible + journals$hybrid_closed_not_eligible
)
write_large_table(journals, "open-access-by-journal")

# Open metadata by journal, for the publisher pages: a publisher can act on its journals
metadata_by_journal <- cc_licensed |>
  filter(publisher %in% !!publisher_pages$publisher) |>
  count_metadata(journal_and_year) |>
  inner_join(journal_titles, by = "issn_l") |>
  select(title, issn_l, publisher, pub_year, cc_licensed:with_abstract) |>
  arrange(issn_l, pub_year)
write_large_table(metadata_by_journal, "metadata-by-journal")

# ---- Packed for the pages ---------------------------------------------------------
# The columns of a journal in a packed file. `rows`: id and v, one string per journal, see
# join_years()
journal_columns <- function(rows) {
  rows <- rows |>
    inner_join(journal_titles, by = c(id = "issn_l")) |>
    left_join(rename(other_issns, id = issn_l), by = "id")
  publishers <- sort(unique(rows$publisher))
  since <- changed_journals$fully_open_since[match(rows$id, changed_journals$issn_l)]
  list(
    years = years,
    pubs = publishers,
    t = rows$title,
    i = rows$id,
    o = coalesce(rows$issns, ""),
    p = match(rows$publisher, publishers) - 1L,
    since = coalesce(since, 0L), # 0: did not change
    v = rows$v
  )
}

# The page Journals has more detail. Fully open: "f" and the articles. Hybrid: articles, open
# access, eligible open access, eligible subscription, repository only
all_journals <- journals |>
  transmute(
    id = issn_l,
    pub_year,
    v = if_else(
      journal_type == "hybrid",
      paste(
        articles,
        hybrid_open_eligible + hybrid_open_not_eligible,
        hybrid_open_eligible,
        hybrid_closed_eligible,
        repository_only,
        sep = ","
      ),
      paste0("f", articles, ",", fully_open_eligible)
    )
  ) |>
  join_years() |>
  journal_columns()
write_packed(all_journals, "journals")

# Per agreement, year and journal: articles by first authors at participating institutions, and
# how many are open access. Loaded when the reader picks an agreement. `journal` and
# `publisher`: positions in the file above, counted from 0
agreement_journal_counts <- jn_tbl(src, "agreement_journal_year") |>
  filter(author_role == "first", work_type %in% c("article", "review"), pub_year %in% !!years) |>
  group_by(agreement_id, issn_l, pub_year) |>
  summarise(articles = sum(articles), articles_oa = sum(articles_oa), .groups = "drop") |>
  collect() |>
  mutate(journal = match(issn_l, all_journals$i) - 1L) |>
  filter(!is.na(journal), articles > 0) |>
  mutate(publisher = all_journals$p[journal + 1])

agreement_years <- agreement_journal_counts |>
  arrange(agreement_id, pub_year, journal) |>
  summarise(
    .by = c(agreement_id, pub_year),
    v = paste(journal, articles, articles_oa, sep = ",", collapse = ";")
  ) |>
  complete(agreement_id, pub_year = years, fill = list(v = "")) |>
  arrange(agreement_id, pub_year) |>
  summarise(.by = agreement_id, v = list(v)) |>
  left_join(
    agreement_journal_counts |>
      summarise(.by = agreement_id, publishers = list(sort(unique(publisher)))),
    by = "agreement_id"
  ) |>
  left_join(
    jn_tbl(src, "agreements") |> distinct(agreement_id, agreement_name) |> collect(),
    by = "agreement_id"
  ) |>
  arrange(agreement_name, desc(agreement_id))
write_packed(
  list(
    id = agreement_years$agreement_id,
    name = agreement_years$agreement_name,
    p = agreement_years$publishers,
    v = agreement_years$v
  ),
  "journals-agreements"
)
