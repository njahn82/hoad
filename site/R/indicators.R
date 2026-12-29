# The indicators of the dashboard, each defined and calculated here only. figures.R counts
# with these functions, the pages take their shares and the texts of "Methods" from here,
# and check-totals.R stops the build if the same number differs between two tables.
# The data viewer has its own copy in assets/viewer-sql.js, compared by check-viewer.mjs.
# Needs settings.R and the tidyverse loaded.

# `name` as on the pages, `text`: how it is counted and why, as running text for "Methods"
indicators <- list(
  open = list(name = "Open access",
    text = "An article can be open access from the publisher in two ways. It appeared in a fully open access journal, where every article is open access. Or it appeared in a hybrid journal and has a Creative Commons licence in Crossref. We use Crossref because publishers deposit the licences there themselves."),
  closed = list(name = "Subscription",
    text = "All other articles in hybrid journals count as subscription. If OpenAlex knows a free copy in a repository, we show them as \"repository only\"."),
  eligible = list(name = "Eligible (est.)",
    text = c("We do not know which articles an agreement paid for, so we estimate which ones were eligible. Take an article from 2025 in an Elsevier journal, with a first author at the University of Göttingen. If the journal and the university are on the lists of the DEAL agreement with Elsevier, we count the article as eligible, because it was published during the term of the agreement.",
      "Eligible articles can also be subscription articles, for example because an agreement covers only a certain number of articles. The lists do not say when a journal or an institution joined, so we use them for the whole term. We look at first authors because corresponding authors are often missing in OpenAlex. Journals count under their current publisher, also for years when they were in another publisher's agreement.")),
  licence = list(name = "Licences",
    text = "The CC BY share is a share of all open access articles. This includes articles in fully open access journals that have no licence in Crossref."),
  metadata = list(name = "Open metadata",
    text = "For open metadata, we look at articles with a Creative Commons licence. An article counts if its Crossref record has the information for at least one author or funder."))

# ---- Open access and agreements: six parts of all articles ------------------------
part_names <- c("hybrid_open_eligible", "hybrid_open_not_eligible", "fully_open_eligible",
  "fully_open_not_eligible", "hybrid_closed_eligible", "hybrid_closed_not_eligible")
# Publisher-provided OA, from the six parts or, for the articles of one agreement, from three
add_share_open <- function(d) mutate(d, share_open = round(rowSums(pick(any_of(part_names[1:4]))) / articles, 4))

# Eligible articles. An article in several agreements counts once per group
covered <- function(by, d = matched) d |>
  distinct(across(all_of(c("doi", by, "oa_model", "is_oa")))) |>
  group_by(across(all_of(by))) |>
  summarise(full_agr = sum(if_else(oa_model == "full_oa", 1L, 0L), na.rm = TRUE),
            agr = sum(if_else(oa_model == "hybrid" & is_oa, 1L, 0L), na.rm = TRUE),
            cov = sum(if_else(oa_model == "hybrid" & !is_oa, 1L, 0L), na.rm = TRUE), .groups = "drop") |>
  collect() |> mutate(across(c(full_agr, agr, cov), as.integer))

# From the aggregates of the release. The totals and the agreement matches are counted
# separately and must fit: every eligible article is one of the articles of its group
parts <- function(counts, cover, by) counts |>
  summarise(.by = all_of(by), full = sum(articles[oa_model == "full_oa"]), open = sum(articles_oa[oa_model == "hybrid"]),
            closed = sum(articles[oa_model == "hybrid"]) - open) |>
  left_join(cover, by = by) |>
  mutate(across(c(full_agr, agr, cov), ~ coalesce(.x, 0L))) |>
  (\(d) { stopifnot(d$agr <= d$open, d$cov <= d$closed, d$full_agr <= d$full); d })() |>
  transmute(across(all_of(by)), hybrid_open_eligible = agr, hybrid_open_not_eligible = open - agr,
            fully_open_eligible = full_agr, fully_open_not_eligible = full - full_agr,
            hybrid_closed_eligible = cov, hybrid_closed_not_eligible = closed - cov,
            articles = full + open + closed) |>
  add_share_open() |> arrange(across(all_of(by)))

# Article by article, from one_by_one() in figures.R
six <- function(d, by) d |> group_by(across(all_of(by))) |>
  summarise(hybrid_open_eligible = sum(hybrid * cc * listed), hybrid_open_not_eligible = sum(hybrid * cc * (1L - listed)),
            fully_open_eligible = sum((1L - hybrid) * listed), fully_open_not_eligible = sum((1L - hybrid) * (1L - listed)),
            hybrid_closed_eligible = sum(hybrid * (1L - cc) * listed),
            hybrid_closed_not_eligible = sum(hybrid * (1L - cc) * (1L - listed)),
            articles = n(), repository_only = sum(hybrid * (1L - cc) * green), .groups = "drop") |>
  collect() |> mutate(across(!any_of(c("publisher", "issn_l", "ror", "id", "part")), as.integer)) |> add_share_open()

# The articles of one agreement, all of them eligible. `d`: grouped, with access and oa_status
three_parts <- function(d) summarise(d, articles = n(),
  hybrid_open_eligible = sum(access == "hybrid open access"), fully_open_eligible = sum(access == "fully open access"),
  hybrid_closed_eligible = sum(access == "subscription"),
  repository_only = sum(access == "subscription" & oa_status %in% "green"), .groups = "drop") |>
  add_share_open() |> relocate(share_open, .before = repository_only)

# ---- Licences: parts of all open access articles ----------------------------------
# In fully open access journals every article is open access, also without a licence in
# Crossref: `no_licence`. In hybrid journals it is the licence that makes it open access
lic_cols <- c(`CC BY` = "cc_by", `CC BY-SA` = "cc_by_sa", `CC BY-ND` = "cc_by_nd", `CC BY-NC` = "cc_by_nc",
  `CC BY-NC-SA` = "cc_by_nc_sa", `CC BY-NC-ND` = "cc_by_nc_nd", none = "no_licence")
open_only <- function(d) d |> filter(!is.na(oa_model), !is.na(cc_license) | oa_model == "full_oa")
# `d`: articles by oa_model, cc_license and `by`, from open_only()
licences <- function(d, by) {
  d <- mutate(d, cc_license = coalesce(cc_license, "none"))
  stopifnot(all(d$cc_license %in% names(lic_cols)), !any(d$cc_license == "none" & d$oa_model == "hybrid"))
  d |> summarise(.by = all_of(c(by, "oa_model", "cc_license")), n = sum(articles)) |>
    mutate(cc_license = factor(lic_cols[cc_license], lic_cols)) |>
    pivot_wider(names_from = cc_license, values_from = n, values_fill = 0, names_sort = TRUE,
      names_expand = TRUE) |>  # all licences, also those with no article
    mutate(cc_licensed = rowSums(pick(all_of(setdiff(unname(lic_cols), "no_licence")))),
      open_access = cc_licensed + no_licence, share_cc_by = round(cc_by / open_access, 4)) |>
    filter(open_access > 0) |>
    rename(journal_type = oa_model) |> mutate(journal_type = recode(journal_type, full_oa = "fully open")) |>
    arrange(across(any_of(c("publisher", "pub_year", "journal_type"))))
}
# CC BY share of a table from licences(), all rows together
cc_by_share <- function(d) sum(d$cc_by) / sum(d$open_access)

# ---- Crossref and OpenAlex: licence gaps in hybrid journals --------------------------
# As in hoaddash ("License metadata gaps", hoaddata: inst/sql/cc_upw_cr.sql): two shares of all
# articles in hybrid journals. Crossref: with a CC licence for the version of record. OpenAlex:
# with the status "hybrid", an open licence at the publisher. The difference shows gaps in
# either source. Not for fully open access journals, where OpenAlex has the status gold or
# diamond with or without a licence
two_sources <- function(d, by) d |>
  mutate(cr = if_else(is.na(cc_license), 0L, 1L), ox = if_else(oa_status == "hybrid", 1L, 0L, missing = 0L)) |>
  group_by(across(all_of(by))) |> summarise(articles = n(), open_crossref = sum(cr), open_openalex = sum(ox), .groups = "drop") |>
  collect() |> mutate(across(where(is.numeric), as.integer)) |> arrange(across(all_of(by)))
