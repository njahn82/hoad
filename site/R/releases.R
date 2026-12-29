# The page "Changes": the newest data release next to the one before. Reads the key
# figures that release.R keeps in data/releases/. Needs setup.R.

release_table <- function(release, name) {
  read_csv(
    file.path("data", "releases", release, paste0(name, ".csv")),
    na = "",
    show_col_types = FALSE
  )
}

# One sentence per line, written by hand; a release without changes in method has none
release_notes <- function(release) {
  file <- file.path("data", "releases", release, "notes.md")
  if (file.exists(file)) read_lines(file, skip_empty_rows = TRUE)
}

with_sign <- function(x, format = comma) {
  paste0(if_else(x > 0, "+", if_else(x < 0, "\u2212", "")), format(abs(x)))
}

points <- function(before, now) with_sign(round(100 * now) - round(100 * before)) # of the rounded shares, as shown

# Articles and open access share in both releases. `by`: the columns of a row
compare_articles <- function(before, now, by) {
  counts <- \(d) {
    summarise(
      d,
      .by = all_of(by),
      articles = sum(articles),
      share = sum(open_access) / sum(articles)
    )
  }
  full_join(counts(before), counts(now), by = by, suffix = c("_before", "_now"))
}

# Agreements that are new, gone or have another term, one row each
compare_agreements <- function(before, now) {
  term <- \(start, end) if_else(is.na(start), "", paste(month_year(start), "to", month_year(end)))
  homes <- figure_data("agreement-countries") # where the release has no country
  full_join(before, now, by = "agreement_id", suffix = c("_before", "_now")) |>
    mutate(
      change = case_when(
        is.na(publisher_before) ~ "New",
        is.na(publisher_now) ~ "No longer listed",
        start_date_before != start_date_now | end_date_before != end_date_now ~ "Another term"
      ),
      publisher = coalesce(publisher_now, publisher_before),
      country = country_name(coalesce(
        country_now,
        country_before,
        homes$country_code[match(agreement_id, homes$agreement_id)]
      )),
      before = term(start_date_before, end_date_before),
      now = term(start_date_now, end_date_now)
    ) |>
    filter(!is.na(change)) |>
    select(agreement_id, publisher, country, change, before, now) |>
    arrange(change, publisher, agreement_id)
}

# A plain table: `d` with ready texts, numbers are the columns named in `num`
plain_table <- function(d, label, num = setdiff(names(d), names(d)[1])) {
  cell <- \(tag, column, ...) tag(class = if (column %in% num) "num", ...)
  div(
    class = "oa-jscroll",
    tags$table(
      class = "oa-jt oa-myears",
      `aria-label` = label,
      tags$thead(tags$tr(lapply(names(d), \(column) cell(tags$th, column, scope = "col", column)))),
      tags$tbody(lapply(seq_len(nrow(d)), \(i) {
        tags$tr(
          tags$th(scope = "row", d[[1]][i]),
          lapply(names(d)[-1], \(column) cell(tags$td, column, d[[column]][i]))
        )
      }))
    )
  )
}
