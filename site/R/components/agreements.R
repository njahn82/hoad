# Agreements: introduction of a page and the tables of agreements.

# The first lines of an agreement page, in whole sentences. `run`: its agreements, one of
# them "current", `by_year`: their eligible articles
agreement_intro <- function(run, by_year, who, pub) {
  now <- filter(run, relation == "current"); of_now <- filter(by_year, agreement_id == now$agreement_id)
  stopifnot(nrow(now) == 1, nrow(of_now) > 0)
  many <- \(n, what) paste(comma(n), if (n == 1) what else paste0(what, "s"))
  full <- \(d) paste(month.name[as.integer(format(d, "%m"))], format(d, "%Y"))
  # "2025", "2024 and 2025", "2024 to 2028", with months unless it is whole years
  term <- \(a, z) {
    y <- as.integer(format(c(a, z), "%Y"))
    if (format(a, "%m-%d") != "01-01" || format(z, "%m-%d") != "12-31") paste(full(a), "to",
      full(z)) else if (y[1] == y[2]) y[1] else paste(y[1], if (y[2] - y[1] == 1) "and" else "to", y[2])
  }
  when <- \(r) { x <- term(r$start_date, r$end_date); paste(if (str_detect(x, "^\\d")) "for" else "from", x) }
  run <- arrange(run, start_date); ended <- now$end_date <= as.Date(release); one <- nrow(run) == 1
  each <- map_chr(seq_len(nrow(run)), \(i) sprintf("%s (%s)", registry_link(run$agreement_id[i]),
    term(run$start_date[i], run$end_date[i])))
  paste0("This dashboard presents ",
    if (str_detect(who, "Library$|Libraries$|Consortium$|Konsortium$")) "the ", who,
    if (str_detect(who, "s$")) "\u2019 " else "\u2019s ", if (one) "agreement" else "agreements", " with ",
    if (str_detect(pub, "^(American|Association|Royal) ")) "the ", pub,
    if (one) paste0(", ", each) else paste0(" over time, starting with ", each[1], ", followed by ",
      knitr::combine_words(each[-1], oxford_comma = FALSE)), ". ",
    if (one) "It" else if (ended) paste("The agreement", when(now)) else "The current agreement", " lists ",
    many(now$institutions, "institution"), " and ", many(now$journals, "journal"), ". ",
    if (ended) "An" else "So far, an", " estimated ", many(sum(of_now$articles), "article"),
    if (ended) " were" else " have been", " eligible, and ",
    pct(1 - sum(of_now$hybrid_closed_eligible) / sum(of_now$articles)), " of them are open access.")
}

# Agreements of a country, one row per publisher and consortium with the latest
# record; a click opens all its records. `d`: figures/<CC>/agreements.csv, `until`:
# end of the year of the data release
# "Tohoku University and 9 others" for an agreement that names all its institutions
short_list <- function(x) { all <- str_split_1(x, " *, +")
  if (length(all) > 3) span(title = x, sprintf("%s and %d others", all[1], length(all) - 1)) else x }
month_year <- function(x) paste0(month.abb[as.integer(format(x, "%m"))], "\u00a0", format(x, "%Y"))
# `dates` is FALSE if only the year in the agreement ID is known
with_dates <- function(d) if (is.null(d$dates)) mutate(d, dates = TRUE) else d
agreement_rows <- function(d, until, by = "publisher") with_dates(d) |>
  filter(end_date >= as.Date(paste0(y0, "-01-01"))) |> arrange(end_date, start_date) |>
  summarise(.by = all_of(c(by, "consortium")), start = last(start_date), end = last(end_date), known = last(dates),
            # all eligible articles, open access or not: caps can leave some of them subscription
            open = sum(open_access, na.rm = TRUE), articles = if (all(is.na(articles))) NA else sum(articles, na.rm = TRUE)) |>
  mutate(key = paste(.data[[by]], consortium, sep = " | "), later = if_else(end <= until, "no later record", ""),
         share = open / articles) |>
  # the table sorts by end date, latest first, and turns the order of equal dates around
  arrange(desc(end), !is.na(articles), articles)
# On a publisher page (`by` = "country") one row per country and consortium. "No later
# record" stands only where a registry-<CC>.csv says so, not on publisher pages
# An agreement ID leads to its entry in the OA Forward Registry (formerly ESAC). `known`:
# FALSE if the registry data of the release do not have it
registry_url <- "https://oaforward.org/community-resources/agreement-registry/"
registry_link <- function(id, known = TRUE) if (known) a(href = paste0(registry_url, id, "/"),
  title = "Entry in the OA Forward Registry", id) else id
# "Wiley agreements in Japan": publisher and country, as the page is not about the consortium
# `region`: from agreement-pages.csv, where an agreement covers only a part of the country
agreement_title <- function(publisher, country_code, n, region = NA) sprintf("%s agreement%s in %s",
  publisher, if_else(n > 1, "s", ""), coalesce(region, the_country(country_code)))
# The page that has one of these agreements, if any
agreement_page <- function(ids) agreement_pages$page[map_lgl(str_split(agreement_pages$agreements,
  fixed("|")), \(x) any(x %in% ids))]
agreement_table <- function(d, until, by = "publisher") {
  checked <- by == "publisher" && is.null(d$dates)  # dates from a registry-<CC>.csv
  d <- with_dates(d)
  rows <- agreement_rows(d, until, by) |> transmute(key, first = .data[[by]], consortium,
    start = if_else(known, format(start), format(start, "%Y")), end = if_else(known, format(end), NA), later, articles, share)
  if (!checked) rows$later <- NULL
  recs <- d |> mutate(key = paste(.data[[by]], consortium, sep = " | ")) |> filter(key %in% rows$key) |>
    arrange(desc(end_date), desc(start_date)) |>
    mutate(year = pmax(as.integer(format(start_date, "%Y")), pmin(as.integer(format(end_date, "%Y")), y1)))
  data <- json_data("agr-data", list(root = site_root, registry = registry_url, years = c(y0, y2),
    keys = lapply(split(recs, recs$key), \(r) unname(Map(
    \(id, known, s, e, lists, i, a, o, y) list(id = id, known = known, s = s, e = e, lists = lists, i = i, a = a, o = o, y = y),
    r$agreement_id, r$dates, if_else(r$dates, month_year(r$start_date), format(r$start_date, "%Y")),
    if_else(r$dates, month_year(r$end_date), "not known"), r$lists, coalesce(r$institutions, 0),
    coalesce(r$articles, 0), coalesce(r$open_access, 0), r$year)))))
  when <- reactable::JS("(c) => oaTables.month(c.value)")
  col <- \(title, w, ...) reactable::colDef(name = title, align = "right", width = w, searchable = FALSE,
    ...)  # not `name`: `na` would match it
  tagList(data, oa_reactable(rows, sort = "end", searchable = TRUE, elementId = "agr-table",
    language = reactable::reactableLang(searchPlaceholder = "Search agreements", pageSizeOptions = "Show {rows}"),
    showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
    details = reactable::colDef(width = 30, class = "oa-open-row", html = TRUE,
      details = reactable::JS("(r) => oaTables.agreements(r.values.key)")), onClick = "expand",
        rowStyle = list(cursor = "pointer"),
    columns = compact(list(
      key = reactable::colDef(show = FALSE, searchable = FALSE),
      first = reactable::colDef(name = str_to_title(by), minWidth = if (by == "country") 130 else 190),
      consortium = reactable::colDef(name = "Consortium or institution", minWidth = 250, cell = \(value, i) {
        page <- agreement_page(d$agreement_id[paste(d[[by]], d$consortium, sep = " | ") == rows$key[i]])
        tagList(short_list(value), if (length(page)) a(class = "oa-who-link oa-own oa-agr-page",
          href = paste0(site_root, "agreements/", page, "/"), "Agreement page"))
      }),
      start = col("Starts", 84, cell = when), end = col("Ends", 84, cell = when),
      later = if (checked) reactable::colDef(name = "", width = 128, searchable = FALSE, sortable = FALSE, class = "oa-later"),
      articles = col(sprintf("Eligible (est.), %d to %d", y0, y2), 200,
        format = reactable::colFormat(separators = TRUE, locales = "en-US"), na = "–"),
      share = col("Open access", 104, style = list(fontWeight = 600),
        format = reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US"), na = "–")))))
}

agreement_data <- function(page, name) figure_data(file.path("agreements", page, name))

# Agreements with a page, one row per consortium and publisher. `d`: agreement_pages with
# the columns run (agreements.csv of the page) and by_year (its articles-by-year)
pages_table <- function(d) {
  zero <- list(articles = 0, hybrid_closed_eligible = 0, hybrid_open_eligible = 0, fully_open_eligible = 0, repository_only = 0)
  all <- lapply(d$by_year, \(x) x |> complete(pub_year = years, fill = zero) |> arrange(pub_year))
  last <- bind_rows(all) |> filter(pub_year == y1)
  now <- d$run |> map(\(r) filter(r, relation == "current")) |> bind_rows()
  term <- \(r) div(class = "oa-period", registry_link(r$agreement_id),
    span(class = "oa-also", paste(month_year(r$start_date), "to", month_year(r$end_date))))
  rows <- transmute(d, page, publisher, country = if_else(is.na(region), country_name(country_code),
    paste0(region, ", ", country_name(country_code))), consortium,
      agreements = map_chr(run, \(r) paste(r$agreement_id[r$relation != "other"], collapse = " ")),
    institutions = now$institutions, journals = now$journals, articles = last$articles, oa = last$share_open,
    hybrid = last$hybrid_open_eligible / articles,
    full = last$fully_open_eligible / articles, repository = last$repository_only / articles,
    trend = 0)  # trend: drawn by tables.js
  n <- reactable::colFormat(separators = TRUE, locales = "en-US")
  p <- reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US")
  col <- \(title, w, format = p, ...) reactable::colDef(name = title, align = "right", width = w,
    searchable = FALSE, format = format, ...)
  tagList(
    json_data("who-data", list(years = years, col = as.list(type_col),
      lab = list(closed = "Subscription", open = "Hybrid open access", full_oa = "Fully open access"),
      keys = setNames(Map(\(x, name) list(name = name,
        v = unname(as.matrix(select(x, articles, hybrid_closed_eligible, hybrid_open_eligible,
          fully_open_eligible)))), all, paste0(d$publisher, ", ", coalesce(d$region, country_name(d$country_code)))), d$page))),
    oa_reactable(rows, elementId = "agreement-pages", sort = "articles", searchable = TRUE,
      language = reactable::reactableLang(searchPlaceholder = "Search agreements", pageSizeOptions = "Show {rows}"),
      showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
      columns = list(
        page = reactable::colDef(show = FALSE, searchable = FALSE), country = reactable::colDef(show = FALSE, searchable = TRUE),
        publisher = reactable::colDef(name = "Publisher", minWidth = 120, cell = \(value, i) tagList(
          a(class = "oa-who-link oa-own", href = paste0(site_root, "agreements/", rows$page[i], "/"),
            title = paste("Page on", agreement_title(value, d$country_code[i], 2, d$region[i])), value),
              span(class = "oa-also", rows$country[i]))),
        consortium = reactable::colDef(name = "Consortium", minWidth = 110),
        agreements = reactable::colDef(name = "Agreements", minWidth = 152,
          cell = \(value, i) { run <- filter(d$run[[i]], relation != "other"); lapply(seq_len(nrow(run)), \(k) term(run[k, ])) }),
        institutions = col("Institutions listed", 92, n), journals = col("Journals listed", 76, n),
        articles = col(paste("Eligible (est.),", y1), 100, n),
        oa = col("Open access", 72, style = list(fontWeight = 600)), hybrid = col("Hybrid", 66),
        full = col("Fully open access", 78),
        repository = col("Repository only", 88, class = "oa-est", headerClass = "oa-est"),
        trend = reactable::colDef(name = "Trend", html = TRUE, align = "left", width = 134,
          class = "oa-jmini", sortable = FALSE, searchable = FALSE,
          cell = reactable::JS("(c) => oaTables.whoTrend(c.row.page)")))))
}
