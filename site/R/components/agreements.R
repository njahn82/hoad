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

# Agreements of a country, one row per publisher and consortium with the latest record; a click
# opens all its records. First those that run at the time of the release, the next to end at the
# top, then those without dates, then those that have ended. `d`: figures/<CC>/agreements.csv,
# `until`: end of the year of the release
# "Tohoku University and 9 others" for an agreement that names all its institutions
short_list <- function(x) { all <- str_split_1(x, " *, +")
  if (length(all) > 3) span(title = x, sprintf("%s and %d others", all[1], length(all) - 1)) else x }
month_year <- function(x) paste0(month.abb[as.integer(format(x, "%m"))], "\u00a0", format(x, "%Y"))
# `dates` is FALSE if only the year in the agreement ID is known
with_dates <- function(d) if (is.null(d$dates)) mutate(d, dates = TRUE) else d
# `key`: publisher or country and consortium. If a consortium has two pages with a publisher, each has
# a row of its own, with the name used on the page if these differ (Jisc and SHEDL)
with_key <- function(d, by) d |> mutate(on = map_int(agreement_id, \(id) match(TRUE, agreement_pages$page %in% agreement_page(id)))) |>
  mutate(.by = all_of(c(by, "consortium")), on = coalesce(on, first(na.omit(on))), several = n_distinct(on) > 1,
    consortium = if_else(several & n_distinct(agreement_pages$consortium[on]) > 1, agreement_pages$consortium[on], consortium)) |>
  mutate(key = paste(.data[[by]], consortium, sep = " | "), key = if_else(several, paste(key, on, sep = " | "), key)) |>
  select(!c(on, several))
agreement_rows <- function(d, until, by = "publisher") with_key(with_dates(d), by) |>
  filter(end_date >= as.Date(paste0(y0, "-01-01"))) |> arrange(end_date, start_date) |>
  summarise(.by = all_of(c("key", by, "consortium")), start = last(start_date), end = last(end_date), known = last(dates),
            ids = paste(agreement_id, collapse = " "),
            # all eligible articles, open access or not: caps can leave some of them subscription
            open = sum(open_access, na.rm = TRUE), articles = if (all(is.na(articles))) NA else sum(articles, na.rm = TRUE)) |>
  mutate(later = if_else(end <= until, "no later record", ""),
         share = open / articles, runs = known & end >= as.Date(release)) |>
  arrange(desc(runs), known, if_else(runs, as.integer(end), -as.integer(end)), desc(articles))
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
  rows <- agreement_rows(d, until, by) |> transmute(key, ids, first = .data[[by]], consortium,
    start = if_else(known, format(start), format(start, "%Y")), end = if_else(known, format(end), NA), later, articles, share)
  if (!checked) rows$later <- NULL
  recs <- with_key(d, by) |> filter(key %in% rows$key) |>
    arrange(desc(end_date), desc(start_date)) |>
    mutate(year = pmax(as.integer(format(start_date, "%Y")), pmin(as.integer(format(end_date, "%Y")), y1)))
  data <- json_data("agr-data", list(root = site_root, registry = registry_url, years = c(y0, y2),
    keys = lapply(split(recs, recs$key), \(r) unname(Map(
    \(id, known, s, e, lists, i, a, o, y) list(id = id, known = known, s = s, e = e, lists = lists, i = i, a = a, o = o, y = y),
    r$agreement_id, r$dates, if_else(r$dates, month_year(r$start_date), format(r$start_date, "%Y")),
    if_else(r$dates, month_year(r$end_date), "not known"), r$lists, coalesce(r$institutions, 0),
    coalesce(r$articles, 0), coalesce(r$open_access, 0), r$year)))))
  when <- reactable::JS("(c) => oaTables.month(c.value)")
  col <- \(title, w, searchable = FALSE, ...) reactable::colDef(name = title, align = "right",
    width = w, searchable = searchable, ...)  # not `name`: `na` would match it
  tagList(data, oa_reactable(rows, searchable = TRUE, elementId = "agr-table",
    language = reactable::reactableLang(searchPlaceholder = "Search agreements", pageSizeOptions = "Show {rows}"),
    showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
    details = reactable::colDef(width = 30, class = "oa-open-row", html = TRUE,
      details = reactable::JS("(r) => oaTables.agreements(r.values.key)")), onClick = "expand",
        rowStyle = list(cursor = "pointer"),
    columns = compact(list(
      key = reactable::colDef(show = FALSE, searchable = FALSE),
      ids = reactable::colDef(show = FALSE, searchable = TRUE),  # the search finds an agreement by its ID, too
      first = reactable::colDef(name = str_to_title(by), minWidth = if (by == "country") 130 else 190,
        cell = \(value) name_link(own_pages(by)[[value]], value)),
      consortium = reactable::colDef(name = "Consortium or institution", minWidth = 250,
        cell = \(value, i) tagList(short_list(value), agreement_link(agreement_page(str_split_1(rows$ids[i], " "))))),
      start = col("Starts", 88, TRUE, cell = when), end = col("Ends", 88, TRUE, cell = when),
      later = if (checked) reactable::colDef(name = "", width = 120, searchable = FALSE, sortable = FALSE, class = "oa-later"),
      articles = col(sprintf("Eligible (est.), %d to %d", y0, y2), 200,
        format = reactable::colFormat(separators = TRUE, locales = "en-US"), na = "–"),
      share = col("Open access", 104, style = list(fontWeight = 600),
        format = reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US"), na = "–")))))
}

agreement_data <- function(page, name) figure_data(file.path("agreements", page, name))

# All agreements, one row per publisher, country and consortium, from figures/agreements.csv and
# agreements-by-year.csv. With filters for publisher and country, see assets/agreements.js. The cells
# are drawn by tables.js (allAgreements), which keeps the page small
agreements_table <- function() {
  year_or_month <- \(date, dates) if_else(dates, month_year(date), format(date, "%Y"))
  d <- figure_data("agreements") |> left_join(select(agreement_pages, row = page, region, page_consortium = consortium), by = "row") |>
    mutate(page = if_else(row %in% agreement_pages$page, row, ""), consortium = coalesce(page_consortium, consortium),
      home = coalesce(country_name(country_code), ""), country = if_else(is.na(region), home, paste0(region, ", ", home)),
      # as shown, so the search finds IDs and months
      term = if_else(is.na(start_date), "not known", paste(year_or_month(start_date, dates), "to", if_else(dates, month_year(end_date), "not known"))),
      now = coalesce(start_date <= as.Date(paste0(y1, "-12-31")) & end_date >= as.Date(paste0(y1, "-01-01")), FALSE)) |>
    arrange(row, start_date)
  # what an agreement lists: the one of the last complete year, or else the latest with lists
  listed <- d |> filter(!is.na(institutions)) |> arrange(row, now, start_date) |> slice_tail(n = 1, by = row) |> select(row, institutions, journals)
  counts <- figure_data("agreements-by-year")
  rows <- d |> summarise(.by = row, page = first(page), country = first(country), publisher = first(publisher), consortium = first(consortium),
      agreements = paste(agreement_id, term, collapse = " | ")) |>
    left_join(listed, by = "row") |>
    left_join(filter(counts, pub_year == y1) |> transmute(row, articles, oa = share_open, hybrid = hybrid_open_eligible / articles,
      full = fully_open_eligible / articles, repository = repository_only / articles), by = "row") |>
    mutate(trend = 0) |> arrange(desc(articles), publisher, country)
  by_year <- counts |> semi_join(rows, by = "row") |> mutate(k = match(row, rows$row), at = match(pub_year, years)) |>
    transmute(k, at, v = pmap(list(articles, hybrid_closed_eligible, hybrid_open_eligible, fully_open_eligible), c)) |> split(~k) |>
    map(\(x) { all <- rep(list(0), length(years)); all[x$at] <- x$v; all })
  rows$row <- as.character(seq_len(nrow(rows)))
  n <- reactable::colFormat(separators = TRUE, locales = "en-US")
  p <- reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US")
  col <- \(title, w, format = p, ...) reactable::colDef(name = title, align = "right", width = w,
    searchable = FALSE, format = format, na = "–", ...)
  drawn <- \(part) reactable::JS(sprintf("(c) => oaTables.allAgreements.%s(c)", part))
  # `value`: the names that fit, from agreements.js. The country is the last part of "California, United States"
  chosen <- reactable::JS("(rows, id, value) => rows.filter((r) => value.includes(r.values[id].split(', ').at(-1)))")
  field <- \(id, label, hint, list = NULL) div(class = "oa-jf", tags$label(`for` = id, label), tags$input(id = id, type = "search",
    placeholder = hint, list = list, autocomplete = "off", spellcheck = "false", disabled = NA), if (!is.null(list)) tags$datalist(id = list))
  pairs <- distinct(d, publisher, home) |> filter(home != "")
  tagList(
    div(class = "oa-jfs oa-agr-fields",
      field("agr-publisher", "Publisher", "All publishers", "agr-publishers"),
      field("agr-country", "Country", "All countries", "agr-countries"),
      field("agr-find", "Search", "Consortium, agreement ID or date")),
    list_key(),
    json_data("agreement-pairs", unname(Map(c, pairs$publisher, pairs$home))),
    tags$script(src = asset("agreements.js"), defer = NA),
    json_data("all-agreements", list(root = site_root, registry = registry_url, years = years, col = as.list(type_col),
      lab = list(closed = "Subscription", open = "Hybrid open access", full_oa = "Fully open access"),
      publishers = own_pages("publisher"), rows = by_year)),
    oa_reactable(rows, elementId = "agreement-pages",
      language = reactable::reactableLang(pageSizeOptions = "Show {rows}", noData = "No agreement with these choices"),
      showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
      columns = list(
        row = reactable::colDef(show = FALSE, searchable = FALSE), page = reactable::colDef(show = FALSE, searchable = FALSE),
        country = reactable::colDef(show = FALSE, searchable = TRUE, filterMethod = chosen),
        publisher = reactable::colDef(name = "Publisher", minWidth = 128, filterMethod = chosen, html = TRUE, cell = drawn("publisher")),
        consortium = reactable::colDef(name = "Consortium", minWidth = 112, html = TRUE, cell = drawn("consortium")),
        agreements = reactable::colDef(name = "Agreements", minWidth = 148, html = TRUE, cell = drawn("ids")),
        institutions = col("Institutions listed", 88, n), journals = col("Journals listed", 72, n),
        articles = col(paste("Eligible (est.),", y1), 92, n),
        oa = col("Open access", 72, style = list(fontWeight = 600)), hybrid = col("Hybrid", 64),
        full = col("Fully open access", 78),
        repository = col("Repository only", 84, class = "oa-est", headerClass = "oa-est"),
        trend = reactable::colDef(name = "Trend", html = TRUE, align = "left", width = 134,
          class = "oa-jmini", sortable = FALSE, searchable = FALSE, cell = drawn("trend")))))
}
