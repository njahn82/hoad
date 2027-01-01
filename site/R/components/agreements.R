# Agreements: introduction of a page and the tables of agreements.

# ---- First lines of an agreement page -------------------------------------------------
# In whole sentences. `run`: the agreements of the page, one of them "current", `by_year`: their
# eligible articles, `who`: the consortium, `pub`: the publisher
agreement_intro <- function(run, by_year, who, pub) {
  run <- arrange(run, start_date)
  now <- filter(run, relation == "current")
  of_now <- filter(by_year, agreement_id == now$agreement_id)
  stopifnot(nrow(now) == 1, nrow(of_now) > 0)
  ended <- now$end_date <= as.Date(release)
  articles <- sum(of_now$articles)
  open <- 1 - sum(of_now$hybrid_closed_eligible) / articles
  subject <- if (nrow(run) == 1) {
    "It"
  } else if (ended) {
    paste("The agreement", for_term(now$start_date, now$end_date))
  } else {
    "The current agreement"
  }
  paste(
    sprintf(
      "This dashboard presents %s %s with %s%s.",
      possessive(who),
      if (nrow(run) == 1) "agreement" else "agreements",
      with_article(pub, "^(American|Association|Royal) "),
      list_agreements(run)
    ),
    sprintf(
      "%s lists %s and %s.",
      subject,
      counted(now$institutions, "institution"),
      counted(now$journals, "journal")
    ),
    sprintf(
      "%s estimated %s %s eligible, and %s of them are open access.",
      if (ended) "An" else "So far, an",
      counted(articles, "article"),
      if (ended) "were" else "have been",
      pct(open)
    )
  )
}

# ", els2023deal (2023 to 2028)", or " over time, starting with" and all in a row
list_agreements <- function(run) {
  each <- pmap_chr(list(run$agreement_id, run$start_date, run$end_date), \(id, start, end) {
    sprintf("%s (%s)", registry_link(id), term_text(start, end))
  })
  if (length(each) == 1) {
    return(paste0(", ", each))
  }
  sprintf(
    " over time, starting with %s, followed by %s",
    each[1],
    knitr::combine_words(each[-1], oxford_comma = FALSE)
  )
}

counted <- function(n, what) paste(comma(n), if (n == 1) what else paste0(what, "s"))

# "the Royal Society" for names that match `pattern`
with_article <- function(name, pattern) if (str_detect(name, pattern)) paste("the", name) else name

possessive <- function(name) {
  paste0(
    with_article(name, "Library$|Libraries$|Consortium$|Konsortium$"),
    if (str_detect(name, "s$")) "\u2019" else "\u2019s"
  )
}

# "2025", "2024 and 2025", "2024 to 2028", with months unless it is whole years
term_text <- function(start, end) {
  month <- \(date) paste(month.name[as.integer(format(date, "%m"))], format(date, "%Y"))
  y <- as.integer(format(c(start, end), "%Y"))
  if (format(start, "%m-%d") != "01-01" || format(end, "%m-%d") != "12-31") {
    paste(month(start), "to", month(end))
  } else if (y[1] == y[2]) {
    as.character(y[1])
  } else {
    paste(y[1], if (y[2] - y[1] == 1) "and" else "to", y[2])
  }
}

for_term <- function(start, end) {
  term <- term_text(start, end)
  paste(if (str_detect(term, "^\\d")) "for" else "from", term)
}

# ---- Table of a country or publisher page ---------------------------------------------
# "Tohoku University and 9 others" for an agreement that names all its institutions
short_list <- function(x) {
  all <- str_split_1(x, " *, +")
  if (length(all) > 3) span(title = x, sprintf("%s and %d others", all[1], length(all) - 1)) else x
}

month_year <- function(x) paste0(month.abb[as.integer(format(x, "%m"))], "\u00a0", format(x, "%Y"))

# `dates` is FALSE if only the year in the agreement ID is known
with_dates <- function(d) if (is.null(d$dates)) mutate(d, dates = TRUE) else d

# `key`: publisher or country and consortium. If a consortium has two pages with a publisher, each has
# a row of its own, with the name used on the page if these differ (Jisc and SHEDL)
with_key <- function(d, by) {
  d |>
    mutate(
      on = map_int(agreement_id, \(id) match(TRUE, agreement_pages$page %in% agreement_page(id)))
    ) |>
    mutate(
      .by = all_of(c(by, "consortium")),
      on = coalesce(on, first(na.omit(on))),
      several = n_distinct(on) > 1,
      consortium = if_else(
        several & n_distinct(agreement_pages$consortium[on]) > 1,
        agreement_pages$consortium[on],
        consortium
      )
    ) |>
    mutate(
      key = paste(.data[[by]], consortium, sep = " | "),
      key = if_else(several, paste(key, on, sep = " | "), key)
    ) |>
    select(!c(on, several))
}

# Agreements of a country, one row per publisher and consortium with the latest record; a click
# opens all its records. First those that run at the time of the release, the next to end at the
# top, then those without dates, then those that have ended. `d`: figures/<CC>/agreements.csv,
# `until`: end of the year of the release
# `by`: "publisher", or "country" on a publisher page. "No later record" stands only where a
# registry-<CC>.csv says so, not on publisher pages
agreement_rows <- function(d, until, by = "publisher") {
  with_key(with_dates(d), by) |>
    filter(end_date >= as.Date(paste0(y0, "-01-01"))) |>
    arrange(end_date, start_date) |>
    summarise(
      .by = all_of(c("key", by, "consortium")),
      start = last(start_date),
      end = last(end_date),
      known = last(dates),
      ids = paste(agreement_id, collapse = " "),
      # all eligible articles, open access or not: caps can leave some of them subscription
      open = sum(open_access, na.rm = TRUE),
      articles = if (all(is.na(articles))) NA else sum(articles, na.rm = TRUE)
    ) |>
    mutate(
      later = if_else(end <= until, "no later record", ""),
      share = open / articles,
      runs = known & end >= as.Date(release)
    ) |>
    arrange(desc(runs), known, if_else(runs, as.integer(end), -as.integer(end)), desc(articles))
}

# An agreement ID leads to its entry in the OA Forward Registry (formerly ESAC). `known`:
# FALSE if the registry data of the release do not have it
registry_url <- "https://oaforward.org/community-resources/agreement-registry/"

registry_link <- function(id, known = TRUE) {
  if (known) {
    a(href = paste0(registry_url, id, "/"), title = "Entry in the OA Forward Registry", id)
  } else {
    id
  }
}

# "Wiley agreements in Japan": publisher and country, as the page is not about the consortium
# `region`: from agreement-pages.csv, where an agreement covers only a part of the country
agreement_title <- function(publisher, country_code, n, region = NA) {
  sprintf(
    "%s agreement%s in %s",
    publisher,
    if_else(n > 1, "s", ""),
    coalesce(region, the_country(country_code))
  )
}

# The page that has one of these agreements, if any
agreement_page <- function(ids) {
  agreement_pages$page[map_lgl(str_split(agreement_pages$agreements, fixed("|")), \(x) {
    any(x %in% ids)
  })]
}

# The other consortia in a country with an agreement with the same publisher in `year`, as a
# sentence; those with a page lead there. `d`: agreements of a page, `who`: its consortium
other_consortia <- function(d, who, pub, from, year = y1) {
  d <- d |>
    filter(
      relation == "other",
      start_date <= as.Date(sprintf("%d-12-31", year)),
      end_date >= as.Date(sprintf("%d-01-01", year))
    )
  page <- map_chr(d$agreement_id, \(id) c(agreement_page(id), NA)[1])
  others <- d |>
    mutate(
      page = page,
      name = coalesce(agreement_pages$consortium[match(page, agreement_pages$page)], consortium)
    ) |>
    filter(name != who) |>
    arrange(is.na(page), tolower(name)) |>
    distinct(name, .keep_all = TRUE) |>
    arrange(tolower(name))
  if (!nrow(others)) {
    return("")
  }
  name <- htmltools::htmlEscape(others$name)
  links <- sprintf('<a class="oa-own" href="%sagreements/%s/">%s</a>', site_root, others$page, name)
  sprintf(
    " Other agreements with %s in %s in %d: %s.",
    htmltools::htmlEscape(pub),
    from,
    year,
    knitr::combine_words(if_else(is.na(others$page), name, links), oxford_comma = FALSE)
  )
}

agreement_table <- function(d, until, by = "publisher") {
  checked <- by == "publisher" && is.null(d$dates) # dates from a registry-<CC>.csv
  d <- with_dates(d)
  rows <- agreement_rows(d, until, by) |>
    transmute(
      key,
      ids,
      first = .data[[by]],
      consortium,
      start = if_else(known, format(start), format(start, "%Y")),
      end = if_else(known, format(end), NA),
      later,
      articles,
      share
    )
  if (!checked) {
    rows$later <- NULL
  }
  recs <- with_key(d, by) |>
    filter(key %in% rows$key) |>
    arrange(desc(end_date), desc(start_date)) |>
    mutate(
      year = pmax(
        as.integer(format(start_date, "%Y")),
        pmin(as.integer(format(end_date, "%Y")), y1)
      )
    )
  data <- json_data(
    "agr-data",
    list(
      root = site_root,
      registry = registry_url,
      years = c(y0, y2),
      keys = lapply(split(recs, recs$key), \(r) {
        unname(Map(
          \(id, known, s, e, lists, i, a, o, y) {
            list(id = id, known = known, s = s, e = e, lists = lists, i = i, a = a, o = o, y = y)
          },
          r$agreement_id,
          r$dates,
          if_else(r$dates, month_year(r$start_date), format(r$start_date, "%Y")),
          if_else(r$dates, month_year(r$end_date), "not known"),
          r$lists,
          coalesce(r$institutions, 0),
          coalesce(r$articles, 0),
          coalesce(r$open_access, 0),
          r$year
        ))
      })
    )
  )
  when <- reactable::JS("(c) => oaTables.month(c.value)")
  col <- \(title, w, searchable = FALSE, ...) {
    reactable::colDef(name = title, align = "right", width = w, searchable = searchable, ...)
  } # not `name`: `na` would match it
  tagList(
    data,
    oa_reactable(
      rows,
      searchable = TRUE,
      elementId = "agr-table",
      language = table_language(searchPlaceholder = "Search agreements"),
      page_sizes = c(10, 25, 100),
      details = reactable::colDef(
        width = 30,
        class = "oa-open-row",
        html = TRUE,
        details = reactable::JS("(r) => oaTables.agreements(r.values.key)")
      ),
      onClick = "expand",
      rowStyle = list(cursor = "pointer"),
      columns = compact(list(
        key = reactable::colDef(show = FALSE, searchable = FALSE),
        ids = reactable::colDef(show = FALSE, searchable = TRUE), # the search finds an agreement by its ID, too
        first = reactable::colDef(
          name = str_to_title(by),
          minWidth = if (by == "country") 130 else 190,
          cell = \(value) name_link(own_pages(by)[[value]], value)
        ),
        consortium = reactable::colDef(
          name = "Consortium or institution",
          minWidth = 250,
          cell = \(value, i) {
            tagList(
              short_list(value),
              agreement_link(agreement_page(str_split_1(rows$ids[i], " ")))
            )
          }
        ),
        start = col("Starts", 88, TRUE, cell = when),
        end = col("Ends", 88, TRUE, cell = when),
        later = if (checked) {
          reactable::colDef(
            name = "",
            width = 120,
            searchable = FALSE,
            sortable = FALSE,
            class = "oa-later"
          )
        },
        articles = col(
          sprintf("Eligible (est.), %d to %d", y0, y2),
          200,
          format = count_format,
          na = "–"
        ),
        share = col(
          "Open access",
          104,
          style = list(fontWeight = 600),
          format = share_format,
          na = "–"
        )
      ))
    )
  )
}

agreement_data <- function(page, name) figure_data(file.path("agreements", page, name))

# ---- Table of the Agreements page -----------------------------------------------------
# All agreements, one row per publisher, country and consortium, with filters for publisher and
# country, see assets/agreements.js. The cells are drawn by tables.js (allAgreements), which keeps
# the page small
all_agreements_table <- function() {
  agreements <- read_all_agreements()
  counts <- figure_data("agreements-by-year")
  rows <- all_agreements_rows(agreements, counts)
  tagList(
    all_agreements_filters(agreements),
    list_key(),
    json_data(
      "all-agreements",
      list(
        root = site_root,
        registry = registry_url,
        years = years,
        col = as.list(type_col),
        lab = type_names,
        publishers = own_pages("publisher"),
        rows = articles_by_row(counts, rows$row)
      )
    ),
    oa_reactable(
      mutate(rows, row = as.character(row_number())),
      elementId = "agreement-pages",
      language = table_language(noData = "No agreement with these choices"),
      page_sizes = c(10, 25, 100),
      columns = all_agreements_columns()
    )
  )
}

# One row per agreement, from figures/agreements.csv, with the names and dates as shown, so that
# the search finds them. `now`: runs in the last complete year
read_all_agreements <- function() {
  year_or_month <- \(date, dates) if_else(dates, month_year(date), format(date, "%Y"))
  figure_data("agreements") |>
    left_join(
      select(agreement_pages, row = page, region, page_consortium = consortium),
      by = "row"
    ) |>
    mutate(
      page = if_else(row %in% agreement_pages$page, row, ""),
      consortium = coalesce(page_consortium, consortium),
      home = coalesce(country_name(country_code), ""),
      country = if_else(is.na(region), home, paste0(region, ", ", home)),
      term = if_else(
        is.na(start_date),
        "not known",
        paste(
          year_or_month(start_date, dates),
          "to",
          if_else(dates, month_year(end_date), "not known")
        )
      ),
      now = coalesce(
        start_date <= as.Date(paste0(y1, "-12-31")) & end_date >= as.Date(paste0(y1, "-01-01")),
        FALSE
      )
    ) |>
    arrange(row, start_date)
}

# The rows of the table. `counts`: agreements-by-year
all_agreements_rows <- function(agreements, counts) {
  # what an agreement lists: the one of the last complete year, or else the latest with lists
  listed <- agreements |>
    filter(!is.na(institutions)) |>
    arrange(row, now, start_date) |>
    slice_tail(n = 1, by = row) |>
    select(row, institutions, journals)
  shares <- counts |>
    filter(pub_year == y1) |>
    transmute(
      row,
      articles,
      oa = share_open,
      hybrid = hybrid_open_eligible / articles,
      full = fully_open_eligible / articles,
      repository = repository_only / articles
    )
  agreements |>
    summarise(
      .by = row,
      page = first(page),
      country = first(country),
      publisher = first(publisher),
      consortium = first(consortium),
      agreements = paste(agreement_id, term, collapse = " | ")
    ) |>
    left_join(listed, by = "row") |>
    left_join(shares, by = "row") |>
    mutate(trend = 0) |>
    arrange(desc(articles), publisher, country)
}

# For the column Trend: articles, subscription, hybrid and fully open access of each year, by
# position in `rows`. 0 for a year without articles
articles_by_row <- function(counts, rows) {
  counts |>
    filter(row %in% rows) |>
    mutate(
      position = match(row, rows),
      year = match(pub_year, years),
      v = pmap(list(articles, hybrid_closed_eligible, hybrid_open_eligible, fully_open_eligible), c)
    ) |>
    select(position, year, v) |>
    split(~position) |>
    map(\(d) {
      of_years <- rep(list(0), length(years))
      of_years[d$year] <- d$v
      of_years
    })
}

all_agreements_filters <- function(agreements) {
  field <- \(id, label, hint, list = NULL) {
    filter_field(
      id,
      label,
      tagList(
        search_input(id, hint, list, disabled = NA),
        if (!is.null(list)) tags$datalist(id = list)
      )
    )
  }
  pairs <- distinct(agreements, publisher, home) |> filter(home != "")
  tagList(
    div(
      class = "oa-jfs oa-agr-fields",
      field("agr-publisher", "Publisher", "All publishers", "agr-publishers"),
      field("agr-country", "Country", "All countries", "agr-countries"),
      field("agr-find", "Search", "Consortium, agreement ID or date")
    ),
    json_data("agreement-pairs", unname(Map(c, pairs$publisher, pairs$home))),
    tags$script(src = asset("agreements.js"), defer = NA)
  )
}

all_agreements_columns <- function() {
  number <- \(title, width, format = share_format, ...) {
    reactable::colDef(
      name = title,
      align = "right",
      width = width,
      searchable = FALSE,
      format = format,
      na = "–",
      ...
    )
  }
  drawn <- \(part) reactable::JS(sprintf("(c) => oaTables.allAgreements.%s(c)", part))
  text <- \(title, width, part, ...) {
    reactable::colDef(name = title, minWidth = width, html = TRUE, cell = drawn(part), ...)
  }
  hidden <- \(...) reactable::colDef(show = FALSE, ...)
  # `value`: the names that fit, from agreements.js. The country is the last part of
  # "California, United States"
  chosen <- reactable::JS(
    "(rows, id, value) => rows.filter((r) => value.includes(r.values[id].split(', ').at(-1)))"
  )
  list(
    row = hidden(searchable = FALSE),
    page = hidden(searchable = FALSE),
    country = hidden(searchable = TRUE, filterMethod = chosen),
    publisher = text("Publisher", 130, "publisher", filterMethod = chosen),
    consortium = text("Consortium", 152, "consortium"),
    agreements = text("Agreements", 152, "ids"),
    institutions = number("Institutions listed", 90, count_format),
    journals = number("Journals listed", 68, count_format),
    articles = number(paste("Eligible (est.),", y1), 84, count_format),
    oa = number("Open access", 64, style = list(fontWeight = 600)),
    hybrid = number("Hybrid", 60),
    full = number("Fully open access", 62),
    repository = number("Repository only", 84, class = "oa-est", headerClass = "oa-est"),
    trend = reactable::colDef(
      name = "Trend",
      html = TRUE,
      align = "left",
      width = 126,
      class = "oa-jmini",
      sortable = FALSE,
      searchable = FALSE,
      cell = drawn("trend")
    )
  )
}
