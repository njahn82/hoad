# Links to the data viewer and to the pages of countries and publishers.

# What the data viewer counts, as in its form: `by` year, publisher, journal, country,
# institution or agreement; `show` agreements, access, licences, metadata or openapc.
# Then the filters year, access, publisher, issn, country, institution and agreement, and
# the way back: `back` the chapter, `at` the page, e.g. "countries/DE/". See assets/viewer.js
enc <- function(x) {
  gsub(
    "'",
    "%27",
    vapply(as.character(x), URLencode, "", reserved = TRUE, USE.NAMES = FALSE),
    fixed = TRUE
  )
}

viewer <- function(by, show = "agreements", ...) {
  x <- compact(list(by = by, show = show, ...))
  paste0(names(x), "=", vapply(x, enc, ""), collapse = "&")
}

viewer_url <- function(query) paste0(site_root, "data/#", query)

# One number in the data viewer, pointed out there: `query` from viewer(), the column, and
# what identifies the row
number_href <- function(query, column, ...) {
  row <- list(...)
  paste0(
    viewer_url(query),
    "&mark=",
    column,
    do.call(paste0, unname(Map(\(k, v) paste0("&row.", k, "=", enc(v)), names(row), row)))
  )
}

# The same from a bar or dot. Only in the wide charts, as phones have no query form.
# Backticks: ggiraph turns straight quotes into curly ones
to_number <- function(...) sprintf("location.href=`%s`", number_href(...))
to_viewer <- "Open in the data viewer"

hint <- function(text) {
  sprintf('<div style="margin-top:4px;font-size:11px;color:#6A6A6A">%s</div>', text)
}

click_hint <- hint("Click to open in the data viewer")

short_country <- function(cc) {
  recode(
    country_name(cc),
    `United Kingdom` = "UK",
    `United States` = "USA",
    `South Korea` = "Korea",
    `Hong Kong SAR China` = "Hong Kong"
  )
}

# "in the United States", but "in Germany"
the_country <- function(cc) {
  paste0(if_else(cc %in% c("US", "GB", "NL", "AE", "PH"), "the ", ""), country_name(cc))
}

# The page of a country or publisher, NA if it has none
country_href <- function(cc) {
  if_else(cc %in% country_pages$country_code, paste0(site_root, "countries/", cc, "/"), NA)
}

publisher_href <- function(pub) {
  page <- publisher_pages$page[match(pub, publisher_pages$publisher)]
  if_else(is.na(page), NA, paste0(site_root, "publishers/", page, "/"))
}

# Same rule in all tables: a name leads to a page, a number to the data. A name with a page
# is set in bold (.oa-own in components.css), any other name is plain text. The number of
# articles leads to the data viewer, on agreement pages to the tab Articles
name_link <- function(href, name) {
  if (is.null(href) || is.na(href)) {
    name
  } else {
    a(class = "oa-who-link oa-own", href = href, title = paste(name, "has its own page"), name)
  }
}

number_link <- function(href, n) a(class = "oa-number", href = href, title = to_viewer, comma(n))

# The page of an agreement opens from this link beside the consortium, in every table. `page`:
# in agreement-pages.csv, may be empty
agreement_link <- function(page) {
  if (!length(page)) {
    return(NULL)
  }
  p <- agreement_pages[match(page, agreement_pages$page), ]
  stopifnot(nrow(p) == 1)
  a(
    class = "oa-who-link oa-own oa-agr-page",
    href = paste0(site_root, "agreements/", page, "/"),
    title = agreement_title(
      p$publisher,
      p$country_code,
      lengths(str_split(p$agreements, fixed("|"))),
      p$region
    ),
    "Agreement page"
  )
}

own_note <- function(what) paste0(" ", what, " in bold have their own page.")

# How to use a table or chart, for its introduction. Not printed, as paper cannot be clicked
# (one string: tags of their own would put spaces before the punctuation)
how_to <- function(text, class = "oa-how-to") {
  HTML(sprintf(' <span class="%s">%s</span>', class, text))
}

# The part on the data viewer is not shown on phones either
click_note <- function(row = NULL) {
  how_to(paste0(
    if (!is.null(row)) paste("Click a row to see", row),
    '<span class="oa-to-viewer">',
    if (is.null(row)) "Click" else ", or",
    ' the number of articles to open it in the data viewer',
    if (is.null(row)) ".",
    "</span>",
    if (!is.null(row)) "."
  ))
}

# Names and addresses of the pages, for tables drawn in the browser
own_pages <- function(by) {
  if (by == "country") {
    with(country_pages, as.list(setNames(country_href(country_code), country_name(country_code))))
  } else {
    as.list(setNames(publisher_href(publisher_pages$publisher), publisher_pages$publisher))
  }
}

# Pages of countries or publishers by key, for `own` in rows_data()
row_pages <- function(by) {
  if (by == "country") {
    with(country_pages, setNames(paste0("countries/", country_code, "/"), country_code))
  } else {
    with(publisher_pages, setNames(paste0("publishers/", page, "/"), publisher))
  }
}
