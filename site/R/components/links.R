# Links to the data viewer and to the pages of countries and publishers.

# What the data viewer counts, as in its form: `by` year, publisher, journal, country,
# institution or agreement; `show` agreements, access, licences, metadata or openapc.
# Then the filters year, access, publisher, issn, country, institution and agreement, and
# the way back: `back` the chapter, `at` the page, e.g. "countries/DE/". See assets/viewer.js
enc <- function(x) gsub("'", "%27", vapply(as.character(x), URLencode, "", reserved = TRUE, USE.NAMES = FALSE), fixed = TRUE)
viewer <- function(by, show = "agreements", ...) {
  x <- compact(list(by = by, show = show, ...))
  paste0(names(x), "=", vapply(x, enc, ""), collapse = "&")
}
viewer_url <- function(query) paste0(site_root, "data/#", query)

# From a bar or dot to its number in the data viewer: `query` from viewer(), the column,
# and what identifies the row. Only in the wide charts, as phones have no query form.
to_number <- function(query, column, ...) {
  row <- list(...)
  # backticks: ggiraph turns straight quotes into curly ones
  sprintf("location.href=`%s&mark=%s%s`", viewer_url(query), column,
          do.call(paste0, unname(Map(\(k, v) paste0("&row.", k, "=", enc(v)), names(row), row))))
}
click_hint <- '<div style="margin-top:4px;font-size:11px;color:#6A6A6A">Click for the numbers</div>'

short_country <- function(cc) recode(country_name(cc), `United Kingdom` = "UK", `United States` = "USA",
  `South Korea` = "Korea", `Hong Kong SAR China` = "Hong Kong")

# "in the United States", but "in Germany"
the_country <- function(cc) paste0(if_else(cc %in% c("US", "GB", "NL", "AE", "PH"), "the ", ""), country_name(cc))
# Where a country leads: to its page if it has one, else to the data viewer
country_href <- function(cc) if_else(cc %in% country_pages$country_code,
  paste0(site_root, "countries/", cc, "/"), viewer_url(paste0(viewer("year"), "&country=", cc)))

publisher_href <- function(pub) {
  page <- publisher_pages$page[match(pub, publisher_pages$publisher)]
  if_else(is.na(page), viewer_url(paste0(viewer("year"), "&publisher=", enc(pub))), paste0(site_root, "publishers/", page, "/"))
}
# A name in a table. Same rule everywhere: a name with a page leads to it and is
# set in bold (.oa-own in components.css); any other link leads to the data viewer
name_link <- function(href, name) {
  own <- !str_detect(href, fixed("/data/#"))
  a(class = paste("oa-who-link", if (own) "oa-own"), href = href,
    title = if (own) paste(name, "has its own page") else "Numbers in the data viewer", name)
}
own_note <- function(what) paste0(" ", what, " in bold have their own page.")
# Names and addresses of the pages, for tables drawn in the browser
own_pages <- function(by) if (by == "country") with(country_pages,
  as.list(setNames(country_href(country_code),
    country_name(country_code)))) else as.list(setNames(publisher_href(publisher_pages$publisher), publisher_pages$publisher))
# Pages of countries or publishers by key, for `own` in rows_data()
row_pages <- function(by) if (by == "country") with(country_pages,
  setNames(paste0("countries/", country_code, "/"), country_code)) else with(publisher_pages,
  setNames(paste0("publishers/", page, "/"), publisher))
