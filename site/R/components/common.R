# Used by all parts: the published tables, colours and names of the parts, tooltips.

# NA is Namibia in the country codes, so only empty cells are missing
figure_data <- function(name) {
  read_csv(sprintf("site/figures/%s.csv", name), na = "", show_col_types = FALSE)
}

# What the overview shows: all years, or publishers and countries in the last complete year
chart_data <- function(name) {
  switch(
    name,
    open = figure_data("open-access-by-year"),
    publishers = figure_data("open-access-by-publisher") |>
      filter(pub_year == y1, articles > 0) |>
      arrange(desc(articles), publisher),
    countries = figure_data("open-access-by-country") |>
      filter(pub_year == y1, articles >= 100) |>
      arrange(desc(articles), country_code),
    metadata = figure_data("metadata-by-publisher") |>
      filter(pub_year == y1, cc_licensed > 0) |>
      select(publisher, cc_licensed, starts_with("with_")) |>
      arrange(desc(cc_licensed), publisher)
  )
}

# Short names for the parts of a chart table, as the charts use them, and their sums
as_parts <- function(d) {
  d |>
    mutate(
      agr = hybrid_open_eligible,
      other = hybrid_open_not_eligible,
      full_agr = fully_open_eligible,
      full_other = fully_open_not_eligible,
      covered = hybrid_closed_eligible,
      uncovered = hybrid_closed_not_eligible,
      total = articles,
      open = agr + other,
      full_oa = full_agr + full_other,
      closed = covered + uncovered,
      oa = open + full_oa
    )
}

# ---- Colours and names --------------------------------------------------------------
# Licences are terracotta (lic_col), metadata in Crossref is teal (md_col)
muted <- "#6A6A6A" # small grey text, contrast 5.4 on white
md_col <- "#4E9C9A" # a nod to Crossref's cyan, green enough not to read as hybrid blue

# The publication model leads; the agreement estimate is only one small step
# darker within each colour, so it never outweighs the confirmed totals
part_col <- c(
  agr = pal[["hybrid"]],
  full_agr = "#C99A4E",
  full_other = pal[["full_oa"]],
  other = open_light,
  covered = "#BDBDBD",
  uncovered = "#DADADA"
)

# Eligible (est.): published during the term of an agreement that lists the
# first author's institution and the journal. Whether the agreement paid for the article is not known.
part_lab <- c(
  agr = "Hybrid, eligible (est.)",
  other = "Hybrid, other",
  full_agr = "Fully open access, eligible (est.)",
  full_other = "Fully open access, other",
  covered = "Subscription, eligible (est.)",
  uncovered = "Subscription, other"
)

# The same labels in two lines, beside the bars of the large chart
part_lab2 <- c(
  agr = "Hybrid, eligible (est.)",
  other = "Hybrid, other",
  full_agr = "Fully open access,\neligible (est.)",
  full_other = "Fully open access, other",
  covered = "Subscription,\neligible (est.)",
  uncovered = "Subscription, other"
)

# From the zero line up: both blues together, so that hybrid reads as one
open_parts <- c("agr", "other", "full_agr", "full_other")
closed_parts <- c("covered", "uncovered")

# The same parts as columns of the chart tables and in the data viewer
part_column <- c(
  agr = "hybrid_open_eligible",
  full_agr = "fully_open_eligible",
  full_other = "fully_open_not_eligible",
  other = "hybrid_open_not_eligible",
  covered = "hybrid_closed_eligible",
  uncovered = "hybrid_closed_not_eligible"
)

# How to read the first chart of the overview, a country page and a publisher page
bold_note <- "The bold numbers show the open access share."
eligible_note <- "Eligible (est.): published during the term of an agreement that lists the first author\u2019s institution and the journal."

# The introductions of the chapters on licences and metadata, the same on all these pages.
# Methods has the details
licence_note <- "Each column shows the share of CC BY, with the number of open access articles above it."
metadata_note <- "Share of CC-licensed articles whose Crossref record has this information."
trend_note <- sprintf("The mini columns show %d to %d, from 0 to 100%%.", y0, y2)

# `articles`: those compared, `where`: whose institutions, `under`: which agreement
openapc_note <- function(where, articles = "Eligible open access articles (est.)", under = "an agreement") {
  HTML(sprintf(
    '%s, and how many of them institutions in %s have reported to <a href="https://openapc.net/">OpenAPC</a>. The bold numbers show this share. Articles below the line were reported there under %s, but are not in our estimate.',
    articles,
    where,
    under
  ))
}

part_keys <- function(k = c(rev(closed_parts), open_parts)) {
  do.call(key_row, setNames(as.list(part_col[k]), part_lab[k]))
}

# ---- Tooltips -----------------------------------------------------------------------
# For charts that show the parts with and without an agreement
split_tip <- function(title, r) {
  order <- c(rev(open_parts), closed_parts)
  tip(
    title,
    paste0(
      vapply(
        order,
        \(k) tip_row(part_lab[[k]], comma(r[[k]]), pct(r[[k]] / r$total), colour = part_col[[k]]),
        ""
      ),
      collapse = ""
    ),
    tip_row("All articles", comma(r$total), class = "total")
  )
}

# For charts that show journal types only, so that the tooltip has the same parts as the
# chart: number and share of each, and the total. `order`: as in the key or the stack
type_tip <- function(title, d, order = c("open", "full_oa", "closed"), more = "") {
  n <- d$open + d$full_oa + d$closed
  tip(
    title,
    do.call(
      paste0,
      lapply(order, \(k) {
        tip_row(type_lab[[k]], comma(d[[k]]), pct(d[[k]] / n), colour = type_col[[k]])
      })
    ),
    tip_row("All articles", comma(n), class = "total"),
    more
  )
}

stack_order <- c("full_oa", "open", "closed") # from the top of a column or area down

# Tooltip row with a short vertical line in the colour of its category, so a
# row can be matched with its part of the bar.
# Rows without a colour keep the space, so the labels stay aligned.
tip_row <- function(label, value, note = "", class = "", colour = NA) {
  mark <- sprintf(
    "<i class='oa-tip-mark' style='background:%s'></i>",
    ifelse(is.na(colour), "transparent", colour)
  )
  sprintf(
    "<tr class='%s'><td>%s%s</td><td class='num'>%s</td><td class='num note'>%s</td></tr>",
    class,
    mark,
    label,
    value,
    note
  )
}

# ---- Scripts, sizes and axes --------------------------------------------------------
# A script in assets/. The version in its address changes with the file, so no browser
# draws a new page with an old script
asset <- function(file) {
  sprintf(
    "%sassets/%s?v=%s",
    site_root,
    file,
    substr(tools::md5sum(file.path("site/assets", file)), 1, 8)
  )
}

# Wide charts are drawn 10.5 in wide and shown about 1072 px wide: text size 3 (mm)
# and base size 10 (pt) come out at 12 px, the size of labels in the HTML
by_size <- function(size, wide, narrow, small = narrow) {
  switch(size, wide = wide, narrow = narrow, small = small)
}

# The axis and the menus say which year is not complete
year_axis <- function(y) sub(" ", "\n", year_name(y))

# The year so far at the end of a sentence below a small chart, after the last complete year
and_so_far <- function(share) {
  if (length(so_far) && length(share)) sprintf(", %s in %s", pct(share), year_name(so_far)) else ""
}

year_options <- function(yy, selected = y1) {
  lapply(sort(yy, decreasing = TRUE), \(y) {
    tags$option(value = y, selected = if (y == selected) NA, year_name(y))
  })
}

# Journal types, without the agreement estimate
type_col <- c(full_oa = pal[["full_oa"]], open = pal[["hybrid"]], closed = pal[["closed"]])
type_lab <- c(full_oa = "Fully open access", open = "Hybrid open access", closed = "Subscription")
type_names <- as.list(rev(type_lab)) # for the page scripts

# Once per page, at the top: the tables need it, so it is not deferred
tables_js <- tags$script(src = asset("tables.js"), `data-last` = y1) # the last complete year

json_data <- function(id, x) {
  tags$script(
    type = "application/json",
    id = id,
    HTML(gsub("</", "<\\/", jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA), fixed = TRUE))
  )
}

# A field above a table, and the field to type a name in. `list`: ID of the names to choose from
filter_field <- function(id, label, control) {
  div(class = "oa-jf", tags$label(`for` = id, label), control)
}

search_input <- function(id, placeholder, list = NULL, ...) {
  tags$input(
    id = id,
    type = "search",
    list = list,
    autocomplete = "off",
    spellcheck = "false",
    placeholder = placeholder,
    ...
  )
}

# The largest of `steps` that at least `rows` values reach, else the smallest step
at_least <- function(n, steps, rows) {
  c(steps[vapply(steps, \(s) sum(n >= s) >= rows, NA)], min(steps))[1]
}

# Which publishers the dashboard covers, for the first lines of a page. Without their number:
# it changes with each release and says little. All have agreements there, or figures.R stops
publishers_covered <- "publishers with a hybrid journal portfolio and agreements in the OA Forward Registry"
