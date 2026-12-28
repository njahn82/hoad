# Reusable page elements of the site, loaded by setup.R after settings.R and theme.R.
#
#   page_head()       breadcrumb and fact line
#   question_card()   small multiple: a question, a small chart, the answer, a link
#   page_nav()        sticky links to the chapters, marks the one in view
#   split_chart()     open above the line, closed below, per year (small or large)
#   strip_chart()     rows of dots, one dot per publisher: only for metadata in Crossref
#   licence_chart()   licence mix per year
#   use_data()        download and counting rule under a chart
#   link_cards()      where to go from here

# The pages read published tables only, written by R/figures.R. The queries of the data
# viewer count the same from its article table, see R/check-viewer.mjs.
# NA is Namibia in the country codes, so only empty cells are missing
figure_data <- function(name) read_csv(sprintf("site/figures/%s.csv", name), na = "", show_col_types = FALSE)
# What the overview shows: all years, or publishers and countries in the last complete year
chart_data <- function(name) switch(name,
  open = figure_data("open-access-by-year"),
    publishers = figure_data("open-access-by-publisher") |> filter(pub_year == y1, articles > 0) |> arrange(desc(articles), publisher),
  countries = figure_data("open-access-by-country") |> filter(pub_year == y1, articles >= 100) |> arrange(desc(articles), country_code),
  metadata = figure_data("metadata-by-publisher") |> filter(pub_year == y1, cc_licensed > 0) |> select(publisher, cc_licensed, starts_with("with_")) |> arrange(desc(cc_licensed), publisher))
as_parts <- function(d) d |> mutate(
  agr = hybrid_open_agreement, other = hybrid_open_other, full_agr = fully_open_agreement, full_other = fully_open_other,
  covered = hybrid_closed_agreement, uncovered = hybrid_closed_other, total = articles,
  open = agr + other, full_oa = full_agr + full_other, closed = covered + uncovered, oa = open + full_oa)

# ---- The colour rule: hue = journal type, dark = eligible under an agreement (est.) -------
# Licences are terracotta (lic_col), metadata in Crossref is teal (md_col)

muted <- "#6A6A6A"  # small grey text, contrast 5.4 on white
md_col <- "#4E9C9A"  # a nod to Crossref's cyan, green enough not to read as hybrid blue

# The publication model leads; the agreement estimate is only one small step
# darker within each colour, so it never outweighs the confirmed totals
part_col <- c(agr = pal[["hybrid"]], full_agr = "#C99A4E",
              full_other = pal[["full_oa"]], other = open_light,
              covered = "#BDBDBD", uncovered = "#DADADA")
# Eligible (est.): the first author's institution and the journal were
# listed that year. Whether the agreement paid for the article is not known.
part_lab <- c(agr = "Hybrid, eligible (est.)", other = "Hybrid, other",
              full_agr = "Fully open access, eligible (est.)", full_other = "Fully open access, other",
              covered = "Subscription, eligible (est.)", uncovered = "Subscription, other")
# The same labels in two lines, beside the bars of the large chart
part_lab2 <- c(agr = "Hybrid, eligible (est.)", other = "Hybrid, other",
               full_agr = "Fully open access,\neligible (est.)", full_other = "Fully open access, other",
               covered = "Subscription,\neligible (est.)", uncovered = "Subscription, other")
# From the zero line up: both blues together, so that hybrid reads as one
open_parts   <- c("agr", "other", "full_agr", "full_other")
closed_parts <- c("covered", "uncovered")
# The same parts as columns of the chart tables and in the data viewer
part_column <- c(agr = "hybrid_open_agreement", full_agr = "fully_open_agreement", full_other = "fully_open_other", other = "hybrid_open_other",
                 covered = "hybrid_closed_agreement", uncovered = "hybrid_closed_other")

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

part_keys <- function(k = c(rev(closed_parts), open_parts)) do.call(key_row, setNames(as.list(part_col[k]), part_lab[k]))

split_sum <- function(d) summarise(d, across(where(is.numeric) & !any_of("pub_year"), sum))
split_tip <- function(title, r) {
  order <- c(rev(open_parts), closed_parts)
  tip(title, paste0(vapply(order, \(k) tip_row(part_lab[[k]], comma(r[[k]]), pct(r[[k]] / r$total), colour = part_col[[k]]), ""), collapse = ""),
      tip_row("All articles", comma(r$total), class = "total"))
}

# Tooltip row with a short vertical line in the colour of its category, so a
# row can be matched with its part of the bar.
# Rows without a colour keep the space, so the labels stay aligned.
tip_row <- function(label, value, note = "", class = "", colour = NA) {
  mark <- sprintf("<i class='oa-tip-mark' style='background:%s'></i>", ifelse(is.na(colour), "transparent", colour))
  sprintf("<tr class='%s'><td>%s%s</td><td class='num'>%s</td><td class='num note'>%s</td></tr>", class, mark, label, value, note)
}

# ---- Page furniture -----------------------------------------------------------

# The same menu on every page. Each page is a folder: overview/, countries/, ...
# `crumbs`: the path above the title, e.g. c(Agreements = "../", "Elsevier")
site_menu <- c(overview = "Overview", countries = "Countries", publishers = "Publishers", agreements = "Agreements", journals = "Journals", data = "Data viewer")
# A script in assets/. The version in its address changes with the file, so no browser
# draws a new page with an old script
asset <- function(file) sprintf("%sassets/%s?v=%s", site_root, file, substr(tools::md5sum(file.path("site/assets", file)), 1, 8))
page_head <- function(active, root = site_root) {
  item <- function(id) sprintf('<a href="%s%s/"%s>%s</a>', root, id, if (id == active) ' aria-current="page"' else "", site_menu[[id]])
  tagList(HTML(paste0('<header class="oa-site-header"><div class="oa-site-header-inner">
  <a class="oa-wordmark" href="', root, 'overview/">HOAD</a><span class="oa-site-name">Hybrid Open Access Dashboard</span><nav class="oa-nav">',
    paste0(vapply(names(site_menu), item, ""), collapse = ""), "</nav></div></header>")))
}
crumbs <- function(...) {
  x <- list(...)
  div(class = "oa-crumbs", lapply(seq_along(x), \(i) if (nzchar(names(x)[i] %||% "")) tagList(a(href = x[[i]], names(x)[i]), " › ") else span(x[[i]])))
}
# Last line of every page: who to contact, where the code is, what may be reused
page_foot <- function() tags$footer(class = "oa-foot",
  "Contact: Najko Jahn, ", a(href = "mailto:najko.jahn@sub.uni-goettingen.de", "najko.jahn@sub.uni-goettingen.de"), " | ",
  a(href = "https://github.com/njahn82/hoad", "Source code"), " (MIT) | ",
  a(href = "https://huggingface.co/datasets/najkoja/jn_analytics", "Data"), " (CC0)")
facts <- function(...) {
  x <- list(...)
  tags$dl(class = "oa-facts", lapply(names(x), \(n) div(tags$dt(n), tags$dd(x[[n]]))))
}
page_nav <- function(items) tagList(
  tags$nav(class = "oa-pagenav", `aria-label` = "On this page",
    lapply(names(items), \(id) a(href = paste0("#", id), items[[id]]))),
  tags$script(HTML("
document.addEventListener('DOMContentLoaded', function(){
  var links = [].slice.call(document.querySelectorAll('.oa-pagenav a'));
  var box = document.querySelector('.oa-pagenav');
  function mark(){
    var now = null;
    links.forEach(function(l){ var s = document.getElementById(l.hash.slice(1)); if (s && s.getBoundingClientRect().top < 140) now = l; });
    links.forEach(function(l){ if (l === now) { if (!l.hasAttribute('aria-current')) { l.setAttribute('aria-current', 'true'); box.scrollLeft = l.offsetLeft - 24; } } else l.removeAttribute('aria-current'); });
  }
  addEventListener('scroll', mark, {passive: true}); mark();
});")))

# A small multiple: question, chart, answer. The whole card leads to the chapter.
# `big`: the large chart, shown in an overlay by the enlarge icon (as in V1)
question_card <- function(question, answer, href, chart, hover = hover_bar, big = NULL) {
  id <- paste0("zoom-", sub("^#", "", href))
  div(class = "oa-q",
    a(class = "oa-q-title", href = href, question),
    div(class = "oa-q-chart", role = "img", `aria-label` = paste("Chart:", question),
      if (inherits(chart, c("shiny.tag", "shiny.tag.list"))) chart else chapter_girafe(chart, w = 2.6, h = 1.95, hover = hover)),
    p(class = "oa-q-answer", answer),
    div(class = "oa-q-foot",
      a(class = "oa-q-more", href = href, `aria-hidden` = "true", tabindex = "-1", "More ↓"),
      if (!is.null(big)) tags$button(type = "button", class = "oa-expand", title = "Enlarge", `aria-label` = paste("Enlarge chart:", question),
        `aria-haspopup` = "dialog", onclick = sprintf("oaZoom('%s', this)", id), expand_icon)),
    if (!is.null(big)) div(id = id, class = "oa-zoom", hidden = NA, onclick = "if (event.target === this) oaZoom()",
      div(class = "oa-zoom-box", role = "dialog", `aria-modal` = "true", `aria-label` = question,
        div(class = "oa-zoom-head", div(class = "oa-zoom-title", question),
          tags$button(type = "button", class = "oa-zoom-close", `aria-label` = "Close", title = "Close (Esc)", onclick = "oaZoom()", HTML("&times;"))),
        div(class = "oa-zoom-chart", role = "img", `aria-label` = paste("Chart:", question), big),
        p(class = "oa-q-answer", answer),
        a(class = "oa-q-more", href = href, onclick = "oaZoom(null, null, true)", "More ↓"))))
}
# The large chart for the overlay
zoom_chart <- function(f, h, hover = hover_bar, w = 9) chapter_girafe(f("wide"), w = w, h = h, hover = hover)
expand_icon <- HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" aria-hidden="true"><path d="M20 5C20 4.4 19.6 4 19 4H13C12.4 4 12 3.6 12 3C12 2.4 12.4 2 13 2H21C21.6 2 22 2.4 22 3V11C22 11.6 21.6 12 21 12C20.4 12 20 11.6 20 11V5ZM4 19C4 19.6 4.4 20 5 20H11C11.6 20 12 20.4 12 21C12 21.6 11.6 22 11 22H3C2.4 22 2 21.6 2 21V13C2 12.4 2.4 12 3 12C3.6 12 4 12.4 4 13V19Z"/></svg>')
# Opens one overlay, closes it with ×, Escape or a click beside it, and gives
# the focus back to the icon. `go`: leaving for the chapter, so no focus back.
zoom_js <- tags$script(HTML("
var oaZoomFrom = null;
function oaZoom(id, from, go){
  document.querySelectorAll('.oa-zoom:not([hidden])').forEach(function(z){ z.hidden = true; });
  document.documentElement.classList.toggle('oa-zoomed', !!id);
  if (id) { oaZoomFrom = from; var z = document.getElementById(id); z.hidden = false; z.querySelector('.oa-zoom-close').focus(); }
  else { if (oaZoomFrom && !go) oaZoomFrom.focus({preventScroll: true}); oaZoomFrom = null; }
}
addEventListener('keydown', function(e){ if (e.key === 'Escape' && document.querySelector('.oa-zoom:not([hidden])')) oaZoom(); });"))
# `cols = 3`: for six cards in two rows
question_grid <- function(..., cols = 4) div(class = paste("oa-qgrid", if (cols == 3) "three"), ...)
link_cards <- function(...) {
  x <- Filter(Negate(is.null), list(...))
  div(class = "oa-links", lapply(x, \(i) a(href = i[[1]], tags$b(i[[2]], " →"), span(i[[3]]))))
}

# A chapter without the numbered label of ../R/helpers.R: the menu names it already
chapter <- function(id, title, intro, ...) tags$section(id = id, class = "oa-chapter",
  h2(title), p(class = "oa-intro", intro), ...)

# Wide chart for the desktop, narrow one for the phone and, on a wider canvas,
# for the tablet; CSS shows one of them
# `alt` describes the chart for screen readers, which skip the text inside it
both <- function(f, h, h_narrow = h, h_medium = h, hover = hover_bar, w = 9, w_narrow = 4.2, class = NULL, alt = "Chart") tagList(
  div(class = paste("oa-wide", class), role = "img", `aria-label` = alt, chapter_girafe(f("wide"), w = w * 7 / 6, h = h * 7 / 6, hover = hover)),
  div(class = paste("oa-medium", class), role = "img", `aria-label` = alt, chapter_girafe(f("narrow"), w = 7, h = h_medium, hover = hover)),
  div(class = paste("oa-narrow", class), role = "img", `aria-label` = alt, chapter_girafe(f("narrow"), w = w_narrow, h = h_narrow, hover = hover)))
# Wide charts are drawn 10.5 in wide and shown about 1072 px wide: text size 3 (mm)
# and base size 10 (pt) come out at 12 px, the size of labels in the HTML
by_size <- function(size, wide, narrow, small = narrow) switch(size, wide = wide, narrow = narrow, small = small)

# ---- Charts. Each returns function(size): "wide", "narrow" or "small" ----------

# The axis and the menus say which year is not complete
year_axis <- function(y) sub(" ", "\n", year_name(y))
year_options <- function(yy, selected = y1) lapply(sort(yy, decreasing = TRUE), \(y) tags$option(value = y, selected = if (y == selected) NA, year_name(y)))

# Open above the line, closed below, per year. `start`, `end`: dates of the
# agreements on the page, as vectors, with one label each. A light grey area behind
# the columns shows the time of each, with its name and years at the top.
# `query`: makes each part clickable, see to_number()
# `h_wide`: height of the wide chart in inches, so the labels keep their spacing
split_chart <- function(by_year, start = NULL, end = NULL, start_label = "agreement", query = NULL, h_wide = 4.2) {
  yy <- sort(by_year$pub_year); a <- min(yy); z <- max(yy)
  long <- by_year |> select(pub_year, all_of(names(part_col))) |> pivot_longer(-pub_year, names_to = "part", values_to = "n")
  up <- long |> filter(part %in% open_parts) |> arrange(pub_year, match(part, open_parts)) |>
    mutate(.by = pub_year, hi = cumsum(n), lo = hi - n)
  down <- long |> filter(part %in% closed_parts) |> arrange(pub_year, match(part, closed_parts)) |>
    mutate(.by = pub_year, lo = -cumsum(n), hi = lo + n)
  b <- bind_rows(up, down)
  by_year$tooltip <- vapply(seq_len(nrow(by_year)), \(i) split_tip(year_name(by_year$pub_year[i]), by_year[i, ]), "")
  top <- max(by_year$oa); low <- max(by_year$closed); span <- top + low
  step <- scales::breaks_extended(4)(c(0, span))[2]
  grid_y <- setdiff(seq(-step * 20, step * 20, step), 0)
  grid_y <- grid_y[grid_y > -low & grid_y < top]
  function(size = "wide") {
    fs <- by_size(size, 3, 2.9, 2.6); g <- span * by_size(size, 0.003, 0.003, 0.004)
    shown <- if (size == "small") filter(by_year, pub_year %in% c(a, z)) else by_year
    p <- ggplot(b)
    if (!is.null(start)) {
      at <- \(d) as.integer(format(d, "%Y")) + (as.integer(format(d, "%j")) - 1) / 365 - 0.5
      y <- top + span * by_size(size, 0.21, 0.23, 0.02)  # room for the name above the shares
      # a white gap between two agreements in a row; to the edge if one runs on
      # in a short term the ID takes both lines: "wiley2025", "justice"; on a phone only
      # "wiley", "2025" for a single year, as the page is about one consortium
      two_lines <- str_replace(start_label, "(\\d{4})(?=.)", "\\1\n")
      run <- tibble(from = pmax(at(start), a - 0.5) + 0.02, to = pmin(at(end) - 0.02, z + 0.42),
                    label = case_when(to - from < 1.6 & size == "narrow" ~ str_replace(start_label, "(\\d{4}).*$", "\n\\1"),
                                      to - from < 1.6 | (size == "narrow" & to - from < 2.1 & nchar(start_label) > 10) ~ two_lines,
                                      .default = sprintf("%s\n%s to %s", start_label, format(start, "%Y"), format(end, "%Y")))) |> filter(to > from)
      p <- p + geom_rect(data = run, aes(xmin = from, xmax = to), ymin = -low - span * 0.02, ymax = y, fill = "#F3F3F3")
      if (size != "small") p <- p + geom_text(data = run, aes(x = from + 0.07, label = label), y = y - span * 0.018, hjust = 0, vjust = 1, lineheight = 1, size = fs, colour = ink, family = plot_font)
    }
    p <- p +
      geom_rect(data = filter(b, n > span * 0.004), aes(xmin = pub_year - 0.33, xmax = pub_year + 0.33, ymin = lo + g, ymax = hi - g, fill = part)) +
      # as Datawrapper: faint grid lines over the bars, from the axis labels to the
      # last bar, and a black baseline; nothing runs on towards the labels
      (if (size != "small") annotate("segment", x = a - 0.5, xend = z + 0.33, y = grid_y, yend = grid_y, colour = ink, alpha = 0.12, linewidth = 0.35)) +
      annotate("segment", x = a - 0.5, xend = z + 0.33, y = 0, yend = 0, colour = ink, linewidth = 0.5) +
      geom_rect_interactive(data = by_year, aes(xmin = pub_year - 0.45, xmax = pub_year + 0.45, ymin = -closed, ymax = oa,
                                                tooltip = tooltip, data_id = pub_year), fill = "transparent") +
      (if (!is.null(query) && size == "wide") geom_rect_interactive(
        data = filter(b, n > 0) |> left_join(select(by_year, pub_year, tooltip), by = "pub_year") |>
          mutate(tooltip = paste0(tooltip, click_hint), go = to_number(query, part_column[part], year = pub_year)),
        aes(xmin = pub_year - 0.33, xmax = pub_year + 0.33, ymin = lo, ymax = hi, tooltip = tooltip, data_id = paste(pub_year, part), onclick = go), fill = "transparent")) +
      geom_text(data = shown, aes(pub_year, oa, label = pct(oa / total)), vjust = -0.5, fontface = "bold", size = fs, colour = ink, family = plot_font) +
      scale_fill_manual(values = part_col) +
      scale_y_continuous(breaks = c(0, grid_y), labels = \(x) fmt_axis(abs(x)), expand = expansion(mult = if (is.null(start)) c(0.02, by_size(size, 0.1, 0.1, 0.16)) else c(0, 0))) +
      theme_chapter(by_size(size, 10, 9, 10.7)) +
      theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
    if (size == "small") {
      # hue names the journal type; the card says that darker means eligible
      l <- filter(by_year, pub_year == z)
      grp <- tibble(label = c("Subscription", "Hybrid", "Fully open\naccess"),
                    y = c(-l$closed / 2, (l$agr + l$other) / 2, l$agr + l$other + (l$full_agr + l$full_other) / 2))
      if (sum(by_year$full_agr, by_year$full_other) == 0) grp <- grp[1:2, ]  # an agreement without fully open journals
      return(p + geom_text(data = grp, aes(x = z + 0.55, y = y, label = label), hjust = 0, lineheight = 0.85, size = fs, colour = ink, family = plot_font) +
        scale_x_continuous(breaks = c(a, z), expand = expansion(add = c(0.4, 2.9))) + theme(axis.text.y = element_blank(), plot.margin = margin(2, 2, 2, 2)))
    }
    if (size == "narrow") return(p + scale_x_continuous(breaks = yy, labels = year_axis))
    lab <- filter(b, pub_year == z, n > 0) |> mutate(y = (lo + hi) / 2, label = part_lab2[part], lines = 1 + str_count(label, "\n")) |> arrange(y)
    # keep labels of thin parts apart, with room between them; a colour mark
    # before each label, as in the tooltips, says which part it names
    line <- span * 4.2 / h_wide * fs / 3.5 * 0.052
    for (i in seq_len(nrow(lab))[-1]) lab$y[i] <- max(lab$y[i], lab$y[i - 1] + line * ((lab$lines[i] + lab$lines[i - 1]) / 2 + 0.75))
    # no label above the top of the chart: move the labels down if needed,
    # keeping the room between them
    over <- max(lab$y + line * lab$lines / 2) - top * 1.1
    if (over > 0) {
      lab$y[nrow(lab)] <- lab$y[nrow(lab)] - over
      for (i in rev(seq_len(nrow(lab) - 1))) lab$y[i] <- min(lab$y[i], lab$y[i + 1] - line * ((lab$lines[i] + lab$lines[i + 1]) / 2 + 0.75))
    }
    p + geom_segment(data = lab, aes(x = z + 0.47, xend = z + 0.47, y = y - line * lines * 0.42, yend = y + line * lines * 0.42, colour = part), linewidth = 1.1, lineend = "butt") +
      scale_colour_manual(values = part_col, guide = "none") +
      geom_text(data = lab, aes(x = z + 0.56, y = y, label = label), hjust = 0, lineheight = 0.9, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = yy, labels = year_axis, expand = expansion(add = c(0.1, 2.9)))
  }
}

# Articles per year by journal type as stacked areas, as in V1: fully open
# access on top, open access in hybrid journals, subscription at the bottom.
# `d`: pub_year, full_oa, open (hybrid open access), closed
type_col <- c(full_oa = pal[["full_oa"]], open = pal[["hybrid"]], closed = pal[["closed"]])
type_lab <- c(full_oa = "Fully open access", open = "Hybrid open access", closed = "Subscription")
area_chart <- function(d) {
  d <- filter(d, pub_year <= y1)
  a <- min(d$pub_year); z <- max(d$pub_year)
  long <- d |> select(pub_year, all_of(names(type_col))) |> pivot_longer(-pub_year, names_to = "type", values_to = "n") |>
    mutate(type = factor(type, names(type_col))) |> arrange(pub_year, desc(type)) |>
    mutate(.by = pub_year, hi = cumsum(n), lo = hi - n, mid = (lo + hi) / 2)
  tips <- d |> mutate(total = full_oa + open + closed, ymin = 0, ymax = total,
    tooltip = tip(pub_year, tip_row(type_lab[["full_oa"]], comma(full_oa), pct(full_oa / total), colour = type_col[["full_oa"]]),
      tip_row(type_lab[["open"]], comma(open), pct(open / total), colour = type_col[["open"]]),
      tip_row(type_lab[["closed"]], comma(closed), pct(closed / total), colour = type_col[["closed"]]),
      tip_row("All articles", comma(total), class = "total")))
  function(size = "wide") {
    big <- size != "small"; fs <- by_size(size, 3, 2.9, 3.2)
    lab <- filter(long, pub_year == z) |> mutate(label = if (size == "small") c(full_oa = "Fully open\naccess", open = "Hybrid", closed = "Subscription")[as.character(type)] else type_lab[as.character(type)])
    # enlarged, as Datawrapper draws area charts: faint grid lines over the areas,
    # from the axis labels to the last year, a black baseline, no outlines
    grid_y <- scales::breaks_extended(3)(c(0, max(long$hi))); grid_y <- grid_y[grid_y > 0 & grid_y < max(long$hi)]
    p <- ggplot(long, aes(pub_year, n)) +
      geom_area(aes(fill = type), colour = if (big) NA else "white", linewidth = 0.3) +
      (if (big) list(
        annotate("segment", x = a - 0.35, xend = z, y = grid_y, yend = grid_y, colour = ink, alpha = 0.12, linewidth = 0.35),
        annotate("segment", x = a - 0.35, xend = z, y = 0, yend = 0, colour = ink, linewidth = 0.45))) +
      hover_years(tips, transmute(long, pub_year, y = hi), big) +
      geom_text(data = lab, aes(x = z + 0.15, y = mid, label = label), hjust = 0, lineheight = 0.85, size = fs, colour = ink, family = plot_font) +
      scale_fill_manual(values = type_col) +
      scale_y_continuous(labels = fmt_axis) +
      theme_chapter(by_size(size, 10, 9, 10.7)) +
      theme(axis.line.x = element_blank(), axis.ticks.x = element_blank())
    if (size == "small") return(p + scale_x_continuous(breaks = c(a, z), expand = expansion(add = c(0, 3.4))) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.05))) + coord_cartesian(clip = "off") +
      theme(axis.text.y = element_blank(), panel.grid.major = element_blank(), plot.margin = margin(6, 2, 2, 10)))
    # the chart area ends at the last year and the labels stand in the margin
    # beside it, so the grid lines stop at the areas and never run under a label
    p + scale_x_continuous(breaks = a:z) + scale_y_continuous(breaks = c(0, grid_y), labels = fmt_axis) +
      theme(panel.grid.major = element_blank()) +
      coord_cartesian(xlim = c(a - 0.35, z), ylim = c(0, max(long$hi) * 1.05), expand = FALSE, clip = "off") +
      theme(plot.margin = margin(6, 150, 4, 4))
  }
}

# Articles at institutions that take part in an agreement and at the others in the country,
# side by side on one scale, below each other on a phone. `d`: participation-by-year,
# `run`: the agreements of the page, whose terms are grey areas, `place`: country or region
participation_chart <- function(d, run, place, from) {
  groups <- c(participating = "Participating institutions", other = paste("Other institutions in", from))
  d <- mutate(d, group = factor(groups[institutions], groups)) |> arrange(group, pub_year)
  yy <- sort(unique(d$pub_year)); a <- min(yy); z <- max(yy); top <- max(d$articles)
  d$tooltip <- vapply(seq_len(nrow(d)), \(i) with(d[i, ], tip(paste(group, year_name(pub_year), sep = ", "),
    tip_row(type_lab[["full_oa"]], comma(fully_open), pct(fully_open / articles), colour = type_col[["full_oa"]]),
    tip_row(type_lab[["open"]], comma(hybrid_open), pct(hybrid_open / articles), colour = type_col[["open"]]),
    tip_row(type_lab[["closed"]], comma(subscription), pct(subscription / articles), colour = type_col[["closed"]]),
    tip_row("All articles", comma(articles), class = "total"))), "")
  b <- d |> select(group, pub_year, open = hybrid_open, full_oa = fully_open, closed = subscription) |> pivot_longer(c(open, full_oa, closed), names_to = "part", values_to = "n") |>
    mutate(.by = c(group, pub_year), hi = cumsum(n), lo = hi - n)
  at <- \(x) as.integer(format(x, "%Y")) + (as.integer(format(x, "%j")) - 1) / 365 - 0.5
  # the terms stand behind the participating institutions only
  area <- run |> transmute(group = factor(groups[["participating"]], groups), from = pmax(at(start_date), a - 0.5) + 0.02, to = pmin(at(end_date) - 0.02, z + 0.46),
    label = str_replace(agreement_id, "(\\d{4})(?=.)", "\\1\n")) |> filter(to > from)
  grid_y <- scales::breaks_extended(4)(c(0, top)); grid_y <- grid_y[grid_y > 0 & grid_y <= top]
  one <- n_distinct(d$group) == 1
  function(size = "wide") {
    fs <- by_size(size, 3, 2.9)
    ggplot(b) +
      geom_rect(data = area, aes(xmin = from, xmax = to), ymin = 0, ymax = top * 1.3, fill = "#F3F3F3") +
      geom_text(data = area, aes(x = from + 0.07, label = label), y = top * 1.28, hjust = 0, vjust = 1, lineheight = 1, size = fs, colour = ink, family = plot_font) +
      annotate("segment", x = a - 0.5, xend = z + 0.36, y = grid_y, yend = grid_y, colour = goe_grid, linewidth = 0.35) +
      geom_rect(data = filter(b, n > 0), aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = lo, ymax = hi, fill = part), colour = "white", linewidth = 0.2) +
      annotate("segment", x = a - 0.5, xend = z + 0.36, y = 0, yend = 0, colour = ink, linewidth = 0.5) +
      geom_text(data = d, aes(pub_year, articles, label = pct(share_open)), vjust = -0.5, fontface = "bold", size = fs, colour = ink, family = plot_font) +
      geom_rect_interactive(data = d, aes(xmin = pub_year - 0.48, xmax = pub_year + 0.48, ymin = 0, ymax = articles, tooltip = tooltip, data_id = paste(group, pub_year)), fill = "transparent") +
      facet_wrap(~group, nrow = by_size(size, 1, if (one) 1 else 2), drop = TRUE, axes = "all_x") +
      scale_fill_manual(values = type_col) +
      scale_x_continuous(breaks = yy, labels = year_axis, expand = expansion(add = 0.05)) +
      scale_y_continuous(breaks = c(0, grid_y), labels = fmt_axis, limits = c(0, top * 1.3), expand = expansion(0)) +
      theme_chapter(by_size(size, 10, 9)) +
      theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank(), panel.spacing.x = unit(22, "pt"), panel.spacing.y = unit(16, "pt"),
        strip.text = element_text(size = rel(1), margin = margin(b = 6)))
  }
}

# Change by journal type since a year the reader chooses, as in V1: all
# publishers on the left, each publisher in a table on the right. Drawn in
# the browser, so the start year can change. `totals`: pub_year, full_oa,
# open, closed; `pubs`: the same with publisher. On a country page `country` is its
# code, `n_pub` stays empty and `back` is the chapter
# `by`: "publisher", or "country" on a publisher page. The rows are then countries, with
# `codes` (named by country) for the links; `link` and `all` replace the defaults
change_block <- function(totals, pubs, n_pub = NULL, country = NULL, back = "open", by = "publisher", link = NULL, all = NULL, codes = NULL) {
  totals <- filter(totals, pub_year <= y1); pubs <- filter(pubs, pub_year <= y1)  # a change up to a complete year
  yy <- sort(unique(totals$pub_year)); z <- max(yy); many <- c(publisher = "publishers", country = "countries")[[by]]
  three <- \(d) unname(as.list(as.data.frame(t(as.matrix(d[, names(type_col)])))))
  data <- list(end = z, all = all %||% paste(c("All", n_pub, "publishers"), collapse = " "), back = back, by = by, codes = as.list(codes), pages = own_pages(by),
    link = link %||% viewer_url(viewer("year", country = country, at = if (!is.null(country)) sprintf("countries/%s/", country))),
    col = as.list(type_col), lab = as.list(type_lab),
    total = setNames(three(arrange(totals, pub_year)), arrange(totals, pub_year)$pub_year),
    pubs = lapply(split(arrange(pubs, pub_year), arrange(pubs, pub_year)[[by]]), \(d) setNames(three(d), d$pub_year)))
  tagList(
    div(class = "oa-fig-grid oa-change",
      tags$figure(class = "oa-fig",
        div(class = "oa-from", tags$label(`for` = "chg-from", "Change since"),
          tags$select(id = "chg-from", lapply(rev(setdiff(yy, z)), \(y) tags$option(value = y, selected = if (y == min(yy)) NA, y)))),
        tags$figcaption(id = "chg-all-cap"),
        div(id = "chg-all", class = "oa-chg"),
        p(id = "chg-all-note", class = "oa-fig-note")),
      tags$figure(class = "oa-fig",
        tags$figcaption(class = "oa-chg-head", span(id = "chg-pub-cap"),
          tags$input(id = "chg-search", class = "oa-chg-search", type = "search", placeholder = paste("Search", many), `aria-label` = paste("Search", many))),
        div(class = "oa-chg-scroll", tags$table(class = "oa-chg-table",
          tags$thead(tags$tr(tags$th(str_to_title(by)),
            tags$th(class = "num", style = "width:106px", tags$button(type = "button", `data-sort` = "to", id = "chg-th-to")),
            tags$th(class = "num", style = "width:120px", id = "chg-th-oa"),
            tags$th(class = "num", style = "width:82px", tags$button(type = "button", `data-sort` = "change", "Change")),
            tags$th(class = "bar", "By type"))),
          tags$tbody(id = "chg-rows"))))),
    tags$script(type = "application/json", id = "chg-data", HTML(gsub("</", "<\\/", jsonlite::toJSON(data, auto_unbox = TRUE), fixed = TRUE))),
    tags$script(HTML(change_js)))
}
# Once per page, at the top: the tables need it, so it is not deferred
tables_js <- tags$script(src = asset("tables.js"), `data-last` = y1)  # the last complete year
json_data <- function(id, x) tags$script(type = "application/json", id = id, HTML(gsub("</", "<\\/", jsonlite::toJSON(x, auto_unbox = TRUE, digits = NA), fixed = TRUE)))
change_js <- "
document.addEventListener('DOMContentLoaded', function(){
  var D = JSON.parse(document.getElementById('chg-data').textContent), keys = ['full_oa', 'open', 'closed'];
  var from = document.getElementById('chg-from'), search = document.getElementById('chg-search'), sort = 'to';
  var pages = oaTables.pager(document.getElementById('chg-rows').closest('.oa-chg-scroll'), draw);
  var big = Object.keys(D.total).some(function(y){ return D.total[y][0] + D.total[y][1] + D.total[y][2] >= 1e6; });
  var M = function(x){ return big ? (x / 1e6).toFixed(2) + 'M' : (x / 1e3).toFixed(1) + 'k'; };
  var sign = function(x, f){ return (x < 0 ? '\u2212' : '+') + f(Math.abs(x)); };
  var C = function(x){ return Math.round(x).toLocaleString('en-US'); };
  var esc = function(s){ return String(s).replace(/[&<>\"']/g, function(c){ return '&#' + c.charCodeAt(0) + ';'; }); };
  var mark = function(c){ return \"<i class='oa-tip-mark' style='background:\" + (c || 'transparent') + \"'></i>\"; };
  var row = function(l, v, c, cls){ return \"<tr class='\" + (cls || '') + \"'><td>\" + mark(c) + l + \"</td><td class='num'>\" + v + '</td></tr>'; };
  var tip = function(t, rows){ return \"<div class='oa-tip'><b>\" + esc(t) + '</b><table>' + rows + '</table></div>'; };
  var sum = function(v){ return v[0] + v[1] + v[2]; };
  function draw(){
    var y0 = +from.value, z = D.end, a = D.total[y0], b = D.total[z];
    var ch = keys.map(function(k, i){ return b[i] - a[i]; });
    // all publishers: one bar per journal type, from the zero line
    var lo = Math.min(0, Math.min.apply(null, ch)), hi = Math.max(0, Math.max.apply(null, ch)), w = hi - lo || 1;
    var X = function(v){ return 78 * (v - lo) / w; };
    document.getElementById('chg-all-cap').textContent = D.all + ', change ' + y0 + ' to ' + z;
    document.getElementById('chg-all').innerHTML = keys.map(function(k, i){
      var c = ch[i], l = X(Math.min(0, c)), r = X(Math.max(0, c));
      var t = tip(D.lab[k], row(y0, C(a[i])) + row(z, C(b[i])) + row('Change', sign(c, C), null, 'total'));
      return \"<div class='oa-chg-row' data-tip=\\\"\" + esc(t) + \"\\\"><span>\" + D.lab[k] + \"</span><span class='oa-chg-track' style='--z:\" + X(0) + \"%'>\" +
        \"<i style='left:\" + l + '%;width:' + Math.max(r - l, 0.3) + '%;background:' + D.col[k] + \"'></i><b style='left:calc(\" + r + \"% + 6px)'>\" + sign(c, M) + '</b></span></div>';
    }).join('');
    document.getElementById('chg-all-note').textContent = M(sum(a)) + ' articles in ' + y0 + ', ' + M(sum(b)) + ' in ' + z + '.';
    // each publisher: articles in the end year, change, and the change by type on one scale
    document.getElementById('chg-pub-cap').textContent = 'By ' + D.by + ': articles in ' + z + ', change since ' + y0;
    document.getElementById('chg-th-to').textContent = 'Articles ' + z;
    document.getElementById('chg-th-oa').textContent = 'Open access ' + z;
    var q = search.value.trim().toLowerCase();
    var rows = Object.keys(D.pubs).map(function(n){
      var p = D.pubs[n], u = p[y0] || [0, 0, 0], v = p[z] || [0, 0, 0];
      var d = keys.map(function(k, i){ return v[i] - u[i]; });
      return { n: n, to: sum(v), from: sum(u), change: sum(v) - sum(u), d: d, oa: sum(v) ? (v[0] + v[1]) / sum(v) : null };
    });
    var neg = Math.min.apply(null, rows.map(function(r){ return r.d.filter(function(x){ return x < 0; }).reduce(function(s, x){ return s + x; }, 0); }));
    var pos = Math.max.apply(null, rows.map(function(r){ return r.d.filter(function(x){ return x > 0; }).reduce(function(s, x){ return s + x; }, 0); }));
    var S = function(v){ return 2 + 156 * (v - neg) / ((pos - neg) || 1); };
    rows = rows.filter(function(r){ return (r.to > 0 || r.from > 0) && (!q || r.n.toLowerCase().indexOf(q) >= 0); })
               .sort(function(p, r){ return r[sort] - p[sort]; });
    document.getElementById('chg-rows').innerHTML = pages.show(rows).map(function(r){
      var up = 0, dn = 0, rects = keys.map(function(k, i){
        var x = r.d[i], s, e;
        if (x >= 0) { s = up; e = up + x; up = e; } else { e = dn; s = dn + x; dn = s; }
        return \"<rect x='\" + S(s).toFixed(2) + \"' y='4' height='12' width='\" + Math.max(S(e) - S(s), 0).toFixed(2) + \"' fill='\" + D.col[k] + \"'/>\";
      }).join('');
      var t = tip(r.n, row('Articles ' + y0, C(r.from)) + row('Articles ' + z, C(r.to)) +
        keys.map(function(k, i){ return row(D.lab[k], sign(r.d[i], C), D.col[k]); }).join('') + row('Change', sign(r.change, C), null, 'total'));
      var own = D.pages[r.n];
      return \"<tr><td><a class='oa-chg-link\" + (own ? ' oa-own' : '') + \"' title='\" + esc(r.n) + (own ? ' has its own page' : ': numbers in the data viewer') + \"' href='\" + (own || D.link + '&' + keep() + (D.by === 'country' ? '&country=' + D.codes[r.n] : '&publisher=' + enc(r.n))) + \"'>\" + esc(r.n) + '</a></td>' + \"<td class='num'>\" + C(r.to) + \"</td><td class='num'><b>\" + (r.oa == null ? '\u2013' : Math.round(100 * r.oa) + '%') + \"</b></td><td class='num'>\" + sign(r.change, C) + '</td>' +
        \"<td class='bar'><svg viewBox='0 0 160 20' width='160' height='20' role='img' aria-label='Change by journal type' data-tip=\\\"\" + esc(t) + \"\\\">\" + rects +
        \"<line x1='\" + S(0).toFixed(2) + \"' x2='\" + S(0).toFixed(2) + \"' y1='0' y2='20' stroke='#333333'/></svg></td></tr>\";
    }).join('') || \"<tr><td colspan='5' class='oa-fig-note'>No \" + D.by + \" found.</td></tr>\";
    document.querySelectorAll('.oa-chg-table [data-sort]').forEach(function(btn){ btn.setAttribute('aria-pressed', btn.dataset.sort === sort); });
  }
  // the way back from the data viewer brings the start year, search and order along
  function enc(s){ return encodeURIComponent(s).replace(/'/g, '%27'); }
  function keep(){ var f = search.value.trim();
    return 'back=' + D.back + '&since=' + from.value + (f ? '&find=' + enc(f) : '') + (sort === 'to' ? '' : '&sort=' + sort) + (pages.page ? '&page=' + (pages.page + 1) : ''); }
  var back = new URLSearchParams(location.hash === '#' + D.back ? location.search : '');
  if ([].some.call(from.options, function(o){ return o.value === back.get('since'); })) from.value = back.get('since');
  if (back.get('find')) search.value = back.get('find').slice(0, 80);
  if (back.get('sort') === 'change') sort = 'change';
  if (/^\\d{1,2}$/.test(back.get('page') || '')) pages.page = back.get('page') - 1;
  from.addEventListener('change', draw); search.addEventListener('input', function(){ pages.page = 0; draw(); });
  document.querySelectorAll('.oa-chg-table [data-sort]').forEach(function(btn){ btn.addEventListener('click', function(){ sort = btn.dataset.sort; pages.page = 0; draw(); }); });
  draw();
});"

# Rows of dots on one scale from 0 to 100%, sized by articles. `d`: row (ordered
# factor), id, name, n, share, tooltip. `marks`: row, share and label of a
# reference line. The `n_lab` largest dots of each row are named. `mark`: id of
# a dot that is always named and drawn in black. `go` in `d`: where a click leads.
strip_chart <- function(d, marks, n_lab = 6, mark = NULL) {
  d$mark <- d$id %in% mark
  rows <- levels(d$row); d$y <- length(rows) - as.integer(d$row); marks$y <- length(rows) - as.integer(factor(marks$row, rows))
  d <- d |> mutate(.by = row, rel = n / max(n), rk = rank(-n, ties.method = "first"))
  function(size = "wide") {
    fs <- by_size(size, 3, 2.7, 3.2); clicks <- "go" %in% names(d) && size == "wide"
    p <- ggplot(d, aes(share, y)) +
      annotate("segment", x = 0, xend = 1, y = seq_along(rows) - 1, yend = seq_along(rows) - 1, colour = track, linewidth = 0.5) +
      geom_point_interactive(data = if (clicks) mutate(arrange(d, desc(n)), tooltip = paste0(tooltip, click_hint)) else arrange(d, desc(n)),
                             if (clicks) aes(size = rel, tooltip = tooltip, data_id = id, onclick = go) else aes(size = rel, tooltip = tooltip, data_id = id), shape = 21, colour = "white", stroke = by_size(size, 0.35, 0.3, 0.15), fill = dot_col, alpha = 0.4) +
      geom_point_interactive(data = filter(d, mark), aes(size = rel, tooltip = tooltip, data_id = id), shape = 21, colour = "white", stroke = by_size(size, 0.35, 0.3, 0.15), fill = "#111111") +
      geom_segment(data = marks, aes(x = share, xend = share, y = y - 0.2, yend = y + 0.24), colour = ref_col, linewidth = 0.6) +
      # near 0% the label would be cut off or cross the row name: move it right
      geom_text(data = mutate(marks, label = if (size == "small" && "short" %in% names(marks)) short else label, low = share < 0.12, lx = if_else(low, by_size(size, 0, 0, 0.36), share), ly = y + if_else(low, by_size(size, 0.27, 0.25, 0.5), 0.27)),
                aes(x = lx, y = ly, label = label, hjust = if_else(low, 0, 0.5)), vjust = 0, size = fs, colour = ref_col, family = plot_font) +
      annotate("text", x = 0, y = length(rows) - seq_along(rows) + by_size(size, 0.46, 0.5, 0.42), label = rows, hjust = 0, vjust = 0, size = fs, fontface = "bold", colour = ink, family = plot_font)
    if (size != "small") p <- p + ggrepel::geom_text_repel(data = filter(d, mark | rk <= by_size(size, n_lab, min(n_lab, 3))), aes(label = name, fontface = if_else(mark, "bold", "plain")), seed = 4, size = fs, colour = ink, bg.color = "white", bg.r = 0.18,
      family = plot_font, nudge_y = -0.3, direction = "both", box.padding = 0.2, force = 1.5, min.segment.length = 0.1, segment.size = 0.25, segment.colour = "#9A9A9A", max.overlaps = Inf)
    p + scale_size_area(max_size = by_size(size, 11, 7, 4.5)) +
      scale_x_continuous(labels = scales::label_percent(), breaks = by_size(size, seq(0, 1, 0.25), seq(0, 1, 0.25), c(0, 0.5, 1)), limits = c(0, 1), expand = expansion(add = 0.03)) +
      scale_y_continuous(limits = c(by_size(size, -0.5, -0.5, -0.25), length(rows) - 0.25), breaks = NULL) +
      coord_cartesian(clip = "off") + theme_chapter(by_size(size, 10, 9, 10.7)) + theme(panel.grid.major = element_blank(), plot.margin = if (size == "small") margin(6, 11, 2, 5) else margin(4, 4, 2, 2))
  }
}

# Licence mix per year as 100% columns. `d`: pub_year, group, cc_by, other_cc,
# nc_nd, none, from licence_rows(). The small chart adds the groups up. `query`: as in split_chart()
lic_name <- c(cc_by = "CC BY", other_cc = "Other CC licence", nc_nd = "CC BY-NC-ND", none = "No CC licence in Crossref")
lic_parts <- names(lic_name)
# `d`: a table from licences() in indicators.R
licence_rows <- function(d) d |> transmute(pub_year, group = factor(journal_type, c("hybrid", "fully open"), c("Hybrid journals", "Fully open journals")),
  cc_by, other_cc = cc_licensed - cc_by - cc_by_nc_nd, nc_nd = cc_by_nc_nd, none = no_licence, cc_licensed, open_access)
# Licences on a diverging scale, the same in every licence chart: CC BY
# salmon red (as in V1), the only strong colour; other CC licences and CC BY-NC-ND in soft greys.
# Panel titles in ink, so CC BY stays the only colour in the chart. Without a licence: dark grey
lic_col <- c(cc_by = "#BF5A48", other_cc = "#E6E6E6", nc_nd = "#BDBDBD", none = "#7A7A7A")
type_text <- c(`Hybrid journals` = ink, `Fully open journals` = ink)
lic_fill <- function(part, group) unname(lic_col[part])
licence_chart <- function(d, query = NULL) {
  d <- filter(d, pub_year <= y1)
  shape <- function(d) d |> pivot_longer(all_of(lic_parts), names_to = "part", values_to = "n") |>
    mutate(.by = c(pub_year, group), share = n / sum(n), hi = cumsum(share), lo = hi - share)
  a <- min(d$pub_year); z <- max(d$pub_year)
  function(size = "wide") {
    if (size == "small") d <- summarise(d, .by = pub_year, group = "All", across(all_of(lic_parts), sum))
    b <- shape(d) |> mutate(fill = lic_fill(part, group)); fs <- by_size(size, 3, 2.7, 3.2); last <- filter(b, pub_year == z)
    tips <- b |> summarise(.by = c(pub_year, group), tooltip = tip(paste(first(group), first(pub_year)),
      paste0(rev(tip_row(lic_name[part], comma(n), pct(share), colour = fill)[n > 0 | part != "none"]), collapse = ""), tip_row("Open access articles", comma(sum(n)), class = "total")))
    lab <- filter(b, part == "cc_by"); if (size == "small") lab <- filter(lab, pub_year %in% c(a, z))
    p <- ggplot(b) +
      geom_rect(aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = lo + 0.004, ymax = hi - 0.004, fill = fill)) +
      geom_text(data = lab, aes(pub_year, hi - 0.03, label = pct(share)), vjust = 1, colour = "white", fontface = "bold", size = by_size(size, 3, 2.4, 1.9), family = plot_font) +
      geom_rect_interactive(data = tips, aes(xmin = pub_year - 0.48, xmax = pub_year + 0.48, ymin = 0, ymax = 1, tooltip = tooltip, data_id = paste(group, pub_year)), fill = "transparent") +
      (if (!is.null(query) && size == "wide") geom_rect_interactive(
        data = filter(b, n > 0) |> left_join(tips, by = c("pub_year", "group")) |>
          mutate(tooltip = paste0(tooltip, click_hint), go = to_number(paste0(query, "&access=", if_else(group == "Hybrid journals", "hybrid", "fully"), "%20open%20access"), recode(part, nc_nd = "cc_by_nc_nd", none = "no_licence"), year = pub_year)),
        aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = lo, ymax = hi, tooltip = tooltip, data_id = paste(group, pub_year, part), onclick = go), fill = "transparent")) +
      scale_fill_identity() + scale_y_continuous(breaks = NULL, expand = expansion(0.01)) +
      coord_cartesian(clip = "off") + theme_chapter(by_size(size, 10, 9, 10.7)) + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
    # labels at the last year, from the top down, each at least `gap` below the one above
    apart <- \(x, gap) { o <- order(-x); y <- x[o]; for (i in seq_along(y)[-1]) y[i] <- min(y[i], y[i - 1] - gap); x[o] <- y; x }
    last <- last |> mutate(.by = group, at = apart((lo + hi) / 2, by_size(size, 0.055, 0.055, 0.09)))
    # articles without a licence have a label if they were ever more than a thin line
    if (size == "small") return(p + geom_text(data = filter(last, part != "none" | max(b$share[b$part == "none"]) > 0.05), aes(z + 0.5, at, label = c(cc_by = "CC BY", other_cc = "Other", nc_nd = "NC-ND", none = "No licence")[part]), hjust = 0, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = c(a, z), expand = expansion(add = c(0.1, 2.5))) + theme(plot.margin = margin(2, 2, 2, 2)))
    # panel titles in the colour of the journal type
    p <- p + facet_wrap(~group, nrow = by_size(size, 1, 2)) + theme(strip.text = element_blank(), panel.spacing.x = unit(26, "pt")) +
      geom_text(data = distinct(b, group), aes(a - 0.4, 1.035, label = group, colour = group), hjust = 0, vjust = 0, fontface = "bold", size = fs, family = plot_font) +
      scale_colour_manual(values = type_text, guide = "none")
    if (size == "narrow") return(p + scale_x_continuous(breaks = unique(d$pub_year)))
    p + geom_text(data = filter(last, as.integer(group) == max(as.integer(group)), part != "none" | n > 0), aes(z + 0.5, at, label = lic_name[part]), hjust = 0, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = unique(d$pub_year)) + theme(plot.margin = margin(6, 150, 4, 4))
  }
}

# Licences per year by journal type, for all publishers or the one the reader
# picks; drawn in the browser by assets/licences.js. `query`: the numbers in the data
# viewer, from viewer(). `all`: licences-by-year, `pubs`: licences-by-publisher.
# Without `pubs`, as on the page of an agreement, there is no field to pick one.
# `by`: "country" on a publisher page, where the reader picks a country
# `none`: said in place of the columns for fully open journals, if an agreement has none
licence_block <- function(query, all, pubs = NULL, n_pub = 1, by = "publisher", none = NULL) {
  if (by == "country") pubs <- mutate(select(pubs, -publisher), publisher = country)
  if (!is.null(pubs)) pubs <- filter(pubs, .by = publisher, sum(open_access) > 0)
  four <- \(d) lapply(split(d, d$pub_year), \(r) unname(colSums(licence_rows(r)[lic_parts])))
  per <- \(d) list(hybrid = four(filter(d, journal_type == "hybrid")), full = four(filter(d, journal_type == "fully open")))
  data <- compact(list(years = sort(unique(all$pub_year)), n = n_pub, by = by, link = viewer_url(query),
    col = as.list(lic_col), lab = as.list(lic_name),
    none = none, all = per(all), pubs = if (!is.null(pubs)) lapply(split(pubs, pubs$publisher), per)))
  panel <- \(id, name) tags$figure(class = "oa-fig", tags$figcaption(name), div(id = id, class = "oa-lic-plot", role = "img", `aria-label` = paste("CC BY share per year in", tolower(name))))
  tagList(
    div(class = "oa-lic-head",
      if (!is.null(pubs)) div(class = "oa-from", tags$label(`for` = "lic-pub", str_to_title(by)),
        # type to find a publisher or country; empty means all
        tags$input(id = "lic-pub", type = "search", list = "lic-pubs", autocomplete = "off", spellcheck = "false",
          placeholder = if (by == "country") "All countries" else sprintf("All %d publishers", n_pub)),
        tags$datalist(id = "lic-pubs", lapply(sort(names(data$pubs)), \(x) tags$option(value = x)))),
      # one legend for both panels
      div(class = "oa-lic-legend", lapply(lic_parts, \(k) span(tags$i(style = sprintf("background:%s", lic_col[[k]])), lic_name[[k]])))),
    div(class = "oa-lic", panel("lic-hybrid", "Hybrid journals"), panel("lic-full", "Fully open journals")),
    tags$script(type = "application/json", id = "lic-data", HTML(gsub("</", "<\\/", jsonlite::toJSON(data, auto_unbox = TRUE), fixed = TRUE))),
    tags$script(src = asset("licences.js"), defer = NA))
}

# One line below each chart, the same everywhere: source, release, then the numbers in the
# data viewer (`query`, from viewer()) and as a file. What counts and what the data cannot
# show stands once per page, in how_block()
source_text <- function(release, more = NULL) sprintf("Source: OA Forward Registry, Journal Checker Tool, Crossref, OpenAlex%s. Release %s. First authors.", if (is.null(more)) "" else paste0(", ", more), release)
use_data <- function(file, release, query = NULL, dir = paste0(site_root, "figures"), more = NULL) div(class = "oa-use",
  div(class = "oa-source-line", span(class = "oa-use-rel", source_text(release, more)), " ",
    span(class = "oa-use-links",
      # "Data viewer" opens the numbers there, as in the top menu; "CSV" downloads the file
      if (!is.null(query)) a(class = "oa-open-query", href = viewer_url(query), "Data viewer"),
      lapply(file, \(f) if (endsWith(f, ".parquet")) a(href = paste0(dir, "/", f), download = NA, title = paste("Download", f), "Parquet, all years") else a(href = sprintf("%s/%s.csv", dir, f), download = NA, title = paste0("Download ", f, ".csv"), if (length(file) > 1) paste("CSV", names(file)[file == f] %||% sub("^.*-by-", "by ", f)) else "CSV")),
      a(href = "#how", "Methods"))))

# The methods note, last chapter of every page and the only place for caveats.
# `articles`: which articles the page covers; `has`: the entries it needs;
# `left_out`: publishers below hybrid_min; `kb`: institutions as coded by the KB;
# `countries`: added to that entry; `extra`: entries of its own
how_block <- function(release, articles, has = NULL, left_out = NULL, kb = FALSE, countries = NULL, extra = NULL) {
  entry <- \(title, ...) div(tags$b(title), p(...))
  tags$section(id = "how", class = "oa-chapter oa-how",
    h2("Methods"),
    p(class = "oa-intro", "Independent analysis based on open research information. The figures show trends. Treat exact numbers with care."),
    div(class = "oa-about oa-how-list",
      entry("Articles", articles, if (length(left_out)) sprintf(" These publishers have at least 5%% hybrid articles. Below that, and not included: %s.", knitr::combine_words(left_out))),
      entry(indicators$open$name, indicators$open$text),
      entry(indicators$closed$name, indicators$closed$text),
      entry(indicators$eligible$name, indicators$eligible$text),
      entry("Year", "Publication date in Crossref.", if (length(so_far)) sprintf(" %d covers articles up to the release of %s. Rankings and changes use %d.", so_far, release, y1)),
      if ("Countries" %in% has) entry("Countries", "By the first author's institution, from OpenAlex. An article counts once for each country, so countries can add up to more than the total. Articles without a known country are only in the total.", countries),
      if ("Income groups" %in% has) entry("Income groups", "As used by Elsevier, based on the World Bank classification. China is shown on its own."),
      if ("Institutions" %in% has) entry("Institutions", "By first author, from OpenAlex. An article counts once for each institution, so institutions can add up to more than the total. NA: no institution in OpenAlex.",
        if (kb) " German institutions and sectors follow the Kompetenznetzwerk Bibliometrie (KB): universities count with their hospital, Max Planck and Fraunhofer with their institutes."),
      if ("Participating institutions" %in% has) entry("Participating institutions", "Listed in the agreement, or part of a listed institution. The lists have no dates of joining, so each agreement has one list for its whole term. Years before the first agreement use its list, so the same institutions are compared."),
      if ("Agreements" %in% has) entry("Agreements", "Dates from the OA Forward Registry, lists of institutions and journals from the Journal Checker Tool."),
      if ("Licences and metadata" %in% has) tagList(entry(indicators$licence$name, indicators$licence$text), entry(indicators$metadata$name, indicators$metadata$text)),
      extra,
      entry("Data", sprintf("Release %s, CC0. The data viewer counts from one table with one row per article, shows the query and lists the articles behind a number. ", release),
        a(href = paste0(site_root, "figures/README.md"), "All columns"))),
    p(class = "oa-how-links", "More detail: ",
      a(href = paste0(site_root, "countries/"), "Countries"), " | ", a(href = paste0(site_root, "publishers/"), "Publishers"), " | ", a(href = paste0(site_root, "agreements/"), "Agreements"), " | ",
      a(href = paste0(site_root, "journals/"), "Journals"), " | ", a(href = paste0(site_root, "data/"), "Data viewer")))
}

# The largest of `steps` that at least `rows` values reach, else the smallest step
at_least <- function(n, steps, rows) c(steps[vapply(steps, \(s) sum(n >= s) >= rows, NA)], min(steps))[1]

# ---- Names --------------------------------------------------------------------

short_country <- function(cc) recode(country_name(cc), `United Kingdom` = "UK", `United States` = "USA", `South Korea` = "Korea", `Hong Kong SAR China` = "Hong Kong")

# "in the United States", but "in Germany"
the_country <- function(cc) paste0(if_else(cc %in% c("US", "GB", "NL", "AE", "PH"), "the ", ""), country_name(cc))
# Where a country leads: to its page if it has one, else to the data viewer
country_href <- function(cc) if_else(cc %in% country_pages$country_code, paste0(site_root, "countries/", cc, "/"), viewer_url(paste0(viewer("year"), "&country=", cc)))

publisher_href <- function(pub) {
  page <- publisher_pages$page[match(pub, publisher_pages$publisher)]
  if_else(is.na(page), viewer_url(paste0(viewer("year"), "&publisher=", enc(pub))), paste0(site_root, "publishers/", page, "/"))
}
# On a country or publisher page: to the page if there is one, else to the numbers of
# this pair. `query`: from viewer(), `what`: "publisher" or "country"
or_viewer <- function(href, query, what) \(x) { h <- href(x); if_else(str_detect(h, fixed("/data/#")), viewer_url(paste0(query, "&", what, "=", enc(x))), h) }
# A name in a table. Same rule everywhere: a name with a page leads to it and is
# set in bold (.oa-own in components.css); any other link leads to the data viewer
name_link <- function(href, name) {
  own <- !str_detect(href, fixed("/data/#"))
  a(class = paste("oa-who-link", if (own) "oa-own"), href = href, title = if (own) paste(name, "has its own page") else "Numbers in the data viewer", name)
}
own_note <- function(what) paste0(" ", what, " in bold have their own page.")
# Names and addresses of the pages, for tables drawn in the browser
own_pages <- function(by) if (by == "country") with(country_pages, as.list(setNames(country_href(country_code), country_name(country_code)))) else as.list(setNames(publisher_href(publisher_pages$publisher), publisher_pages$publisher))

# Chapter 3: the V1 table. One row per publisher or country, listed by size:
# articles, share of all, open access split into hybrid and fully open, and the
# agreement estimate in grey (all shares of all articles). Mini columns per
# year; a click on a row opens the numbers per year. The name links to the
# data viewer. `d` has one row per key and year (as_parts), `all_totals` the
# articles of all publishers or all countries per year.
# Mini columns and the numbers per year are drawn by tables.js from who_data().
# `order`: a fixed row order (income groups) instead of by size; `link` NULL: no link
who_data <- function(..., all_totals) {
  per <- function(d) {
    d <- complete(select(d, key, name, pub_year, total, closed, open, full_oa, agr, full_agr, covered), nesting(key, name), pub_year = years,
                  fill = list(total = 0, closed = 0, open = 0, full_oa = 0, agr = 0, full_agr = 0, covered = 0)) |> arrange(key, pub_year)
    lapply(split(d, d$key), \(r) list(name = r$name[1], v = unname(as.matrix(transmute(r, total, closed, open, full_oa, agr + full_agr + covered)))))
  }
  json_data("who-data", list(years = years, all = arrange(all_totals, pub_year)$all_total, col = as.list(type_col),
    lab = list(closed = "Subscription", open = "Hybrid open access", full_oa = "Fully open access"), keys = do.call(c, lapply(list(...), per))))
}
who_table <- function(d, all_totals, what, link, id, search, order = NULL) {
  zero <- c("total", "closed", "open", "full_oa", "oa", "agr", "full_agr", "covered")
  d <- d |>
    complete(nesting(key, name), pub_year = years, fill = setNames(as.list(rep(0, length(zero))), zero)) |>
    mutate(hybrid = open) |> left_join(all_totals, by = "pub_year") |> arrange(key, pub_year)
  rows <- d |> filter(pub_year == y1, total > 0) |>
    transmute(key, name, total, share_all = total / all_total, oa = oa / total, hybrid = hybrid / total,
              full = full_oa / total, agr = (agr + full_agr + covered) / total)  # with subscription articles, as in the tables by journal and institution
  if (!is.null(order)) rows <- arrange(rows, factor(name, order))
  rows$trend <- 0  # drawn by tables.js
  p0 <- reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US")
  rc <- \(name, width, format = p0, ...) reactable::colDef(name = name, align = "right", width = width, searchable = FALSE, format = format, ...)
  oa_reactable(rows, elementId = id, sort = if (is.null(order)) "total", searchable = is.null(order),
    language = reactable::reactableLang(searchPlaceholder = search, pageSizeOptions = "Show {rows}"),
    showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
    details = reactable::colDef(html = TRUE, details = reactable::JS("(r) => oaTables.whoYears(r.values.key)")), onClick = "expand", rowStyle = list(cursor = "pointer"),
    columns = list(
      key = reactable::colDef(show = FALSE, searchable = FALSE),
      name = reactable::colDef(name = what, minWidth = 200,
        cell = if (!is.null(link)) \(value, index) { h <- link(rows$key[index]); if (is.na(h)) value else name_link(h, value) }),
      total = rc(paste("Articles,", y1), 112, reactable::colFormat(separators = TRUE, locales = "en-US")),
      share_all = rc("Share of all", 92),
      oa = rc("Open access", 100, style = list(fontWeight = 600)),
      hybrid = rc("Hybrid", 74),
      full = rc("Fully open access", 86),
      agr = rc("Eligible (est.)", 118, class = "oa-est", headerClass = "oa-est"),
      trend = reactable::colDef(name = "Trend", html = TRUE, align = "left", cell = reactable::JS("(c) => oaTables.whoTrend(c.row.key)"), sortable = FALSE, searchable = FALSE, minWidth = 220)))
}

# Income groups as used by Elsevier (based on the World Bank), as in V1; China
# has no Elsevier group and is shown on its own. `d`: one row per country and
# year (as_parts), all countries, not only those listed
income_levels <- c("High-income", "China", "Upper-middle income 1", "Upper-middle income 2", "Upper-middle income 3", "Lower-middle income", "Low-income", "Not classified")
by_income <- function(d) d |>
  left_join(read_tsv("site/R/wb_data.tsv", na = "", show_col_types = FALSE) |> transmute(country_code = iso2c, income = trimws(income_group_els)), by = "country_code") |>
  mutate(name = case_when(country_code == "CN" ~ "China", is.na(income) | income == "" ~ "Not classified", TRUE ~ income), key = name) |>
  summarise(.by = c(pub_year, key, name), across(c(total, closed, open, full_oa, oa, agr, full_agr, covered), sum))

# The way to the data viewer and back keeps the tab and the search. On a publisher
# page, the chapter is "countries" and the links name it already
who_js <- tags$script(HTML("
(function () {
  var who = document.getElementById('who'), root = who || document.getElementById('countries'); if (!root) return;
  var q = new URLSearchParams(location.search), where = /\\/(countries|publishers)\\//.exec(location.pathname);
  var state = function (id) { try { return Reactable.getState(id).searchValue || ''; } catch (e) { return ''; } };
  // capture: the click on a name only leads to the data viewer, it does not open the row
  root.addEventListener('click', function (e) {
    var a = e.target.closest('a.oa-who-link'); if (!a) return;
    e.stopPropagation();
    if (a.getAttribute('href').indexOf('#') < 0) return; // to a country page
    var panel = a.closest('[role=tabpanel]') || root, t = panel.querySelector('.reactable');
    var tab = Math.max(0, [].indexOf.call(root.querySelectorAll('[role=tabpanel]'), panel));
    var find = state(t && t.id);
    a.href = (who ? a.getAttribute('href').replace(/&back=.*/, '') + '&back=who' + (where ? '&at=' + where[1] + '/' : '') : a.getAttribute('href').replace(/&(tab|wfind)=[^&]*/g, '')) + (tab ? '&tab=' + ['income', 'countries'][tab] : '') + (find ? '&wfind=' + encodeURIComponent(find) : '');
  }, true);
  var at = ['income', 'countries'].indexOf(q.get('tab'));
  if (at > 0) { var b = root.querySelectorAll('[role=tab]')[at]; if (b) b.click(); }
  var find = q.get('wfind'); if (!find) return;
  var id = ['who-countries', 'who-publishers', 'country-table'].find(function (x) { return document.getElementById(x); }), n = 0;
  (function set() { try { Reactable.setSearch(id, find); } catch (e) { if (n++ < 40) setTimeout(set, 100); } })();
})();"))

# Chapter 4, part 1: licence metadata gaps, laid out as in hoaddash. One table: each
# publisher with its open access share in hybrid journals by Crossref and by OpenAlex, and the
# difference, for a year. Drawn by gap.js. `d`: licences-crossref-openalex
gap_block <- function(d) {
  rows <- d |> mutate(v = paste(articles, open_crossref, open_openalex, sep = ",")) |> complete(publisher, pub_year = years, fill = list(v = "")) |>
    arrange(publisher, pub_year) |> summarise(.by = publisher, v = paste(v, collapse = ";")) |> deframe() |> as.list()
  field <- function(id, label, control) div(class = "oa-jf", tags$label(`for` = id, label), control)
  num <- \(w, k, title) tags$th(class = "num", style = sprintf("width:%s", w), tags$button(type = "button", `data-sort` = k, title))
  tagList(
    div(class = "oa-jfs oa-gap-fields",
      field("gap-search", "Publisher", tags$input(id = "gap-search", type = "search", placeholder = "All publishers", autocomplete = "off", spellcheck = "false")),
      field("gap-year", "Publication year", tags$select(id = "gap-year", year_options(years)))),
    div(class = "oa-chg-scroll oa-gaps", tags$table(class = "oa-chg-table",
      tags$thead(tags$tr(tags$th("Publisher"), num("24%", "cr", "Crossref, % OA"), num("24%", "ox", "OpenAlex, % OA"), num("24%", "d", "Difference"))),
      tags$tbody(id = "gap-rows"))),
    json_data("gap-data", list(years = years, pages = own_pages("publisher"), col = list(cr = md_col, ox = "#A6A6A6"), pubs = rows)),
    tags$script(src = asset("gap.js"), defer = NA))
}

# Country pages: the estimate next to OpenAPC, laid out like gap_block(). Left: all
# publishers per year. Above the line the estimate, below it the articles only
# OpenAPC has, in grey as OpenAlex there. Right: each publisher in a year you
# choose, drawn by openapc.js. `d`: the table openapc-by-publisher, `first`: that year.
# `by`: "country" on a publisher page, "institution" on the page of an agreement; `total`:
# openapc-by-year there, as an article can count for two countries or institutions
apc_col <- c(both = md_col, est = "#CBE0DF", only = "#A6A6A6")
apc_lab <- c(both = "In both", est = "Only in the estimate", only = "Only in OpenAPC")
apc_counts <- function(d) d |> transmute(pub_year, key = if ("key" %in% names(d)) key else NA, both = in_openapc_agreement + in_openapc_apc, est = not_in_openapc, only = only_in_openapc)
# Empty for a year without an estimate, "0%" if nobody has reported
apc_share <- function(both, est) if_else(both + est > 0, pct(both / (both + est)), "")
openapc_chart <- function(d) {
  d <- apc_counts(d) |> summarise(.by = pub_year, across(c(both, est, only), sum)) |> arrange(pub_year)
  d$tooltip <- with(d, tip(year_name(pub_year), tip_row(apc_lab[["est"]], comma(est), colour = apc_col[["est"]]), tip_row(apc_lab[["both"]], comma(both), colour = apc_col[["both"]]),
    tip_row(apc_lab[["only"]], comma(only), colour = apc_col[["only"]]), tip_row("Share of the estimate in OpenAPC", apc_share(both, est), class = "total")))
  a <- min(d$pub_year); z <- max(d$pub_year); top <- max(d$both + d$est); low <- max(d$only); g <- (top + low) * 0.004
  grid_y <- setdiff(scales::breaks_extended(4)(c(-low, top)), 0); grid_y <- grid_y[grid_y < top & grid_y > -low]
  part <- \(k, lo, hi) geom_rect(aes(xmin = pub_year - 0.35, xmax = pub_year + 0.35, ymin = {{ lo }}, ymax = {{ hi }}), fill = apc_col[[k]])
  ggplot(d) + part("both", 0, pmax(both - g, 0)) + part("est", both + g, pmax(both + est, both + g)) + part("only", -only, -pmin(g, only)) +
    annotate("segment", x = a - 0.5, xend = z + 0.35, y = grid_y, yend = grid_y, colour = ink, alpha = 0.12, linewidth = 0.35) +
    annotate("segment", x = a - 0.5, xend = z + 0.35, y = 0, yend = 0, colour = ink, linewidth = 0.5) +
    geom_text(aes(pub_year, both + est, label = apc_share(both, est)), vjust = -0.5, fontface = "bold", size = 3.1, colour = ink, family = plot_font) +
    geom_rect_interactive(aes(xmin = pub_year - 0.45, xmax = pub_year + 0.45, ymin = -only, ymax = both + est, tooltip = tooltip, data_id = pub_year), fill = "transparent") +
    scale_x_continuous(breaks = d$pub_year, labels = year_axis(d$pub_year)) + scale_y_continuous(breaks = c(0, grid_y), labels = \(x) fmt_axis(abs(x)), expand = expansion(mult = c(0.02, 0.09))) +
    theme_chapter(9.5) + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
}
openapc_block <- function(d, first, by = "publisher", total = d, all = "All publishers") {
  many <- c(publisher = "publishers", country = "countries", institution = "institutions")[[by]]
  n <- apc_counts(mutate(d, key = .data[[by]])) |> summarise(.by = c(key, pub_year), across(c(both, est, only), sum)); yy <- sort(unique(n$pub_year)); sums <- apc_counts(total) |> summarise(.by = pub_year, across(c(both, est, only), sum)) |> arrange(pub_year)
  trio <- \(x) setNames(pmap(x[c("both", "est", "only")], \(both, est, only) c(both, est, only)), x$pub_year)
  tagList(
    div(class = "oa-fig-grid oa-change oa-lcmp",
      tags$figure(class = "oa-fig",
        tags$figcaption(sprintf("%s, %d to %d", all, min(yy), max(yy))),
        div(role = "img", `aria-label` = paste0("Open access articles per year. Share of the estimate that is in OpenAPC, and articles only in OpenAPC: ",
          paste(sprintf("%d %s and %s", sums$pub_year, apc_share(sums$both, sums$est), comma(sums$only)), collapse = ", "), "."),
          chapter_girafe(openapc_chart(total), w = 3.5, h = 3.6, hover = hover_bar)),
        div(style = "padding-top:12px", do.call(key_row, setNames(as.list(apc_col[c("est", "both", "only")]), apc_lab[c("est", "both", "only")])))),
      tags$figure(class = "oa-fig",
        div(class = "oa-from", tags$label(`for` = "apc-year", "Year"),
          tags$select(id = "apc-year", year_options(yy, min(first, max(yy))))),
        tags$figcaption(class = "oa-chg-head", span(id = "apc-cap"),
          tags$input(id = "apc-search", class = "oa-chg-search", type = "search", placeholder = paste("Search", many), `aria-label` = paste("Search", many))),
        div(class = "oa-chg-scroll", tags$table(class = "oa-chg-table",
          tags$thead(tags$tr(tags$th(str_to_title(by)),
            tags$th(class = "num", style = "width:84px", tags$button(type = "button", `data-sort` = "n", "Estimate")),
            tags$th(class = "num", style = "width:84px", "In OpenAPC"),
            tags$th(class = "num", style = "width:70px", tags$button(type = "button", `data-sort` = "s", "Share")),
            tags$th(class = "num", style = "width:128px", tags$button(type = "button", `data-sort` = "o", "Only in OpenAPC")))),
          tags$tbody(id = "apc-rows"))))),
    json_data("apc-data", list(by = by, pages = if (by != "institution") own_pages(by) else setNames(list(), character()), col = as.list(apc_col), lab = as.list(apc_lab), pubs = lapply(split(n, n$key), trio))),
    tags$script(src = asset("openapc.js"), defer = NA))
}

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
    if (format(a, "%m-%d") != "01-01" || format(z, "%m-%d") != "12-31") paste(full(a), "to", full(z)) else if (y[1] == y[2]) y[1] else paste(y[1], if (y[2] - y[1] == 1) "and" else "to", y[2])
  }
  when <- \(r) { x <- term(r$start_date, r$end_date); paste(if (str_detect(x, "^\\d")) "for" else "from", x) }
  run <- arrange(run, start_date); ended <- now$end_date <= as.Date(release); one <- nrow(run) == 1
  each <- map_chr(seq_len(nrow(run)), \(i) sprintf("%s (%s)", registry_link(run$agreement_id[i]), term(run$start_date[i], run$end_date[i])))
  paste0("This dashboard presents ", if (str_detect(who, "Library$")) "the ", who, "\u2019s ", if (one) "agreement" else "agreements", " with ", pub,
    if (one) paste0(", ", each) else paste0(" over time, starting with ", each[1], ", followed by ", knitr::combine_words(each[-1], oxford_comma = FALSE)), ". ",
    if (one) "It" else if (ended) paste("The agreement", when(now)) else "The current agreement", " lists ", many(now$institutions, "institution"), " and ", many(now$journals, "journal"), ". ",
    if (ended) "An" else "So far, an", " estimated ", many(sum(of_now$articles), "article"), if (ended) " were" else " have been", " eligible, and ",
    pct(1 - sum(of_now$hybrid_closed_agreement) / sum(of_now$articles)), " of them are open access.")
}

# For the methods note of pages with this comparison
openapc_note <- function() div(tags$b("OpenAPC"), p("Articles that institutions report with their costs, under an agreement or with an article processing charge. Reporting is voluntary. Data of 18 December 2026, Open Database License 1.0."))

# Chapter 4, part 2: the V1 metadata table. One row per publisher with
# CC-licensed articles in the end year; per element the share in that year and
# mini columns for every year on a scale from 0 to 100%.
# `link`: a publisher's numbers in the data viewer
# `what`: "Country" on a publisher page, with the country names in the column `publisher`
md_table <- function(mdp, link = TRUE, what = "Publisher") {
  find <- c(Publisher = "Search publishers", Country = "Search countries")[[what]]
  vars <- metadata_vars  # the same names and order as in the small charts and on agreement pages
  d <- mdp |> complete(publisher, pub_year = years, fill = list(cc_licensed = 0)) |> arrange(publisher, pub_year)
  rows <- d |> filter(pub_year == y1, cc_licensed > 0) |>
    transmute(publisher, cc_licensed, across(all_of(names(vars)), ~ .x / cc_licensed))
  data <- json_data("md-data", list(years = years, vars = as.list(vars), col = md_col,
    pubs = lapply(split(d, d$publisher), \(r) { m <- as.matrix(r[, c("cc_licensed", names(vars))]); m[is.na(m)] <- 0; unname(m) })))
  share_col <- \(v) reactable::colDef(name = vars[[v]], align = "right", minWidth = 150, searchable = FALSE, html = TRUE,
    cell = reactable::JS(sprintf("(c) => oaTables.metadata(c.row.publisher, '%s')", v)))
  tagList(data, oa_reactable(rows, sort = "cc_licensed", searchable = TRUE, elementId = "md-table",
    language = reactable::reactableLang(searchPlaceholder = find, pageSizeOptions = "Show {rows}"),
    showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
    columns = c(list(
      publisher = reactable::colDef(name = what, minWidth = 210,
        cell = \(value) {
          page <- own_pages(str_to_lower(what))[[value]]
          if (!is.null(page)) name_link(page, value)
          else if (link) name_link(viewer_url(viewer("publisher", "metadata", year = y1, back = "metadata", mark = "cc_licensed", row.publisher = value)), value)
          else value
        }),
      cc_licensed = reactable::colDef(name = paste0("CC-licensed, ", y1), align = "right", width = 150, searchable = FALSE,
        format = reactable::colFormat(separators = TRUE, locales = "en-US"))),
      setNames(lapply(names(vars), share_col), names(vars)))))
}

# ---- Country pages ---------------------------------------------------------------

# Articles by publisher and publication model, the largest first. `d`: as_parts()
# with name, tooltip
publisher_chart <- function(d, n_wide = 15) {
  d <- arrange(d, desc(total))
  function(size = "wide") {
    small <- size == "small"; e <- head(d, if (small) 5 else n_wide) |> mutate(y = n() + 1 - row_number())
    fs <- by_size(size, 3, 2.9, 3.2)
    b <- e |> select(y, open, full_oa, closed) |> pivot_longer(-y, names_to = "part", values_to = "n") |>
      arrange(y, match(part, c("open", "full_oa", "closed"))) |> mutate(.by = y, hi = cumsum(n), lo = hi - n)
    half <- if (small) c(-0.4, -0.04) else c(-0.34, 0.34)
    p <- ggplot(b) +
      geom_rect(aes(xmin = lo, xmax = hi, ymin = y + half[1], ymax = y + half[2], fill = part)) +
      geom_rect_interactive(data = e, aes(xmin = 0, xmax = max(total), ymin = y - 0.48, ymax = y + 0.48, tooltip = tooltip, data_id = name), fill = "transparent") +
      geom_text(data = e, aes(total, y + mean(half), label = paste0(pct(oa / total), if_else(y == max(y), " OA", ""))), hjust = -0.1, size = fs, fontface = "bold", colour = ink, family = plot_font) +
      scale_fill_manual(values = type_col) + theme_chapter(by_size(size, 10, 9, 10.7)) +
      theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
    if (small) return(p + geom_text(data = e, aes(0, y + 0.02, label = name), hjust = 0, vjust = 0, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = NULL, expand = expansion(mult = c(0, 0.33))) + scale_y_continuous(breaks = NULL, expand = expansion(add = c(0.05, 0.1))) + theme(plot.margin = margin(2, 2, 2, 2)))
    p + scale_x_continuous(labels = fmt_axis, breaks = scales::breaks_extended(by_size(size, 5, 3)), expand = expansion(mult = c(0, by_size(size, 0.08, 0.2)))) + scale_y_continuous(breaks = e$y, labels = e$name, expand = expansion(add = 0.1)) +
      theme(axis.text.y = element_text(colour = ink, hjust = 0))
  }
}

# Agreements of a country, one row per publisher and consortium with the latest
# record; a click opens all its records. `d`: figures/<CC>/agreements.csv, `until`:
# end of the year of the data release
# "Tohoku University and 9 others" for an agreement that names all its institutions
short_list <- function(x) { all <- str_split_1(x, " *, +"); if (length(all) > 3) span(title = x, sprintf("%s and %d others", all[1], length(all) - 1)) else x }
month_year <- function(x) paste0(month.abb[as.integer(format(x, "%m"))], "\u00a0", format(x, "%Y"))
# `dates` is FALSE if only the year in the agreement ID is known
with_dates <- function(d) if (is.null(d$dates)) mutate(d, dates = TRUE) else d
agreement_rows <- function(d, until, by = "publisher") with_dates(d) |> filter(end_date >= as.Date(paste0(y0, "-01-01"))) |> arrange(end_date, start_date) |>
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
registry_link <- function(id, known = TRUE) if (known) a(href = paste0(registry_url, id, "/"), title = "Entry in the OA Forward Registry", id) else id
# "Wiley agreements in Japan": publisher and country, as the page is not about the consortium
# `region`: from agreement-pages.csv, where an agreement covers only a part of the country
agreement_title <- function(publisher, country_code, n, region = NA) sprintf("%s agreement%s in %s", publisher, if_else(n > 1, "s", ""), coalesce(region, the_country(country_code)))
# The page that has one of these agreements, if any
agreement_page <- function(ids) agreement_pages$page[map_lgl(str_split(agreement_pages$agreements, fixed("|")), \(x) any(x %in% ids))]
agreement_table <- function(d, until, by = "publisher") {
  checked <- by == "publisher" && is.null(d$dates)  # dates from a registry-<CC>.csv
  d <- with_dates(d)
  rows <- agreement_rows(d, until, by) |> transmute(key, first = .data[[by]], consortium, start = if_else(known, format(start), format(start, "%Y")), end = if_else(known, format(end), NA), later, articles, share)
  if (!checked) rows$later <- NULL
  recs <- d |> mutate(key = paste(.data[[by]], consortium, sep = " | ")) |> filter(key %in% rows$key) |> arrange(desc(end_date), desc(start_date)) |>
    mutate(year = pmax(as.integer(format(start_date, "%Y")), pmin(as.integer(format(end_date, "%Y")), y1)))
  data <- json_data("agr-data", list(root = site_root, registry = registry_url, years = c(y0, y2), keys = lapply(split(recs, recs$key), \(r) unname(Map(
    \(id, known, s, e, lists, i, a, o, y) list(id = id, known = known, s = s, e = e, lists = lists, i = i, a = a, o = o, y = y),
    r$agreement_id, r$dates, if_else(r$dates, month_year(r$start_date), format(r$start_date, "%Y")), if_else(r$dates, month_year(r$end_date), "not known"), r$lists, coalesce(r$institutions, 0), coalesce(r$articles, 0), coalesce(r$open_access, 0), r$year)))))
  when <- reactable::JS("(c) => oaTables.month(c.value)")
  col <- \(title, w, ...) reactable::colDef(name = title, align = "right", width = w, searchable = FALSE, ...)  # not `name`: `na` would match it
  tagList(data, oa_reactable(rows, sort = "end", searchable = TRUE, elementId = "agr-table",
    language = reactable::reactableLang(searchPlaceholder = "Search agreements", pageSizeOptions = "Show {rows}"),
    showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
    details = reactable::colDef(width = 30, class = "oa-open-row", html = TRUE, details = reactable::JS("(r) => oaTables.agreements(r.values.key)")), onClick = "expand", rowStyle = list(cursor = "pointer"),
    columns = compact(list(
      key = reactable::colDef(show = FALSE, searchable = FALSE),
      first = reactable::colDef(name = str_to_title(by), minWidth = if (by == "country") 130 else 190),
      consortium = reactable::colDef(name = "Consortium or institution", minWidth = 250, cell = \(value, i) {
        page <- agreement_page(d$agreement_id[paste(d[[by]], d$consortium, sep = " | ") == rows$key[i]])
        tagList(short_list(value), if (length(page)) a(class = "oa-who-link oa-own oa-agr-page", href = paste0(site_root, "agreements/", page, "/"), "Agreement page"))
      }),
      start = col("Starts", 84, cell = when), end = col("Ends", 84, cell = when),
      later = if (checked) reactable::colDef(name = "", width = 128, searchable = FALSE, sortable = FALSE, class = "oa-later"),
      articles = col(sprintf("Eligible (est.), %d to %d", y0, y2), 200, format = reactable::colFormat(separators = TRUE, locales = "en-US"), na = "–"),
      share = col("Open access", 104, style = list(fontWeight = 600), format = reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US"), na = "–")))))
}

# Journals and institutions of a country page, drawn by assets/lists.js from
# figures/<CC>/journals.json.gz and institutions.json.gz when the reader comes near.
# One search per section, at the right above its table.
# `folder`: where the files are in figures/. `agreement`: TRUE on an agreement page.
# `publisher`: the page in publisher_pages, for the worldwide lists of a publisher page.
# `trend`: first and last year of the mini columns, `mixed`: FALSE if an agreement page has
# no articles in fully open journals, so the tables leave out the split by journal type.
# `across`: pages whose institutions the table puts side by side, each with page and name
lists_data <- function(country, folder = country, agreement = NULL, across = NULL, publisher = NULL, trend = NULL, mixed = NULL) tagList(
  json_data("lists-data", compact(list(root = site_root, country = country, folder = folder, agreement = agreement, publisher = publisher, name = if (!is.null(publisher)) publisher_pages$publisher[publisher_pages$page == publisher], across = across, trend = trend, mixed = mixed, year = y1, years = years, col = as.list(type_col), lab = list(closed = "Subscription", open = "Hybrid open access", full_oa = "Fully open access")))),
  tags$script(src = asset("lists.js"), defer = NA))
# Rows that stand in the page, drawn like the journals and institutions: the publishers of
# a country, or the countries and income groups of a publisher. `d`: as_parts() with key
# and name, `id`: of the tab, `repo`: key, pub_year and repository_only, where it is known,
# `all`: all articles per year, `own`: pages of the keys, `fixed`: keep the order, no links
rows_data <- function(id, d, repo = NULL, all = NULL, own = NULL, fixed = NULL) {
  if (is.null(all)) all <- summarise(d, .by = pub_year, n = sum(total))
  d <- if (is.null(repo)) mutate(d, repository_only = 0L) else left_join(d, repo, by = c("key", "pub_year"))
  w <- d |> transmute(key, name, pub_year, v = paste(total, open, full_oa, agr + full_agr + covered, coalesce(repository_only, 0L), sep = ",")) |>
    complete(nesting(key, name), pub_year = years, fill = list(v = "")) |> arrange(name, pub_year)
  rows <- summarise(w, .by = c(key, name), v = paste(v, collapse = ";"))
  if (!is.null(fixed)) rows <- arrange(rows, factor(name, fixed))
  json_data(paste0(id, "-data"), compact(list(years = years, all = all$n[match(years, all$pub_year)], t = rows$name, i = enc(rows$key),
    own = if (!is.null(own)) coalesce(unname(own[rows$key]), ""), repo = !is.null(repo), fixed = if (!is.null(fixed)) TRUE, v = rows$v)))
}
list_key <- function(mixed = TRUE) div(class = "oa-who-key", do.call(key_row, c(list(Subscription = pal[["closed"]], `Hybrid open access` = pal[["hybrid"]]), if (mixed) list(`Fully open access` = pal[["full_oa"]]))), span("Trend: articles per year, scaled per row."))
# `search` NULL: a short table without a search
country_list <- function(search, mixed = TRUE) div(class = "oa-list",
  div(class = "oa-list-head",
    list_key(mixed),
    tags$input(type = "search", class = "oa-list-find oa-chg-search", `aria-label` = search, placeholder = search, autocomplete = "off", spellcheck = "false", disabled = NA, hidden = if (is.null(search)) NA)),
  div(class = "oa-jscroll", tags$table(class = "oa-jt", tags$thead(), tags$tbody(tags$tr(tags$td("Loading \u2026"))))))

# ---- Agreement pages -------------------------------------------------------------

agreement_data <- function(page, name) figure_data(file.path("agreements", page, name))

# Open metadata of the CC-licensed articles in the agreements of a page. `d`:
# metadata-by-year.csv. The small chart shows the last complete year, the table all years
metadata_vars <- c(with_orcid = "ORCID iDs", with_funder = "Funders", with_abstract = "Abstracts", with_affiliation = "Affiliations")
metadata_bars <- function(d) {
  r <- filter(d, pub_year == y1)
  b <- tibble(row = unname(metadata_vars), n = unlist(r[names(metadata_vars)]), share = n / r$cc_licensed, y = rev(seq_along(metadata_vars)),
    tooltip = tip(row, tip_row("CC-licensed articles with this information", comma(n), pct(share), colour = md_col), tip_row("CC-licensed articles", comma(r$cc_licensed), class = "total")))
  ggplot(b) +
    geom_rect(aes(xmin = 0, xmax = 1, ymin = y - 0.16, ymax = y + 0.16), fill = track) +
    geom_rect(aes(xmin = 0, xmax = share, ymin = y - 0.16, ymax = y + 0.16), fill = md_col) +
    geom_text(aes(0, y + 0.24, label = row), hjust = 0, vjust = 0, size = 3.2, colour = ink, family = plot_font) +
    geom_text(aes(1, y + 0.24, label = pct(share)), hjust = 1, vjust = 0, size = 3.2, fontface = "bold", colour = ink, family = plot_font) +
    geom_rect_interactive(aes(xmin = 0, xmax = 1, ymin = y - 0.3, ymax = y + 0.6, tooltip = tooltip, data_id = row), fill = "transparent") +
    scale_x_continuous(breaks = NULL, expand = expansion(0)) + scale_y_continuous(breaks = NULL, limits = c(0.6, length(metadata_vars) + 0.7), expand = expansion(0)) +
    theme_chapter(10.7) + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), plot.margin = margin(4, 2, 4, 2))
}
# The same by year, for the overlay
metadata_columns <- function(d) \(size = "wide") {
  b <- filter(d, pub_year <= y1, cc_licensed > 0) |> pivot_longer(all_of(names(metadata_vars)), names_to = "what", values_to = "n") |>
    mutate(what = factor(metadata_vars[what], metadata_vars), share = n / cc_licensed,
      tooltip = tip(paste(what, pub_year), tip_row("CC-licensed articles with this information", comma(n), pct(share), colour = md_col), tip_row("CC-licensed articles", comma(cc_licensed), class = "total")))
  ggplot(b, aes(pub_year)) + facet_wrap(~what, nrow = 1) +
    geom_rect(aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = 0, ymax = 1), fill = track) +
    geom_rect(aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = 0, ymax = share), fill = md_col) +
    geom_text(aes(y = 1.03, label = pct(share)), vjust = 0, size = if (n_distinct(b$pub_year) > 5) 2.3 else 2.8, fontface = "bold", colour = ink, family = plot_font) +
    geom_rect_interactive(aes(xmin = pub_year - 0.48, xmax = pub_year + 0.48, ymin = 0, ymax = 1.1, tooltip = tooltip, data_id = paste(what, pub_year)), fill = "transparent") +
    scale_x_continuous(breaks = \(x) { y <- sort(unique(b$pub_year)); if (length(y) > 5) range(y) else y }, expand = expansion(add = 0.2)) +
    scale_y_continuous(breaks = NULL, limits = c(0, 1.1), expand = expansion(0)) +
    theme_chapter(10) + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank(), panel.spacing.x = unit(22, "pt"),
      strip.text = element_text(face = "bold", hjust = 0, colour = ink, margin = margin(0, 0, 8, 0)), strip.background = element_blank())
}
metadata_years <- function(d) {
  num <- \(x) tags$td(class = "num", x)
  div(class = "oa-jscroll", tags$table(class = "oa-jt oa-myears", style = sprintf("max-width:%dpx", 230 + 105 * nrow(d)),
    tags$thead(tags$tr(tags$th(scope = "col", "Information"), lapply(d$pub_year, \(y) tags$th(scope = "col", class = "num", year_name(y))))),
    tags$tbody(
      lapply(names(metadata_vars), \(v) tags$tr(tags$th(scope = "row", metadata_vars[[v]]), lapply(seq_len(nrow(d)), \(i) num(if (d$cc_licensed[i] > 0) pct(d[[v]][i] / d$cc_licensed[i]) else "\u2013")))),
      tags$tr(class = "other", tags$th(scope = "row", "CC-licensed articles"), lapply(d$cc_licensed, \(n) num(comma(n)))))))
}

# Table of the articles, filtered in the browser by assets/articles.js.
# `years`: years with articles, `n_inst`: institutions in the last one, `mixed`: see lists_data()
articles_block <- function(page, years, n_inst, mixed = TRUE) {
  f <- function(id, label, control) div(class = "oa-jf", tags$label(`for` = id, label), control)
  text <- function(id, placeholder, list = NULL) tags$input(id = id, type = "search", list = list, autocomplete = "off", spellcheck = "false", placeholder = placeholder)
  tagList(
    json_data("ar-data", list(root = site_root, page = page, mixed = mixed, year = y1, years = I(years), col = as.list(type_col), lab = as.list(type_lab))),
    tags$form(class = "oa-jfs oa-afs", id = "ar-form", role = "search", `aria-label` = "Filter articles",
      f("ar-year", "Year", tags$select(id = "ar-year", year_options(years))),
      f("ar-access", "Access type", tags$select(id = "ar-access", Map(\(v, l) tags$option(value = v, l), c("", "o", if (mixed) c("h", "f"), "s"),
        c("All articles", "Open access", if (mixed) c(type_lab[["open"]], type_lab[["full_oa"]]), type_lab[["closed"]])) |> unname())),
      f("ar-inst", "Institution", tagList(text("ar-inst", sprintf("All %s institutions", comma(n_inst)), "ar-insts"), tags$datalist(id = "ar-insts"))),
      f("ar-journal", "Journal", text("ar-journal", "Title or ISSN"))),
    div(class = "oa-jline", p(id = "ar-sum", role = "status", "Loading articles \u2026"),
      span(tags$button(type = "button", id = "ar-clear", hidden = NA, "Clear filters"), tags$button(type = "button", id = "ar-csv", disabled = NA, "Download CSV"))),
    div(class = "oa-jscroll", tags$table(class = "oa-jt oa-at", tags$thead(), tags$tbody(id = "ar-rows"))),
    tags$script(src = asset("articles.js"), defer = NA))
}

# Tables of one chapter behind tabs, see assets/tabs.js. An address with #<id> of a table
# opens its tab. `...`: one element per tab, named by its ID; `labels`: the names to show
tab_block <- function(label, labels, ...) {
  x <- list(...); stopifnot(identical(names(x), names(labels)))
  first <- names(x)[1]
  tagList(
    div(class = "oa-tablist", role = "tablist", `aria-label` = label, lapply(names(x), \(id)
      tags$button(type = "button", role = "tab", id = paste0("tab-", id), `aria-controls` = id, `aria-selected` = if (id == first) "true" else "false", tabindex = if (id == first) "0" else "-1", labels[[id]]))),
    lapply(names(x), \(id) div(id = id, class = "oa-tabbed", role = "tabpanel", `aria-labelledby` = paste0("tab-", id), hidden = if (id != first) NA, x[[id]])),
    tags$script(src = asset("tabs.js"), defer = NA))
}

# Agreements with a page, one row per consortium and publisher. `d`: agreement_pages with
# the columns run (agreements.csv of the page) and by_year (its articles-by-year)
pages_table <- function(d) {
  zero <- list(articles = 0, hybrid_closed_agreement = 0, hybrid_open_agreement = 0, fully_open_agreement = 0, repository_only = 0)
  all <- lapply(d$by_year, \(x) x |> complete(pub_year = years, fill = zero) |> arrange(pub_year))
  last <- bind_rows(all) |> filter(pub_year == y1)
  now <- d$run |> map(\(r) filter(r, relation == "current")) |> bind_rows()
  term <- \(r) div(class = "oa-period", registry_link(r$agreement_id), span(class = "oa-also", paste(month_year(r$start_date), "to", month_year(r$end_date))))
  rows <- transmute(d, page, publisher, country = if_else(is.na(region), country_name(country_code), paste0(region, ", ", country_name(country_code))), consortium, agreements = map_chr(run, \(r) paste(r$agreement_id[r$relation != "other"], collapse = " ")),
    institutions = now$institutions, journals = now$journals, articles = last$articles, oa = last$share_open, hybrid = last$hybrid_open_agreement / articles,
    full = last$fully_open_agreement / articles, repository = last$repository_only / articles, trend = 0)  # trend: drawn by tables.js
  n <- reactable::colFormat(separators = TRUE, locales = "en-US"); p <- reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US")
  col <- \(title, w, format = p, ...) reactable::colDef(name = title, align = "right", width = w, searchable = FALSE, format = format, ...)
  tagList(
    json_data("who-data", list(years = years, col = as.list(type_col), lab = list(closed = "Subscription", open = "Hybrid open access", full_oa = "Fully open access"),
      keys = setNames(Map(\(x, name) list(name = name, v = unname(as.matrix(select(x, articles, hybrid_closed_agreement, hybrid_open_agreement, fully_open_agreement)))), all, paste0(d$publisher, ", ", coalesce(d$region, country_name(d$country_code)))), d$page))),
    oa_reactable(rows, elementId = "agreement-pages", sort = "articles", searchable = TRUE,
      language = reactable::reactableLang(searchPlaceholder = "Search agreements", pageSizeOptions = "Show {rows}"),
      showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
      columns = list(
        page = reactable::colDef(show = FALSE, searchable = FALSE), country = reactable::colDef(show = FALSE, searchable = TRUE),
        publisher = reactable::colDef(name = "Publisher", minWidth = 120, cell = \(value, i) tagList(
          a(class = "oa-who-link oa-own", href = paste0(site_root, "agreements/", rows$page[i], "/"), title = paste("Page on", agreement_title(value, d$country_code[i], 2, d$region[i])), value), span(class = "oa-also", rows$country[i]))),
        consortium = reactable::colDef(name = "Consortium", minWidth = 110),
        agreements = reactable::colDef(name = "Agreements", minWidth = 138, cell = \(value, i) { run <- filter(d$run[[i]], relation != "other"); lapply(seq_len(nrow(run)), \(k) term(run[k, ])) }),
        institutions = col("Institutions listed", 92, n), journals = col("Journals listed", 76, n), articles = col(paste("Eligible (est.),", y1), 100, n),
        oa = col("Open access", 72, style = list(fontWeight = 600)), hybrid = col("Hybrid", 66), full = col("Fully open access", 78),
        repository = col("Repository only", 88, class = "oa-est", headerClass = "oa-est"),
        trend = reactable::colDef(name = "Trend", html = TRUE, align = "left", width = 134, class = "oa-jmini", sortable = FALSE, searchable = FALSE,
          cell = reactable::JS("(c) => oaTables.whoTrend(c.row.page)")))))
}

# ---- Journals --------------------------------------------------------------------

# Filters and table of the Journals page, drawn by assets/journals.js from
# figures/journals.json.gz; the agreements follow when the reader opens that field.
# The choices stand in the address, so a selection can be shared.
journal_block <- function(pubs) {
  f <- function(id, label, control) div(class = "oa-jf", tags$label(`for` = id, label), control)
  text <- function(id, placeholder, list = NULL) tags$input(id = id, type = "search", list = list, autocomplete = "off", spellcheck = "false", placeholder = placeholder)
  tagList(
    json_data("jn-data", list(root = site_root, year = y1, col = as.list(type_col), lab = list(closed = "Subscription", open = "Hybrid open access", full_oa = "Fully open access"))),
    tags$form(class = "oa-jfs", id = "jn-form", role = "search", `aria-label` = "Filter journals",
      f("jn-year", "Year", tags$select(id = "jn-year", year_options(years))),
      f("jn-pub", "Publisher", tagList(text("jn-pub", sprintf("All %d publishers", length(pubs)), "jn-pubs"), tags$datalist(id = "jn-pubs", lapply(pubs, \(x) tags$option(value = x))))),
      f("jn-agr", "Agreement", tagList(text("jn-agr", "Publisher, consortium or ID", "jn-agrs"), tags$datalist(id = "jn-agrs"))),
      f("jn-type", "Journal type", tags$select(id = "jn-type", tags$option(value = "", "All journals"), tags$option(value = "hybrid", "Hybrid"), tags$option(value = "full", "Fully open access"))),
      f("jn-find", "Journal", text("jn-find", "Title or ISSN"))),
    div(class = "oa-jline", p(id = "jn-sum", role = "status", "Loading journals \u2026"),
      span(tags$button(type = "button", id = "jn-clear", hidden = NA, "Clear filters"), tags$button(type = "button", id = "jn-csv", disabled = NA, "Download CSV"))),
    div(class = "oa-jscroll", tags$table(class = "oa-jt", tags$thead(), tags$tbody(id = "jn-rows"))),
    tags$script(src = asset("journals.js"), defer = NA))
}
