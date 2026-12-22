# Reusable page elements of the site. Needs tidyverse, ggiraph,
# htmltools, jnanalytics, and R/helpers.R, R/scope.R and R/portfolio.R loaded.
#
#   page_head()       breadcrumb and fact line
#   question_card()   small multiple: a question, a small chart, the answer, a link
#   page_nav()        sticky links to the chapters, marks the one in view
#   split_chart()     open above the line, closed below, per year (small or large)
#   split_table()     the same split as one bar per row (countries, publishers, ...)
#   swarm_chart()     one dot per institution
#   finder()          search box that lights up a dot in swarm_chart()
#   agreement_chart() other agreements with the same publisher
#   strip_chart()     rows of dots, one dot per publisher, country, ...
#   licence_chart()   licence mix per year
#   use_data()        download and counting rule under a chart
#   deeper()          collapsed details at the end of a chapter
#   link_cards()      where to go from here

# From the page to the top of the site. Country pages are one level deeper and set
# site_root <- "../../" before they load this file.
if (!exists("site_root")) site_root <- "../"
# Countries with a page of their own; the others lead to the data viewer.
# Their tables come from figures.R, the page from countries/_country.qmd
country_pages <- "DE"
# Publishers with a page of their own, the mirror image of a country page.
# Tables from figures.R, the page from publishers/_publisher.qmd
# Which ones: DEAL, Forum 13+ (publish and read for journals) and Oxford University Press
publisher_pages <- read_csv("site/R/publisher-pages.csv", show_col_types = FALSE)
# Agreements with a page: consecutive agreements of one consortium and publisher
# share it. Tables from figures.R, the page from agreements/_agreement.qmd
agreement_pages <- tribble(~page, ~publisher, ~consortium,
  "deal-elsevier", "Elsevier", "DEAL",
  "deal-springer-nature", "Springer Nature", "DEAL",
  "deal-wiley", "Wiley", "DEAL")

# The pages read published tables only. chart-*.csv are the results of the SQL in
# site/sql/, which the data viewer shows too; the others come from R/figures.R.
# NA is Namibia in the country codes, so only empty cells are missing
figure_data <- function(name) read_csv(sprintf("site/figures/%s.csv", name), na = "", show_col_types = FALSE)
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
# The same parts as columns of the chart tables, see site/sql/
part_column <- c(agr = "hybrid_open_agreement", full_agr = "fully_open_agreement", full_other = "fully_open_other", other = "hybrid_open_other",
                 covered = "hybrid_closed_agreement", uncovered = "hybrid_closed_other")

# From a bar or dot to its number in the data viewer: `question`, the column, and
# what identifies the row. Only in the wide charts, as phones have no query form.
to_number <- function(question, column, ...) {
  enc <- function(x) gsub("'", "%27", vapply(as.character(x), URLencode, "", reserved = TRUE), fixed = TRUE)
  row <- list(...)
  # backticks: ggiraph turns straight quotes into curly ones
  sprintf("location.href=`%sdata/#question=%s&mark=%s%s`", site_root, question, column,
          do.call(paste0, unname(Map(\(k, v) paste0("&row.", k, "=", enc(v)), names(row), row))))
}
click_hint <- '<div style="margin-top:4px;font-size:11px;color:#6A6A6A">Click for the numbers</div>'

part_keys <- function(k = c(rev(closed_parts), open_parts)) do.call(key_row, setNames(as.list(part_col[k]), part_lab[k]))

# First-author articles at participating institutions, in agreement journals.
# One row per agreement, institution and article.
agreement_first <- function(ids) {
  jn_tbl(src, "agreement_articles") |>
    filter(agreement_id %in% !!ids, author_role == "first", work_type %in% c("article", "review"),
           pub_year %in% !!years) |>
    distinct(agreement_id, ror, doi, pub_year, issn_l, oa_model, is_oa, cc_license) |>
    collect() |>
    filter(issn_l %in% scope_issn)
}

# The six parts per group: `counts` (from jn_oa: oa_model, articles,
# articles_oa and the columns in `by`) against `matched` (agreement articles).
# The two are counted separately, so small groups are capped, not exact.
split_parts <- function(counts, matched, by) {
  counts |>
    summarise(.by = all_of(by), full_oa = sum(articles[oa_model == "full_oa"]),
              open = sum(articles_oa[oa_model == "hybrid"]),
              closed = sum(articles[oa_model == "hybrid"]) - open) |>
    left_join(matched |> distinct(across(all_of(c("doi", by, "oa_model", "is_oa")))) |>
                summarise(.by = all_of(by), full_agr = sum(oa_model == "full_oa"),
                          agr = sum(oa_model == "hybrid" & is_oa), covered = sum(oa_model == "hybrid" & !is_oa)),
              by = by) |>
    mutate(across(c(agr, full_agr, covered), ~ coalesce(.x, 0L)),
           agr = pmin(agr, open), covered = pmin(covered, closed), full_agr = pmin(full_agr, full_oa),
           full_other = full_oa - full_agr, other = open - agr, uncovered = closed - covered,
           total = full_oa + open + closed, oa = full_oa + open)
}
split_sum <- function(d) summarise(d, across(where(is.numeric) & !any_of("pub_year"), sum))
split_tip <- function(title, r) {
  order <- c(rev(open_parts), closed_parts)
  tip(title, paste0(vapply(order, \(k) tip_row(part_lab[[k]], comma(r[[k]]), pct(r[[k]] / r$total), colour = part_col[[k]]), ""), collapse = ""),
      tip_row("All articles", comma(r$total), class = "total"))
}

# Tooltip row with a short vertical line in the colour of its category, so a
# row can be matched with its part of the bar. Masks tip_row() of R/helpers.R.
# Rows without a colour keep the space, so the labels stay aligned.
tip_row <- function(label, value, note = "", class = "", colour = NA) {
  mark <- sprintf("<i class='oa-tip-mark' style='background:%s'></i>", ifelse(is.na(colour), "transparent", colour))
  sprintf("<tr class='%s'><td>%s%s</td><td class='num'>%s</td><td class='num note'>%s</td></tr>", class, mark, label, value, note)
}

# ---- Page furniture -----------------------------------------------------------

# The same menu on every page. Each page is a folder: overview/, countries/, ...
# `crumbs`: the path above the title, e.g. c(Agreements = "../", "Elsevier")
site_menu <- c(overview = "Overview", countries = "Countries", publishers = "Publishers", agreements = "Agreements", journals = "Journals", data = "Data viewer")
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
# Who made the page, in one line below the title (style guide, principle 7)
byline <- function(text = "Independent analysis of open data. Not prepared by publishers or consortia.") p(class = "oa-byline", text)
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
deeper <- function(label, ...) tags$details(class = "oa-more", tags$summary(label), ...)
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

# Open above the line, closed below, per year. `start`, `end`: dates of the
# agreements on the page, as vectors, with one label each. A light grey area behind
# the columns shows the time of each, with its name and years at the top.
# `question`: makes each part clickable, see to_number()
# `h_wide`: height of the wide chart in inches, so the labels keep their spacing
split_chart <- function(by_year, start = NULL, end = NULL, start_label = "agreement", question = NULL, h_wide = 4.2) {
  yy <- sort(by_year$pub_year); a <- min(yy); z <- max(yy)
  long <- by_year |> select(pub_year, all_of(names(part_col))) |> pivot_longer(-pub_year, names_to = "part", values_to = "n")
  up <- long |> filter(part %in% open_parts) |> arrange(pub_year, match(part, open_parts)) |>
    mutate(.by = pub_year, hi = cumsum(n), lo = hi - n)
  down <- long |> filter(part %in% closed_parts) |> arrange(pub_year, match(part, closed_parts)) |>
    mutate(.by = pub_year, lo = -cumsum(n), hi = lo + n)
  b <- bind_rows(up, down)
  by_year$tooltip <- vapply(seq_len(nrow(by_year)), \(i) split_tip(by_year$pub_year[i], by_year[i, ]), "")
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
      run <- tibble(from = at(start) + 0.02, to = pmin(at(end) - 0.02, z + 0.42),
                    label = sprintf("%s\n%s to %s", start_label, format(start, "%Y"), format(end, "%Y")))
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
      (if (!is.null(question) && size == "wide") geom_rect_interactive(
        data = filter(b, n > 0) |> left_join(select(by_year, pub_year, tooltip), by = "pub_year") |>
          mutate(tooltip = paste0(tooltip, click_hint), go = to_number(question, part_column[part], pub_year = pub_year)),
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
      return(p + geom_text(data = grp, aes(x = z + 0.55, y = y, label = label), hjust = 0, lineheight = 0.85, size = fs, colour = ink, family = plot_font) +
        scale_x_continuous(breaks = c(a, z), expand = expansion(add = c(0.4, 2.9))) + theme(axis.text.y = element_blank(), plot.margin = margin(2, 2, 2, 2)))
    }
    if (size == "narrow") return(p + scale_x_continuous(breaks = yy))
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
      scale_x_continuous(breaks = yy, expand = expansion(add = c(0.1, 2.9)))
  }
}

# The same split as a table: `rows` has the parts plus `name`; `mark` = name of
# the row to highlight, `rest` = name of the summary row
split_table <- function(rows, what, mark = NULL, rest = NULL) {
  seg <- function(k, r) if (r[[k]] > 0) tags$i(style = sprintf("width:%.2f%%;background:%s", 100 * r[[k]] / r$total, part_col[[k]]))
  tags$table(class = "oa-split",
    tags$thead(tags$tr(tags$th(what),
      tags$th(class = "bar", div(span(span(class = "arrow", "← "), "subscription"), span("open access", span(class = "arrow", " →")))),
      tags$th(class = "num", "Open access"), tags$th(class = "num", "Subscription"), tags$th(class = "num opt", "Articles"))),
    tags$tbody(lapply(seq_len(nrow(rows)), function(i) {
      r <- as.list(rows[i, ])
      tags$tr(class = if (identical(r$name, mark)) "mark" else if (identical(r$name, rest)) "rest",
        tags$td(r$name),
        tags$td(class = "bar", `data-tip` = split_tip(r$name, r),
          div(class = "oa-half", role = "img", `aria-label` = sprintf("%s open access, %s subscription", pct(r$oa / r$total), pct(r$closed / r$total)),
            div(lapply(rev(closed_parts), seg, r)), div(lapply(open_parts, seg, r)))),
        tags$td(class = "num", tags$b(pct(r$oa / r$total))), tags$td(class = "num", comma(r$closed)), tags$td(class = "num opt", comma(r$total)))
    })))
}

# Beeswarm: large dots first, each as close to the line as it fits. Radius in
# inches of a ggplot point of size s: 0.01482 * s
swarm <- function(d, w, size_max, size_min = 1.3) {
  d <- arrange(d, desc(n)) |> mutate(size = pmax(size_min, size_max * sqrt(n / max(n))), r = 0.01482 * size + 0.004, x = share * w, y = NA_real_)
  for (i in seq_len(nrow(d))) {
    near <- which(!is.na(d$y) & abs(d$x - d$x[i]) < d$r + d$r[i])
    if (!length(near)) { d$y[i] <- 0; next }
    h <- sqrt((d$r[near] + d$r[i])^2 - (d$x[near] - d$x[i])^2)
    cand <- c(0, d$y[near] + h, d$y[near] - h)
    ok <- vapply(cand, \(y) all((d$y[near] - y)^2 >= h^2 - 1e-9), logical(1))
    d$y[i] <- cand[ok][which.min(abs(cand[ok]))]
  }
  d
}
# `d`: id, name, n, share, tooltip
swarm_chart <- function(d, fill = pal[["hybrid"]]) {
  med <- median(d$share)
  dims <- list(wide = c(8.5, 10), narrow = c(3.7, 5.5), small = c(2.3, 3.6))
  laid <- lapply(dims, \(k) swarm(d, k[1], k[2], if (k[1] < 3) 0.7 else 1.3))
  out <- function(size = "wide") {
    w <- dims[[size]][1]; e <- laid[[size]]; top <- max(e$y + e$r); fs <- by_size(size, 3, 2.9, 2.6)
    ggplot(e, aes(share * w, y)) +
      geom_point_interactive(aes(size = size, tooltip = tooltip, data_id = id), shape = 21, stroke = by_size(size, 0.25, 0.2, 0.1), colour = "white", fill = fill) +
      annotate("segment", x = med * w, xend = med * w, y = min(e$y - e$r), yend = top + 0.06, colour = ref_col, linewidth = 0.5) +
      annotate("text", x = med * w, y = top + 0.1, label = paste("median", pct(med)), vjust = 0, size = fs, colour = ref_col, family = plot_font) +
      scale_size_identity() +
      scale_x_continuous(breaks = by_size(size, seq(0, 1, 0.25), seq(0, 1, 0.25), c(0, 0.5, 1)) * w, labels = \(x) pct(x / w), limits = c(0, w), expand = expansion(add = 0.15)) +
      coord_fixed(clip = "off") + theme_chapter(by_size(size, 10, 9, 10.7)) +
      theme(axis.text.y = element_blank(), panel.grid.major = element_blank(), plot.margin = margin(12, 2, 2, 2))
  }
  attr(out, "h") <- vapply(laid, \(e) max(e$y + e$r) - min(e$y - e$r) + 0.85, 0)
  out
}
finder <- function(picks, label = "Find an institution") tagList(
  div(class = "oa-find", tags$label(`for` = "member", label),
    tags$input(id = "member", list = "member-list", placeholder = "Type a name", autocomplete = "off"),
    tags$datalist(id = "member-list", unname(Map(\(x, a) tags$option(value = x, label = if (nzchar(a)) a), picks$name, picks$alias))),
    tags$output(`for` = "member", id = "member-out")),
  tags$script(type = "application/json", id = "member-data", HTML(gsub("</", "<\\/", jsonlite::toJSON(select(picks, name, id, text)), fixed = TRUE))),
  tags$script(HTML("
document.addEventListener('DOMContentLoaded', function(){
  var d = JSON.parse(document.getElementById('member-data').textContent);
  document.getElementById('member').addEventListener('input', function(e){
    var hit = d.find(function(x){ return x.name === e.target.value; });
    document.querySelectorAll('.oa-dots').forEach(function(box){
      box.classList.toggle('has-pick', !!hit);
      box.querySelectorAll('circle.pick').forEach(function(c){ c.classList.remove('pick'); });
      if (hit) box.querySelectorAll('circle[data-id]').forEach(function(c){
        if (c.getAttribute('data-id') === hit.id) c.classList.add('pick');
      });
    });
    document.getElementById('member-out').textContent = hit ? hit.text : '';
  });
});")))

# Agreements with one publisher on two rows: hybrid only, or with fully open
# journals too. `d`: id, label, n, share, scope, this, tooltip
agreement_chart <- function(d) {
  d <- mutate(d, row = if_else(scope == "both", 1, 0))
  med <- median(d$share)
  function(size = "wide") {
    fs <- by_size(size, 3, 2.7, 2.6)
    lab <- if (size == "small") filter(d, this) else filter(d, this | rank(-n) <= by_size(size, 10, 6))
    p <- ggplot(d, aes(share, row)) +
      annotate("segment", x = 0, xend = 1, y = c(0, 1), yend = c(0, 1), colour = track, linewidth = 0.5) +
      annotate("segment", x = med, xend = med, y = by_size(size, -0.85, -0.85, -0.4), yend = by_size(size, 1.95, 1.95, 1.42), colour = ref_col, linewidth = 0.5) +
      annotate("text", x = med, y = by_size(size, 1.98, 1.98, 1.46), label = paste("median", pct(med)), vjust = 0, size = fs, colour = ref_col, family = plot_font) +
      geom_point_interactive(data = arrange(d, this, desc(n)), aes(size = n, fill = this, tooltip = tooltip, data_id = id), shape = 21, colour = "white", stroke = 0.4, alpha = 0.9) +
      ggrepel::geom_text_repel(data = lab, aes(label = label, fontface = if_else(this, "bold", "plain"), point.size = NULL), seed = 4, size = fs, colour = ink, bg.color = "white", bg.r = 0.18, family = plot_font,
        nudge_y = if (size == "small") -0.38 else if_else(lab$row == 1, 0.42, -0.42), direction = "both", box.padding = 0.3, force = 2, min.segment.length = 0.1, segment.size = 0.25, segment.colour = "#9A9A9A", max.overlaps = Inf) +
      scale_fill_manual(values = c(`TRUE` = agr_col[["hybrid"]], `FALSE` = "#B9B9B9")) +
      scale_size_area(max_size = by_size(size, 13, 8, 6.5)) +
      scale_x_continuous(labels = scales::label_percent(), breaks = by_size(size, seq(0, 1, 0.25), seq(0, 1, 0.25), c(0, 0.5, 1)), limits = c(0, 1), expand = expansion(add = 0.03)) +
      coord_cartesian(clip = "off") + theme_chapter(by_size(size, 10, 9, 10.7)) + theme(panel.grid.major = element_blank(), plot.margin = margin(12, 4, 2, 2))
    rows <- c("Hybrid\njournals only", "Hybrid and fully\nopen journals")
    if (size == "small") p + scale_y_continuous(limits = c(-0.5, 1.6), breaks = NULL) else
      p + scale_y_continuous(limits = c(-0.95, 2.05), breaks = 0:1, labels = rows) + theme(axis.text.y = element_text(colour = ink, hjust = 0))
  }
}

# Articles per year by journal type as stacked areas, as in V1: fully open
# access on top, open access in hybrid journals, subscription at the bottom.
# `d`: pub_year, full_oa, open (hybrid open access), closed
type_col <- c(full_oa = pal[["full_oa"]], open = pal[["hybrid"]], closed = pal[["closed"]])
type_lab <- c(full_oa = "Fully open access", open = "Hybrid open access", closed = "Subscription")
area_chart <- function(d) {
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

# Change by journal type since a year the reader chooses, as in V1: all
# publishers on the left, each publisher in a table on the right. Drawn in
# the browser, so the start year can change. `totals`: pub_year, full_oa,
# open, closed; `pubs`: the same with publisher. On a country page `country` is its
# code, `n_pub` stays empty and `back` is the chapter
# `by`: "publisher", or "country" on a publisher page. The rows are then countries, with
# `codes` (named by country) for the links; `link` and `all` replace the defaults
change_block <- function(totals, pubs, n_pub = NULL, country = NULL, back = "open", by = "publisher", link = NULL, all = NULL, codes = NULL) {
  yy <- sort(unique(totals$pub_year)); z <- max(yy); many <- c(publisher = "publishers", country = "countries")[[by]]
  three <- \(d) unname(as.list(as.data.frame(t(as.matrix(d[, names(type_col)])))))
  data <- list(end = z, all = all %||% paste(c("All", n_pub, "publishers"), collapse = " "), back = back, by = by, codes = as.list(codes), pages = own_pages(by),
    link = link %||% paste0(site_root, "data/#question=", if (is.null(country)) "publisher" else sprintf("country-publisher&page_country=%s&at=countries/%s/", country, country)),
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
tables_js <- tags$script(src = paste0(site_root, "assets/tables.js"))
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
      return \"<tr><td><a class='oa-chg-link\" + (own ? ' oa-own' : '') + \"' title='\" + esc(r.n) + (own ? ' has its own page' : ': numbers in the data viewer') + \"' href='\" + (own || D.link + '&' + keep() + (D.by === 'country' ? '&country=' + D.codes[r.n] : '&all_publisher=' + enc(r.n))) + \"'>\" + esc(r.n) + '</a></td>' + \"<td class='num'>\" + C(r.to) + \"</td><td class='num'><b>\" + (r.oa == null ? '\u2013' : Math.round(100 * r.oa) + '%') + \"</b></td><td class='num'>\" + sign(r.change, C) + '</td>' +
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
# nc_nd. The small chart adds the groups up. `question`: as in split_chart()
lic_name <- c(cc_by = "CC BY", other_cc = "Other CC licence", nc_nd = "CC BY-NC-ND")
# Licences on a diverging scale, the same in every licence chart: CC BY
# salmon red (as in V1), the only strong colour; other CC licences and CC BY-NC-ND in soft greys.
# Panel titles in ink, so CC BY stays the only colour in the chart.
lic_col <- c(cc_by = "#BF5A48", other_cc = "#E6E6E6", nc_nd = "#BDBDBD")
type_text <- c(`Hybrid journals` = ink, `Fully open journals` = ink)
lic_fill <- function(part, group) unname(lic_col[part])
licence_chart <- function(d, question = NULL) {
  shape <- function(d) d |> pivot_longer(c(cc_by, other_cc, nc_nd), names_to = "part", values_to = "n") |>
    mutate(.by = c(pub_year, group), share = n / sum(n), hi = cumsum(share), lo = hi - share)
  a <- min(d$pub_year); z <- max(d$pub_year)
  function(size = "wide") {
    if (size == "small") d <- summarise(d, .by = pub_year, group = "All", across(c(cc_by, other_cc, nc_nd), sum))
    b <- shape(d) |> mutate(fill = lic_fill(part, group)); fs <- by_size(size, 3, 2.7, 3.2); last <- filter(b, pub_year == z)
    tips <- b |> summarise(.by = c(pub_year, group), tooltip = tip(paste(first(group), first(pub_year)),
      paste0(rev(tip_row(lic_name[part], comma(n), pct(share), colour = fill)), collapse = ""), tip_row("CC-licensed", comma(sum(n)), class = "total")))
    lab <- filter(b, part == "cc_by"); if (size == "small") lab <- filter(lab, pub_year %in% c(a, z))
    p <- ggplot(b) +
      geom_rect(aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = lo + 0.004, ymax = hi - 0.004, fill = fill)) +
      geom_text(data = lab, aes(pub_year, hi - 0.03, label = pct(share)), vjust = 1, colour = "white", fontface = "bold", size = by_size(size, 3, 2.4, 1.9), family = plot_font) +
      geom_rect_interactive(data = tips, aes(xmin = pub_year - 0.48, xmax = pub_year + 0.48, ymin = 0, ymax = 1, tooltip = tooltip, data_id = paste(group, pub_year)), fill = "transparent") +
      (if (!is.null(question) && size == "wide") geom_rect_interactive(
        data = filter(b, n > 0) |> left_join(tips, by = c("pub_year", "group")) |>
          mutate(tooltip = paste0(tooltip, click_hint), go = to_number(question, recode(part, nc_nd = "cc_by_nc_nd"), pub_year = pub_year, journal_type = if_else(group == "Hybrid journals", "hybrid", "full_oa"))),
        aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = lo, ymax = hi, tooltip = tooltip, data_id = paste(group, pub_year, part), onclick = go), fill = "transparent")) +
      scale_fill_identity() + scale_y_continuous(breaks = NULL, expand = expansion(0.01)) +
      coord_cartesian(clip = "off") + theme_chapter(by_size(size, 10, 9, 10.7)) + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
    # labels at the last year, from the top down, each at least `gap` below the one above
    apart <- \(x, gap) { o <- order(-x); y <- x[o]; for (i in seq_along(y)[-1]) y[i] <- min(y[i], y[i - 1] - gap); x[o] <- y; x }
    last <- last |> mutate(.by = group, at = apart((lo + hi) / 2, by_size(size, 0.055, 0.055, 0.09)))
    if (size == "small") return(p + geom_text(data = last, aes(z + 0.5, at, label = c(cc_by = "CC BY", other_cc = "Other", nc_nd = "NC-ND")[part]), hjust = 0, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = c(a, z), expand = expansion(add = c(0.1, 2.5))) + theme(plot.margin = margin(2, 2, 2, 2)))
    # panel titles in the colour of the journal type
    p <- p + facet_wrap(~group, nrow = by_size(size, 1, 2)) + theme(strip.text = element_blank(), panel.spacing.x = unit(26, "pt")) +
      geom_text(data = distinct(b, group), aes(a - 0.4, 1.035, label = group, colour = group), hjust = 0, vjust = 0, fontface = "bold", size = fs, family = plot_font) +
      scale_colour_manual(values = type_text, guide = "none")
    if (size == "narrow") return(p + scale_x_continuous(breaks = unique(d$pub_year)))
    p + geom_text(data = filter(last, as.integer(group) == max(as.integer(group))), aes(z + 0.5, at, label = lic_name[part]), hjust = 0, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = unique(d$pub_year)) + theme(plot.margin = margin(6, 110, 4, 4))
  }
}

# Licences per year by journal type, for all publishers or the one the reader
# picks; drawn in the browser by assets/licences.js. `all`: chart-licences,
# `pubs`: licences-by-publisher. `country`: code of the country on a country page.
# Without `pubs`, as on the page of one publisher, there is no field to pick one
# `by`: "country" on a publisher page, where the reader picks a country; `query`: the
# link of the page's own numbers in the data viewer
licence_block <- function(all, pubs = NULL, n_pub = 1, country = NULL, by = "publisher", query = NULL) {
  if (by == "country") pubs <- mutate(select(pubs, -publisher), publisher = country)
  if (!is.null(pubs)) pubs <- mutate(pubs, other_cc = cc_by_sa + cc_by_nd + cc_by_nc + cc_by_nc_sa) |> filter(.by = publisher, sum(cc_licensed) > 0)
  all <- mutate(all, journal_type = recode(journal_type, full_oa = "fully open"))
  three <- \(d) lapply(split(d, d$pub_year), \(r) c(sum(r$cc_by), sum(r$other_cc), sum(r$cc_by_nc_nd)))
  per <- \(d) list(hybrid = three(filter(d, journal_type == "hybrid")), full = three(filter(d, journal_type == "fully open")))
  data <- compact(list(years = sort(unique(all$pub_year)), n = n_pub, root = site_root, country = country, query = query,
    col = as.list(lic_col),
    all = per(all), pubs = if (!is.null(pubs)) lapply(split(pubs, pubs$publisher), per)))
  panel <- \(id, name) tags$figure(class = "oa-fig", tags$figcaption(name), div(id = id, class = "oa-lic-plot", role = "img", `aria-label` = paste("CC BY share per year in", tolower(name))))
  tagList(
    div(class = "oa-lic-head",
      if (!is.null(pubs)) div(class = "oa-from", tags$label(`for` = "lic-pub", str_to_title(by)),
        # type to find a publisher or country; empty means all
        tags$input(id = "lic-pub", type = "search", list = "lic-pubs", autocomplete = "off", spellcheck = "false",
          placeholder = if (by == "country") "All countries" else sprintf("All %d publishers", n_pub)),
        tags$datalist(id = "lic-pubs", lapply(sort(names(data$pubs)), \(x) tags$option(value = x)))),
      # one legend for both panels
      div(class = "oa-lic-legend", lapply(c(cc_by = "CC BY", other_cc = "Other CC licence", nc_nd = "CC BY-NC-ND"),
        \(x) span(tags$i(style = sprintf("background:%s", lic_col[[names(which(c(cc_by = "CC BY", other_cc = "Other CC licence", nc_nd = "CC BY-NC-ND") == x))]])), x)))),
    div(class = "oa-lic", panel("lic-hybrid", "Hybrid journals"), panel("lic-full", "Fully open journals")),
    tags$script(type = "application/json", id = "lic-data", HTML(gsub("</", "<\\/", jsonlite::toJSON(data, auto_unbox = TRUE), fixed = TRUE))),
    tags$script(src = paste0(site_root, "assets/licences.js"), defer = NA))
}

# One line below each chart, the same everywhere: source, release, counting,
# then the data, the query and how it is counted (style guide p. 9 and 10).
# `query`: the matching question of the data viewer, e.g. "question=chart-open".
# Two queries behind one chart: c(Publishers = "question=…", Countries = "question=…")
# `limit`: what the data cannot show, right at the chart
source_text <- function(release, more = NULL) sprintf("Source: OA Forward Registry, Journal Checker Tool, Crossref, OpenAlex%s. Release %s. First authors.", if (is.null(more)) "" else paste0(", ", more), release)
use_data <- function(file, text, release, query = NULL, dir = paste0(site_root, "figures"), limit = NULL, more = NULL) div(class = "oa-use",
  if (!is.null(limit)) p(class = "oa-limit", limit),
  div(class = "oa-source-line", span(class = "oa-use-rel", source_text(release, more)), " ",
    span(class = "oa-use-links",
      # "Data viewer" opens the numbers there, as in the top menu; "CSV" downloads the file
      if (!is.null(query)) Map(\(q, l) a(class = "oa-open-query", href = paste0(site_root, "data/#", q), l), query, if (length(query) > 1) paste("Data viewer:", tolower(names(query))) else "Data viewer") |> unname(),
      lapply(file, \(f) if (endsWith(f, ".parquet")) a(href = paste0(dir, "/", f), download = NA, title = paste("Download", f), "Parquet, all years") else a(href = sprintf("%s/%s.csv", dir, f), download = NA, title = paste0("Download ", f, ".csv"), if (length(file) > 1) paste("CSV", names(file)[file == f] %||% sub("^.*-by-", "by ", f)) else "CSV")),
      tags$details(tags$summary("How it is counted"), p(text, " ", if (!is.null(file)) a(href = paste0(site_root, "figures/README.md"), "All columns"))))))

about_block <- function(release = "2026-11-18") div(class = "oa-about",
  div(tags$b("Open access"), p("Publisher-provided open access: all articles in fully open access journals, and articles in hybrid journals with a Creative Commons licence in Crossref. Repository copies are not counted.")),
  div(tags$b("Subscription"), p("Articles in hybrid journals without a Creative Commons licence in Crossref. Some may be available in a repository.")),
  div(tags$b("Eligible under an agreement (est.)"), p("Our estimate: the first author's institution and the journal were both listed in an agreement that year. Not every eligible article is published open access under the agreement, for example because of article caps, the article type or the corresponding author. We do not know whether the agreement paid for an article. In fully open access journals, an agreement can mean a discount instead of full payment. Some agreements have no open record, so some eligible articles are missing.")),
  div(tags$b("Sources"), p(sprintf("OA Forward Registry, Journal Checker Tool, Crossref, OpenAlex. Data release %s, CC0. An independent analysis of open data, not prepared by publishers or consortia.", release))))

# End of the overview: how the page works, without a chapter number. The
# definitions of about_block(), then how to use the figures, what is left out
# and the other pages.
# `leave_out`: entries a page does not need; `extra`: its own, after the countries
# `intro`: another first line
how_block <- function(release, n_pub, y0, y1, left_out, leave_out = NULL, extra = NULL,
                      intro = sprintf("Research articles and reviews in journals of %d publishers with a portfolio of hybrid journals, %d to %d.", n_pub, y0, y1)) tags$section(id = "how", class = "oa-chapter oa-how",
  h2("How it works"),
  p(class = "oa-intro", intro),
  # one list: the definitions of about_block(), then how to read the page, sources last
  div(class = "oa-about oa-how-list",
    if (!"Publishers" %in% leave_out) div(tags$b("Publishers"), p(paste0("Publishers with a portfolio of hybrid journals: at least 5% of their articles are in hybrid journals. Fully open access journals of these publishers are included. Below 5%, and not included: ", knitr::combine_words(left_out), "."))),
    about_block(release)$children[1:3],
    if (!"Licences and metadata" %in% leave_out) div(tags$b("Licences and metadata"), p("From Crossref, where publishers deposit them for their articles.", if (!"OpenAlex" %in% leave_out) " OpenAlex, which also checks publisher websites, is shown for comparison.")),
    if (!"Countries" %in% leave_out) div(tags$b("Countries"), p("By the first author's institution. An article with first-author affiliations in several countries counts once for each.")),
    extra,
    if (!"Income groups" %in% leave_out) div(tags$b("Income groups"), p("As used by Elsevier, based on the World Bank classification. Elsevier splits upper-middle-income countries into three groups, 1 to 3. China has no group and is shown on its own.")),
    div(tags$b("Behind each figure"), p("The data viewer shows its numbers and the query that produced them. A number there leads to the articles behind it. CSV downloads the numbers. How it is counted explains the figure and links to all columns.")),
    about_block(release)$children[[4]]),
  p(class = "oa-how-links", "More detail: ",
    a(href = paste0(site_root, "countries/"), "Countries"), " | ", a(href = paste0(site_root, "publishers/"), "Publishers"), " | ", a(href = paste0(site_root, "agreements/"), "Agreements"), " | ",
    a(href = paste0(site_root, "journals/"), "Journals"), " | ", a(href = paste0(site_root, "data/"), "Data viewer")))

# ---- Names --------------------------------------------------------------------

# Country for agreements the data release has without one (from the live registry)
fill_countries <- function(agr, file = "site/R/registry-countries.csv") {
  if (!file.exists(file)) return(agr)
  f <- read_csv(file, show_col_types = FALSE) |> mutate(cc = countrycode::countrycode(country_name, "country.name", "iso2c", warn = FALSE))
  left_join(agr, select(f, agreement_id, cc), by = "agreement_id") |> mutate(country = coalesce(country, cc), .keep = "unused")
}
# Short name of a consortium from the last part of its registry ID
known <- c(deal = "DEAL", jisc = "Jisc", coup = "Couperin", bibsam = "Bibsam", finelib = "FinELib", sikt = "Sikt", justice = "JUSTICE",
           ie = "IReL", kb = "Royal Library", cas = "CAS", cdl = "California", csal = "Swiss Consortium", galileo = "GALILEO", lyrasis = "Lyrasis",
           vanderbilt = "Vanderbilt", slov = "CTK", co = "Consorcio Colombia", skelib = "SKeLib", tubitak = "TÜBİTAK", heal = "HEAL-Link")
short_id <- function(id) { s <- str_remove(str_extract(id, "(?<=20\\d\\d).*$"), "\\d$"); coalesce(unname(known[s]), toupper(s)) }
short_country <- function(cc) recode(country_name(cc), `United Kingdom` = "UK", `United States` = "USA", `South Korea` = "Korea", `Hong Kong SAR China` = "Hong Kong")

# "in the United States", but "in Germany"
the_country <- function(cc) paste0(if_else(cc %in% c("US", "GB", "NL", "AE", "CZ", "PH"), "the ", ""), country_name(cc))
# Where a country leads: to its page if it has one, else to the data viewer
country_href <- function(cc) if_else(cc %in% country_pages, paste0(site_root, "countries/", cc, "/"), paste0(site_root, "data/#question=country&country=", cc))

publisher_href <- function(pub) {
  page <- publisher_pages$page[match(pub, publisher_pages$publisher)]
  if_else(is.na(page), paste0(site_root, "data/#question=publisher&all_publisher=", vapply(pub, URLencode, "", reserved = TRUE)), paste0(site_root, "publishers/", page, "/"))
}
# On a country or publisher page: to the page if there is one, else to the numbers of
# this pair. `query`: the address in the data viewer, up to the name or code
or_viewer <- function(href, query) \(x) { h <- href(x); if_else(str_detect(h, fixed("/data/#")), paste0(site_root, "data/#", query, vapply(x, URLencode, "", reserved = TRUE)), h) }
# A name in a table. Same rule everywhere: a name with a page leads to it and is
# set in bold (.oa-own in components.css); any other link leads to the data viewer
name_link <- function(href, name) {
  own <- !str_detect(href, fixed("/data/#"))
  a(class = paste("oa-who-link", if (own) "oa-own"), href = href, title = if (own) paste(name, "has its own page") else "Numbers in the data viewer", name)
}
own_note <- function(what) paste0(" ", what, " in bold have their own page.")
# Names and addresses of the pages, for tables drawn in the browser
own_pages <- function(by) if (by == "country") as.list(setNames(country_href(country_pages), country_name(country_pages))) else as.list(setNames(publisher_href(publisher_pages$publisher), publisher_pages$publisher))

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
      trend = reactable::colDef(name = paste(y0, "to", y1), html = TRUE, align = "left", cell = reactable::JS("(c) => oaTables.whoTrend(c.row.key)"), sortable = FALSE, searchable = FALSE, minWidth = 220)))
}

# Income groups as used by Elsevier (based on the World Bank), as in V1; China
# has no Elsevier group and is shown on its own. `d`: one row per country and
# year (as_parts), all countries, not only those listed
income_levels <- c("High-income", "China", "Upper-middle income 1", "Upper-middle income 2", "Upper-middle income 3", "Lower-middle income", "Low-income", "Not classified")
by_income <- function(d) d |>
  left_join(read_tsv("wb_data.tsv", na = "", show_col_types = FALSE) |> transmute(country_code = iso2c, income = trimws(income_group_els)), by = "country_code") |>
  mutate(name = case_when(country_code == "CN" ~ "China", is.na(income) | income == "" ~ "Not classified", TRUE ~ income), key = name) |>
  summarise(.by = c(pub_year, key, name), across(c(total, closed, open, full_oa, oa, agr, full_agr, covered), sum))
income_text <- "Income groups as used by Elsevier, based on the World Bank classification; China is shown on its own."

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

# Chapter 4, part 1: licences in Crossref and OpenAlex, laid out like "Compare
# over the years". Left: all publishers, two bars for a year you choose. Right:
# each publisher with only the difference. Drawn by gap.js from `mdp`
# (metadata-by-publisher: hybrid_articles, hybrid_open_crossref, hybrid_open_openalex).
gap_block <- function(mdp, n_pub) {
  yy <- sort(unique(mdp$pub_year)); z <- max(yy)
  # all journals of a publisher: articles, CC licence in Crossref, open access in OpenAlex
  trio <- \(d) unname(as.list(as.data.frame(t(as.matrix(d[, c("articles", "cc_crossref", "open_openalex")])))))
  tot <- mdp |> summarise(.by = pub_year, across(c(articles, cc_crossref, open_openalex), sum)) |> arrange(pub_year)
  pubs <- mdp |> filter(articles > 0) |> arrange(pub_year)
  # Crossref, our source, in the colour of metadata; OpenAlex in grey, as the reference
  data <- list(end = z, n = n_pub, pages = own_pages("publisher"), col = list(cr = md_col, ox = "#A6A6A6"),
    total = setNames(trio(tot), tot$pub_year),
    pubs = lapply(split(pubs, pubs$publisher), \(d) setNames(trio(d), d$pub_year)))
  tagList(
    div(class = "oa-fig-grid oa-change oa-lcmp",
      tags$figure(class = "oa-fig",
        div(class = "oa-from", tags$label(`for` = "gap-year", "Year"),
          tags$select(id = "gap-year", lapply(rev(yy), \(y) tags$option(value = y, y)))),
        tags$figcaption(id = "gap-all-cap"),
        div(id = "gap-all", class = "oa-gap-bars"),
        p(id = "gap-all-note", class = "oa-fig-note")),
      tags$figure(class = "oa-fig",
        tags$figcaption(class = "oa-chg-head", span(id = "gap-pub-cap"),
          tags$input(id = "gap-search", class = "oa-chg-search", type = "search", placeholder = "Search publishers", `aria-label` = "Search publishers")),
        div(class = "oa-chg-scroll", tags$table(class = "oa-chg-table",
          tags$thead(tags$tr(tags$th("Publisher"),
            tags$th(class = "num", style = "width:90px", tags$button(type = "button", `data-sort` = "n", id = "gap-th-n")),
            tags$th(class = "num", style = "width:84px", "Crossref"),
            tags$th(class = "num", style = "width:84px", "OpenAlex"),
            tags$th(class = "num", style = "width:128px", tags$button(type = "button", `data-sort` = "d", "Difference, points")))),
          tags$tbody(id = "gap-rows"))))),
    tags$script(type = "application/json", id = "gap-data", HTML(gsub("</", "<\\/", jsonlite::toJSON(data, auto_unbox = TRUE), fixed = TRUE))),
    tags$script(src = "../assets/gap.js", defer = NA))
}

# Country pages: the estimate next to OpenAPC, laid out like gap_block(). Left: all
# publishers per year. Above the line the estimate, below it the articles only
# OpenAPC has, in grey as OpenAlex there. Right: each publisher in a year you
# choose, drawn by openapc.js. `d`: the table openapc-by-publisher, `first`: that year
apc_col <- c(both = md_col, est = "#CBE0DF", only = "#A6A6A6")
apc_lab <- c(both = "In both", est = "Only in the estimate", only = "Only in OpenAPC")
apc_counts <- function(d) d |> transmute(publisher, pub_year, both = in_openapc_agreement + in_openapc_apc, est = not_in_openapc, only = only_in_openapc)
openapc_chart <- function(d) {
  d <- apc_counts(d) |> summarise(.by = pub_year, across(c(both, est, only), sum)) |> arrange(pub_year)
  d$tooltip <- with(d, tip(pub_year, tip_row(apc_lab[["est"]], comma(est), colour = apc_col[["est"]]), tip_row(apc_lab[["both"]], comma(both), colour = apc_col[["both"]]),
    tip_row(apc_lab[["only"]], comma(only), colour = apc_col[["only"]]), tip_row("Share of the estimate in OpenAPC", pct(both / (both + est)), class = "total")))
  a <- min(d$pub_year); z <- max(d$pub_year); top <- max(d$both + d$est); low <- max(d$only); g <- (top + low) * 0.004
  grid_y <- setdiff(scales::breaks_extended(4)(c(-low, top)), 0); grid_y <- grid_y[grid_y < top & grid_y > -low]
  part <- \(k, lo, hi) geom_rect(aes(xmin = pub_year - 0.35, xmax = pub_year + 0.35, ymin = {{ lo }}, ymax = {{ hi }}), fill = apc_col[[k]])
  ggplot(d) + part("both", 0, both - g) + part("est", both + g, both + est) + part("only", -only, -g) +
    annotate("segment", x = a - 0.5, xend = z + 0.35, y = grid_y, yend = grid_y, colour = ink, alpha = 0.12, linewidth = 0.35) +
    annotate("segment", x = a - 0.5, xend = z + 0.35, y = 0, yend = 0, colour = ink, linewidth = 0.5) +
    geom_text(aes(pub_year, both + est, label = pct(both / (both + est))), vjust = -0.5, fontface = "bold", size = 3.1, colour = ink, family = plot_font) +
    geom_rect_interactive(aes(xmin = pub_year - 0.45, xmax = pub_year + 0.45, ymin = -only, ymax = both + est, tooltip = tooltip, data_id = pub_year), fill = "transparent") +
    scale_x_continuous(breaks = d$pub_year) + scale_y_continuous(breaks = c(0, grid_y), labels = \(x) fmt_axis(abs(x)), expand = expansion(mult = c(0.02, 0.09))) +
    theme_chapter(9.5) + theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
}
openapc_block <- function(d, first) {
  n <- apc_counts(d); yy <- sort(unique(n$pub_year)); all <- n |> summarise(.by = pub_year, across(c(both, est, only), sum)) |> arrange(pub_year)
  trio <- \(x) setNames(pmap(x[c("both", "est", "only")], \(both, est, only) c(both, est, only)), x$pub_year)
  tagList(
    div(class = "oa-fig-grid oa-change oa-lcmp",
      tags$figure(class = "oa-fig",
        tags$figcaption(sprintf("All publishers, %d to %d", min(yy), max(yy))),
        div(role = "img", `aria-label` = paste0("Open access articles per year. Share of the estimate that is in OpenAPC, and articles only in OpenAPC: ",
          paste(sprintf("%d %s and %s", all$pub_year, pct(all$both / (all$both + all$est)), comma(all$only)), collapse = ", "), "."),
          chapter_girafe(openapc_chart(d), w = 3.5, h = 3.6, hover = hover_bar)),
        div(style = "padding-top:12px", do.call(key_row, setNames(as.list(apc_col[c("est", "both", "only")]), apc_lab[c("est", "both", "only")])))),
      tags$figure(class = "oa-fig",
        div(class = "oa-from", tags$label(`for` = "apc-year", "Year"),
          tags$select(id = "apc-year", lapply(rev(yy), \(y) tags$option(value = y, selected = if (y == first) NA, y)))),
        tags$figcaption(class = "oa-chg-head", span(id = "apc-cap"),
          tags$input(id = "apc-search", class = "oa-chg-search", type = "search", placeholder = "Search publishers", `aria-label` = "Search publishers")),
        div(class = "oa-chg-scroll", tags$table(class = "oa-chg-table",
          tags$thead(tags$tr(tags$th("Publisher"),
            tags$th(class = "num", style = "width:84px", tags$button(type = "button", `data-sort` = "n", "Estimate")),
            tags$th(class = "num", style = "width:84px", "In OpenAPC"),
            tags$th(class = "num", style = "width:70px", tags$button(type = "button", `data-sort` = "s", "Share")),
            tags$th(class = "num", style = "width:128px", tags$button(type = "button", `data-sort` = "o", "Only in OpenAPC")))),
          tags$tbody(id = "apc-rows"))))),
    json_data("apc-data", list(pages = own_pages("publisher"), col = as.list(apc_col), lab = as.list(apc_lab), pubs = lapply(split(n, n$publisher), trio))),
    tags$script(src = paste0(site_root, "assets/openapc.js"), defer = NA))
}

# Chapter 4, part 2: the V1 metadata table. One row per publisher with
# CC-licensed articles in the end year; per element the share in that year and
# mini columns for every year on a scale from 0 to 100%.
# `link`: a publisher's numbers in the data viewer
# `what`: "Country" on a publisher page, with the country names in the column `publisher`
md_table <- function(mdp, link = TRUE, what = "Publisher") {
  find <- c(Publisher = "Search publishers", Country = "Search countries")[[what]]
  vars <- c(with_affiliation = "Affiliation", with_orcid = "ORCID iD", with_funder = "Funder", with_abstract = "Abstract")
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
          else if (link) name_link(paste0(site_root, "data/#question=metadata&year=", y1, "&back=metadata&mark=cc_licensed&row.publisher=", URLencode(value, reserved = TRUE)), value)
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
      geom_text(data = e, aes(total, y + mean(half), label = pct(oa / total)), hjust = -0.2, size = fs, fontface = "bold", colour = ink, family = plot_font) +
      scale_fill_manual(values = type_col) + theme_chapter(by_size(size, 10, 9, 10.7)) +
      theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
    if (small) return(p + geom_text(data = e, aes(0, y + 0.02, label = name), hjust = 0, vjust = 0, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = NULL, expand = expansion(mult = c(0, 0.16))) + scale_y_continuous(breaks = NULL, expand = expansion(add = c(0.05, 0.1))) + theme(plot.margin = margin(2, 2, 2, 2)))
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
# On a publisher page (`by` = "country") one row per country and consortium. Its
# records were not checked against the registry, so it does not say "no later record"
agreement_table <- function(d, until, by = "publisher") {
  d <- with_dates(d)
  pub <- d$publisher[1]
  rows <- agreement_rows(d, until, by) |> transmute(key, first = .data[[by]], consortium, start = if_else(known, format(start), format(start, "%Y")), end = if_else(known, format(end), NA), later, articles, share)
  if (by == "country") rows$later <- NULL
  recs <- d |> mutate(key = paste(.data[[by]], consortium, sep = " | ")) |> filter(key %in% rows$key) |> arrange(desc(end_date), desc(start_date)) |>
    mutate(year = pmin(as.integer(format(end_date, "%Y")), y1))
  data <- json_data("agr-data", list(root = site_root, years = c(y0, y1), keys = lapply(split(recs, recs$key), \(r) unname(Map(
    \(id, s, e, lists, i, a, o, y) list(id = id, s = s, e = e, lists = lists, i = i, a = a, o = o, y = y),
    r$agreement_id, if_else(r$dates, month_year(r$start_date), format(r$start_date, "%Y")), if_else(r$dates, month_year(r$end_date), "not known"), r$lists, coalesce(r$institutions, 0), coalesce(r$articles, 0), coalesce(r$open_access, 0), r$year)))))
  when <- reactable::JS("(c) => oaTables.month(c.value)")
  col <- \(title, w, ...) reactable::colDef(name = title, align = "right", width = w, searchable = FALSE, ...)  # not `name`: `na` would match it
  tagList(data, oa_reactable(rows, sort = "end", searchable = TRUE, elementId = "agr-table",
    language = reactable::reactableLang(searchPlaceholder = "Search agreements", pageSizeOptions = "Show {rows}"),
    showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
    details = reactable::colDef(html = TRUE, details = reactable::JS("(r) => oaTables.agreements(r.values.key)")), onClick = "expand", rowStyle = list(cursor = "pointer"),
    columns = compact(list(
      key = reactable::colDef(show = FALSE, searchable = FALSE),
      first = reactable::colDef(name = str_to_title(by), minWidth = if (by == "country") 130 else 190),
      consortium = reactable::colDef(name = "Consortium or institution", minWidth = 210, cell = \(value, i) {
        page <- agreement_pages$page[agreement_pages$publisher == (if (by == "country") pub else rows$first[i]) & agreement_pages$consortium == value]
        if (length(page)) name_link(paste0(site_root, "agreements/", page, "/"), value) else short_list(value)
      }),
      start = col("Starts", 92, cell = when), end = col("Ends", 92, cell = when, style = list(fontWeight = 600)),
      later = if (by == "publisher") reactable::colDef(name = "", width = 128, searchable = FALSE, sortable = FALSE, class = "oa-later"),
      articles = col(sprintf("Eligible (est.), %d to %d", y0, y1), 200, format = reactable::colFormat(separators = TRUE, locales = "en-US"), na = "–"),
      share = col("Open access", 92, format = reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US"), na = "–")))))
}

# Journals and institutions of a country page, drawn by assets/lists.js from
# figures/<CC>/journals.json.gz and institutions.json.gz when the reader comes near.
# One search per section, at the right above its table; for institutions it also
# marks the dots. `min_dot`: articles an institution needs for a dot.
# `folder`: where the files are in figures/. `agreement`: TRUE on an agreement page.
# `publisher`: the page in publisher_pages, for the worldwide lists of a publisher page.
# `across`: pages whose institutions the table puts side by side, each with page and name
lists_data <- function(country, min_dot, folder = country, agreement = NULL, across = NULL, publisher = NULL) tagList(
  json_data("lists-data", compact(list(root = site_root, country = country, folder = folder, agreement = agreement, publisher = publisher, across = across, year = y1, min = min_dot, col = as.list(type_col), lab = list(closed = "Subscription", open = "Hybrid open access", full_oa = "Fully open access")))),
  tags$script(src = paste0(site_root, "assets/lists.js"), defer = NA))
list_key <- function() div(class = "oa-who-key", key_row(Subscription = pal[["closed"]], `Hybrid open access` = pal[["hybrid"]], `Fully open access` = pal[["full_oa"]]), span("Mini columns: articles per year, scaled per row."))
country_list <- function(search, dots = FALSE) div(class = "oa-list",
  div(class = "oa-list-head",
    if (dots) span(class = "oa-list-note", "Open access share. Click a dot to mark it.") else list_key(),
    tags$input(type = "search", class = "oa-list-find oa-chg-search", `aria-label` = search, placeholder = search, autocomplete = "off", spellcheck = "false", disabled = NA)),
  if (dots) tagList(div(class = "oa-swarm"), list_key()),
  div(class = "oa-jscroll", tags$table(class = "oa-jt", tags$thead(), tags$tbody(tags$tr(tags$td("Loading \u2026"))))))

# ---- Agreement pages -------------------------------------------------------------

agreement_data <- function(page, name) figure_data(file.path("agreements", page, name))

# Table of the articles, filtered in the browser by assets/articles.js.
# `years`: years with articles, `n_inst`: institutions in the last one
articles_block <- function(page, years, n_inst) {
  f <- function(id, label, control) div(class = "oa-jf", tags$label(`for` = id, label), control)
  text <- function(id, placeholder, list = NULL) tags$input(id = id, type = "search", list = list, autocomplete = "off", spellcheck = "false", placeholder = placeholder)
  tagList(
    json_data("ar-data", list(root = site_root, page = page, year = max(years), years = I(years), col = as.list(type_col), lab = as.list(type_lab))),
    tags$form(class = "oa-jfs oa-afs", id = "ar-form", role = "search", `aria-label` = "Filter articles",
      f("ar-year", "Year", tags$select(id = "ar-year", lapply(sort(years, decreasing = TRUE), \(y) tags$option(value = y, y)))),
      f("ar-access", "Access type", tags$select(id = "ar-access", Map(\(v, l) tags$option(value = v, l), c("", "o", "h", "f", "s"),
        c("All articles", "Open access", type_lab[["open"]], type_lab[["full_oa"]], type_lab[["closed"]])) |> unname())),
      f("ar-inst", "Institution", tagList(text("ar-inst", sprintf("All %s institutions", comma(n_inst)), "ar-insts"), tags$datalist(id = "ar-insts"))),
      f("ar-journal", "Journal", text("ar-journal", "Title or ISSN"))),
    div(class = "oa-jline", p(id = "ar-sum", role = "status", "Loading articles \u2026"),
      span(tags$button(type = "button", id = "ar-clear", hidden = NA, "Clear filters"), tags$button(type = "button", id = "ar-csv", disabled = NA, "Download CSV"))),
    div(class = "oa-jscroll", tags$table(class = "oa-jt oa-at", tags$thead(), tags$tbody(id = "ar-rows"))),
    tags$script(src = paste0(site_root, "assets/articles.js"), defer = NA))
}

# The agreements a page joins, and others in the country with the same publisher.
# `d`: agreements.csv of the page, `what`: says how each one is connected
related_table <- function(d, what) {
  num <- \(n, show = comma) tags$td(class = "num", if (is.na(n)) "\u2013" else show(n))
  col <- \(x, ...) tags$th(scope = "col", x, ...)
  div(class = "oa-jscroll", tags$table(class = "oa-jt oa-related",
    tags$thead(tags$tr(col("Agreement"), col("Consortium or institution"), col("Starts", class = "num"), col("Ends", class = "num"), col("Institutions listed", class = "num"), col("Journals listed", class = "num"),
      col(sprintf("Eligible (est.), %d to %d", y0, y1), class = "num"), col("Open access", class = "num"))),
    tags$tbody(lapply(seq_len(nrow(d)), \(i) { r <- d[i, ]
      tags$tr(class = if (r$relation == "other") "other",
        tags$td(tags$b(r$agreement_id), span(class = "oa-also", what[[r$agreement_id]])), tags$td(r$consortium),
        tags$td(class = "num", month_year(r$start_date)), tags$td(class = "num", month_year(r$end_date)),
        num(r$institutions), num(r$journals), num(r$articles), num(r$open_access / r$articles, \(x) tags$b(pct(x))))
    }))))
}

# Agreements with a page, one row per publisher. `d`: agreement_pages with the columns
# run (agreements.csv of the page) and by_year (its articles-by-year)
pages_table <- function(d) {
  col <- \(x, ...) tags$th(scope = "col", x, ...); num <- \(...) tags$td(class = "num", ...)
  div(class = "oa-jscroll", tags$table(class = "oa-jt oa-related",
    tags$thead(tags$tr(col("Publisher"), col("Agreements"), col("Institutions listed", class = "num"), col("Journals listed", class = "num"), col(paste("Eligible (est.),", y1), class = "num"),
      col("Open access", class = "num"), col("Hybrid", class = "num"), col("Fully open access", class = "num"), col("Repository only", class = "num oa-est"), col(sprintf("%d to %d", y0, y1), class = "oa-jmini"))),
    tags$tbody(lapply(seq_len(nrow(d)), \(i) {
      run <- filter(d$run[[i]], relation != "other"); now <- run[nrow(run), ]; page <- d$page[i]
      all <- d$by_year[[i]] |> complete(pub_year = y0:y1, fill = list(articles = 0, hybrid_closed_agreement = 0, hybrid_open_agreement = 0, fully_open_agreement = 0)) |> arrange(pub_year)
      last <- filter(all, pub_year == y1)
      tags$tr(
        tags$td(a(class = "oa-page-link oa-own", href = paste0(site_root, "agreements/", page, "/"), title = "This agreement has its own page", d$publisher[i]), span(class = "oa-also", d$consortium[i])),
        tags$td(lapply(seq_len(nrow(run)), \(k) div(class = "oa-period", run$agreement_id[k], span(class = "oa-also", paste(month_year(run$start_date[k]), "to", month_year(run$end_date[k])))))),
        num(comma(now$institutions)), num(comma(now$journals)), num(comma(last$articles)), num(tags$b(pct(last$share_open))),
        num(pct(last$hybrid_open_agreement / last$articles)), num(pct(last$fully_open_agreement / last$articles)), tags$td(class = "num oa-est", pct(last$repository_only / last$articles)),
        tags$td(class = "oa-jmini", `data-name` = d$publisher[i], `data-trend` = jsonlite::toJSON(unname(as.matrix(select(all, articles, hybrid_closed_agreement, hybrid_open_agreement, fully_open_agreement))))))
    }))))
}

# ---- Journals --------------------------------------------------------------------

# Filters and table of the Journals page, drawn by assets/journals.js from
# figures/journals.json.gz; the agreements follow when the reader opens that field.
# The choices stand in the address, so a selection can be shared.
journal_block <- function(pubs) {
  f <- function(id, label, control) div(class = "oa-jf", tags$label(`for` = id, label), control)
  text <- function(id, placeholder, list = NULL) tags$input(id = id, type = "search", list = list, autocomplete = "off", spellcheck = "false", placeholder = placeholder)
  tagList(
    json_data("jn-data", list(root = site_root, col = as.list(type_col), lab = list(closed = "Subscription", open = "Hybrid open access", full_oa = "Fully open access"))),
    tags$form(class = "oa-jfs", id = "jn-form", role = "search", `aria-label` = "Filter journals",
      f("jn-year", "Year", tags$select(id = "jn-year", lapply(rev(years), \(y) tags$option(y)))),
      f("jn-pub", "Publisher", tagList(text("jn-pub", sprintf("All %d publishers", length(pubs)), "jn-pubs"), tags$datalist(id = "jn-pubs", lapply(pubs, \(x) tags$option(value = x))))),
      f("jn-agr", "Agreement", tagList(text("jn-agr", "Publisher, consortium or ID", "jn-agrs"), tags$datalist(id = "jn-agrs"))),
      f("jn-type", "Journal type", tags$select(id = "jn-type", tags$option(value = "", "All journals"), tags$option(value = "hybrid", "Hybrid"), tags$option(value = "full", "Fully open access"))),
      f("jn-find", "Journal", text("jn-find", "Title or ISSN"))),
    div(class = "oa-jline", p(id = "jn-sum", role = "status", "Loading journals \u2026"),
      span(tags$button(type = "button", id = "jn-clear", hidden = NA, "Clear filters"), tags$button(type = "button", id = "jn-csv", disabled = NA, "Download CSV"))),
    div(class = "oa-jscroll", tags$table(class = "oa-jt", tags$thead(), tags$tbody(id = "jn-rows"))),
    tags$script(src = paste0(site_root, "assets/journals.js"), defer = NA))
}
