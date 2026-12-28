# Page furniture: head, menu, chapters, small charts with their questions, tabs, the line
# below a chart, methods.

# The same menu on every page. The overview is the start page, every other page a folder
# `crumbs`: the path above the title, e.g. c(Agreements = "../", "Elsevier")
site_menu <- c(overview = "Overview", countries = "Countries", publishers = "Publishers",
  agreements = "Agreements", journals = "Journals", data = "Data viewer")
page_head <- function(active, root = site_root) {
  item <- function(id) sprintf('<a href="%s%s"%s>%s</a>', root, if (id == "overview") "" else paste0(id, "/"),
    if (id == active) ' aria-current="page"' else "", site_menu[[id]])
  tagList(HTML(paste0('<header class="oa-site-header"><div class="oa-site-header-inner">
  <a class="oa-wordmark" href="', root,
    '">HOAD</a><span class="oa-site-name">Hybrid Open Access Dashboard</span><nav class="oa-nav">',
    paste0(vapply(names(site_menu), item, ""), collapse = ""), "</nav></div></header>")))
}
crumbs <- function(...) {
  x <- list(...)
  div(class = "oa-crumbs", lapply(seq_along(x),
    \(i) if (nzchar(names(x)[i] %||% "")) tagList(a(href = x[[i]], names(x)[i]), " › ") else span(x[[i]])))
}
# Last line of every page: who to contact, where the code is, what may be reused
page_foot <- function() tagList(tags$script(src = asset("download.js"), defer = NA), tags$footer(class = "oa-foot",
  "Contact: Najko Jahn, ", a(href = "mailto:najko.jahn@sub.uni-goettingen.de", "najko.jahn@sub.uni-goettingen.de"), " | ",
  a(href = "https://github.com/njahn82/hoad", "Source code"), " (MIT) | ",
  a(href = "https://huggingface.co/datasets/najkoja/jn_analytics", "Data"), " (CC0)"))
facts <- function(...) {
  x <- list(...)
  tags$dl(class = "oa-facts", lapply(names(x), \(n) div(tags$dt(n), tags$dd(x[[n]]))))
}
# `print`: with the button "Print or save as PDF"
page_nav <- function(items, print = TRUE) tagList(
  tags$nav(class = "oa-pagenav", `aria-label` = "On this page",
    lapply(names(items), \(id) a(href = paste0("#", id), items[[id]])),
    if (print) tags$button(type = "button", class = "oa-print", "Print or save as PDF")),
  if (print) tags$script(src = asset("print.js"), defer = NA),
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
# `big_answer`: the sentence below it, if it is not the same
question_card <- function(question, answer, href, chart, hover = hover_bar, big = NULL, big_answer = answer) {
  id <- paste0("zoom-", sub("^#", "", href))
  div(class = "oa-q",
    a(class = "oa-q-title", href = href, question),
    div(class = "oa-q-chart", role = "img", `aria-label` = paste("Chart:", question),
      if (inherits(chart, c("shiny.tag", "shiny.tag.list"))) chart else chapter_girafe(chart, w = 2.6, h = 1.95, hover = hover)),
    p(class = "oa-q-answer", answer),
    div(class = "oa-q-foot",
      a(class = "oa-q-more", href = href, `aria-hidden` = "true", tabindex = "-1", "More ↓"),
      if (!is.null(big)) tags$button(type = "button", class = "oa-expand", title = "Enlarge",
        `aria-label` = paste("Enlarge chart:", question),
        `aria-haspopup` = "dialog", onclick = sprintf("oaZoom('%s', this)", id), expand_icon)),
    if (!is.null(big)) div(id = id, class = "oa-zoom", hidden = NA, onclick = "if (event.target === this) oaZoom()",
      div(class = "oa-zoom-box", role = "dialog", `aria-modal` = "true", `aria-label` = question,
        div(class = "oa-zoom-head", div(class = "oa-zoom-title", question),
          tags$button(type = "button", class = "oa-zoom-close", `aria-label` = "Close", title = "Close (Esc)",
            onclick = "oaZoom()", HTML("&times;"))),
        if (inherits(big, "shiny.tag") && big$name == "table") big else div(class = "oa-zoom-chart",
          role = "img", `aria-label` = paste("Chart:", question), big),
        p(class = "oa-q-answer", big_answer),
        a(class = "oa-q-more", href = href, onclick = "oaZoom(null, null, true)", "More ↓"))))
}
# The large chart for the overlay
zoom_chart <- function(f, h, hover = hover_bar, w = 9) chapter_girafe(f("wide"), w = w, h = h, hover = hover)
# The line below the small map: Germany alone, no comparison of countries
germany_line <- function(d) {
  de <- filter(d, country_code == "DE", total > 0); share <- \(y) with(filter(de, pub_year == y), oa / total)
  HTML(paste0(sprintf("Publisher-provided OA in Germany: <b>%s</b> in %d", pct(share(y1)), y1),
    if (length(share(y0))) sprintf(", %s in %d", pct(share(y0)), y0), "."))
}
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
  div(class = paste("oa-wide", class), role = "img", `aria-label` = alt,
    chapter_girafe(f("wide"), w = w * 7 / 6, h = h * 7 / 6, hover = hover)),
  div(class = paste("oa-medium", class), role = "img", `aria-label` = alt,
    chapter_girafe(f("narrow"), w = 7, h = h_medium, hover = hover)),
  div(class = paste("oa-narrow", class), role = "img", `aria-label` = alt,
    chapter_girafe(f("narrow"), w = w_narrow, h = h_narrow, hover = hover)))

# One line below each chart, the same everywhere: source, release, then the numbers in the
# data viewer (`query`, from viewer()) and as a file. The menu "Download" says how the
# files can be reused, and download.js copies that into the picture; what is made with
# OpenAPC (`more`) is under its licence. What counts and what the data cannot show stands
# once per page, in how_block()
licence_link <- function(openapc = FALSE) if (openapc) a(href = "https://opendatacommons.org/licenses/odbl/1-0/",
  title = "Open Database License", .noWS = "outside", "ODbL 1.0") else a(href = "https://creativecommons.org/publicdomain/zero/1.0/",
  title = "Free to reuse for any purpose", .noWS = "outside", "CC0")
source_text <- function(release, more = NULL) sprintf(
  "Source: OA Forward Registry, Journal Checker Tool, Crossref, OpenAlex%s. Release %s. First authors.",
  if (is.null(more)) "" else paste0(", ", more), release)
reuse_text <- function(openapc = FALSE) p(class = "oa-dl-reuse",
  if (openapc) "Reuse with OpenAPC as source, under " else "Free to reuse under ", licence_link(openapc), ".")
use_data <- function(file, release, query = NULL, dir = paste0(site_root, "figures"), more = NULL) div(class = "oa-use",
  div(class = "oa-source-line", span(class = "oa-use-rel", source_text(release, more)), " ",
    span(class = "oa-use-links",
      # "Data viewer" opens the numbers there, as in the top menu. "Download" has the files,
      # and download.js adds the chart as a picture
      if (!is.null(query)) a(class = "oa-open-query", href = viewer_url(query), "Data viewer"),
      if (length(file)) tags$details(class = "oa-dl", tags$summary("Download"),
        div(class = "oa-dl-menu", div(class = "oa-dl-groups", div(class = "oa-dl-group", span("Data"),
          lapply(file, \(f) if (endsWith(f, ".parquet")) a(href = paste0(dir, "/", f), download = NA,
            title = paste("Download", f), "Parquet, all years") else a(href = sprintf("%s/%s.csv", dir, f),
            download = NA, title = paste0("Download ", f, ".csv"),
            if (length(file) > 1) paste("CSV", names(file)[file == f] %||% sub("^.*-by-", "by ", f)) else "CSV")))),
          reuse_text(identical(more, "OpenAPC")))),
      a(href = "#how", "Methods"))))

# The methods note, last chapter of every page and the only place for caveats.
# `articles`: which articles the page covers; `has`: the entries it needs;
# `left_out`: publishers below hybrid_min; `kb`: institutions as coded by the KB;
# `countries`: added to that entry; `extra`: openapc_note() on pages with that chapter
how_block <- function(release, articles, has = NULL, left_out = NULL, kb = FALSE, countries = NULL, extra = NULL) {
  entry <- \(title, ...) div(tags$b(title), p(...))
  tags$section(id = "how", class = "oa-chapter oa-how",
    h2("Methods"),
    p(class = "oa-intro",
      "Independent analysis based on open research information. The figures show trends. Treat exact numbers with care."),
    div(class = "oa-about oa-how-list",
      entry("Articles", articles,
        if (length(left_out)) sprintf(" These publishers have at least 5%% hybrid articles. Below that, and not included: %s.",
          knitr::combine_words(left_out))),
      entry(indicators$open$name, indicators$open$text),
      entry(indicators$closed$name, indicators$closed$text),
      entry(indicators$eligible$name, indicators$eligible$text),
      entry("Year", "Publication date in Crossref.",
        if (length(so_far)) sprintf(" %d covers articles up to the release of %s. Rankings and changes use %d.", so_far, release,
          y1)),
      if ("Countries" %in% has) entry("Countries",
        "By the first author's institution, from OpenAlex. An article counts once for each country, so countries can add up to more than the total. Articles without a known country are only in the total.",
        countries),
      if ("Income groups" %in% has) entry("Income groups",
        "As used by Elsevier, based on the World Bank classification. China is shown on its own."),
      if ("Institutions" %in% has) entry("Institutions",
        "By first author, from OpenAlex. An article counts once for each institution, so institutions can add up to more than the total. NA: no institution in OpenAlex.",
        if (kb) " German institutions and sectors follow the Kompetenznetzwerk Bibliometrie (KB): universities count with their hospital, Max Planck and Fraunhofer with their institutes."),
      if ("Participating institutions" %in% has) entry("Participating institutions",
        "Listed in the agreement, or part of a listed institution. The lists have no dates of joining, so each agreement has one list for its whole term. Years before the first agreement use its list, so the same institutions are compared."),
      if ("Agreements" %in% has) entry("Agreements",
        "Dates from the OA Forward Registry (CC BY 4.0), lists of institutions and journals from the Journal Checker Tool."),
      if ("Licences and metadata" %in% has) tagList(entry(indicators$licence$name, indicators$licence$text),
        entry(indicators$metadata$name, indicators$metadata$text)),
      extra,
      entry("Data",
        sprintf("Release %s. The data viewer counts from one table with one row per article, shows the query and lists the articles behind a number. ",
          release),
        a(href = paste0(site_root, "figures/README.md"), "All columns"), " | ",
        a(href = paste0(site_root, "releases/"), "Changes since the last release")),
      entry("Reuse", "You can reuse the charts and the data for any purpose, without asking, under ", licence_link(), ".",
        if (!is.null(extra)) tagList(" Charts and tables with data from OpenAPC are under its licence, the ", licence_link(TRUE),
          ": name OpenAPC as a source, and share tables made from them under the same licence."))),
    p(class = "oa-how-links", "More detail: ",
      a(href = paste0(site_root, "countries/"), "Countries"), " | ",
      a(href = paste0(site_root, "publishers/"), "Publishers"), " | ",
      a(href = paste0(site_root, "agreements/"), "Agreements"), " | ",
      a(href = paste0(site_root, "journals/"), "Journals"), " | ", a(href = paste0(site_root, "data/"), "Data viewer")))
}

# For the methods note of pages with this comparison
openapc_note <- function() div(tags$b("OpenAPC"),
  p("Articles that institutions report with their costs, under an agreement or with an article processing charge. Reporting is voluntary. Data of 18 December 2026."))

# Tables of one chapter behind tabs, see assets/tabs.js. An address with #<id> of a table
# opens its tab. `...`: one element per tab, named by its ID; `labels`: the names to show
tab_block <- function(label, labels, ...) {
  x <- list(...); stopifnot(identical(names(x), names(labels)))
  first <- names(x)[1]
  tagList(
    div(class = "oa-tablist", role = "tablist", `aria-label` = label, lapply(names(x), \(id)
      tags$button(type = "button", role = "tab", id = paste0("tab-", id), `aria-controls` = id,
        `aria-selected` = if (id == first) "true" else "false", tabindex = if (id == first) "0" else "-1", labels[[id]]))),
    lapply(names(x), \(id) div(id = id, class = "oa-tabbed", role = "tabpanel",
      `aria-labelledby` = paste0("tab-", id), `data-title` = labels[[id]], hidden = if (id != first) NA, x[[id]])),
    tags$script(src = asset("tabs.js"), defer = NA))
}
