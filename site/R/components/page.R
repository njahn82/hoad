# Page furniture: head, menu, chapters, small charts with their questions, tabs, the line
# below a chart, the note at the end.

# The same menu on every page. The overview is the start page, every other page a folder
# `crumbs`: the path above the title, e.g. c(Agreements = "../", "Elsevier")
site_menu <- c(
  overview = "Overview",
  countries = "Countries",
  publishers = "Publishers",
  agreements = "Agreements",
  journals = "Journals",
  data = "Data viewer",
  methods = "Methods"
)

page_head <- function(active, root = site_root) {
  item <- function(id) {
    sprintf(
      '<a href="%s%s"%s>%s</a>',
      root,
      if (id == "overview") "" else paste0(id, "/"),
      if (id == active) ' aria-current="page"' else "",
      site_menu[[id]]
    )
  }
  tagList(HTML(paste0(
    '<header class="oa-site-header"><div class="oa-site-header-inner">
  <a class="oa-wordmark" href="',
    root,
    '">HOAD</a><span class="oa-site-name">Hybrid Open Access Dashboard</span><nav class="oa-nav">',
    paste0(vapply(names(site_menu), item, ""), collapse = ""),
    "</nav></div></header>"
  )))
}

crumbs <- function(...) {
  x <- list(...)
  div(
    class = "oa-crumbs",
    lapply(seq_along(x), \(i) {
      if (nzchar(names(x)[i] %||% "")) {
        tagList(a(href = x[[i]], names(x)[i]), " › ")
      } else {
        span(x[[i]])
      }
    })
  )
}

# Last lines of every page: how charts and data can be reused (only here, not at the
# charts), who to contact, where the code is
# The logo is of the library, where HOAD is developed: the one on its website, where it is
# white on blue, in the blue of the library. The DFG is named in words, not with its
# logo "Funded by", because the project has ended
page_foot <- function() {
  tagList(
    tags$script(src = asset("download.js"), defer = NA),
    tags$footer(
      class = "oa-foot",
      div(
        p(
          "Charts and data are free to reuse under ",
          a(href = "https://creativecommons.org/publicdomain/zero/1.0/", .noWS = "outside", "CC0"),
          ", those with data from OpenAPC under ",
          a(href = "https://opendatacommons.org/licenses/odbl/1-0/", .noWS = "outside", "ODbL 1.0"),
          "."
        ),
        p(
          "HOAD started in a ",
          a(href = "https://gepris.dfg.de/gepris/projekt/416115939", "project"),
          " funded by the German Research Foundation (DFG)."
        ),
        p(
          "Contact: Najko Jahn, ",
          a(href = "mailto:najko.jahn@sub.uni-goettingen.de", "najko.jahn@sub.uni-goettingen.de"),
          " | ",
          a(href = "https://github.com/njahn82/hoad", "Source code"),
          " (MIT) | ",
          a(href = "https://huggingface.co/datasets/najkoja/jn_analytics", "Data"),
          " | ",
          a(href = paste0(site_root, "privacy/"), "Privacy"),
          " | ",
          a(href = "https://www.sub.uni-goettingen.de/impressum/", hreflang = "de", "Imprint")
        )
      ),
      a(
        class = "oa-logo",
        href = "https://www.sub.uni-goettingen.de/en/",
        tags$img(
          src = asset("logos/sub.svg"),
          width = 340,
          height = 31,
          alt = "Göttingen State and University Library"
        )
      )
    )
  )
}

facts <- function(...) {
  x <- list(...)
  tags$dl(class = "oa-facts", lapply(names(x), \(n) div(tags$dt(n), tags$dd(x[[n]]))))
}

page_nav <- function(items) {
  tagList(
    tags$nav(
      class = "oa-pagenav",
      `aria-label` = "On this page",
      lapply(names(items), \(id) a(href = paste0("#", id), items[[id]])),
      a(class = "oa-top", href = "#top", `aria-label` = "Back to the top", "Top \u2191")
    ),
    tags$script(HTML(
      "
document.addEventListener('DOMContentLoaded', function(){
  var links = [].slice.call(document.querySelectorAll('.oa-pagenav a:not(.oa-top)'));
  var box = document.querySelector('.oa-pagenav');
  function mark(){
    var now = null;
    box.classList.toggle('stuck', scrollY > 0 && box.getBoundingClientRect().top <= 0);
    links.forEach(function(l){ var s = document.getElementById(l.hash.slice(1)); if (s && s.getBoundingClientRect().top < 140) now = l; });
    var page = document.documentElement;
    if (scrollY > 0 && scrollY + innerHeight >= page.scrollHeight - 2 && now) now = links[links.length - 1];
    links.forEach(function(l){ if (l === now) { if (!l.hasAttribute('aria-current')) { l.setAttribute('aria-current', 'true'); box.scrollLeft = l.offsetLeft - 24; } } else l.removeAttribute('aria-current'); });
  }
  addEventListener('scroll', mark, {passive: true}); mark();
});"
    ))
  )
}

# A small multiple: question, chart, answer. The whole card leads to the chapter.
# `big`: the large chart, shown in an overlay by the enlarge icon
# `big_answer`: the sentence below it, if it is not the same
question_card <- function(
  question,
  answer,
  href,
  chart,
  hover = hover_bar,
  big = NULL,
  big_answer = answer
) {
  id <- paste0("zoom-", sub("^#", "", href))
  div(
    class = "oa-q",
    a(class = "oa-q-title", href = href, question),
    div(
      class = "oa-q-chart",
      role = "img",
      `aria-label` = paste("Chart:", question),
      if (inherits(chart, c("shiny.tag", "shiny.tag.list"))) {
        chart
      } else {
        chapter_girafe(chart, w = 2.6, h = 1.95, hover = hover)
      }
    ),
    p(class = "oa-q-answer", answer),
    div(
      class = "oa-q-foot",
      a(class = "oa-q-more", href = href, `aria-hidden` = "true", tabindex = "-1", "More ↓"),
      if (!is.null(big)) {
        tags$button(
          type = "button",
          class = "oa-expand",
          title = "Enlarge",
          `aria-label` = paste("Enlarge chart:", question),
          `aria-haspopup` = "dialog",
          onclick = sprintf("oaZoom('%s', this)", id),
          expand_icon
        )
      }
    ),
    if (!is.null(big)) {
      div(
        id = id,
        class = "oa-zoom",
        hidden = NA,
        onclick = "if (event.target === this) oaZoom()",
        div(
          class = "oa-zoom-box",
          role = "dialog",
          `aria-modal` = "true",
          `aria-label` = question,
          div(
            class = "oa-zoom-head",
            div(class = "oa-zoom-title", question),
            tags$button(
              type = "button",
              class = "oa-zoom-close",
              `aria-label` = "Close",
              title = "Close (Esc)",
              onclick = "oaZoom()",
              HTML("&times;")
            )
          ),
          if (inherits(big, "shiny.tag") && big$name == "table") {
            big
          } else {
            div(
              class = "oa-zoom-chart",
              role = "img",
              `aria-label` = paste("Chart:", question),
              big
            )
          },
          p(class = "oa-q-answer", big_answer),
          a(class = "oa-q-more", href = href, onclick = "oaZoom(null, null, true)", "More ↓")
        )
      )
    }
  )
}

# The large chart for the overlay
zoom_chart <- function(f, h, hover = hover_bar, w = 9) {
  chapter_girafe(f("wide"), w = w, h = h, hover = hover)
}

# The line below the small map: Germany alone, no comparison of countries
germany_line <- function(d) {
  de <- filter(d, country_code == "DE", total > 0)
  share <- \(y) with(filter(de, pub_year == y), oa / total)
  HTML(paste0(
    "Publisher-provided OA in Germany: ",
    if (length(share(y0))) sprintf("%s in %d, ", pct(share(y0)), y0),
    sprintf("<b>%s</b> in %d.", pct(share(y1)), y1)
  ))
}

expand_icon <- HTML(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" aria-hidden="true"><path d="M20 5C20 4.4 19.6 4 19 4H13C12.4 4 12 3.6 12 3C12 2.4 12.4 2 13 2H21C21.6 2 22 2.4 22 3V11C22 11.6 21.6 12 21 12C20.4 12 20 11.6 20 11V5ZM4 19C4 19.6 4.4 20 5 20H11C11.6 20 12 20.4 12 21C12 21.6 11.6 22 11 22H3C2.4 22 2 21.6 2 21V13C2 12.4 2.4 12 3 12C3.6 12 4 12.4 4 13V19Z"/></svg>'
)

# Opens one overlay, closes it with ×, Escape or a click beside it, and gives
# the focus back to the icon. `go`: leaving for the chapter, so no focus back.
zoom_js <- tags$script(HTML(
  "
var oaZoomFrom = null;
function oaZoom(id, from, go){
  document.querySelectorAll('.oa-zoom:not([hidden])').forEach(function(z){ z.hidden = true; });
  document.documentElement.classList.toggle('oa-zoomed', !!id);
  if (id) { oaZoomFrom = from; var z = document.getElementById(id); z.hidden = false; z.querySelector('.oa-zoom-close').focus(); }
  else { if (oaZoomFrom && !go) oaZoomFrom.focus({preventScroll: true}); oaZoomFrom = null; }
}
addEventListener('keydown', function(e){ if (e.key === 'Escape' && document.querySelector('.oa-zoom:not([hidden])')) oaZoom(); });"
))

# `cols = 3`: for six cards in two rows
question_grid <- function(..., cols = 4) div(class = paste("oa-qgrid", if (cols == 3) "three"), ...)

# A chapter of a page. `intro`: what the reader sees there
# `intro`: NULL if the parts of the chapter have introductions of their own
chapter <- function(id, title, intro, ...) {
  intro <- if (!is.null(intro)) p(class = "oa-intro", intro)
  tags$section(id = id, class = "oa-chapter", h2(title), intro, ...)
}

# Wide chart for the desktop, narrow one for the phone and, on a wider canvas,
# for the tablet; CSS shows one of them
# `alt` describes the chart for screen readers, which skip the text inside it
both <- function(
  f,
  h,
  h_narrow = h,
  h_medium = h,
  hover = hover_bar,
  w = 9,
  w_narrow = 4.2,
  class = NULL,
  alt = "Chart"
) {
  tagList(
    div(
      class = paste("oa-wide", class),
      role = "img",
      `aria-label` = alt,
      chapter_girafe(f("wide"), w = w * 7 / 6, h = h * 7 / 6, hover = hover)
    ),
    div(
      class = paste("oa-medium", class),
      role = "img",
      `aria-label` = alt,
      chapter_girafe(f("narrow"), w = 7, h = h_medium, hover = hover)
    ),
    div(
      class = paste("oa-narrow", class),
      role = "img",
      `aria-label` = alt,
      chapter_girafe(f("narrow"), w = w_narrow, h = h_narrow, hover = hover)
    )
  )
}

# One line below each chart, the same everywhere: the numbers in the data viewer (`query`,
# from viewer()), as a file, and the section of "Methods" that explains them. The sources
# are the same for all charts, so they stand once at the end of a page. Only OpenAPC is
# named here, because its licence asks for a notice where the data are used. A downloaded
# picture leaves the page, so download.js writes all sources into it (`data-source`)
source_text <- function(release, more = NULL) {
  sprintf(
    "Source: OA Forward Registry, Journal Checker Tool, Crossref, OpenAlex%s. Release %s. First authors.",
    if (is.null(more)) "" else paste0(", ", more),
    release
  )
}

odbl_url <- "https://opendatacommons.org/licenses/odbl/1-0/"

methods_url <- function(section = NULL) {
  paste0(site_root, "methods/", if (!is.null(section)) paste0("#", section))
}

# The section for a chart, by what it counts: `query` first, else its file
methods_at <- function(file, query = NULL, more = NULL) {
  name <- basename(as.character(file))
  by <- str_match(query %||% "", "^by=([a-z]+)")[, 2]
  if (!is.null(more)) {
    "openapc"
  } else if (any(str_detect(name, "^(licences|metadata)-"))) {
    "metadata"
  } else if (by %in% c("country", "institution") || any(str_detect(name, "by-institution$"))) {
    "places"
  } else if (
    !length(name) && is.na(by) || any(str_detect(name, "^(agreements|participation-by-year)$"))
  ) {
    "eligible"
  } else {
    "open-access"
  }
}

use_data <- function(file, release, query = NULL, dir = paste0(site_root, "figures"), more = NULL) {
  div(
    class = "oa-use",
    `data-source` = source_text(release, if (!is.null(more)) paste(more, "(ODbL 1.0)")),
    div(
      class = "oa-source-line",
      if (!is.null(more)) {
        span(
          "With data from ",
          a(href = "https://github.com/OpenAPC/openapc-de", more),
          " (",
          a(href = odbl_url, .noWS = "outside", "ODbL 1.0"),
          ")"
        )
      },
      " ",
      span(
        class = "oa-use-links",
        # "Data viewer" opens the numbers there, as in the top menu. "Download" has the files,
        # and download.js adds the chart as a picture
        if (!is.null(query)) a(class = "oa-open-query", href = viewer_url(query), "Data viewer"),
        if (length(file)) {
          tags$details(
            class = "oa-dl",
            tags$summary("Download"),
            div(
              class = "oa-dl-menu",
              div(
                class = "oa-dl-group",
                span("Data"),
                lapply(file, \(f) {
                  if (endsWith(f, ".parquet")) {
                    a(
                      href = paste0(dir, "/", f),
                      download = NA,
                      title = paste("Download", f),
                      if (length(file) > 1) {
                        paste(
                          "Parquet",
                          str_extract(f, "by-\\w+") |>
                            str_replace("-", " ")
                        )
                      } else {
                        "Parquet, all years"
                      }
                    )
                  } else {
                    a(
                      href = sprintf("%s/%s.csv", dir, f),
                      download = NA,
                      title = paste0("Download ", f, ".csv"),
                      if (length(file) > 1) {
                        paste("CSV", names(file)[file == f] %||% sub("^.*-by-", "by ", f))
                      } else {
                        "CSV"
                      }
                    )
                  }
                })
              )
            )
          )
        },
        a(href = methods_url(methods_at(file, query, more)), "Methods")
      )
    )
  )
}

# Last lines of a page, the only place for caveats, and the same everywhere: what to keep in
# mind, where the methods are, and once the sources. The first lines of a page say which
# articles it covers. `...`: what holds for this page only; `openapc`: it has this comparison
figures_note <- function(release, ..., openapc = FALSE) {
  tags$section(
    id = "about",
    class = "oa-chapter oa-note",
    h2("About the figures"),
    p(
      class = "oa-intro",
      "The figures show trends, so treat exact numbers with care. ",
      ...,
      a(href = methods_url(), "Methods"),
      span(class = "oa-print-only", sprintf("(%s/methods/)", llms_site)),
      " explains how we count and estimate. The data come from the OA Forward Registry, the Journal Checker Tool, ",
      if (openapc) "Crossref, OpenAlex and OpenAPC. " else "Crossref and OpenAlex. ",
      sprintf("This is release %s.", release)
    )
  )
}

# Tables of one chapter behind tabs, see assets/tabs.js. An address with #<id> of a table
# opens its tab. `...`: one element per tab, named by its ID; `labels`: the names to show
tab_block <- function(label, labels, ...) {
  x <- list(...)
  stopifnot(identical(names(x), names(labels)))
  first <- names(x)[1]
  tagList(
    div(
      class = "oa-tablist",
      role = "tablist",
      `aria-label` = label,
      lapply(names(x), \(id) {
        tags$button(
          type = "button",
          role = "tab",
          id = paste0("tab-", id),
          `aria-controls` = id,
          `aria-selected` = if (id == first) "true" else "false",
          tabindex = if (id == first) "0" else "-1",
          labels[[id]]
        )
      })
    ),
    lapply(names(x), \(id) {
      div(
        id = id,
        class = "oa-tabbed",
        role = "tabpanel",
        `aria-labelledby` = paste0("tab-", id),
        `data-title` = labels[[id]],
        hidden = if (id != first) NA,
        x[[id]]
      )
    }),
    tags$script(src = asset("tabs.js"), defer = NA)
  )
}
