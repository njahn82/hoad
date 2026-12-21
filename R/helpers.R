# Shared helpers for all pages: colours, formatters, plot themes, tooltips,
# chapter layout, tables. Needs tidyverse, ggiraph, bslib and htmltools loaded,
# and source("R/theme_goe.R").

# Colours and font from the "Five findings" design
ink   <- "#333333"
muted <- "#808080"
track <- "#E2E2E2"
plot_font <- "Public Sans"  # local copy in fonts/, picked up by systemfonts
# Dots for publishers and countries (panels 3, 5): neutral charcoal, semi-
# transparent so overlaps build up to near black
dot_col   <- "#3a3a3a"
dot_alpha <- 0.3
# Summary lines over the dots (median, weighted mean, share across all articles)
# Near-black: reads as a neutral reference mark next to the dot clouds and does
# not compete with the data colours (blue, orange, terracotta)
ref_col   <- "#111111"
pal   <- c(full_oa = "#DCAA5D", hybrid = "#4B92B7", closed = "#DADADA")
# Darker shades for open access through an agreement; light blue for open
# access without one
agr_col <- c(hybrid = "#2E6A8E", full_oa = "#A87A30")
open_light <- "#79ACCD"
# Closed and open access by licence (panel 2, chapter 2): terracotta, so it does
# not read as hybrid or fully open. Licences run from CC BY (dark) to less
# permissive (lighter): other CC licences, CC BY-NC-ND
oc_col <- c(closed = pal[["closed"]], cc_by = "#BF5A48", other_cc = "#D9887A",
            nc_nd = "#E9B1A6")

fmt_m    <- scales::label_number(accuracy = 0.01, scale = 1e-6, suffix = "M")
fmt_k    <- scales::label_number(accuracy = 1, scale_cut = scales::cut_short_scale())
fmt_axis <- scales::label_number(scale_cut = scales::cut_short_scale())
pct      <- scales::label_percent(accuracy = 1)
comma    <- scales::label_comma()

# Small = the grid of small multiples; big = the expanded (full-screen) card
sz <- function(big, small, large) if (big) large else small

theme_panel <- function(big = FALSE) {
  t <- theme_goe(base_size = sz(big, 8.5, 13), base_family = plot_font) +
    theme(
      legend.position = "none",
      axis.title      = element_blank(),
      strip.text      = element_text(face = "plain", colour = ink, size = rel(0.95),
                                     hjust = 0, margin = margin(b = 2)),
      panel.spacing.y = unit(sz(big, 4, 14), "pt"),
      plot.background = element_blank(),
      plot.margin     = margin(4, sz(big, 34, 80), 2, sz(big, 8, 20))
    )
  if (!big) t <- t + theme(axis.text.y = element_blank(), panel.grid.major = element_blank())
  t
}

# Dot strips (one row per facet): no y axis, x axis only when expanded
theme_strip <- function(big) {
  theme_panel(big) +
    theme(
      axis.text.y = element_blank(), axis.ticks.x = element_blank(),
      axis.line.x = element_blank(), panel.grid.major = element_blank(),
      axis.text.x = if (big) element_text() else element_blank(),
      strip.text  = element_text(face = "bold", size = rel(0.9), hjust = 0)
    )
}

# Tooltip as a small HTML table (vectorised, one tooltip per row of data)
tip_row <- function(label, value, note = "", class = "") {
  sprintf("<tr class='%s'><td>%s</td><td class='num'>%s</td><td class='num note'>%s</td></tr>",
          class, label, value, note)
}
tip <- function(title, ...) {
  paste0("<div class='oa-tip'><b>", title, "</b><table>", paste0(...), "</table></div>")
}

# Hover per year: an invisible column carries the tooltip; a vertical guide and
# dots appear on hover (styled by the hover CSS below)
hover_years <- function(cols, dots, big) {
  cols <- mutate(cols,
    xmin = pmax(pub_year - 0.5, min(years)),
    xmax = pmin(pub_year + 0.5, max(years))
  )
  list(
    geom_segment_interactive(
      data = cols, aes(x = pub_year, xend = pub_year, y = ymin, yend = ymax, data_id = pub_year),
      inherit.aes = FALSE, colour = NA
    ),
    geom_point_interactive(
      data = dots, aes(x = pub_year, y = y, data_id = pub_year),
      inherit.aes = FALSE, shape = 21, size = sz(big, 1.6, 3.2),
      colour = "white", fill = "white", alpha = 0
    ),
    geom_rect_interactive(
      data = cols, aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf,
                       tooltip = tooltip, data_id = pub_year),
      inherit.aes = FALSE, fill = NA
    )
  )
}

hover_guide <- girafe_css(css = "", line = "stroke:#333333;stroke-width:1px;",
                          point = "fill:white;stroke:#333333;stroke-width:1.5px;")
hover_dot   <- girafe_css(css = "", point = "fill:#333333;fill-opacity:1;")
hover_bar   <- girafe_css(css = "", area = "stroke:#333333;stroke-width:1.5px;")

# Hoverable chart, size in inches; all charts share the tooltip style
chapter_girafe <- function(p, w = 6, h = 3.4, hover = hover_bar) {
  girafe(
    ggobj = p, width_svg = w, height_svg = h, bg = "transparent",
    fonts = list(sans = plot_font),
    options = list(
      opts_hover(css = hover),
      opts_tooltip(
        css = "background:white;color:#333333;padding:6px 8px;border:1px solid #dedede;border-radius:3px;box-shadow:0 2px 6px rgba(0,0,0,.08);",
        use_fill = FALSE, opacity = 1, offx = 12, offy = 12
      ),
      opts_toolbar(hidden = c("selection", "zoom", "misc")),
      opts_sizing(rescale = TRUE)
    )
  )
}

# Small multiple (small) or its expanded card (big)
as_girafe <- function(p, big, hover) {
  chapter_girafe(p, w = sz(big, 2.1, 9), h = sz(big, 1.8, 5.2), hover = hover)
}

# Expand icon under the chart (bslib's icon): clicks bslib's own (hidden)
# full-screen button, so bslib still handles the overlay, Close button and Escape key
expand_button <- tags$button(
  type = "button", class = "oa-expand", title = "Expand", `aria-label` = "Expand chart",
  onclick = "this.closest('.card').querySelector('.bslib-full-screen-enter').click()",
  HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" aria-hidden="true"><path d="M20 5C20 4.4 19.6 4 19 4H13C12.4 4 12 3.6 12 3C12 2.4 12.4 2 13 2H21C21.6 2 22 2.4 22 3V11C22 11.6 21.6 12 21 12C20.4 12 20 11.6 20 11V5ZM4 19C4 19.6 4.4 20 5 20H11C11.6 20 12 20.4 12 21C12 21.6 11.6 22 11 22H3C2.4 22 2 21.6 2 21V13C2 12.4 2.4 12 3 12C3.6 12 4 12.4 4 13V19Z"/></svg>')
)

# One panel: heading linking to its section, small chart, large chart for full screen
oa_panel <- function(title, href, plot_fun, hover, footer = NULL) {
  card(
    full_screen = TRUE,
    class = "oa-panel",
    card_header(tags$a(
      class = "oa-panel-title", href = href,
      # Keep the last word and the arrow together, so the arrow never wraps alone
      sub("\\s+\\S+$", " ", title),
      span(style = "white-space:nowrap", sub(".*\\s", "", title), span(class = "oa-arrow", HTML("&nbsp;&rarr;")))
    )),
    card_body(
      div(class = "oa-small", as_girafe(plot_fun(FALSE), FALSE, hover)),
      expand_button,
      bindFillRole(div(class = "oa-big", as_girafe(plot_fun(TRUE), TRUE, hover)),
                   container = TRUE, item = TRUE),
      footer,
      padding = 0, gap = 0
    )
  )
}

# ---- Chapters ------------------------------------------------------------

theme_chapter <- function(base_size = 11) {
  theme_goe(base_size = base_size, base_family = plot_font) +
    theme(
      legend.position = "none",
      axis.title      = element_blank(),
      plot.background = element_blank(),
      plot.margin     = margin(6, 14, 4, 4)
    )
}

chapter <- function(id, number, kicker, title, intro, ...) {
  tags$section(
    id = id, class = "oa-chapter",
    div(class = "oa-kicker", paste0(number, "  ", kicker)),
    h2(title),
    p(class = "oa-intro", intro),
    ...
  )
}
fig      <- function(caption, ...) tags$figure(class = "oa-fig", tags$figcaption(caption), ...)
fig_grid <- function(...) div(class = "oa-fig-grid", ...)
fig_note <- function(...) p(class = "oa-fig-note", ...)
source_line <- function(...) div(class = "oa-source", ...)

# Collapsed DuckDB query that fetches a chapter's data from the release on
# Hugging Face, with a copy button. `id` must be unique on the page.
data_code <- function(id, sql, release) {
  url <- paste0("https://huggingface.co/datasets/najkoja/jn_analytics/tree/", release)
  tags$details(
    class = "oa-code",
    tags$summary("Get this data with DuckDB"),
    p(class = "oa-code-note",
      "Paste the query into DuckDB. It reads the ", a(href = url, paste("data release", release)),
      " from Hugging Face directly, without an account or a download."),
    div(class = "oa-code-box",
        div(class = "oa-code-bar",
            tags$span("SQL"),
            tags$span(
              class = "oa-copy",
              tags$button(type = "button", command = "--copy", commandfor = id, "Copy"),
              tags$span(class = "oa-copy-tip", role = "status")
            )),
        tags$pre(tabindex = "0", role = "region", `aria-label` = "SQL query", .noWS = "inside",
                 tags$code(id = id, .noWS = "outside", trimws(sql)))),
    singleton(copy_js)
  )
}

# Copies the element named in the button's commandfor. Browsers without
# command events get a click listener instead.
copy_js <- tags$script(HTML("
(function(){
  var timers = new WeakMap(), last = '';
  function report(button, ok) {
    var tip = button.nextElementSibling, msg = ok ? 'Copied' : 'Copy failed';
    clearTimeout(timers.get(button));
    if (msg === last) msg += '\\u00A0';  // otherwise VoiceOver skips a repeated message
    last = msg;
    tip.textContent = '';
    requestAnimationFrame(function(){ tip.textContent = msg; });
    timers.set(button, setTimeout(function(){ tip.textContent = ''; }, 2000));
  }
  async function copy(button, target) {
    try { await navigator.clipboard.writeText(target.innerText.trim()); report(button, true); }
    catch (e) { report(button, false); }
  }
  if ('CommandEvent' in window) {
    document.addEventListener('command', function(e){
      if (e.command === '--copy') copy(e.source, e.target);
    }, true);
  } else {
    document.addEventListener('click', function(e){
      var button = e.target.closest('button[command=\"--copy\"]');
      var target = button && document.getElementById(button.getAttribute('commandfor'));
      if (target) copy(button, target);
    });
  }
})();"))

# Colour keys; a key with two colours is drawn half and half
key_row <- function(...) {
  items <- list(...)
  div(class = "oa-keys", lapply(names(items), function(nm) {
    cols <- items[[nm]]
    bg <- if (length(cols) == 2) {
      sprintf("background:linear-gradient(90deg, %s 50%%, %s 50%%)", cols[1], cols[2])
    } else {
      sprintf("background:%s", cols)
    }
    span(class = "oa-key", span(class = "sw", style = bg), nm)
  }))
}

# Simple tabs: buttons switch which panel is visible (no Bootstrap tab plugin)
oa_tabs <- function(...) {
  panels <- list(...)
  switch_js <- paste0(
    "var t=this.closest('.oa-tabs'),i=+this.dataset.i;",
    "t.querySelectorAll('[role=tab]').forEach(function(b,j){b.setAttribute('aria-selected',j===i)});",
    "t.querySelectorAll('[role=tabpanel]').forEach(function(p,j){p.hidden=j!==i});"
  )
  div(
    class = "oa-tabs",
    div(role = "tablist", class = "oa-tablist",
        lapply(seq_along(panels), function(i) tags$button(
          type = "button", role = "tab", `data-i` = i - 1,
          `aria-selected` = if (i == 1) "true" else "false",
          onclick = switch_js, names(panels)[i]
        ))),
    lapply(seq_along(panels), function(i) div(
      role = "tabpanel", class = "oa-tabpanel", hidden = if (i > 1) NA else NULL, panels[[i]]
    ))
  )
}

oa_reactable <- function(data, columns, sort, page_size = 10, ...) {
  reactable::reactable(
    data, columns = columns, defaultSorted = sort, defaultSortOrder = "desc", ...,
    defaultPageSize = page_size, showPageInfo = TRUE, paginationType = "simple",
    highlight = TRUE, compact = TRUE, borderless = FALSE,
    theme = reactable::reactableTheme(
      color = ink, borderColor = "#E7E7E7", headerStyle = list(borderBottom = "1px solid #333333",
        fontWeight = 500, fontSize = "13px", color = muted),
      style = list(fontFamily = "inherit", fontSize = "15px", fontVariantNumeric = "tabular-nums"),
      searchInputStyle = list(width = "200px", alignSelf = "flex-start", marginBottom = "6px",
                              padding = "3px 8px", fontSize = "13px", color = ink,
                              border = "1px solid #E2E2E2", borderRadius = "3px")
    )
  )
}

# Stacked change bars (inline SVG) for table cells, one per row of `d`:
# losses stack left of zero, gains right, on one scale for all rows
change_bars <- function(d, cols, tooltip, label, w = 180, h = 20, pad = 2) {
  m  <- as.matrix(d)
  lo_all <- min(rowSums(pmin(m, 0))); hi_all <- max(rowSums(pmax(m, 0)))
  X  <- function(v) pad + (v - lo_all) / (hi_all - lo_all) * (w - 2 * pad)
  vapply(seq_len(nrow(m)), function(i) {
    v <- m[i, ]
    pos <- cumsum(pmax(v, 0)); neg <- cumsum(pmin(v, 0))
    lo <- ifelse(v >= 0, pos - v, neg); hi <- ifelse(v >= 0, pos, neg - v)
    rects <- paste0(sprintf('<rect x="%.2f" y="4" width="%.2f" height="%d" fill="%s"/>',
                            X(lo), pmax(X(hi) - X(lo), 0), h - 8, cols[colnames(m)]), collapse = "")
    sprintf(paste0(
      '<svg class="oa-bar" viewBox="0 0 %d %d" width="%d" height="%d" data-tip="%s" role="img" aria-label="%s">',
      '%s<line x1="%.2f" x2="%.2f" y1="0" y2="%d" stroke="#333333"/></svg>'),
      w, h, w, h, htmlEscape(tooltip[i], attribute = TRUE), label, rects, X(0), X(0), h)
  }, character(1))
}
bar_col <- function(name) {
  reactable::colDef(name = name, html = TRUE, sortable = FALSE, searchable = FALSE, minWidth = 150)
}

# Publisher table next to a chart: five rows, page size menu, search by name
search_table <- function(rows, columns, sort) {
  oa_reactable(
    rows, columns = columns, sort = sort, page_size = 5,
    showPageSizeOptions = TRUE, pageSizeOptions = c(5, 10, 25, 100),
    searchable = TRUE, style = list(fontSize = "14px"),
    language = reactable::reactableLang(searchPlaceholder = "Search publishers",
                                        pageSizeOptions = "Show {rows}")
  )
}

# Colour key with a hover note on the same line
key_note <- function(..., note = "Hover over the bars for the numbers; table bars share one scale.") {
  tagAppendChild(key_row(...), span(class = "oa-key-note", note))
}

signed_fmt <- function(value) if (value < 0) paste0("−", comma(abs(value))) else paste0("+", comma(value))

# One floating tooltip for all elements with data-tip (table bars)
tip_js <- tags$script(HTML("
(function(){
  var tip = document.createElement('div'); tip.className = 'oa-float-tip'; tip.hidden = true;
  document.addEventListener('DOMContentLoaded', function(){ document.body.appendChild(tip); });
  document.addEventListener('pointerover', function(e){
    var el = e.target.closest && e.target.closest('[data-tip]');
    if (!el) { tip.hidden = true; return; }
    tip.innerHTML = el.getAttribute('data-tip'); tip.hidden = false;
  });
  document.addEventListener('pointermove', function(e){
    if (tip.hidden) return;
    var x = e.clientX + 14, y = e.clientY + 14, r = tip.getBoundingClientRect();
    if (x + r.width > innerWidth - 8) x = e.clientX - r.width - 14;
    if (y + r.height > innerHeight - 8) y = e.clientY - r.height - 14;
    tip.style.left = x + 'px'; tip.style.top = y + 'px';
  });
})();"))

signed_m <- function(x) paste0(if_else(x < 0, "−", "+"), fmt_m(abs(x)))
signed_k <- function(x) paste0(if_else(x < 0, "−", "+"), fmt_k(abs(x)))

# Tiny chart per row (inline SVG): one column per year with the number of
# articles, stacked into fully open (bottom), hybrid open and closed (top).
# Free scale: each row's tallest year fills the height. Each year has a tooltip.
spark_mix <- function(d, name, w = 210, tips = TRUE) {
  h <- 30; n <- nrow(d); gap <- 4; bw <- (w - gap * (n - 1)) / n
  k <- h / max(d$total, 1)
  cols <- vapply(seq_len(n), function(i) {
    r <- d[i, ]; x <- (i - 1) * (bw + gap)
    tip_html <- tip(paste(name, r$pub_year),
      tip_row("Articles", comma(r$total)),
      tip_row("Closed", pct(r$closed / max(r$total, 1))),
      tip_row("Hybrid open", pct(r$hybrid / max(r$total, 1))),
      tip_row("Fully open", pct(r$full_oa / max(r$total, 1))),
      tip_row("Open access", pct(r$oa / max(r$total, 1)), class = "total"))
    if (r$total == 0) {
      parts <- sprintf('<rect x="%.2f" y="%d" width="%.2f" height="1" fill="#DADADA"/>', x, h - 1, bw)
    } else {
      hf <- r$full_oa * k; hh <- r$hybrid * k; hc <- r$closed * k; top <- h - hf - hh - hc
      parts <- sprintf(paste0(
        # transparent full-height rect so the whole column catches the pointer
        '<rect x="%.2f" y="0" width="%.2f" height="%d" fill="transparent"/>',
        '<rect x="%.2f" y="%.2f" width="%.2f" height="%.2f" fill="%s"/>',
        '<rect x="%.2f" y="%.2f" width="%.2f" height="%.2f" fill="%s"/>',
        '<rect x="%.2f" y="%.2f" width="%.2f" height="%.2f" fill="%s"/>'),
        x, bw, h, x, top, bw, hc, pal[["closed"]], x, top + hc, bw, hh, pal[["hybrid"]],
        x, top + hc + hh, bw, hf, pal[["full_oa"]])
    }
    if (tips) sprintf('<g data-tip="%s">%s</g>', htmlEscape(tip_html, attribute = TRUE), parts) else sprintf('<g>%s</g>', parts)
  }, character(1))
  sprintf('<svg class="oa-spark" viewBox="0 0 %d %d" width="%d" height="%d" role="img" aria-label="Closed, hybrid and fully open by year, %d to %d">%s</svg>',
          w, h, w, h, min(d$pub_year), max(d$pub_year), paste(cols, collapse = ""))
}
