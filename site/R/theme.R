# Colours, number formats, chart theme, tooltips and table style. Needs the tidyverse,
# ggiraph and htmltools, and settings.R.

goe_ink   <- "#121417"  # titles, text, zero line
goe_grey  <- "#737373"  # subtitles, axis labels, source line (4.7:1 on white)
goe_grid  <- "#dedede"  # gridlines and rules

theme_goe <- function(base_size = 11, base_family = "sans",
                      title_family = base_family,
                      grid = c("y", "x", "none"), baseline = TRUE) {
  grid <- match.arg(grid)
  t <- theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      text                  = element_text(colour = goe_ink),
      plot.title            = element_text(family = title_family, face = "bold",
                                           colour = goe_ink, size = rel(1.35),
                                           lineheight = 1.05,
                                           margin = margin(b = 6)),
      plot.subtitle         = element_text(colour = goe_grey, margin = margin(b = 12)),
      plot.caption          = element_text(colour = goe_grey, size = rel(0.8),
                                           hjust = 0, margin = margin(t = 12)),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.title            = element_text(colour = goe_grey, size = rel(0.85)),
      axis.text             = element_text(colour = goe_grey, size = rel(0.85)),
      axis.line.x           = if (baseline) element_line(colour = goe_ink, linewidth = 0.4)
                              else element_blank(),
      axis.ticks.x          = element_line(colour = goe_ink, linewidth = 0.4),
      axis.ticks.length.x   = unit(3, "pt"),
      axis.ticks.y          = element_blank(),
      panel.grid.major      = element_line(colour = goe_grid, linewidth = 0.3),
      panel.grid.minor      = element_blank(),
      legend.position       = "top",
      legend.justification  = "left",
      legend.title          = element_blank(),
      strip.text            = element_text(face = "bold", colour = goe_ink, hjust = 0),
      plot.margin           = margin(10, 10, 10, 10)
    )
  if (grid == "y")    t <- t + theme(panel.grid.major.x = element_blank())
  if (grid == "x")    t <- t + theme(panel.grid.major.y = element_blank())
  if (grid == "none") t <- t + theme(panel.grid.major = element_blank())
  t
}

# Colours and font from the "Five findings" design
ink   <- "#333333"
track <- "#E2E2E2"
plot_font <- "Public Sans"  # files in R/fonts/, registered in setup.R

# Dots for publishers and countries: neutral charcoal
dot_col   <- "#3a3a3a"

# Lines over the dots: median, or share across all articles
ref_col   <- "#111111"

pal   <- c(full_oa = "#DCAA5D", hybrid = "#4B92B7", closed = "#DADADA")

open_light <- "#79ACCD"

# Licences are terracotta, from CC BY (dark) to CC BY-NC-ND (light)
oc_col <- c(closed = pal[["closed"]], cc_by = "#BF5A48", other_cc = "#D9887A",
            nc_nd = "#E9B1A6")

fmt_axis <- scales::label_number(scale_cut = scales::cut_short_scale())
pct      <- scales::label_percent(accuracy = 1)
comma    <- scales::label_comma()

sz <- function(big, small, large) if (big) large else small

tip <- function(title, ...) {
  paste0("<div class='oa-tip'><b>", title, "</b><table>", paste0(...), "</table></div>")
}

# Hover per year: an invisible column carries the tooltip; a vertical guide and
# dots appear on hover (styled by the hover CSS below)
hover_years <- function(cols, dots, big) {
  cols <- mutate(cols,
    xmin = pmax(pub_year - 0.5, min(pub_year)),
    xmax = pmin(pub_year + 0.5, max(pub_year))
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

# Only the font of the site. By default, girafe() adds 18 MB of Liberation fonts to
# every page, which no chart uses
chart_fonts <- gdtools::font_set(sans = plot_font, serif = plot_font, mono = plot_font, symbol = plot_font)
chart_fonts$dependencies <- list()

# Hoverable chart, size in inches; all charts share the tooltip style
chapter_girafe <- function(p, w = 6, h = 3.4, hover = hover_bar) {
  girafe(
    ggobj = p, width_svg = w, height_svg = h, bg = "transparent",
    font_set = chart_fonts,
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

theme_chapter <- function(base_size = 11) {
  theme_goe(base_size = base_size, base_family = plot_font) +
    theme(
      legend.position = "none",
      axis.title      = element_blank(),
      plot.background = element_blank(),
      plot.margin     = margin(6, 14, 4, 4)
    )
}

fig      <- function(caption, ...) tags$figure(class = "oa-fig", tags$figcaption(caption), ...)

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
