# Colours, number formats, chart theme, tooltips and table style. Needs the tidyverse,
# ggiraph and htmltools, and settings.R.

# ---- Colours and font -----------------------------------------------------------------
ink <- "#333333"
axis_ink <- "#121417"
axis_grey <- "#737373" # axis labels (4.7:1 on white)
grid_grey <- "#dedede"
track <- "#E2E2E2"
plot_font <- "Public Sans" # files in R/fonts/, registered in setup.R

# Dots for publishers: neutral charcoal
dot_col <- "#3a3a3a"

# Lines over the dots: share across all articles
ref_col <- "#111111"

pal <- c(full_oa = "#DCAA5D", hybrid = "#4B92B7", closed = "#DADADA")

open_light <- "#79ACCD"

fmt_axis <- scales::label_number(scale_cut = c(0, k = 1e3, M = 1e6)) # 627k, as in the tables, see short() in tables.js
pct <- scales::label_percent(accuracy = 1)
comma <- scales::label_comma()

tip <- function(title, ...) {
  paste0("<div class='oa-tip'><b>", title, "</b><table>", paste0(...), "</table></div>")
}

# Hover per year: an invisible column carries the tooltip; a vertical guide and
# dots appear on hover (styled by the hover CSS below)
hover_years <- function(cols, dots, big) {
  cols <- mutate(
    cols,
    xmin = pmax(pub_year - 0.5, min(pub_year)),
    xmax = pmin(pub_year + 0.5, max(pub_year))
  )
  list(
    geom_segment_interactive(
      data = cols,
      aes(x = pub_year, xend = pub_year, y = ymin, yend = ymax, data_id = pub_year),
      inherit.aes = FALSE,
      colour = NA
    ),
    geom_point_interactive(
      data = dots,
      aes(x = pub_year, y = y, data_id = pub_year),
      inherit.aes = FALSE,
      shape = 21,
      size = if (big) 3.2 else 1.6,
      colour = "white",
      fill = "white",
      alpha = 0
    ),
    geom_rect_interactive(
      data = cols,
      aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf, tooltip = tooltip, data_id = pub_year),
      inherit.aes = FALSE,
      fill = NA
    )
  )
}

hover_guide <- girafe_css(
  css = "",
  line = "stroke:#333333;stroke-width:1px;",
  point = "fill:white;stroke:#333333;stroke-width:1.5px;"
)
hover_dot <- girafe_css(css = "", point = "fill:#333333;fill-opacity:1;")
hover_bar <- girafe_css(css = "", area = "stroke:#333333;stroke-width:1.5px;")

# Only the font of the site. By default, girafe() adds 18 MB of Liberation fonts to
# every page, which no chart uses
chart_fonts <- gdtools::font_set(
  sans = plot_font,
  serif = plot_font,
  mono = plot_font,
  symbol = plot_font
)
chart_fonts$dependencies <- list()

# Hoverable chart, size in inches; all charts share the tooltip style
chapter_girafe <- function(p, w = 6, h = 3.4, hover = hover_bar) {
  girafe(
    ggobj = p,
    width_svg = w,
    height_svg = h,
    bg = "transparent",
    font_set = chart_fonts,
    options = list(
      opts_hover(css = hover),
      opts_tooltip(
        css = "background:white;color:#333333;padding:6px 8px;border:1px solid #dedede;border-radius:3px;box-shadow:0 2px 6px rgba(0,0,0,.08);",
        use_fill = FALSE,
        opacity = 1,
        offx = 12,
        offy = 12
      ),
      opts_toolbar(hidden = c("selection", "zoom", "misc")),
      opts_sizing(rescale = TRUE)
    )
  )
}

theme_chapter <- function(base_size = 11) {
  theme_minimal(base_size = base_size, base_family = plot_font) +
    theme(
      text = element_text(colour = axis_ink),
      axis.title = element_blank(),
      axis.text = element_text(colour = axis_grey, size = rel(0.85)),
      axis.line.x = element_line(colour = axis_ink, linewidth = 0.4),
      axis.ticks.x = element_line(colour = axis_ink, linewidth = 0.4),
      axis.ticks.length.x = unit(3, "pt"),
      axis.ticks.y = element_blank(),
      panel.grid.major = element_line(colour = grid_grey, linewidth = 0.3),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", colour = axis_ink, hjust = 0),
      legend.position = "none",
      plot.background = element_blank(),
      plot.margin = margin(6, 14, 4, 4)
    )
}

fig <- function(caption, ...) tags$figure(class = "oa-fig", tags$figcaption(caption), ...)

# Colour keys; a key with two colours is drawn half and half
key_row <- function(...) {
  items <- list(...)
  div(
    class = "oa-keys",
    lapply(names(items), function(nm) {
      cols <- items[[nm]]
      bg <- if (length(cols) == 2) {
        sprintf("background:linear-gradient(90deg, %s 50%%, %s 50%%)", cols[1], cols[2])
      } else {
        sprintf("background:%s", cols)
      }
      span(class = "oa-key", span(class = "sw", style = bg), nm)
    })
  )
}

# A table written by R. `sort`: the column it is sorted by, NULL for the order of its rows.
# All tables search in the same way, see tables.js; a page with such a table needs tables_js
# `page_sizes`: the reader can show more rows on a page, `language`: from table_language()
oa_reactable <- function(
  data,
  columns,
  sort = NULL,
  page_size = 10,
  page_sizes = NULL,
  ...
) {
  reactable::reactable(
    data,
    columns = columns,
    defaultSorted = sort,
    defaultSortOrder = "desc",
    ...,
    showPageSizeOptions = !is.null(page_sizes),
    pageSizeOptions = page_sizes %||% c(10, 25, 50, 100),
    searchMethod = reactable::JS("oaTables.searchRows"),
    defaultPageSize = page_size,
    showPageInfo = TRUE,
    paginationType = "simple",
    highlight = TRUE,
    compact = TRUE,
    borderless = FALSE,
    theme = reactable::reactableTheme(
      color = ink,
      borderColor = "#E2E2E2",
      headerStyle = list(
        borderBottom = "1px solid #333333",
        fontWeight = 500,
        fontSize = "13px",
        color = muted
      ),
      style = list(fontFamily = "inherit", fontSize = "14px", fontVariantNumeric = "tabular-nums"),
      searchInputStyle = list(
        width = "200px",
        alignSelf = "flex-start",
        marginBottom = "6px",
        padding = "3px 8px",
        fontSize = "13px",
        color = ink,
        border = "1px solid #E2E2E2",
        borderRadius = "3px"
      )
    )
  )
}

table_language <- function(...) {
  reactable::reactableLang(pageSizeOptions = "Show {rows}", ...)
}

# Numbers and shares in these tables
count_format <- reactable::colFormat(separators = TRUE, locales = "en-US")
share_format <- reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US")

# One floating tooltip for all elements with data-tip (table bars), and for names that a table
# cuts off. A phone has no hover: there an open row has the whole name, see components.css
tip_js <- tags$script(HTML(
  "
(function(){
  var tip = document.createElement('div'); tip.className = 'oa-float-tip'; tip.hidden = true;
  document.addEventListener('DOMContentLoaded', function(){ document.body.appendChild(tip); });
  document.addEventListener('pointerover', function(e){
    var el = e.target.closest && e.target.closest('[data-tip]');
    if (el) { tip.innerHTML = el.getAttribute('data-tip'); tip.hidden = false; return; }
    var cell = e.pointerType === 'mouse' && e.target.closest && e.target.closest('td');
    tip.hidden = !(cell && cell.scrollWidth > cell.clientWidth && getComputedStyle(cell).textOverflow === 'ellipsis');
    if (!tip.hidden) tip.textContent = cell.textContent;
  });
  document.addEventListener('pointermove', function(e){
    if (tip.hidden) return;
    var x = e.clientX + 14, y = e.clientY + 14, r = tip.getBoundingClientRect();
    if (x + r.width > innerWidth - 8) x = e.clientX - r.width - 14;
    if (y + r.height > innerHeight - 8) y = e.clientY - r.height - 14;
    tip.style.left = x + 'px'; tip.style.top = y + 'px';
  });
})();"
))
