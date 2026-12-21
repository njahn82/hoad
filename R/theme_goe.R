# theme_goe.R — chart and table style in Danish-newspaper look
#
# Colours inspired by Berlingske and Weekendavisen, nudged toward Göttingen;
# chart anatomy after think tanks (Urban Institute, Statistics Denmark).
#
#   source("theme_goe.R")
#   ggplot(df, aes(x, y)) + geom_line(colour = goe_blue) + theme_goe()
#
# Font: one standard sans serif everywhere. In R that is the system "sans"
# (Arial on Windows, Helvetica on macOS) — nothing to install.
# Render with ragg for every format so R uses the system fonts:
#   knitr::opts_chunk$set(dev = "ragg_png", dpi = 300)
# Avoid SVG for Typst/PDF: letters get stretched if fonts differ.

library(ggplot2)

# ---- Colours --------------------------------------------------------------
# Inspired by Berlingske and Weekendavisen. The categorical colours are kept
# deliberately apart from the 13 Göttingen faculty colours (distance >= 10 in
# OKLab), so a colour in a chart is never mistaken for a faculty. For charts
# whose categories ARE faculties, use the official goe_faculty colours below.

goe_ink   <- "#121417"  # titles, text, zero line
goe_grey  <- "#737373"  # subtitles, axis labels, source line (4.7:1 on white)
goe_grid  <- "#dedede"  # gridlines and rules
goe_light <- "#f5f5f5"  # panels, table stripes
goe_navy  <- "#0a336a"  # headline numbers (close to Uni-Blau HKS 41)

goe_blue    <- "#0f58a4"  # the default single series / highlight
goe_context <- "#c3c3c3"  # everything that is not the story

# Categorical: always in this order, max 6. Sky blue is below 3:1 on white,
# so label it directly.
goe_palette <- c(
  blau    = "#0f58a4",
  ocker   = "#a9821e",
  beere   = "#911560",
  himmel  = "#48a7db",
  violett = "#9a5fb8",
  gruen   = "#1d9d77"
)

# Official faculty colours (uni-goettingen.de/de/589412.html, via {unicol}).
# Only for charts whose categories are faculties; then colour = faculty,
# the same in every chart.
goe_faculty <- c(
  "Agrarwissenschaften"                  = "#25795d",
  "Biologie und Psychologie"             = "#fd8f4a",
  "Chemie"                               = "#eeb32a",
  "Forstwissenschaften und Waldökologie" = "#256951",
  "Geowissenschaften und Geographie"     = "#ac5b53",
  "Mathematik und Informatik"            = "#e07f41",
  "Physik"                               = "#fda642",
  "Rechtswissenschaften"                 = "#c70d2d",
  "Sozialwissenschaften"                 = "#b52141",
  "Wirtschaftswissenschaften"            = "#2b7ab3",
  "Philosophische Fakultät"              = "#45195c",
  "Theologie"                            = "#44253d",
  "Universitätsmedizin"                  = "#153268"
)

# ---- Theme ----------------------------------------------------------------
# Urban-Institute-style defaults: left-aligned title, horizontal grid only,
# short ticks on the x-axis only, legend on top, source bottom-left.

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

# The dark baseline is the x-axis line itself, so the x ticks always sit on it.
# For it to be the zero line, start the y-axis exactly at zero:
#   + scale_y_goe_zero()
scale_y_goe_zero <- function(..., top = 0.05)
  scale_y_continuous(..., limits = c(0, NA),
                     expand = expansion(mult = c(0, top)))

# Data that runs below zero (e.g. diverging bars): keep the axis line off and
# draw zero inside the panel instead:
#   theme_goe(baseline = FALSE) + goe_zero_line()
goe_zero_line <- function(y = 0)
  geom_hline(yintercept = y, colour = goe_ink, linewidth = 0.4)
goe_baseline <- goe_zero_line  # old name, kept so existing code still runs

# ---- Scales ---------------------------------------------------------------

scale_colour_goe <- function(...) scale_colour_manual(values = unname(goe_palette), ...)
scale_color_goe  <- scale_colour_goe
scale_fill_goe   <- function(...) scale_fill_manual(values = unname(goe_palette), ...)

# Faculty charts: names in the data must match names(goe_faculty).
# Several faculty colours are light or close to each other: label directly.
scale_colour_goe_faculty <- function(...) scale_colour_manual(values = goe_faculty, ...)
scale_fill_goe_faculty   <- function(...) scale_fill_manual(values = goe_faculty, ...)

# Sequential (one hue, light -> dark) for magnitude: light blue -> blue
# -> dark blue, interpolated in a perceptual colour space.
goe_seq <- c("#e4edf7", "#9ab7db", "#5585be", "#0f58a4", "#0a336a")

scale_fill_goe_seq <- function(...)
  scale_fill_gradientn(colours = goe_seq, ...)
scale_colour_goe_seq <- function(...)
  scale_colour_gradientn(colours = goe_seq, ...)
# Binned version (classed maps, heatmaps): five steps
scale_fill_goe_binned <- function(...)
  scale_fill_stepsn(colours = goe_seq, n.breaks = 5, ...)

# Diverging (two hues, neutral midpoint) for above/below a reference:
# berry/pink <- light grey -> blue. Both sides have matched lightness.
goe_div <- c("#911560", "#ce6196", "#e9b2c9", "#efefef",
             "#acc7e4", "#4f90d2", "#0f58a4")

scale_fill_goe_div <- function(midpoint = 0, limits = NULL, ...)
  scale_fill_gradientn(colours = goe_div, limits = limits,
                       rescaler = function(x, to = c(0, 1), from = range(x, na.rm = TRUE))
                         scales::rescale_mid(x, to, from, mid = midpoint), ...)
scale_colour_goe_div <- function(midpoint = 0, limits = NULL, ...)
  scale_colour_gradientn(colours = goe_div, limits = limits,
                         rescaler = function(x, to = c(0, 1), from = range(x, na.rm = TRUE))
                           scales::rescale_mid(x, to, from, mid = midpoint), ...)
# Binned: symmetric limits, e.g. scale_fill_goe_div_binned(limits = c(-15, 15))
scale_fill_goe_div_binned <- function(limits, n.breaks = 7, ...)
  scale_fill_stepsn(colours = goe_div, limits = limits, n.breaks = n.breaks, ...)

# Highlight one group, grey the rest:
#   aes(colour = goe_focus(group, "Master")) + scale_colour_identity()
goe_focus <- function(x, focus) ifelse(x %in% focus, goe_blue, goe_context)

# Source line in DST style: source + table/dataset + data date
#   labs(caption = goe_source("Studierendenstatistik", "Stand: 01.12.2025"))
goe_source <- function(source, date = NULL, data = NULL) {
  paste(c(paste("Quelle:", source), data, date), collapse = " · ")
}

# ---- Tables (gt) ----------------------------------------------------------

gt_goe <- function(data, font = c("Arial", "Helvetica", "sans-serif")) {
  data |>
    gt::opt_table_font(font = font) |>
    gt::tab_options(
      table.font.color                  = goe_ink,
      table.font.size                   = gt::px(14),
      heading.align                     = "left",
      heading.title.font.weight         = "bold",
      table.border.top.style            = "none",
      heading.border.bottom.style       = "none",
      column_labels.font.weight         = "bold",
      column_labels.border.top.style    = "none",
      column_labels.border.bottom.color = goe_ink,
      column_labels.border.bottom.width = gt::px(1.5),
      table_body.hlines.color           = goe_grid,
      table_body.border.bottom.color    = goe_ink,
      data_row.padding                  = gt::px(5),
      source_notes.font.size            = gt::px(12),
      table.border.bottom.style         = "none"
    )
}
