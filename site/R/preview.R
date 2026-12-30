# The picture that chats and social media show beside a link to the site: name and the three
# colours of the charts, no figures, so it stays the same with each data release.
# Run from the project root, only after a change of name or colours: Rscript site/R/preview.R

site_root <- ""
source("site/R/setup.R")

bands <- tibble(type = names(type_col), xmin = 0:2 / 3, xmax = 1:3 / 3)
picture <- ggplot(bands) +
  geom_rect(aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = 0.05, fill = type)) +
  annotate(
    "text",
    x = 0.075,
    y = c(0.62, 0.43),
    label = c("HOAD", "Hybrid Open Access Dashboard"),
    size = c(34, 15),
    fontface = c("bold", "plain"),
    colour = ink,
    family = plot_font,
    hjust = 0
  ) +
  scale_fill_manual(values = type_col, guide = "none") +
  coord_cartesian(xlim = 0:1, ylim = 0:1, expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA))
# 1200 x 630 pixels, the size these services ask for
ragg::agg_png("site/assets/preview.png", width = 1200, height = 630, res = 100)
print(picture)
invisible(dev.off())
