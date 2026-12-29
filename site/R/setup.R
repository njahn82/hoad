# Loaded by every page. Pages two folders deep set site_root <- "../../" before.

suppressPackageStartupMessages({
  library(tidyverse)
  library(ggiraph)
  library(htmltools)
})
systemfonts::add_fonts(list.files("site/R/fonts", "ttf$", full.names = TRUE))
if (!exists("site_root")) {
  site_root <- "../"
}
source("site/R/settings.R")
source("site/R/indicators.R")
source("site/R/theme.R")
for (part in c(
  "common",
  "links",
  "page",
  "charts",
  "change",
  "licences",
  "metadata",
  "openapc",
  "agreements",
  "lists"
)) {
  source(sprintf("site/R/components/%s.R", part))
}
source("site/R/llms.R")
release <- jsonlite::fromJSON("my_data/jn_release.json")$release
stopifnot(release == data_release)
