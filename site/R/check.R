# Checks the built site before it is published: every page is there, links and files
# inside the site exist, no missing values in the text, and it fits on GitHub Pages.
# Run from the project root after `quarto render site`: Rscript site/R/check.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
site <- "site/_site"
problems <- character()

# index.html is the overview, overview/ forwards from its former address
pages <- c("index.html", file.path(c("overview", "countries", "publishers", "agreements", "journals", "data",
  file.path("countries", country_pages$country_code), file.path("publishers", publisher_pages$page), file.path("agreements", agreement_pages$page)), "index.html"))
missing <- pages[!file.exists(file.path(site, pages))]
if (length(missing)) problems <- c(problems, paste("Missing page:", missing))

for (page in setdiff(pages, missing)) {
  html <- read_file(file.path(site, page))
  links <- str_match_all(html, '<(?:a|link|script|img)\\b[^>]*?\\s(?:href|src)="([^"]*)"')[[1]][, 2] |> unique()
  links <- links[!str_detect(links, "^([a-z]+:|//|#|\\?|$)")] |> str_remove("[?#].*$") |> URLdecode() |> unique()
  to <- file.path(site, dirname(page), links)
  gone <- links[!file.exists(if_else(str_detect(to, "/$"), paste0(to, "index.html"), to))]
  if (length(gone)) problems <- c(problems, paste0(page, ": no such file: ", gone))
  ids <- str_match_all(html, '\\sid="([^"]+)"')[[1]][, 2]
  anchors <- str_match_all(html, 'href="#([^"]+)"')[[1]][, 2] |> unique()
  if (length(setdiff(anchors, ids))) problems <- c(problems, paste0(page, ": no such anchor: #", setdiff(anchors, ids)))
  text <- html |> str_remove_all("(?s)<(script|style)\\b.*?</\\1>") |> str_remove_all("<[^>]+>")
  if (str_detect(text, "\\bNaN\\b|\\bNA%|\\bInf%")) problems <- c(problems, paste0(page, ": missing value in the text"))
}

size <- sum(file.size(list.files(site, recursive = TRUE, full.names = TRUE))) / 1e6
message(length(pages), " pages, ", round(size), " MB")
if (size > 900) problems <- c(problems, "Larger than 900 MB; GitHub Pages takes up to 1 GB")
if (length(problems)) stop(length(problems), " problems:\n", paste(head(problems, 40), collapse = "\n"), call. = FALSE)
