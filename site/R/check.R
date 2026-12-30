# Checks the built site before it is published: every page is there, links and files
# inside the site exist, no missing values in the text, the Markdown versions are
# complete, and it fits on GitHub Pages.
# Run from the project root after `quarto render site`: Rscript site/R/check.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
site <- "site/_site"
problems <- character()

# What stands in the brackets of `pattern`, each once
find_all <- function(text, pattern) unique(str_match_all(text, pattern)[[1]][, 2])

# index.html is the overview, overview/ forwards from its former address
pages <- c(
  "index.html",
  file.path(
    c(
      "overview",
      "countries",
      "publishers",
      "agreements",
      "journals",
      "data",
      "methods",
      "tutorial",
      "privacy",
      "releases",
      file.path("countries", country_pages$country_code),
      file.path("publishers", publisher_pages$page),
      file.path("agreements", agreement_pages$page)
    ),
    "index.html"
  )
)
missing <- c(pages, "404.html")[!file.exists(file.path(site, c(pages, "404.html")))]
if (length(missing)) {
  problems <- c(problems, paste("Missing page:", missing))
}

# The sections of Methods, which the links below the charts lead to
sections <- if ("methods/index.html" %in% missing) {
  character()
} else {
  find_all(read_file(file.path(site, "methods/index.html")), '\\sid="([^"]+)"')
}

for (page in setdiff(pages, missing)) {
  html <- read_file(file.path(site, page))
  links <- find_all(html, '<(?:a|link|script|img)\\b[^>]*?\\s(?:href|src)="([^"]*)"')
  links <- links[!str_detect(links, "^([a-z]+:|//|#|\\?|$)")] |>
    str_remove("[?#].*$") |>
    URLdecode() |>
    unique()
  to <- file.path(site, dirname(page), links)
  gone <- links[!file.exists(if_else(str_detect(to, "/$"), paste0(to, "index.html"), to))]
  if (length(gone)) {
    problems <- c(problems, paste0(page, ": no such file: ", gone))
  }
  ids <- find_all(html, '\\sid="([^"]+)"')
  # "#sql=" on the page of the data viewer opens a query there, and every browser knows "#top"
  anchors <- find_all(html, 'href="#([^"]+)"') |>
    str_subset("^(sql=|top$)", negate = TRUE)
  if (length(setdiff(anchors, ids))) {
    problems <- c(problems, paste0(page, ": no such anchor: #", setdiff(anchors, ids)))
  }
  to_methods <- find_all(html, 'href="[./]*methods/#([^"]+)"')
  if (length(setdiff(to_methods, sections))) {
    problems <- c(
      problems,
      paste0(page, ": no such section of Methods: #", setdiff(to_methods, sections))
    )
  }
  # without it, tables with a search stay empty, see oa_reactable()
  if (str_detect(html, "oaTables\\.") && !str_detect(html, 'src="[^"]*assets/tables\\.js')) {
    problems <- c(problems, paste0(page, ": has tables, but not tables_js"))
  }
  text <- html |> str_remove_all("(?s)<(script|style)\\b.*?</\\1>") |> str_remove_all("<[^>]+>")
  if (str_detect(text, "\\bNaN\\b|\\bNA%|\\bInf%")) {
    problems <- c(problems, paste0(page, ": missing value in the text"))
  }
}

# The Markdown versions, see llms.R: one per page, with figures, listed in llms.txt, and
# their links inside the site lead to a file
base <- paste0(sub("/$", "", yaml::read_yaml("site/_quarto.yml")$website$`site-url`), "/")
md_pages <- str_replace(setdiff(pages, "overview/index.html"), "html$", "llms.md")
index <- if (file.exists(file.path(site, "llms.txt"))) {
  read_file(file.path(site, "llms.txt"))
} else {
  ""
}
problems <- c(
  problems,
  paste(
    "Not in llms.txt:",
    md_pages[!str_detect(index, fixed(paste0("(", base, md_pages, ")")))]
  ) |>
    str_subset("index")
)
for (page in md_pages) {
  if (!file.exists(file.path(site, page))) {
    problems <- c(problems, paste("Missing:", page))
    next
  }
  md <- read_file(file.path(site, page))
  links <- find_all(md, paste0("\\]\\(", str_escape(base), "([^)#\\s]*)")) |> URLdecode()
  gone <- links[
    !file.exists(file.path(
      site,
      if_else(links == "" | str_detect(links, "/$"), paste0(links, "index.html"), links)
    ))
  ]
  if (length(gone)) {
    problems <- c(problems, paste0(page, ": no such file: ", gone))
  }
  # Methods and Privacy are text and have no table
  if (
    !str_detect(md, "\\n\\|") &&
      !page %in% c("methods/index.llms.md", "privacy/index.llms.md") ||
      str_detect(md, "<div|<svg|base64|\\bNaN\\b|\\bNA%")
  ) {
    problems <- c(problems, paste0(page, ": no table, or something other than Markdown"))
  }
}

size <- sum(file.size(list.files(site, recursive = TRUE, full.names = TRUE))) / 1e6
message(length(pages), " pages, ", round(size), " MB")
if (size > 900) {
  problems <- c(problems, "Larger than 900 MB; GitHub Pages takes up to 1 GB")
}
if (length(problems)) {
  stop(length(problems), " problems:\n", paste(head(problems, 40), collapse = "\n"), call. = FALSE)
}
