# Writes one index.qmd for each country, publisher and agreement with a page, from the
# lists country-pages.csv, publisher-pages.csv and agreement-pages.csv. The pages
# themselves are in _country.qmd, _publisher.qmd and _agreement.qmd.
# Run from the project root: Rscript site/R/pages.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
stub <- '---
pagetitle: "%s | HOAD"
format:
  html:
    css: [../../assets/styles.css, ../../assets/components.css]
    page-layout: full
    title-block-style: none
    html-table-processing: none
execute:
  echo: false
  warning: false
  message: false
---

```{r}
#| label: page-id
# Written by site/R/pages.R, do not edit
knitr::opts_knit$set(root.dir = normalizePath("../../.."))
%s <- "%s"
```

{{< include ../_%s.qmd >}}
'
write_pages <- function(folder, id, title, variable, template) {
  stopifnot(!anyDuplicated(id), !anyNA(id))
  old <- setdiff(list.files(file.path("site", folder), "^index\\.qmd$", recursive = TRUE), c("index.qmd", file.path(id, "index.qmd")))
  unlink(file.path("site", folder, dirname(old)), recursive = TRUE)
  walk2(id, title, \(i, t) {
    dir.create(file.path("site", folder, i), showWarnings = FALSE)
    write_file(sprintf(stub, t, variable, i, template), file.path("site", folder, i, "index.qmd"))
  })
  message(folder, ": ", length(id), " pages")
}
write_pages("countries", country_pages$country_code, country_name(country_pages$country_code), "home", "country")
write_pages("publishers", publisher_pages$page, publisher_pages$publisher, "page", "publisher")
write_pages("agreements", agreement_pages$page, with(agreement_pages, sprintf("%s agreements in %s%s", publisher, if_else(is.na(region) & country_code %in% c("US", "GB", "NL"), "the ", ""), coalesce(region, country_name(country_code)))), "page", "agreement")
