# Writes one index.qmd for each country, publisher and agreement with a page, from the
# lists country-pages.csv, publisher-pages.csv and agreement-pages.csv. The pages
# themselves are in _country.qmd, _publisher.qmd and _agreement.qmd.
# Run from the project root: Rscript site/R/pages.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
stub <- '---
title: "%s"
pagetitle: "%s"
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

# `title` of the browser tab, `llms` in llms.txt, see llms.R
write_pages <- function(folder, id, title, variable, template, llms = title) {
  stopifnot(!anyDuplicated(id), !anyNA(id))
  old <- setdiff(
    list.files(file.path("site", folder), "^index\\.qmd$", recursive = TRUE),
    c("index.qmd", file.path(id, "index.qmd"))
  )
  unlink(file.path("site", folder, dirname(old)), recursive = TRUE)
  pwalk(list(id, title, llms), \(i, t, l) {
    dir.create(file.path("site", folder, i), showWarnings = FALSE)
    write_file(
      sprintf(stub, l, t, variable, i, template),
      file.path("site", folder, i, "index.qmd")
    )
  })
  message(folder, ": ", length(id), " pages")
}

write_pages(
  "countries",
  country_pages$country_code,
  country_name(country_pages$country_code),
  "home",
  "country",
  sprintf(
    "%s: open access by publisher, institution and agreement",
    country_name(country_pages$country_code)
  )
)
write_pages(
  "publishers",
  publisher_pages$page,
  publisher_pages$publisher,
  "page",
  "publisher",
  sprintf("%s: open access by country, institution and agreement", publisher_pages$publisher)
)
write_pages(
  "agreements",
  agreement_pages$page,
  with(
    agreement_pages,
    sprintf(
      "%s %s in %s%s",
      publisher,
      if_else(str_detect(agreements, fixed("|")), "agreements", "agreement"),
      if_else(is.na(region) & country_code %in% c("US", "GB", "NL"), "the ", ""),
      coalesce(region, country_name(country_code))
    )
  ),
  "page",
  "agreement",
  # titles do not name the consortium and can be the same, the list for language models tells them apart
  with(
    agreement_pages,
    sprintf("%s in %s, %s", publisher, coalesce(region, country_name(country_code)), consortium)
  )
)
