# Calculates the small tables behind the charts and writes them to site/figures/. The pages
# read these files, so a chart and its download cannot differ. Run once per data release and
# after a change to the lists of pages, from the project root: Rscript site/R/figures.R
# With a folder, the tables go there, to compare them with those of before:
# Rscript site/R/figures.R /tmp/figures-new

suppressPackageStartupMessages({
  library(jnanalytics)
  library(tidyverse)
})
source("site/R/settings.R")
source("site/R/indicators.R") # how everything is counted
src <- jn_source("my_data") # reads the release as it is, no download
source("site/R/scope.R")

arguments <- commandArgs(trailingOnly = TRUE)
out <- if (length(arguments)) arguments[1] else "site/figures"

# The steps, one file each in site/R/figures/. The order matters: a step uses the tables of
# the steps before it
steps <- c(
  "helpers", # write tables, pack them for the page scripts
  "release-tables", # which articles count, and their matches to agreements
  "overview", # by year, publisher and country, licences, open metadata
  "journals", # by journal
  "institutions", # names of institutions, and their coding in Germany
  "consortia", # names and countries of consortia
  "openapc", # our estimate and OpenAPC
  "country-pages",
  "publisher-pages",
  "agreement-pages",
  "all-agreements", # the table of the Agreements page
  "columns" # what the columns mean, figures/README.md
)
for (step in steps) {
  source(sprintf("site/R/figures/%s.R", step))
}
