# Settings shared by all scripts and pages. Everything runs from the project root.
# Needs the tidyverse loaded.

data_release <- "2026-11-18"  # release of najkoja/jn_analytics on Hugging Face
# First and last complete year: rankings, changes and the numbers at the top use y1.
# `so_far`: a year that the release covers in part, shown in the charts per year and in
# the year menus. When it is complete, make it y1 and set so_far <- NULL
y0 <- 2019; y1 <- 2025
so_far <- 2026
years <- c(y0:y1, so_far); y2 <- max(years)
year_name <- function(y) if_else(y > y1, paste(y, "so far"), as.character(y))
hybrid_min <- 0.05  # publishers with a smaller share of articles in hybrid journals are left out

# Which countries, publishers and agreements have a page of their own. In the code NA
# is Namibia, so only empty cells are missing
page_list <- function(name) read_csv(sprintf("site/R/%s.csv", name), na = "", show_col_types = FALSE)
country_pages <- page_list("country-pages")  # openapc: compare with OpenAPC
publisher_pages <- page_list("publisher-pages")
agreement_pages <- page_list("agreement-pages")  # agreements: IDs of consecutive agreements, separated by "|"
if (!all(agreement_pages$country_code %in% country_pages$country_code)) stop("agreement-pages.csv: each country needs a row in country-pages.csv")

# The SQL of an overview chart with the years filled in. A line with {year} is repeated
# for each year
chart_sql <- function(name) {
  x <- read_lines(sprintf("site/sql/%s.sql", name))
  each <- \(l) if (str_detect(l, fixed("{year}"))) paste0(str_replace_all(l, fixed("{year}"), as.character(years)), c(rep(",", length(years) - 1), "")) else l
  unlist(lapply(x, each)) |> str_replace_all(c("\\{y0\\}" = as.character(y0), "\\{y1\\}" = as.character(y1), "\\{y2\\}" = as.character(y2))) |> paste0("\n", collapse = "")
}

country_name <- function(x) coalesce(countrycode::countrycode(x, "iso2c", "country.name", warn = FALSE), x)
