# Downloads the data release named in settings.R to my_data/ (about 900 MB), or nothing
# if it is already there. Run from the project root: Rscript site/R/data.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
source("site/R/duckdb.R")
jnanalytics::jn_download("my_data", release = data_release)
jnanalytics::jn_download(
  "my_data",
  release = data_release,
  tables = c("articles", "article_first_authors")
)

# Tables that are not in the release yet, see data/README.md
for (file in list.files("data", "parquet$")) {
  if (!file.exists(file.path("my_data", file))) file.copy(file.path("data", file), "my_data")
}

# Eligible articles by country: the country of the participating institution counts, not
# that of the consortium, as New Zealand takes part in agreements of the Australian CAUL.
# The next release counts by the same rule (`articles_eligible` in journal_year_country).
# An article matched through a parent or child of the first author's institution counts
# if the author is in the country where that institution has most of its articles.
# Counted again after every download, which writes jn_release.json
eligible_file <- "my_data/eligible_countries.parquet"
if (
  !file.exists(eligible_file) || file.mtime(eligible_file) < file.mtime("my_data/jn_release.json")
) {
  written <- run_sql("eligible-countries", list(from = y0, to = y2, file = eligible_file))
  if (!written) {
    unlink(eligible_file)
    stop("Eligible articles by country were not counted")
  }
  message("eligible_countries: ", round(file.size(eligible_file) / 1e6), " MB")
}
