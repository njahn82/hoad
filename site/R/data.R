# Downloads the data release named in settings.R to my_data/ (about 700 MB). Files that
# are already there are kept. Run from the project root: Rscript site/R/data.R

suppressPackageStartupMessages(library(tidyverse))
source("site/R/settings.R")
jnanalytics::jn_download("my_data", release = data_release)
jnanalytics::jn_download("my_data", release = data_release, tables = "article_first_authors")
# Two tables that are not in the release yet, see data/README.md
for (file in list.files("data", "parquet$")) if (!file.exists(file.path("my_data", file))) file.copy(file.path("data", file), "my_data")
