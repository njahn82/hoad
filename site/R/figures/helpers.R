# Write the tables, and pack them for the scripts of the pages.

dir.create(out, showWarnings = FALSE, recursive = TRUE)

# Tables of pages that are no longer listed
unlink(
  setdiff(
    list.dirs(out, recursive = FALSE),
    file.path(out, c(country_pages$country_code, "publishers", "agreements", "viewer"))
  ),
  recursive = TRUE
)
unlink(
  setdiff(
    list.dirs(file.path(out, c("publishers", "agreements")), recursive = FALSE),
    file.path(
      out,
      c(
        file.path("publishers", publisher_pages$page),
        file.path("agreements", agreement_pages$page)
      )
    )
  ),
  recursive = TRUE
)

# ---- Files -----------------------------------------------------------------------
# `name`: without the ending, with the folder of the page, e.g. "DE/licences-by-publisher"
write_table <- function(d, name) {
  write_csv(d, file.path(out, paste0(name, ".csv")), na = "")
  message(name, ": ", nrow(d), " rows")
}

# For large tables: a CSV file would have more than 10 MB
write_large_table <- function(d, name) {
  arrow::write_parquet(d, file.path(out, paste0(name, ".parquet")), compression = "zstd")
  message(name, ": ", nrow(d), " rows")
}

# For the scripts of the pages: a list of columns as compressed JSON. Every column stays a
# list there, also with a single value; a single value needs jsonlite::unbox()
write_packed <- function(columns, name) {
  file <- file.path(out, paste0(name, ".json.gz"))
  connection <- gzfile(file, "wb", compression = 9)
  writeLines(jsonlite::toJSON(columns), connection, sep = "")
  close(connection)
  message(name, ": ", round(file.size(file) / 1e6, 2), " MB")
}

# ---- Years in one string ---------------------------------------------------------
# The packed files have one string per row of a table, with the years separated by ";". A year
# without articles is empty

# `d`: one row per `id` and year, with the numbers of that year in `v`
join_years <- function(d) {
  d |>
    complete(id, pub_year = years, fill = list(v = "")) |>
    arrange(id, pub_year) |>
    summarise(.by = id, v = paste(v, collapse = ";"))
}

# Numbers of a year: articles, hybrid open access, fully open access, eligible, repository
# only. Zeros at the end are left out. `d`: from count_articles(), `id`: its column with the ID
pack_years <- function(d, id) {
  d |>
    transmute(
      id = .data[[id]],
      pub_year,
      v = paste(
        articles,
        hybrid_open_eligible + hybrid_open_not_eligible,
        fully_open_eligible + fully_open_not_eligible,
        hybrid_open_eligible + fully_open_eligible + hybrid_closed_eligible,
        repository_only,
        sep = ","
      ) |>
        str_remove("(,0)+$")
    ) |>
    join_years()
}

# The same for the articles of an agreement. All of them are eligible, so this number is 0
# there, and the page does not show it. `d`: from count_agreement_articles()
pack_agreement_years <- function(d, id) {
  d |>
    transmute(
      id = .data[[id]],
      pub_year,
      v = paste(
        articles,
        hybrid_open_eligible,
        fully_open_eligible,
        0,
        repository_only,
        sep = ","
      ) |>
        str_remove("(,0)+$")
    ) |>
    join_years()
}
