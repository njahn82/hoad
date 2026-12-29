# The queries of the tutorial (site/tutorial/index.qmd): run at each build, shown with their
# results. Plain Markdown, so that the version for language models has them, too

# The tables and views as in the data viewer, written by skill.mjs
tutorial_tables <- read_file("skills/hoad-open-access/scripts/setup.sql") |>
  str_replace_all(fixed("{data}"), "site/figures/viewer")

run_query <- function(sql) {
  out <- system2(
    "duckdb",
    c("-no-agent", "-bail", "-csv"),
    input = c(tutorial_tables, sql),
    stdout = TRUE
  )
  if (!is.null(attr(out, "status")) || !length(out)) {
    stop("A query of the tutorial does not work:\n", sql, call. = FALSE)
  }
  read_csv(I(out), show_col_types = FALSE)
}

fenced <- function(sql) paste0("\n```sql\n", sql, "\n```\n\n")

# A query, the link that runs it in the data viewer (tutorial.js) and its first `rows` rows
show_query <- function(sql, result, rows = Inf) {
  shown <- head(result, rows)
  # numbers as on the other pages, but no comma in a year
  cells <- imap(shown, \(x, name) {
    if (is.numeric(x) && name != "year") comma(x) else as.character(x)
  }) |>
    as_tibble()
  row <- \(x) paste0("| ", paste(x, collapse = " | "), " |")
  cat(
    fenced(sql),
    "[Run this query](../data/){.oa-run}\n\n",
    paste(
      c(
        row(names(cells)),
        row(if_else(map_lgl(shown, is.numeric), "---:", ":---")),
        pmap_chr(unname(cells), \(...) row(c(...)))
      ),
      collapse = "\n"
    ),
    "\n\n",
    if (nrow(shown) < nrow(result)) {
      sprintf("The first %d of %d rows.\n\n", nrow(shown), nrow(result))
    },
    sep = ""
  )
}

# For DuckDB on the reader's computer
local_query <- sprintf(
  "CREATE VIEW articles AS
FROM '%s/figures/viewer/articles-%d.parquet';

COPY (
  SELECT access, count(*) AS articles
  FROM articles
  WHERE publisher = 'Elsevier'
  GROUP BY access
) TO 'elsevier.csv';",
  llms_site,
  y1
)
