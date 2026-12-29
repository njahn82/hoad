# Runs the SQL files in site/R/sql/ with DuckDB. Needs the tidyverse.

# `files`: names in sql/, run one after the other in one session, `values`: what stands for
# {name} in them, as a named list. TRUE if everything worked
run_sql <- function(files, values) {
  sql <- map_chr(files, \(file) read_file(sprintf("site/R/sql/%s.sql", file)))
  for (name in names(values)) {
    sql <- str_replace_all(sql, fixed(sprintf("{%s}", name)), as.character(values[[name]]))
  }
  unfilled <- unique(unlist(str_extract_all(sql, "\\{[a-z_0-9]+\\}")))
  if (length(unfilled)) {
    stop("No value for ", paste(unfilled, collapse = ", "), " in ", paste(files, collapse = ", "))
  }
  script <- tempfile(fileext = ".sql")
  write_lines(sql, script)
  system2("duckdb", c("-no-agent", "-bail"), stdin = script) == 0
}
