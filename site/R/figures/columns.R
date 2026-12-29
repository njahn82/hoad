# What the columns of the tables mean: columns.md, with the release and the years filled in.

read_file("site/R/figures/columns.md") |>
  str_glue(.trim = FALSE) |>
  write_file(file.path(out, "README.md"))
