# All agreements, for the table of the Agreements page.

# One row per agreement. `row`: the row of the table, one per publisher, country and consortium;
# it has the name of the page, where there is one
on_page <- agreement_pages |>
  select(row = page, agreement_id = agreements) |>
  separate_longer_delim(agreement_id, fixed("|"))

# Not in the tables of the countries, also those whose country is missing in the release and
# known only from the code of the consortium
other_countries <- agreements |>
  filter(publisher %in% in_scope) |>
  anti_join(country_agreements, by = "agreement_id") |>
  with_consortium() |>
  select(agreement_id, publisher, country_code, consortium, start_date, end_date, dates, lists)

# Agreements that ended before the first year are left out, as in the tables of the countries
table_agreements <- country_agreements |>
  select(!c(institutions, articles, open_access)) |>
  bind_rows(other_countries) |>
  filter(is.na(end_date) | end_date >= as.Date(paste0(y0, "-01-01"))) |>
  left_join(on_page, by = "agreement_id") |>
  # earlier and later ones that are only in the registry join the row of the page
  mutate(
    .by = c(publisher, country_code, consortium),
    row = if_else(lists, row, coalesce(row, first(na.omit(row))))
  ) |>
  mutate(
    row = coalesce(row, paste(publisher, coalesce(country_code, ""), consortium, sep = " | "))
  ) |>
  left_join(institutions_listed, by = "agreement_id") |>
  left_join(journals_listed, by = "agreement_id")
stopifnot(
  !anyDuplicated(table_agreements$agreement_id),
  on_page$agreement_id %in% table_agreements$agreement_id
)
table_agreements |>
  select(
    row,
    agreement_id,
    publisher,
    country_code,
    consortium,
    start_date,
    end_date,
    dates,
    lists,
    institutions,
    journals
  ) |>
  arrange(row, start_date) |>
  write_table("agreements")

# Articles by year. The rows with a page have the numbers of the page
with_page <- agreement_pages$page |>
  set_names() |>
  map(\(page) {
    read_csv(file.path(out, "agreements", page, "articles-by-year.csv"), show_col_types = FALSE)
  }) |>
  bind_rows(.id = "row") |>
  select(!agreement_id)

# In the others, an article in two agreements of a row counts once
row_of <- table_agreements |>
  filter(!row %in% agreement_pages$page) |>
  select(agreement_id, row)
without_page <- matched |>
  filter(agreement_id %in% !!row_of$agreement_id) |>
  anti_join(no_record, by = "doi") |>
  distinct(agreement_id, pub_year, doi, oa_model, is_oa, oa_status) |>
  collect() |>
  inner_join(row_of, by = "agreement_id") |>
  distinct(row, pub_year, doi, oa_model, is_oa, oa_status) |>
  mutate(access = access_type(oa_model, is_oa)) |>
  count_agreement_articles(c("row", "pub_year"))

bind_rows(without_page, with_page) |>
  arrange(row, pub_year) |>
  write_table("agreements-by-year")
