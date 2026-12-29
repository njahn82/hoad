# Names of institutions, and their coding in Germany. In Germany, institutions follow the
# Kompetenznetzwerk Bibliometrie (KB): a university counts with its hospital, Max Planck and
# Fraunhofer with their institutes. Elsewhere each ROR ID counts as one institution.
#
# Two kinds of tables are used by the steps after this one:
# - places: one row per ROR ID, from places_in(). `id` is the ROR ID of the institution it
#   counts with, `part` the hospital or institute, `words` other names for the search
# - article places: one row per article, institution (`id`) and part, from article_places()

no_institution <- "NA (no institution in OpenAlex)" # one row for all articles without a ROR ID
no_hospital <- "Without university hospital"
no_institute <- "NA (no institute given)"

# ---- Names ------------------------------------------------------------------------
# One name per ROR ID, from OpenAlex, for all institutions of first authors: table
# `institutions` of jnanalytics. The names in the agreement lists differ from list to list and
# cover few institutions. Here they only help the search: `other_words` has the words of these
# and of other names in OpenAlex. A handful of IDs are in neither source

# One row per ROR ID and word. `names`: ror and name
split_words <- function(names) {
  names |>
    mutate(word = str_split(str_to_lower(name), "[^[:alnum:]]+")) |>
    select(ror, word) |>
    unnest(word) |>
    filter(str_length(word) > 1) |>
    distinct()
}

read_institution_names <- function() {
  openalex <- arrow::read_parquet("my_data/institutions.parquet") |>
    mutate(other_names = lapply(other_names, as.character))
  listed <- jn_tbl(src, "agreement_institutions") |>
    distinct(ror, inst_name) |>
    collect() |>
    filter(!is.na(inst_name))
  only_listed <- listed |>
    filter(!ror %in% openalex$ror) |>
    arrange(ror, inst_name) |>
    distinct(ror, .keep_all = TRUE) |>
    transmute(ror, institution = str_squish(inst_name))
  names <- bind_rows(transmute(openalex, ror, institution = name), only_listed)
  other_words <- bind_rows(
    openalex |> select(ror, name = other_names) |> unnest(name),
    rename(listed, name = inst_name)
  ) |>
    split_words() |>
    anti_join(split_words(rename(names, name = institution)), by = c("ror", "word")) |>
    summarise(.by = ror, other_words = paste(word, collapse = " "))
  names |>
    left_join(other_words, by = "ror") |>
    mutate(other_words = coalesce(other_words, ""))
}

all_institution_names <- read_institution_names()

institution_names <- function(rors) {
  tibble(ror = unique(na.omit(rors))) |>
    left_join(all_institution_names, by = "ror") |>
    mutate(
      institution = coalesce(institution, paste("ROR", str_remove(ror, "https://ror.org/"))),
      other_words = coalesce(other_words, "")
    )
}

# ---- Coding of the KB -------------------------------------------------------------
# Table kb_institutions of jnanalytics, one row per ROR ID. `kb_unit`: the hospital or institute
kb <- arrow::read_parquet("my_data/kb_institutions.parquet")
write_table(select(kb, ror, kb_group_id, kb_group, kb_unit, kb_sectors), "kb-institutions")

sector_names <- c(
  uni = "University",
  mpg = "Max Planck",
  fhg = "Fraunhofer",
  hgf = "Helmholtz",
  wgl = "Leibniz",
  fh = "University of applied sciences",
  khmh = "Art or music college",
  hosp = "Hospital",
  `res-b` = "Federal research",
  `res-l` = "State research",
  akad = "Academy of sciences",
  com = "Company",
  pub = "Public authority",
  ev = "Association",
  int = "International organisation",
  foreign = "Foreign organisation",
  virt = "Research network",
  prax = "Practice or laboratory",
  sfdfg = "Other research",
  aif = "Industrial research",
  priv = "Private",
  sonst = "Other"
)
stopifnot(all(na.omit(unlist(str_split(kb$kb_sectors, fixed("|")))) %in% names(sector_names)))

# "uni|hosp" as "University | Hospital"
sector_label <- function(kb_sectors) {
  marks <- c("sfdfg", "aif") # stand next to a sector, and count only if there is no other
  map_chr(str_split(kb_sectors, fixed("|")), \(codes) {
    if (anyNA(codes)) {
      return("NA")
    }
    if (!all(codes %in% marks)) {
      codes <- setdiff(codes, marks)
    }
    paste(sector_names[names(sector_names) %in% codes], collapse = " | ")
  })
}

# ---- Places -----------------------------------------------------------------------
# `names`: from institution_names(), `sizes`: articles per ROR ID
places_in <- function(country, names, sizes) {
  if (country == "DE") kb_places(names, sizes) else ror_places(names)
}

# One institution per ROR ID, without sectors and parts
ror_places <- function(names) {
  names |>
    transmute(
      ror,
      id = ror,
      kb_id = NA_character_,
      institution,
      sector = "NA",
      part = NA_character_,
      words = other_words
    )
}

# Germany. The largest ROR ID of an institution stands for it on all pages. Institutions the KB
# does not have keep their name in OpenAlex, with the sector NA
kb_places <- function(names, sizes) {
  top <- kb |>
    filter(is.na(kb_unit)) |>
    left_join(sizes, by = "ror") |>
    arrange(kb_group_id, desc(coalesce(n, 0L)), ror) |>
    distinct(kb_group_id, .keep_all = TRUE) |>
    select(kb_group_id, id = ror, top_sectors = kb_sectors)
  coded <- kb |>
    left_join(top, by = "kb_group_id") |>
    mutate(id = coalesce(id, ror)) |>
    left_join(names, by = "ror") |>
    transmute(
      ror,
      id,
      kb_id = kb_group_id,
      words = str_squish(paste(coalesce(institution, ""), coalesce(other_words, ""))),
      institution = kb_group,
      sector = sector_label(coalesce(top_sectors, kb_sectors)),
      part = kb_unit
    )
  bind_rows(coded, ror_places(filter(names, !ror %in% kb$ror)))
}

# One row per institution, with the words of its parts left out
top_levels <- function(places) {
  places |>
    summarise(
      .by = c(id, kb_id, institution, sector),
      words = paste(unique(words[is.na(part)]), collapse = " ")
    )
}

# `first_authors`: doi and ror. An article with the hospital is not counted as "without", also
# if its author names the university as well
article_places <- function(first_authors, places) {
  with_parts <- unique(places$id[!is.na(places$part)])
  with_institutes <- unique(places$id[places$sector %in% c("Max Planck", "Fraunhofer")])
  first_authors |>
    inner_join(places, by = "ror") |>
    distinct(doi, id, part) |>
    filter(.by = c(doi, id), !is.na(part) | all(is.na(part))) |>
    mutate(
      part = case_when(
        !is.na(part) ~ part,
        id %in% intersect(with_parts, with_institutes) ~ no_institute,
        id %in% with_parts ~ no_hospital
      )
    )
}

# ---- Packed for the pages ---------------------------------------------------------
# The file of a table by institution. `rows`: one row per institution with v, see join_years(),
# and on publisher pages its country. `parts`: the same for hospitals and institutes, with "id",
# a tab and "part" as ID, from part_key(); NULL in countries without parts
write_packed_institutions <- function(rows, parts, places, name) {
  columns <- list(
    years = years,
    t = rows$institution,
    i = str_remove(rows$id, "https://ror.org/"),
    o = rows$words,
    v = rows$v
  )
  if ("country" %in% names(rows)) {
    columns$countries <- sort(unique(rows$country))
    columns$c <- match(rows$country, columns$countries) - 1L
  }
  if (!is.null(parts)) {
    columns$sectors <- sort(unique(rows$sector))
    columns$s <- match(rows$sector, columns$sectors) - 1L
    columns$u <- part_columns(parts, rows$id, places)
  }
  write_packed(columns, name)
}

part_key <- function(d) mutate(d, key = paste(id, part, sep = "\t"))

# For each institution in `ids` a list of its parts: name, years and words for the search
part_columns <- function(parts, ids, places) {
  words <- places |>
    filter(!is.na(part)) |>
    summarise(.by = c(id, part), words = paste(unique(words), collapse = " "))
  by_institution <- parts |>
    separate_wider_delim(id, "\t", names = c("id", "part")) |>
    left_join(words, by = c("id", "part")) |>
    mutate(words = coalesce(words, "")) |>
    arrange(id, part) |>
    summarise(.by = id, parts = list(pmap(list(part, v, words), \(...) c(...))))
  map(match(ids, by_institution$id), \(k) {
    if (is.na(k)) list() else by_institution$parts[[k]]
  })
}
