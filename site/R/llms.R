# The Markdown version of each page, for language models and search. Quarto writes it as
# index.llms.md beside index.html and lists all pages in llms.txt (`llms-txt` in
# _quarto.yml). Charts and the tables drawn in the browser would be missing there, so each
# page ends with a block that only this version has: the key figures as text and tables, from
# the same data as the charts. The page itself is left out of it.
# Needs settings.R, indicators.R and components/

llms_site <- sub("/$", "", yaml::read_yaml("site/_quarto.yml")$website$`site-url`)
llms_link <- function(text, path) sprintf("[%s](%s/%s)", text, llms_site, path)

# Names can have characters that mean something in Markdown
llms_text <- function(x) {
  str_replace_all(coalesce(as.character(x), ""), "([\\\\|*_$<>\\[\\]`])", "\\\\\\1")
}

llms_page_link <- function(text, folder, page) {
  if_else(
    is.na(page),
    llms_text(text),
    llms_link(llms_text(text), paste0(folder, "/", page, "/index.llms.md"))
  )
}

publisher_llms <- function(pub) {
  llms_page_link(pub, "publishers", publisher_pages$page[match(pub, publisher_pages$publisher)])
}

country_llms <- function(cc) {
  llms_page_link(country_name(cc), "countries", if_else(cc %in% country_pages$country_code, cc, NA))
}

agreement_llms <- function(id) {
  own <- agreement_pages |> select(page, agreements) |> separate_longer_delim(agreements, "|")
  llms_page_link(id, "agreements", own$page[match(id, own$agreements)])
}

llms_part <- function(n, total) {
  if_else(total > 0, sprintf("%s (%s)", comma(n), pct(n / total)), "0")
}

# A heading, a sentence on what the table counts, and the table
llms_table <- function(title, text, d) {
  if (!nrow(d)) {
    return(NULL)
  }
  right <- map_lgl(d, \(x) all(str_detect(x, "^[0-9]|^$")))
  c(
    paste("##", title),
    text,
    paste(
      c(
        paste0("| ", paste(names(d), collapse = " | "), " |"),
        paste0("|", paste(if_else(right, "---:", "---"), collapse = "|"), "|"),
        do.call(paste, c(unname(as.list(d)), sep = " | ")) |> (\(x) paste0("| ", x, " |"))()
      ),
      collapse = "\n"
    )
  )
}

# ---- Tables. `d`: from as_parts() unless said otherwise ----------------------------------

llms_access <- function(d) {
  transmute(
    d,
    Articles = comma(total),
    `Open access` = llms_part(oa, total),
    `Hybrid open access` = llms_part(open, total),
    `Fully open access` = llms_part(full_oa, total),
    Subscription = llms_part(closed, total),
    `Eligible (est.)` = llms_part(agr + full_agr + covered, total)
  )
}

llms_years <- function(
  d,
  title = "Articles by year",
  text = "Articles by journal type, with their share of all articles."
) {
  d <- arrange(d, desc(pub_year))
  llms_table(title, text, bind_cols(Year = year_name(d$pub_year), llms_access(d)))
}

# The largest `n` of a year. `name`: column with the names in Markdown
llms_top <- function(d, what, title, text, n = 25, year = y1) {
  d <- filter(d, pub_year == year, total > 0) |> arrange(desc(total))
  more <- nrow(d) > n
  d <- head(d, n)
  llms_table(
    title,
    paste0(text, if (more) sprintf(" The %d with most articles.", n)),
    bind_cols(tibble(!!what := d$name), llms_access(d))
  )
}

# `d`: from licences() in indicators.R
llms_licences <- function(d) {
  d <- licence_rows(d) |>
    summarise(.by = pub_year, across(c(all_of(lic_parts), open_access), sum)) |>
    arrange(desc(pub_year))
  llms_table(
    "Creative Commons licences by year",
    "Open access articles by licence in Crossref, with their share of all open access articles.",
    bind_cols(
      Year = year_name(d$pub_year),
      `Open access articles` = comma(d$open_access),
      map(set_names(lic_parts, lic_name[lic_parts]), \(k) llms_part(d[[k]], d$open_access))
    )
  )
}

# `d`: CC-licensed articles and metadata_vars by year; also by `name`, if `what` says so
llms_metadata <- function(d, title, text, what = NULL) {
  first <- if (is.null(what)) tibble(Year = year_name(d$pub_year)) else tibble(!!what := d$name)
  llms_table(
    title,
    text,
    bind_cols(
      first,
      `CC-licensed articles` = comma(d$cc_licensed),
      map(set_names(names(metadata_vars), metadata_vars), \(k) {
        if_else(d$cc_licensed > 0, pct(d[[k]] / d$cc_licensed), "")
      })
    )
  )
}

# `d`: agreements.csv of a country or publisher, `by`: the other one
llms_agreements <- function(d, by, where) {
  d <- filter(d, end_date >= as.Date(paste0(y1, "-01-01"))) |> arrange(desc(articles), agreement_id)
  llms_table(
    sprintf("Agreements %s running in %d or later", where, y1),
    "Agreements in the OA Forward Registry. Articles: eligible under the agreement (est.) over its whole term so far; empty if its journals and institutions are not listed.",
    tibble(
      Agreement = agreement_llms(d$agreement_id),
      !!by := if (by == "Publisher") {
        publisher_llms(d$publisher)
      } else {
        if_else(is.na(d$country_code), llms_text(d$country), country_llms(d$country_code))
      },
      Consortium = llms_text(d$consortium),
      Start = as.character(d$start_date),
      End = as.character(d$end_date),
      `Eligible articles (est.)` = if_else(is.na(d$articles), "", comma(d$articles)),
      `Open access` = if_else(
        is.na(d$articles) | d$articles == 0,
        "",
        pct(d$open_access / d$articles)
      )
    )
  )
}

# `d`: openapc-by-year.csv, or a table that adds up to it
llms_openapc <- function(d) {
  d <- apc_counts(d) |>
    summarise(.by = pub_year, est = sum(both + est), both = sum(both), only = sum(only)) |>
    filter(est + only > 0) |>
    arrange(desc(pub_year))
  llms_table(
    "Our estimate and OpenAPC",
    paste(
      "Open access articles eligible under an agreement (est.), matched by DOI with those that institutions in the same country have reported to OpenAPC. Reporting is voluntary.",
      "OpenAPC data: Open Database License 1.0."
    ),
    tibble(
      Year = year_name(d$pub_year),
      `Eligible open access articles (est.)` = comma(d$est),
      `Of these in OpenAPC` = llms_part(d$both, d$est),
      `Only in OpenAPC` = comma(d$only)
    )
  )
}

# ---- Key figures in sentences, each one understandable on its own ------------------------

# `who`: "In Germany", "In journals of Elsevier"
llms_facts <- function(who, all, lic = NULL) {
  a0 <- filter(all, pub_year == min(pub_year))
  a1 <- filter(all, pub_year == y1)
  by_share <- \(y) pct(cc_by_share(filter(licence_rows(lic), pub_year == y)))
  c(
    sprintf(
      "%s, %s of %s articles published in %d are open access from the publisher (%s in %d).",
      who,
      pct(a1$oa / a1$total),
      comma(a1$total),
      y1,
      pct(a0$oa / a0$total),
      a0$pub_year
    ),
    sprintf(
      "%s in %d, %s of the articles are hybrid open access, %s fully open access and %s subscription.",
      who,
      y1,
      pct(a1$open / a1$total),
      pct(a1$full_oa / a1$total),
      pct(a1$closed / a1$total)
    ),
    sprintf(
      "%s in %d, an estimated %s of the articles (%s) were eligible under an agreement.",
      who,
      y1,
      comma(a1$agr + a1$full_agr + a1$covered),
      pct((a1$agr + a1$full_agr + a1$covered) / a1$total)
    ),
    if (!is.null(lic)) {
      sprintf(
        "%s in %d, %s of the open access articles have a CC BY licence.",
        who,
        y1,
        by_share(y1)
      )
    }
  )
}

# The whole page. `path`: of the page, `...`: the tables, `csv`: files behind them in figures/
llms_page <- function(title, lede, facts = NULL, ..., path = "", csv = NULL) {
  out <- c(
    lede, # Quarto puts the title of the page above

    if (length(facts)) c("## Key figures", paste("-", facts, collapse = "\n")),
    ...,
    "## How to read the numbers",
    "The figures count research articles and reviews in journals of publishers with a hybrid journal portfolio. They show trends. Treat exact numbers with care.",
    paste(indicators$open$text, indicators$closed$text),
    indicators$eligible$text,
    paste(
      c(
        "Countries and institutions are those of the first author, from OpenAlex. An article counts once for each of them, so they can add up to more than the total.",
        if (length(so_far)) {
          sprintf(
            "For %d, the data end with the release of %s, so it is not a complete year.",
            so_far,
            release
          )
        }
      ),
      collapse = " "
    ),
    "## Source and data",
    sprintf("%s describes in full how we count.", llms_link("Methods", "methods/index.llms.md")),
    sprintf(
      "Hybrid Open Access Dashboard (HOAD), data release %s, CC0 except OpenAPC. Sources: OA Forward Registry, Journal Checker Tool, Crossref, OpenAlex. Page with charts: %s",
      release,
      llms_link(paste0("HOAD, ", title), path)
    ),
    paste(
      "-",
      c(
        if (length(csv)) {
          sprintf("Table as CSV: %s", llms_link(csv, paste0("figures/", csv, ".csv")))
        },
        sprintf("All columns: %s", llms_link("figures/README.md", "figures/README.md")),
        sprintf(
          "One row per article, for own queries: %s",
          llms_link("Data viewer", "data/index.llms.md")
        )
      ),
      collapse = "\n"
    )
  )
  if (any(str_detect(out, "\\bNaN\\b|\\bNA%|\\bInf%"))) {
    stop("Missing value in the Markdown version of ", title)
  }
  knitr::asis_output(paste0("\n\n", paste(out, collapse = "\n\n"), "\n\n"))
}
