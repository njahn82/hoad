# Change in articles since a year the reader chooses, drawn by assets/change.js.

# Change by journal type since a year the reader chooses: all
# publishers on the left, each publisher in a table on the right. Drawn in
# the browser, so the start year can change. `totals`: pub_year, full_oa,
# open, closed; `pubs`: the same with publisher. On a country page `country` is its
# code and `back` is the chapter
# `by`: "publisher", or "country" on a publisher page. The rows are then countries, with
# `codes` (named by country) for the links; `link` and `all` replace the defaults
change_block <- function(
  totals,
  pubs,
  country = NULL,
  back = "open",
  by = "publisher",
  link = NULL,
  all = NULL,
  codes = NULL
) {
  totals <- filter(totals, pub_year <= y1)
  pubs <- filter(pubs, pub_year <= y1) # a change up to a complete year
  yy <- sort(unique(totals$pub_year))
  z <- max(yy)
  many <- c(publisher = "publishers", country = "countries")[[by]]
  three <- \(d) unname(as.list(as.data.frame(t(as.matrix(d[, names(type_col)])))))
  data <- list(
    end = z,
    all = all %||% "All publishers",
    back = back,
    by = by,
    codes = as.list(codes),
    pages = own_pages(by),
    link = link %||%
      viewer_url(viewer(
        "year",
        "access",
        country = country,
        at = if (!is.null(country)) sprintf("countries/%s/", country)
      )),
    col = as.list(type_col),
    lab = as.list(type_lab),
    total = setNames(three(arrange(totals, pub_year)), arrange(totals, pub_year)$pub_year),
    pubs = lapply(split(arrange(pubs, pub_year), arrange(pubs, pub_year)[[by]]), \(d) {
      setNames(three(d), d$pub_year)
    })
  )
  tagList(
    div(
      class = "oa-fig-grid oa-change",
      tags$figure(
        class = "oa-fig",
        div(
          class = "oa-from",
          tags$label(`for` = "chg-from", "Change since"),
          tags$select(
            id = "chg-from",
            lapply(rev(setdiff(yy, z)), \(y) {
              tags$option(value = y, selected = if (y == min(yy)) NA, y)
            })
          )
        ),
        tags$figcaption(id = "chg-all-cap"),
        div(id = "chg-all", class = "oa-chg"),
        p(id = "chg-all-note", class = "oa-fig-note")
      ),
      tags$figure(
        class = "oa-fig",
        tags$figcaption(
          class = "oa-chg-head",
          span(id = "chg-pub-cap"),
          tags$input(
            id = "chg-search",
            class = "oa-chg-search",
            type = "search",
            placeholder = paste("Search", many),
            `aria-label` = paste("Search", many)
          )
        ),
        div(
          class = "oa-chg-scroll",
          tags$table(
            class = "oa-chg-table",
            `aria-label` = paste("Change in articles by", by),
            tags$thead(tags$tr(
              tags$th(str_to_title(by)),
              tags$th(
                class = "num",
                style = "width:86px",
                tags$button(type = "button", `data-sort` = "to", id = "chg-th-to")
              ),
              tags$th(class = "num", style = "width:106px", id = "chg-th-oa"),
              tags$th(
                class = "num",
                style = "width:88px",
                tags$button(type = "button", `data-sort` = "change", "Change")
              ),
              tags$th(class = "bar", "By type")
            )),
            tags$tbody(id = "chg-rows")
          )
        )
      )
    ),
    json_data("chg-data", data),
    tags$script(src = asset("change.js"), defer = NA)
  )
}


# Income groups as used by Elsevier (based on the World Bank); China
# has no Elsevier group and is shown on its own. `d`: one row per country and
# year (as_parts), all countries, not only those listed
income_levels <- c(
  "High-income",
  "China",
  "Upper-middle income 1",
  "Upper-middle income 2",
  "Upper-middle income 3",
  "Lower-middle income",
  "Low-income",
  "Not classified"
)

by_income <- function(d) {
  d |>
    left_join(
      read_tsv("site/R/wb_data.tsv", na = "", show_col_types = FALSE) |>
        transmute(country_code = iso2c, income = trimws(income_group_els)),
      by = "country_code"
    ) |>
    mutate(
      name = case_when(
        country_code == "CN" ~ "China",
        is.na(income) | income == "" ~ "Not classified",
        TRUE ~ income
      ),
      key = name
    ) |>
    summarise(
      .by = c(pub_year, key, name),
      across(c(total, closed, open, full_oa, oa, agr, full_agr, covered), sum)
    )
}
