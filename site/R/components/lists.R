# Tables of publishers, journals, institutions and articles, drawn by assets/lists.js,
# articles.js and journals.js.

# Journals and institutions of a country page, drawn by assets/lists.js from
# figures/<CC>/journals.json.gz and institutions.json.gz when the reader comes near.
# One search per section, at the right above its table.
# `folder`: where the files are in figures/. `agreement`: TRUE on an agreement page.
# `publisher`: the page in publisher_pages, for the worldwide lists of a publisher page.
# `year`: the year of the numbers. `trend`: first and last year of the mini columns, `mixed`: FALSE if an agreement page has
# no articles in fully open journals, so the tables leave out the split by journal type.
# `at`: address of a page on all countries or publishers, "" for the overview
# `across`: pages whose institutions the table puts side by side, each with page and name
# `choose`: the years to choose from, as in country_list(). `agreements`: on an agreement page,
# the agreement of each year, named by year
lists_data <- function(
  country = NULL,
  folder = country,
  agreement = NULL,
  across = NULL,
  publisher = NULL,
  year = y1,
  trend = NULL,
  mixed = NULL,
  at = NULL,
  choose = NULL,
  agreements = NULL
) {
  tagList(
    json_data(
      "lists-data",
      compact(list(
        root = site_root,
        country = country,
        folder = folder,
        agreement = agreement,
        publisher = publisher,
        name = if (!is.null(publisher)) {
          publisher_pages$publisher[publisher_pages$page == publisher]
        },
        across = across,
        trend = trend,
        mixed = mixed,
        at = at,
        choose = if (!is.null(choose)) I(choose), # a list also with one year
        agreements = agreements,
        year = year,
        years = years,
        col = as.list(type_col),
        vars = if (!is.null(publisher)) as.list(metadata_vars),
        metadata = if (!is.null(publisher)) md_col,
        lab = type_names
      ))
    ),
    tags$script(src = asset("lists.js"), defer = NA)
  )
}

# Rows that stand in the page, drawn like the journals and institutions: the publishers of
# a country, the countries and income groups of a publisher, all of them on the overview
# and the pages Countries and Publishers. `d`: as_parts() with key
# and name, `id`: of the tab, `repo`: key, pub_year and repository_only, where it is known,
# `all`: all articles per year, `own`: pages of the keys, `fixed`: keep the order, no links
rows_data <- function(id, d, repo = NULL, all = NULL, own = NULL, fixed = NULL) {
  if (is.null(all)) {
    all <- summarise(d, .by = pub_year, n = sum(total))
  }
  d <- if (is.null(repo)) {
    mutate(d, repository_only = 0L)
  } else {
    left_join(d, repo, by = c("key", "pub_year"))
  }
  w <- d |>
    transmute(
      key,
      name,
      pub_year,
      v = paste(
        total,
        open,
        full_oa,
        agr + full_agr + covered,
        coalesce(repository_only, 0L),
        sep = ","
      )
    ) |>
    complete(nesting(key, name), pub_year = years, fill = list(v = "")) |>
    arrange(name, pub_year)
  rows <- summarise(w, .by = c(key, name), v = paste(v, collapse = ";"))
  if (!is.null(fixed)) {
    rows <- arrange(rows, factor(name, fixed))
  }
  json_data(
    paste0(id, "-data"),
    compact(list(
      years = years,
      all = all$n[match(years, all$pub_year)],
      t = rows$name,
      i = enc(rows$key),
      own = if (!is.null(own)) coalesce(unname(own[rows$key]), ""),
      repo = !is.null(repo),
      fixed = if (!is.null(fixed)) TRUE,
      v = rows$v
    ))
  )
}

list_key <- function(mixed = TRUE) {
  div(
    class = "oa-who-key",
    do.call(
      key_row,
      c(
        list(Subscription = pal[["closed"]], `Hybrid open access` = pal[["hybrid"]]),
        if (mixed) list(`Fully open access` = pal[["full_oa"]])
      )
    ),
    span("Trend shows the articles per year, each row on its own scale.")
  )
}

# `search` NULL: a short table without a search. `key`: the colours, NULL without a trend
# `choose`: years to choose from, on the page of a country, publisher or agreement; `year`: the
# one to start with. The tabs of the chapter share the choice
country_list <- function(search, mixed = TRUE, key = list_key(mixed), choose = NULL, year = y1) {
  find <- tags$input(
    type = "search",
    class = "oa-list-find oa-chg-search",
    `aria-label` = search,
    placeholder = search,
    autocomplete = "off",
    spellcheck = "false",
    disabled = NA,
    hidden = if (is.null(search)) NA
  )
  div(
    class = "oa-list",
    div(
      class = "oa-list-head",
      if (length(choose) > 1) {
        div(
          class = "oa-list-choose",
          div(
            class = "oa-jf oa-list-year",
            tags$select(`aria-label` = "Year", disabled = NA, year_options(choose, year))
          ),
          find
        )
      },
      key,
      if (length(choose) <= 1) find
    ),
    div(
      class = "oa-jscroll",
      tags$table(
        class = "oa-jt",
        `aria-label` = str_to_sentence(str_remove(coalesce(search, "Income groups"), "^Search ")),
        tags$thead(),
        tags$tbody(tags$tr(tags$td("Loading \u2026")))
      )
    )
  )
}

# Table of the articles, filtered in the browser by assets/articles.js.
# `years`: years with articles, `year`: the one to start with, `n_inst`: institutions in it,
# `mixed`: see lists_data()
articles_block <- function(page, years, year, n_inst, mixed = TRUE) {
  tagList(
    json_data(
      "ar-data",
      list(
        root = site_root,
        page = page,
        mixed = mixed,
        year = year,
        years = I(years),
        col = as.list(type_col),
        lab = as.list(type_lab)
      )
    ),
    tags$form(
      class = "oa-jfs oa-afs",
      id = "ar-form",
      role = "search",
      `aria-label` = "Filter articles",
      filter_field("ar-year", "Year", tags$select(id = "ar-year", year_options(years, year))),
      filter_field(
        "ar-access",
        "Access type",
        tags$select(
          id = "ar-access",
          Map(
            \(v, l) tags$option(value = v, l),
            c("", "o", if (mixed) c("h", "f"), "s"),
            c(
              "All articles",
              "Open access",
              if (mixed) c(type_lab[["open"]], type_lab[["full_oa"]]),
              type_lab[["closed"]]
            )
          ) |>
            unname()
        )
      ),
      filter_field(
        "ar-inst",
        "Institution",
        tagList(
          search_input("ar-inst", sprintf("All %s institutions", comma(n_inst)), "ar-insts"),
          tags$datalist(id = "ar-insts")
        )
      ),
      filter_field("ar-journal", "Journal", search_input("ar-journal", "Title or ISSN"))
    ),
    div(
      class = "oa-jline",
      p(id = "ar-sum", role = "status", "Loading articles \u2026"),
      span(
        tags$button(type = "button", id = "ar-clear", hidden = NA, "Clear filters"),
        tags$button(type = "button", id = "ar-csv", disabled = NA, "Download CSV")
      )
    ),
    div(
      class = "oa-jscroll",
      tags$table(
        class = "oa-jt oa-at",
        `aria-label` = "Articles",
        tags$thead(),
        tags$tbody(id = "ar-rows")
      )
    ),
    tags$script(src = asset("articles.js"), defer = NA)
  )
}

# Filters and table of the Journals page, drawn by assets/journals.js from
# figures/journals.json.gz; the agreements follow when the reader opens that field.
# The choices stand in the address, so a selection can be shared.
journal_block <- function(pubs) {
  tagList(
    json_data(
      "jn-data",
      list(
        root = site_root,
        year = y1,
        col = as.list(type_col),
        lab = type_names
      )
    ),
    tags$form(
      class = "oa-jfs",
      id = "jn-form",
      role = "search",
      `aria-label` = "Filter journals",
      filter_field("jn-year", "Year", tags$select(id = "jn-year", year_options(years))),
      filter_field(
        "jn-pub",
        "Publisher",
        tagList(
          search_input("jn-pub", "All publishers", "jn-pubs"),
          tags$datalist(id = "jn-pubs", lapply(pubs, \(x) tags$option(value = x)))
        )
      ),
      filter_field(
        "jn-agr",
        "Agreement",
        tagList(
          search_input("jn-agr", "Publisher, consortium or ID", "jn-agrs"),
          tags$datalist(id = "jn-agrs")
        )
      ),
      filter_field(
        "jn-type",
        "Journal type",
        tags$select(
          id = "jn-type",
          tags$option(value = "", "All journals"),
          tags$option(value = "hybrid", "Hybrid"),
          tags$option(value = "full", "Fully open access")
        )
      ),
      filter_field("jn-find", "Journal", search_input("jn-find", "Title or ISSN"))
    ),
    div(
      class = "oa-jline",
      p(id = "jn-sum", role = "status", "Loading journals \u2026"),
      span(
        tags$button(type = "button", id = "jn-clear", hidden = NA, "Clear filters"),
        tags$button(type = "button", id = "jn-csv", disabled = NA, "Download CSV")
      )
    ),
    div(
      class = "oa-jscroll",
      tags$table(
        class = "oa-jt",
        `aria-label` = "Journals",
        tags$thead(),
        tags$tbody(id = "jn-rows")
      )
    ),
    tags$script(src = asset("journals.js"), defer = NA)
  )
}
