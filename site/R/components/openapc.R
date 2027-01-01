# The estimate next to OpenAPC.

# Country pages: the estimate next to OpenAPC, laid out like gap_block(). Left: all
# publishers per year. Above the line the estimate, below it the articles only
# OpenAPC has, in grey as OpenAlex there. Right: each publisher in a year you
# choose, drawn by openapc.js. `d`: the table openapc-by-publisher, `first`: that year.
# `by`: "country" on a publisher page, "institution" on the page of an agreement; `total`:
# openapc-by-year there, as an article can count for two countries or institutions.
# `query`: counts by year in the data viewer, where the numbers lead. Without it, on the page of
# an agreement, the estimate leads to the articles of an institution in the tab Articles; the data
# viewer has neither agreements nor institutions for OpenAPC
apc_col <- c(both = md_col, est = "#CBE0DF", only = "#A6A6A6")
apc_lab <- c(both = "In both", est = "Only in the estimate", only = "Only in OpenAPC")

apc_counts <- function(d) {
  d |>
    transmute(
      pub_year,
      key = if ("key" %in% names(d)) key else NA,
      both = in_openapc_agreement + in_openapc_apc,
      est = not_in_openapc,
      only = only_in_openapc
    )
}

# Empty for a year without an estimate, "0%" if nobody has reported
apc_share <- function(both, est) if_else(both + est > 0, pct(both / (both + est)), "")

openapc_chart <- function(d) {
  d <- apc_counts(d) |>
    summarise(.by = pub_year, across(c(both, est, only), sum)) |>
    arrange(pub_year)
  d$tooltip <- with(
    d,
    tip(
      year_name(pub_year),
      tip_row(apc_lab[["est"]], comma(est), colour = apc_col[["est"]]),
      tip_row(apc_lab[["both"]], comma(both), colour = apc_col[["both"]]),
      tip_row(apc_lab[["only"]], comma(only), colour = apc_col[["only"]]),
      tip_row("Share of the estimate in OpenAPC", apc_share(both, est), class = "total")
    )
  )
  a <- min(d$pub_year)
  z <- max(d$pub_year)
  top <- max(d$both + d$est)
  low <- max(d$only)
  g <- (top + low) * 0.004
  grid_y <- setdiff(scales::breaks_extended(4)(c(-low, top)), 0)
  grid_y <- grid_y[grid_y < top & grid_y > -low]
  part <- \(k, lo, hi) {
    geom_rect(
      aes(xmin = pub_year - 0.35, xmax = pub_year + 0.35, ymin = {{ lo }}, ymax = {{ hi }}),
      fill = apc_col[[k]]
    )
  }
  ggplot(d) +
    part("both", 0, pmax(both - g, 0)) +
    part("est", both + g, pmax(both + est, both + g)) +
    part("only", -only, -pmin(g, only)) +
    grid_lines(a - 0.5, z + 0.35, grid_y) +
    baseline(a - 0.5, z + 0.35) +
    chart_text(
      d,
      aes(pub_year, both + est, label = apc_share(both, est)),
      3.1,
      vjust = -0.5,
      fontface = "bold"
    ) +
    geom_rect_interactive(
      aes(
        xmin = pub_year - 0.45,
        xmax = pub_year + 0.45,
        ymin = -only,
        ymax = both + est,
        tooltip = tooltip,
        data_id = pub_year
      ),
      fill = "transparent"
    ) +
    scale_x_continuous(breaks = d$pub_year, labels = year_axis(d$pub_year)) +
    scale_y_continuous(
      breaks = c(0, grid_y),
      labels = \(x) fmt_axis(abs(x)),
      expand = expansion(mult = c(0.02, 0.09))
    ) +
    theme_chapter(9.5) +
    without_grid
}

openapc_block <- function(
  d,
  first,
  by = "publisher",
  total = d,
  all = "All publishers",
  query = NULL
) {
  many <- c(publisher = "publishers", country = "countries", institution = "institutions")[[by]]
  n <- apc_counts(mutate(d, key = .data[[by]])) |>
    summarise(.by = c(key, pub_year), across(c(both, est, only), sum))
  yy <- sort(unique(n$pub_year))
  sums <- apc_counts(total) |>
    summarise(.by = pub_year, across(c(both, est, only), sum)) |>
    arrange(pub_year)
  trio <- \(x) {
    setNames(pmap(x[c("both", "est", "only")], \(both, est, only) c(both, est, only)), x$pub_year)
  }
  # what stands for a row in a link: the name of a publisher, the code of a country, the ROR ID of
  # an institution. Two institutions with the same name have no link
  id_column <- c(publisher = "publisher", country = "country_code", institution = "ror")[[by]]
  ids <- distinct(d, name = .data[[by]], id = str_remove(.data[[id_column]], "https://ror.org/")) |>
    filter(!is.na(id)) |>
    filter(.by = name, n() == 1)
  tagList(
    div(
      class = "oa-fig-grid oa-change oa-lcmp",
      tags$figure(
        class = "oa-fig",
        tags$figcaption(sprintf("%s, %d to %d", all, min(yy), max(yy))),
        div(
          role = "img",
          `aria-label` = paste0(
            "Open access articles per year. Share of the estimate that is in OpenAPC, and articles only in OpenAPC: ",
            paste(
              sprintf(
                "%d %s and %s",
                sums$pub_year,
                apc_share(sums$both, sums$est),
                comma(sums$only)
              ),
              collapse = ", "
            ),
            "."
          ),
          chapter_girafe(openapc_chart(total), w = 3.5, h = 3.6, hover = hover_bar)
        ),
        div(
          style = "padding-top:12px",
          do.call(
            key_row,
            setNames(as.list(apc_col[c("est", "both", "only")]), apc_lab[c("est", "both", "only")])
          )
        )
      ),
      tags$figure(
        class = "oa-fig",
        div(
          class = "oa-from",
          tags$label(`for` = "apc-year", "Year"),
          tags$select(id = "apc-year", year_options(yy, min(first, max(yy))))
        ),
        tags$figcaption(
          class = "oa-chg-head",
          span(id = "apc-cap"),
          tags$input(
            id = "apc-search",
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
            `aria-label` = "Our estimate and OpenAPC",
            tags$thead(tags$tr(
              tags$th(str_to_title(by)),
              tags$th(
                class = "num",
                style = "width:84px",
                tags$button(type = "button", `data-sort` = "n", "Estimate")
              ),
              tags$th(class = "num", style = "width:84px", "In OpenAPC"),
              tags$th(
                class = "num",
                style = "width:70px",
                tags$button(type = "button", `data-sort` = "s", "Share")
              ),
              tags$th(
                class = "num",
                style = "width:128px",
                tags$button(type = "button", `data-sort` = "o", "Only in OpenAPC")
              )
            )),
            tags$tbody(id = "apc-rows")
          )
        )
      )
    ),
    json_data(
      "apc-data",
      list(
        by = by,
        link = if (is.null(query)) "" else viewer_url(query),
        ids = as.list(setNames(ids$id, ids$name)),
        pages = if (by != "institution") own_pages(by) else setNames(list(), character()),
        col = as.list(apc_col),
        lab = as.list(apc_lab),
        pubs = lapply(split(n, n$key), trio)
      )
    ),
    tags$script(src = asset("openapc.js"), defer = NA)
  )
}
