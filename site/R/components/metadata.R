# Open metadata in Crossref.

# The kinds of information, in the same order and with the same names everywhere
metadata_vars <- c(
  with_orcid = "ORCID iDs",
  with_funder = "Funders",
  with_abstract = "Abstracts",
  with_affiliation = "Affiliations"
)

# ---- Dots of publishers, for the small card -------------------------------------------
# One row per publisher and kind of information. `d`: a table metadata-by-publisher, one year,
# `query`: from viewer(), where a click on a dot leads
metadata_dots <- function(d, query = NULL, total = "CC-licensed articles") {
  dots <- d |>
    pivot_longer(all_of(names(metadata_vars)), names_to = "var", values_to = "k") |>
    transmute(
      row = factor(metadata_vars[var], metadata_vars),
      var,
      id = paste0("m-", publisher),
      name = publisher,
      n = cc_licensed,
      share = k / n,
      tooltip = tip(
        name,
        tip_row(as.character(row), pct(share)),
        tip_row(total, comma(n), class = "total")
      )
    )
  if (!is.null(query)) {
    dots <- mutate(dots, go = to_number(query, var, publisher = name))
  }
  dots
}

# The share of all articles for each row of the chart
metadata_shares <- function(dots) {
  dots |>
    summarise(.by = row, share = sum(share * n) / sum(n)) |>
    mutate(label = paste("all articles", pct(share)), short = pct(share))
}

# Rows of dots on one scale from 0 to 100%, sized by articles. `d`: from metadata_dots(),
# `marks`: from metadata_shares(), a reference line in each row. The `n_lab` largest dots of
# each row are named
strip_chart <- function(d, marks, n_lab = 3) {
  rows <- levels(d$row)
  d$y <- length(rows) - as.integer(d$row)
  marks$y <- length(rows) - as.integer(factor(marks$row, rows))
  d <- d |> mutate(.by = row, rel = n / max(n), rk = rank(-n, ties.method = "first"))
  function(size = "wide") {
    fs <- by_size(size, 3, 2.7, 3.2)
    clicks <- "go" %in% names(d) && size == "wide"
    p <- ggplot(d, aes(share, y)) +
      annotate(
        "segment",
        x = 0,
        xend = 1,
        y = seq_along(rows) - 1,
        yend = seq_along(rows) - 1,
        colour = track,
        linewidth = 0.5
      ) +
      geom_point_interactive(
        data = if (clicks) {
          mutate(arrange(d, desc(n)), tooltip = paste0(tooltip, click_hint))
        } else {
          arrange(d, desc(n))
        },
        if (clicks) {
          aes(size = rel, tooltip = tooltip, data_id = id, onclick = go)
        } else {
          aes(size = rel, tooltip = tooltip, data_id = id)
        },
        shape = 21,
        colour = "white",
        stroke = by_size(size, 0.35, 0.3, 0.15),
        fill = dot_col,
        alpha = 0.4
      ) +
      geom_segment(
        data = marks,
        aes(x = share, xend = share, y = y - 0.2, yend = y + 0.24),
        colour = ref_col,
        linewidth = 0.6
      ) +
      # near 0% the label would be cut off or cross the row name, which is wider in the small
      # card: move it right
      chart_text(
        mutate(
          marks,
          label = if (size == "small") short else label,
          low = share < by_size(size, 0.12, 0.12, 0.38),
          lx = if_else(low, by_size(size, 0, 0, 0.36), share),
          ly = y + if_else(low, by_size(size, 0.27, 0.25, 0.5), 0.27)
        ),
        aes(x = lx, y = ly, label = label, hjust = if_else(low, 0, 0.5)),
        fs,
        vjust = 0,
        colour = ref_col
      ) +
      annotate(
        "text",
        x = 0,
        y = length(rows) - seq_along(rows) + by_size(size, 0.46, 0.5, 0.42),
        label = rows,
        hjust = 0,
        vjust = 0,
        size = fs,
        fontface = "bold",
        colour = ink,
        family = plot_font
      )
    if (size != "small") {
      p <- p +
        ggrepel::geom_text_repel(
          data = filter(d, rk <= n_lab),
          aes(label = name),
          seed = 4,
          size = fs,
          colour = ink,
          bg.color = "white",
          bg.r = 0.18,
          family = plot_font,
          nudge_y = -0.3,
          direction = "both",
          box.padding = 0.2,
          force = 1.5,
          min.segment.length = 0.1,
          segment.size = 0.25,
          segment.colour = "#9A9A9A",
          max.overlaps = Inf
        )
    }
    p +
      scale_size_area(max_size = by_size(size, 11, 7, 4.5)) +
      scale_x_continuous(
        labels = scales::label_percent(),
        breaks = by_size(size, seq(0, 1, 0.25), seq(0, 1, 0.25), c(0, 0.5, 1)),
        limits = c(0, 1),
        expand = expansion(add = 0.03)
      ) +
      scale_y_continuous(
        limits = c(by_size(size, -0.5, -0.5, -0.25), length(rows) - 0.25),
        breaks = NULL
      ) +
      coord_cartesian(clip = "off") +
      theme_chapter(by_size(size, 10, 10, 10.7)) +
      theme(
        panel.grid.major = element_blank(),
        plot.margin = if (size == "small") margin(6, 11, 2, 5) else margin(4, 4, 2, 2)
      )
  }
}

# ---- Table of publishers --------------------------------------------------------------
# One row per publisher with CC-licensed articles in the last complete year; for each kind of
# information the share in that year and mini columns for every year on a scale from 0 to 100%.
# `query`: the same numbers in the data viewer, from viewer()
# A publisher page has the same by journal, drawn by lists.js
md_table <- function(mdp, query) {
  vars <- metadata_vars
  d <- mdp |>
    complete(publisher, pub_year = years, fill = list(cc_licensed = 0)) |>
    arrange(publisher, pub_year)
  rows <- d |>
    filter(pub_year == y1, cc_licensed > 0) |>
    transmute(publisher, cc_licensed, across(all_of(names(vars)), ~ .x / cc_licensed))
  data <- json_data(
    "md-data",
    list(
      years = years,
      vars = as.list(vars),
      col = md_col,
      pubs = lapply(split(d, d$publisher), \(r) {
        m <- as.matrix(r[, c("cc_licensed", names(vars))])
        m[is.na(m)] <- 0
        unname(m)
      })
    )
  )
  share_col <- \(v) {
    reactable::colDef(
      name = vars[[v]],
      align = "right",
      minWidth = 150,
      searchable = FALSE,
      html = TRUE,
      cell = reactable::JS(sprintf("(c) => oaTables.metadata(c.row.publisher, '%s')", v))
    )
  }
  tagList(
    data,
    oa_reactable(
      rows,
      sort = "cc_licensed",
      searchable = TRUE,
      elementId = "md-table",
      language = table_language(searchPlaceholder = "Search publishers"),
      page_sizes = c(10, 25, 100),
      columns = c(
        list(
          publisher = reactable::colDef(name = "Publisher", minWidth = 210, cell = \(value) {
            name_link(publisher_href(value), value)
          }),
          cc_licensed = reactable::colDef(
            name = paste0("CC-licensed, ", y1),
            align = "right",
            width = 150,
            searchable = FALSE,
            cell = \(value, i) {
              number_link(number_href(query, "cc_licensed", publisher = rows$publisher[i]), value)
            }
          )
        ),
        setNames(lapply(names(vars), share_col), names(vars))
      )
    )
  )
}

# ---- Publisher and agreement pages ------------------------------------------------------
# Open metadata of the CC-licensed articles of a publisher or an agreement. `d`: one row per
# year. The small chart shows the last complete year, the table all years.
# `ref`: the same table for all publishers, shown as a line in each bar
metadata_bars <- function(d, ref = NULL) {
  r <- filter(d, pub_year == y1)
  g <- if (!is.null(ref)) {
    g <- filter(ref, pub_year == y1)
    unlist(g[names(metadata_vars)]) / g$cc_licensed
  }
  b <- tibble(
    row = unname(metadata_vars),
    n = unlist(r[names(metadata_vars)]),
    share = n / r$cc_licensed,
    y = rev(seq_along(metadata_vars)),
    ref = if (is.null(g)) NA_real_ else unname(g),
    tooltip = tip(
      row,
      tip_row("CC-licensed articles with this information", comma(n), pct(share), colour = md_col),
      tip_row("CC-licensed articles", comma(r$cc_licensed), class = "total"),
      if (!is.null(g)) tip_row("All publishers", "", pct(ref), colour = ink) else ""
    )
  )
  ggplot(b) +
    geom_rect(aes(xmin = 0, xmax = 1, ymin = y - 0.16, ymax = y + 0.16), fill = track) +
    geom_rect(aes(xmin = 0, xmax = share, ymin = y - 0.16, ymax = y + 0.16), fill = md_col) +
    (if (!is.null(g)) {
      geom_rect(
        aes(
          xmin = pmin(pmax(ref - 0.006, 0), 0.988),
          xmax = pmin(pmax(ref - 0.006, 0), 0.988) + 0.012,
          ymin = y - 0.21,
          ymax = y + 0.21
        ),
        fill = ink
      )
    }) +
    chart_text(b, aes(0, y + 0.24, label = row), 3.2, hjust = 0, vjust = 0) +
    chart_text(
      b,
      aes(1, y + 0.24, label = pct(share)),
      3.2,
      hjust = 1,
      vjust = 0,
      fontface = "bold"
    ) +
    geom_rect_interactive(
      aes(xmin = 0, xmax = 1, ymin = y - 0.3, ymax = y + 0.6, tooltip = tooltip, data_id = row),
      fill = "transparent"
    ) +
    scale_x_continuous(breaks = NULL, expand = expansion(0)) +
    scale_y_continuous(
      breaks = NULL,
      limits = c(0.6, length(metadata_vars) + 0.7),
      expand = expansion(0)
    ) +
    theme_chapter(10.7) +
    theme(
      panel.grid.major = element_blank(),
      axis.line.x = element_blank(),
      plot.margin = margin(4, 2, 4, 2)
    )
}

# The same by year up to `last`, for the overlay
metadata_columns <- function(d, last = y1) {
  \(size = "wide") {
    b <- filter(d, pub_year <= last, cc_licensed > 0) |>
      pivot_longer(all_of(names(metadata_vars)), names_to = "what", values_to = "n") |>
      mutate(
        what = factor(metadata_vars[what], metadata_vars),
        share = n / cc_licensed,
        tooltip = tip(
          paste(what, year_name(pub_year)),
          tip_row(
            "CC-licensed articles with this information",
            comma(n),
            pct(share),
            colour = md_col
          ),
          tip_row("CC-licensed articles", comma(cc_licensed), class = "total")
        )
      )
    ggplot(b, aes(pub_year)) +
      facet_wrap(~what, nrow = 1) +
      geom_rect(
        aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = 0, ymax = 1),
        fill = track
      ) +
      geom_rect(
        aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = 0, ymax = share),
        fill = md_col
      ) +
      chart_text(
        b,
        aes(y = 1.03, label = pct(share)),
        if (n_distinct(b$pub_year) > 5) 2.3 else 2.8,
        vjust = 0,
        fontface = "bold"
      ) +
      geom_rect_interactive(
        aes(
          xmin = pub_year - 0.48,
          xmax = pub_year + 0.48,
          ymin = 0,
          ymax = 1.1,
          tooltip = tooltip,
          data_id = paste(what, pub_year)
        ),
        fill = "transparent"
      ) +
      scale_x_continuous(
        breaks = \(x) {
          y <- sort(unique(b$pub_year))
          if (length(y) > 5) range(y) else y
        },
        labels = year_axis,
        expand = expansion(add = 0.2)
      ) +
      scale_y_continuous(breaks = NULL, limits = c(0, 1.1), expand = expansion(0)) +
      theme_chapter(10) +
      without_grid +
      theme(
        panel.spacing.x = unit(22, "pt"),
        strip.text = element_text(
          face = "bold",
          hjust = 0,
          colour = ink,
          margin = margin(0, 0, 8, 0)
        ),
        strip.background = element_blank()
      )
  }
}

# A publisher beside all publishers, for the overlay of its page
metadata_beside <- function(d, ref, name) {
  x <- list(filter(d, pub_year == y1), filter(ref, pub_year == y1))
  num <- \(...) tags$td(class = "num", ...)
  tags$table(
    class = "oa-jt oa-myears oa-beside",
    `aria-label` = "Open metadata",
    tags$thead(tags$tr(
      tags$th(scope = "col", "Information"),
      lapply(c(name, "All publishers"), \(n) tags$th(scope = "col", class = "num", n))
    )),
    tags$tbody(
      lapply(names(metadata_vars), \(v) {
        tags$tr(
          tags$th(scope = "row", metadata_vars[[v]]),
          num(tags$b(pct(x[[1]][[v]] / x[[1]]$cc_licensed))),
          num(pct(x[[2]][[v]] / x[[2]]$cc_licensed))
        )
      }),
      tags$tr(
        class = "other",
        tags$th(scope = "row", "CC-licensed articles"),
        lapply(x, \(r) num(comma(r$cc_licensed)))
      )
    )
  )
}

metadata_years <- function(d) {
  num <- \(x) tags$td(class = "num", x)
  div(
    class = "oa-jscroll",
    tags$table(
      class = "oa-jt oa-myears",
      `aria-label` = "Open metadata by year",
      style = sprintf("max-width:%dpx", 230 + 105 * nrow(d)),
      tags$thead(tags$tr(
        tags$th(scope = "col", "Information"),
        lapply(d$pub_year, \(y) tags$th(scope = "col", class = "num", year_name(y)))
      )),
      tags$tbody(
        lapply(names(metadata_vars), \(v) {
          tags$tr(
            tags$th(scope = "row", metadata_vars[[v]]),
            lapply(seq_len(nrow(d)), \(i) {
              num(if (d$cc_licensed[i] > 0) pct(d[[v]][i] / d$cc_licensed[i]) else "\u2013")
            })
          )
        }),
        tags$tr(
          class = "other",
          tags$th(scope = "row", "CC-licensed articles"),
          lapply(d$cc_licensed, \(n) num(comma(n)))
        )
      )
    )
  )
}
