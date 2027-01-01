# Creative Commons licences.

lic_name <- c(
  cc_by = "CC BY",
  other_cc = "Other CC licence",
  nc_nd = "CC BY-NC-ND",
  none = "No CC licence in Crossref"
)
lic_parts <- names(lic_name)
lic_group <- c(hybrid = "Hybrid journals", `fully open` = "Fully open access journals")

# On a diverging scale, the same in every licence chart: CC BY is the only strong colour, other
# CC licences and CC BY-NC-ND are soft greys, no licence is dark grey
lic_col <- c(cc_by = "#BC5746", other_cc = "#E6E6E6", nc_nd = "#BDBDBD", none = "#7A7A7A")

# `d`: a table from licences() in indicators.R
licence_rows <- function(d) {
  d |>
    transmute(
      pub_year,
      group = factor(journal_type, names(lic_group), lic_group),
      cc_by,
      other_cc = cc_licensed - cc_by - cc_by_nc_nd,
      nc_nd = cc_by_nc_nd,
      none = no_licence,
      cc_licensed,
      open_access
    )
}

# Licence mix per year as 100% columns. `d`: from licence_rows(). The small chart adds the journal
# types up. `query`: as in split_chart(), `run`: the agreements of the page; grey areas show their
# terms. `last`: the last year shown
licence_chart <- function(d, query = NULL, run = NULL, last = y1) {
  d <- filter(d, pub_year <= last)
  first_year <- min(d$pub_year)
  last_year <- max(d$pub_year)
  areas <- if (!is.null(run)) {
    term_areas(run$start_date, run$end_date, "", first_year - 0.5, last_year + 0.5)
  }
  function(size = "wide") {
    small <- size == "small"
    if (small) {
      d <- summarise(d, .by = pub_year, group = "All", across(all_of(lic_parts), sum))
    }
    bars <- licence_bars(d)
    tips <- licence_tooltips(bars)
    text_size <- by_size(size, 3, 2.7, 3.2)
    half <- by_size(size, 0.36, 0.42, 0.46)
    p <- ggplot(bars) +
      # a little higher than the columns
      (if (!is.null(run)) {
        geom_rect(
          data = areas,
          aes(xmin = from, xmax = to),
          ymin = -0.04,
          ymax = 1.1,
          fill = "#F3F3F3"
        )
      }) +
      geom_rect(aes(
        xmin = pub_year - half,
        xmax = pub_year + half,
        ymin = lo + 0.004,
        ymax = hi - 0.004,
        fill = fill
      )) +
      # no share in the small chart: its columns are too narrow, and the sentence below has it
      (if (!small) {
        chart_text(
          filter(bars, part == "cc_by"),
          aes(pub_year, hi - 0.03, label = pct(share)),
          text_size,
          vjust = 1,
          fontface = "bold",
          colour = "white"
        )
      }) +
      geom_rect_interactive(
        data = tips,
        aes(
          xmin = pub_year - 0.48,
          xmax = pub_year + 0.48,
          ymin = 0,
          ymax = 1,
          tooltip = tooltip,
          data_id = paste(group, pub_year)
        ),
        fill = "transparent"
      ) +
      (if (!is.null(query) && size == "wide") clickable_licences(bars, tips, query)) +
      scale_fill_identity() +
      scale_y_continuous(
        breaks = NULL,
        expand = if (is.null(run)) expansion(0.01) else expansion(add = c(0.04, 0.1))
      ) +
      coord_cartesian(clip = "off") +
      theme_chapter(by_size(size, 10, 10, 10.7)) +
      without_grid

    # labels stand at the last year
    labels <- bars |>
      filter(pub_year == last_year) |>
      mutate(.by = group, y = below_each_other((lo + hi) / 2, by_size(size, 0.055, 0.055, 0.105)))
    if (small) {
      # articles without a licence have a label if they were ever more than a thin line
      many_without <- max(bars$share[bars$part == "none"]) > 0.05
      short <- c(cc_by = "CC BY", other_cc = "Other", nc_nd = "NC-ND", none = "No licence")
      return(
        p +
          chart_text(
            filter(labels, part != "none" | many_without),
            aes(last_year + 0.65, y, label = short[part]),
            text_size,
            hjust = 0
          ) +
          scale_x_continuous(
            breaks = c(first_year, last_year),
            labels = year_axis,
            expand = expansion(add = c(0.1, 2.75))
          ) +
          theme(plot.margin = margin(2, 2, 2, 2))
      )
    }
    p <- p +
      facet_wrap(~group, nrow = by_size(size, 1, 2)) +
      theme(strip.text = element_blank(), panel.spacing.x = unit(26, "pt")) +
      chart_text(
        distinct(bars, group),
        aes(first_year - 0.4, 1.035, label = group),
        text_size,
        hjust = 0,
        vjust = 0,
        fontface = "bold"
      ) +
      scale_x_continuous(breaks = unique(d$pub_year), labels = year_axis)
    if (size == "narrow") {
      return(p)
    }
    last_panel <- max(as.integer(labels$group))
    p +
      chart_text(
        filter(labels, as.integer(group) == last_panel, part != "none" | n > 0),
        aes(last_year + 0.5, y, label = lic_name[part]),
        text_size,
        hjust = 0
      ) +
      theme(plot.margin = margin(6, 150, 4, 4))
  }
}

# Where each licence begins and ends in its column, as shares
licence_bars <- function(d) {
  d |>
    pivot_longer(all_of(lic_parts), names_to = "part", values_to = "n") |>
    mutate(.by = c(pub_year, group), share = n / sum(n), hi = cumsum(share), lo = hi - share) |>
    mutate(fill = unname(lic_col[part]))
}

licence_tooltips <- function(bars) {
  bars |>
    summarise(
      .by = c(pub_year, group),
      tooltip = tip(
        paste(first(group), year_name(first(pub_year))),
        paste0(
          rev(tip_row(lic_name[part], comma(n), pct(share), colour = fill)[n > 0 | part != "none"]),
          collapse = ""
        ),
        tip_row("Open access articles", comma(sum(n)), class = "total")
      )
    )
}

# A click on a licence leads to its articles in the data viewer
clickable_licences <- function(bars, tips, query) {
  geom_rect_interactive(
    data = filter(bars, n > 0) |>
      left_join(tips, by = c("pub_year", "group")) |>
      mutate(
        access = if_else(group == lic_group[["hybrid"]], "hybrid", "fully"),
        tooltip = paste0(tooltip, click_hint),
        go = to_number(
          paste0(query, "&access=", access, "%20open%20access"),
          recode(part, nc_nd = "cc_by_nc_nd", none = "no_licence"),
          year = pub_year
        )
      ),
    aes(
      xmin = pub_year - 0.36,
      xmax = pub_year + 0.36,
      ymin = lo,
      ymax = hi,
      tooltip = tooltip,
      data_id = paste(group, pub_year, part),
      onclick = go
    ),
    fill = "transparent"
  )
}

# Moves labels down, each at least `gap` below the one above. `y` in any order
below_each_other <- function(y, gap) {
  from_top <- order(-y)
  y[from_top] <- accumulate(y[from_top], \(above, own) min(own, above - gap))
  y
}

# Licences per year by journal type, for all publishers or the one the reader
# picks; drawn in the browser by assets/licences.js. `query`: the numbers in the data
# viewer, from viewer(). `all`: licences-by-year, `pubs`: licences-by-publisher.
# Without `pubs`, as on the page of an agreement, there is no field to pick one.
# `by`: "country" on a publisher page, where the reader picks a country
# `none`: said in place of the columns for fully open journals, if an agreement has none
licence_block <- function(query, all, pubs = NULL, by = "publisher", none = NULL) {
  if (by == "country") {
    pubs <- mutate(select(pubs, -publisher), publisher = country)
  }
  if (!is.null(pubs)) {
    pubs <- filter(pubs, .by = publisher, sum(open_access) > 0)
  }
  four <- \(d) lapply(split(d, d$pub_year), \(r) unname(colSums(licence_rows(r)[lic_parts])))
  per <- \(d) {
    list(
      hybrid = four(filter(d, journal_type == "hybrid")),
      full = four(filter(d, journal_type == "fully open"))
    )
  }
  data <- compact(list(
    years = sort(unique(all$pub_year)),
    by = by,
    link = viewer_url(query),
    col = as.list(lic_col),
    lab = as.list(lic_name),
    none = none,
    all = per(all),
    pubs = if (!is.null(pubs)) lapply(split(pubs, pubs$publisher), per)
  ))
  panel <- \(id, name) {
    tags$figure(
      class = "oa-fig",
      tags$figcaption(name),
      div(
        id = id,
        class = "oa-lic-plot",
        role = "img",
        `aria-label` = paste("CC BY share per year in", tolower(name))
      )
    )
  }
  tagList(
    div(
      class = "oa-lic-head",
      if (!is.null(pubs)) {
        div(
          class = "oa-from",
          tags$label(`for` = "lic-pub", str_to_title(by)),
          # type to find a publisher or country; empty means all
          tags$input(
            id = "lic-pub",
            type = "search",
            list = "lic-pubs",
            autocomplete = "off",
            spellcheck = "false",
            placeholder = if (by == "country") "All countries" else "All publishers"
          ),
          tags$datalist(
            id = "lic-pubs",
            lapply(sort(names(data$pubs)), \(x) tags$option(value = x))
          )
        )
      },
      # one legend for both panels
      div(
        class = "oa-lic-legend",
        lapply(lic_parts, \(k) {
          span(tags$i(style = sprintf("background:%s", lic_col[[k]])), lic_name[[k]])
        })
      )
    ),
    div(
      class = "oa-lic",
      panel("lic-hybrid", lic_group[["hybrid"]]),
      panel("lic-full", lic_group[["fully open"]])
    ),
    json_data("lic-data", data),
    tags$script(src = asset("licences.js"), defer = NA)
  )
}

# Licence metadata gaps, laid out as in hoaddash. One table: each publisher with its open access share in hybrid journals by Crossref and by OpenAlex, and the
# difference, for a year. Drawn by gap.js. `d`: licences-crossref-openalex
gap_block <- function(d) {
  rows <- d |>
    mutate(v = paste(articles, open_crossref, open_openalex, sep = ",")) |>
    complete(publisher, pub_year = years, fill = list(v = "")) |>
    arrange(publisher, pub_year) |>
    summarise(.by = publisher, v = paste(v, collapse = ";")) |>
    deframe() |>
    as.list()
  num <- \(w, k, title) {
    tags$th(
      class = "num",
      style = sprintf("width:%s", w),
      tags$button(type = "button", `data-sort` = k, title)
    )
  }
  tagList(
    div(
      class = "oa-jfs oa-gap-fields",
      filter_field("gap-search", "Publisher", search_input("gap-search", "All publishers")),
      filter_field(
        "gap-year",
        "Publication year",
        tags$select(id = "gap-year", year_options(years))
      )
    ),
    div(
      class = "oa-chg-scroll oa-gaps",
      tags$table(
        class = "oa-chg-table",
        `aria-label` = "Licence metadata gaps",
        tags$thead(tags$tr(
          tags$th("Publisher"),
          num("24%", "cr", "Crossref, % OA"),
          num("24%", "ox", "OpenAlex, % OA"),
          num("24%", "d", "Difference")
        )),
        tags$tbody(id = "gap-rows")
      )
    ),
    json_data(
      "gap-data",
      list(
        years = years,
        pages = own_pages("publisher"),
        col = list(cr = md_col, ox = "#A6A6A6"),
        pubs = rows
      )
    ),
    tags$script(src = asset("gap.js"), defer = NA)
  )
}
