# Charts of articles per year or publisher. Each returns function(size): "wide", "narrow"
# or "small".

# ---- Shared pieces ------------------------------------------------------------------
# Text in the chart, in the size and font of the axis labels
chart_text <- function(data, mapping, size, ..., colour = ink) {
  geom_text(data = data, mapping, size = size, colour = colour, family = plot_font, ...)
}

# As Datawrapper: faint grid lines over the areas, from the axis labels to the last value, and a
# black baseline; nothing runs on towards the labels
grid_lines <- function(from, to, at, colour = ink, alpha = 0.12) {
  annotate(
    "segment",
    x = from,
    xend = to,
    y = at,
    yend = at,
    colour = colour,
    alpha = alpha,
    linewidth = 0.35
  )
}

baseline <- function(from, to, linewidth = 0.5) {
  annotate("segment", x = from, xend = to, y = 0, yend = 0, colour = ink, linewidth = linewidth)
}

without_grid <- theme(
  panel.grid.major = element_blank(),
  axis.line.x = element_blank(),
  axis.ticks.x = element_blank()
)

# Moves labels so that none covers another. `y`: from the bottom up, `room`: to the label below,
# `highest`: the last one stays below it, and pushes the others down if needed
keep_apart <- function(y, room, highest) {
  last <- length(y)
  for (i in seq_len(last)[-1]) {
    y[i] <- max(y[i], y[i - 1] + room[i])
  }
  y[last] <- min(y[last], highest)
  for (i in rev(seq_len(last - 1))) {
    y[i] <- min(y[i], y[i + 1] - room[i + 1])
  }
  y
}

# ---- Terms of agreements as grey areas ----------------------------------------------
# A date on an axis of years, where the column of a year reaches from -0.5 to 0.5
on_axis <- function(date) {
  as.integer(format(date, "%Y")) + (as.integer(format(date, "%j")) - 1) / 365 - 0.5
}

# The name of an agreement at the top of its grey area, from `xmin` to `xmax`. The width is
# known only when the chart is drawn: the first of these that fits stands there, else nothing.
# `years`: also with the term, "tf2021jisc", "2021 to 2023"
term_labels <- function(id, years = NULL) {
  p <- str_match(id, "^(.*?)(\\d{4})(.*)$")
  paste(
    if (!is.null(years)) paste0(id, "\n", years, "|") else "",
    id,
    "|",
    p[, 2],
    p[, 3],
    if_else(p[, 4] == "", "", paste0("\n", p[, 4])),
    "|",
    p[, 2],
    "\n",
    p[, 3],
    p[, 4],
    "|",
    p[, 2],
    "\n",
    p[, 3],
    "|",
    p[, 3],
    sep = ""
  )
}

GeomTerm <- ggproto(
  "GeomTerm",
  Geom,
  required_aes = c("xmin", "xmax", "y", "label"),
  default_aes = aes(size = 3, colour = "black", family = ""),
  draw_key = draw_key_blank,
  draw_panel = function(data, panel_params, coord) {
    grid::gTree(terms = coord$transform(data, panel_params), cl = "term_labels")
  }
)

# grid calls this when the size of the chart is known
makeContent.term_labels <- function(x) {
  labels <- lapply(seq_len(nrow(x$terms)), \(i) term_label_grob(x$terms[i, ]))
  grid::setChildren(x, do.call(grid::gList, labels))
}

# `term`: a row with the area in shares of the chart and the ways to write the label
term_label_grob <- function(term) {
  style <- grid::gpar(
    fontsize = term$size * .pt,
    fontfamily = term$family,
    col = term$colour,
    lineheight = 1
  )
  points <- \(width) grid::convertWidth(width, "pt", valueOnly = TRUE)
  padding <- grid::unit(3, "pt")
  room <- points(grid::unit(term$xmax - term$xmin, "npc") - 2 * padding)
  ways <- strsplit(term$label, "|", fixed = TRUE)[[1]]
  widths <- vapply(ways, \(way) points(grid::grobWidth(grid::textGrob(way, gp = style))), 0)
  if (any(widths <= room)) {
    grid::textGrob(
      ways[widths <= room][1],
      x = grid::unit(term$xmin, "npc") + padding,
      y = term$y,
      hjust = 0,
      vjust = 1,
      gp = style
    )
  } else if (tail(widths, 1) <= room + 5) {
    # the year alone may come close to the edges, then it stands in the middle
    grid::textGrob(
      tail(ways, 1),
      x = (term$xmin + term$xmax) / 2,
      y = term$y,
      hjust = 0.5,
      vjust = 1,
      gp = style
    )
  } else {
    grid::nullGrob()
  }
}

registerS3method("makeContent", "term_labels", makeContent.term_labels, envir = asNamespace("grid"))

geom_term <- function(data, mapping, y, ...) {
  layer(
    geom = GeomTerm,
    stat = "identity",
    position = "identity",
    data = data,
    mapping = mapping,
    inherit.aes = FALSE,
    show.legend = FALSE,
    params = list(y = y, ...)
  )
}

# The grey areas. From `first` to `last` on the axis, to the edge if an agreement runs on, with a
# white gap between two agreements in a row
term_areas <- function(start, end, label, first, last) {
  tibble(
    from = pmax(on_axis(start), first) + 0.02,
    to = pmin(on_axis(end) - 0.02, last),
    label = label
  ) |>
    filter(to > from)
}

# "2024" or "2024 to 2026"
term_years <- function(start, end) {
  start <- format(start, "%Y")
  end <- format(end, "%Y")
  if_else(start == end, start, paste(start, "to", end))
}

# ---- Open access and subscription by year -------------------------------------------
# Open above the line, closed below, per year. `start`, `end`: dates of the agreements on the
# page, as vectors, with one label each. A light grey area behind the columns shows the time of
# each, with its name and years at the top.
# `query`: makes each part clickable, see to_number()
# `h_wide`: height of the wide chart in inches, so the labels keep their spacing
split_chart <- function(
  by_year,
  start = NULL,
  end = NULL,
  start_label = "agreement",
  query = NULL,
  h_wide = 4.2
) {
  all_years <- sort(by_year$pub_year)
  first_year <- min(all_years)
  last_year <- max(all_years)
  top <- max(by_year$oa)
  low <- max(by_year$closed)
  span <- top + low
  step <- scales::breaks_extended(4)(c(0, span))[2]
  grid_y <- setdiff(seq(-step * 20, step * 20, step), 0)
  grid_y <- grid_y[grid_y > -low & grid_y < top]
  bars <- split_bars(by_year)
  by_year$tooltip <- split_tooltips(by_year)

  function(size = "wide") {
    text_size <- by_size(size, 3, 2.9, 3.2)
    gap <- span * by_size(size, 0.003, 0.003, 0.004)
    small <- size == "small"
    p <- ggplot(bars)
    if (!is.null(start)) {
      label <- term_labels(start_label, term_years(start, end))
      areas <- term_areas(start, end, label, first_year - 0.5, last_year + 0.42)
      area_top <- top + span * by_size(size, 0.21, 0.23, 0.12) # room for the name above the shares
      p <- p +
        geom_rect(
          data = areas,
          aes(xmin = from, xmax = to, ymin = -low - span * 0.02, ymax = area_top),
          fill = "#F3F3F3"
        )
      if (!small) {
        p <- p +
          geom_term(
            areas,
            aes(xmin = from, xmax = to, label = label),
            y = area_top - span * 0.018,
            size = text_size,
            colour = ink,
            family = plot_font
          )
      }
    }
    p <- p +
      geom_rect(
        data = filter(bars, n > span * 0.004),
        aes(
          xmin = pub_year - 0.33,
          xmax = pub_year + 0.33,
          ymin = lo + gap,
          ymax = hi - gap,
          fill = part
        )
      ) +
      (if (!small) grid_lines(first_year - 0.5, last_year + 0.33, grid_y)) +
      baseline(first_year - 0.5, last_year + 0.33) +
      geom_rect_interactive(
        data = by_year,
        aes(
          xmin = pub_year - 0.45,
          xmax = pub_year + 0.45,
          ymin = -closed,
          ymax = oa,
          tooltip = tooltip,
          data_id = pub_year
        ),
        fill = "transparent"
      ) +
      (if (!is.null(query) && size == "wide") clickable_bars(bars, by_year, query)) +
      chart_text(
        if (small) first_and_last(by_year) else mutate(by_year, x = pub_year, y = oa),
        aes(x, y, label = pct(oa / total)),
        text_size,
        vjust = -0.5,
        fontface = "bold"
      ) +
      scale_fill_manual(values = part_col) +
      scale_y_continuous(
        breaks = c(0, grid_y),
        labels = \(x) fmt_axis(abs(x)),
        expand = expansion(
          mult = if (is.null(start)) c(0.02, by_size(size, 0.1, 0.1, 0.16)) else c(0, 0)
        )
      ) +
      theme_chapter(by_size(size, 10, 10, 10.7)) +
      without_grid

    switch(
      size,
      wide = p +
        split_labels(
          bars,
          top,
          span,
          span * 4.2 / h_wide * text_size / 3.5 * 0.052,
          text_size
        ) +
        scale_x_continuous(
          breaks = all_years,
          labels = year_axis,
          expand = expansion(add = c(0.1, 2.9))
        ),
      # on a phone not all years fit; the spaces keep those that stay apart
      narrow = p +
        scale_x_continuous(
          breaks = all_years,
          labels = \(y) str_replace(year_axis(y), "^(\\d{4})", "\u00a0\\1\u00a0"),
          guide = guide_axis(check.overlap = TRUE)
        ),
      small = p +
        split_labels_small(by_year, top, span, text_size) +
        scale_x_continuous(
          breaks = c(first_year, last_year),
          labels = year_axis,
          expand = expansion(add = c(0.65, 3.95))
        ) +
        theme(axis.text.y = element_blank(), plot.margin = margin(2, 2, 2, 2))
    )
  }
}

# Where the shares of the small chart stand: the first a little to the left, the last above the
# column beside it, as they are wider than a column
first_and_last <- function(by_year) {
  by_year |>
    arrange(pub_year) |>
    mutate(x = pub_year, y = pmax(oa, lag(oa, default = 0))) |>
    slice(1, n()) |>
    mutate(x = if_else(pub_year == min(pub_year), pub_year - 0.25, pub_year))
}

# Where each part of a column begins and ends, from the zero line up and down
split_bars <- function(by_year) {
  parts <- by_year |>
    select(pub_year, all_of(names(part_col))) |>
    pivot_longer(-pub_year, names_to = "part", values_to = "n")
  open <- parts |>
    filter(part %in% open_parts) |>
    arrange(pub_year, match(part, open_parts)) |>
    mutate(.by = pub_year, hi = cumsum(n), lo = hi - n)
  closed <- parts |>
    filter(part %in% closed_parts) |>
    arrange(pub_year, match(part, closed_parts)) |>
    mutate(.by = pub_year, lo = -cumsum(n), hi = lo + n)
  bind_rows(open, closed)
}

split_tooltips <- function(by_year) {
  titles <- vapply(by_year$pub_year, year_name, "")
  vapply(seq_len(nrow(by_year)), \(i) split_tip(titles[i], by_year[i, ]), "")
}

# A click on a part leads to its articles in the data viewer
clickable_bars <- function(bars, by_year, query) {
  geom_rect_interactive(
    data = filter(bars, n > 0) |>
      left_join(select(by_year, pub_year, tooltip), by = "pub_year") |>
      mutate(
        tooltip = paste0(tooltip, click_hint),
        go = to_number(query, part_column[part], year = pub_year)
      ),
    aes(
      xmin = pub_year - 0.33,
      xmax = pub_year + 0.33,
      ymin = lo,
      ymax = hi,
      tooltip = tooltip,
      data_id = paste(pub_year, part),
      onclick = go
    ),
    fill = "transparent"
  )
}

# The names of the parts beside the last column, with a mark in the colour of each, as in the
# tooltips. `line`: height of a line of text on the axis
split_labels <- function(bars, top, span, line, text_size) {
  last_year <- max(bars$pub_year)
  labels <- bars |>
    filter(pub_year == last_year, n > 0) |>
    mutate(y = (lo + hi) / 2, label = part_lab2[part], lines = 1 + str_count(label, "\n")) |>
    arrange(y)
  labels$y <- keep_apart(
    labels$y,
    room = line * ((labels$lines + lag(labels$lines, default = 0)) / 2 + 0.75),
    highest = top * 1.1 - line * last(labels$lines) / 2
  )
  list(
    geom_segment(
      data = labels,
      aes(
        x = last_year + 0.47,
        xend = last_year + 0.47,
        y = y - line * lines * 0.42,
        yend = y + line * lines * 0.42,
        colour = part
      ),
      linewidth = 1.1,
      lineend = "butt"
    ),
    scale_colour_manual(values = part_col, guide = "none"),
    chart_text(
      labels,
      aes(x = last_year + 0.56, y = y, label = label),
      text_size,
      hjust = 0,
      lineheight = 0.9
    )
  )
}

# In a card, the hue names the journal type; the card says that darker means eligible
split_labels_small <- function(by_year, top, span, text_size) {
  now <- slice_max(by_year, pub_year)
  labels <- tibble(
    label = c("Subscription", "Hybrid", "Fully open\naccess"),
    y = c(-now$closed / 2, now$open / 2, now$open + now$full_oa / 2),
    room = span * c(0, 0.12, 0.17) # more for two lines
  )
  highest <- top + span * 0.01
  # an agreement without fully open access journals
  if (sum(by_year$full_oa) == 0) {
    labels <- labels[1:2, ]
    highest <- top + span * 0.06
  }
  labels$y <- keep_apart(labels$y, labels$room, highest)
  chart_text(
    labels,
    aes(x = now$pub_year + 0.9, y = y, label = label), # clear of the share above the last column
    text_size,
    hjust = 0,
    lineheight = 0.85
  )
}

# Articles per year by journal type as stacked areas: fully open access on top, open access in
# hybrid journals, subscription at the bottom. `d`: pub_year, full_oa, open (hybrid), closed.
# `last`: the last year shown
area_chart <- function(d, last = y1) {
  d <- filter(d, pub_year <= last)
  a <- min(d$pub_year)
  z <- max(d$pub_year)
  long <- d |>
    select(pub_year, all_of(names(type_col))) |>
    pivot_longer(-pub_year, names_to = "type", values_to = "n") |>
    mutate(type = factor(type, names(type_col))) |>
    arrange(pub_year, desc(type)) |>
    mutate(.by = pub_year, hi = cumsum(n), lo = hi - n, mid = (lo + hi) / 2)
  tips <- d |>
    mutate(
      total = full_oa + open + closed,
      ymin = 0,
      ymax = total,
      tooltip = type_tip(year_name(pub_year), d, stack_order)
    )
  function(size = "wide") {
    big <- size != "small"
    fs <- by_size(size, 3, 2.9, 3.2)
    lab <- filter(long, pub_year == z, n > 0) |>
      mutate(
        label = if (size == "small") {
          c(full_oa = "Fully open\naccess", open = "Hybrid", closed = "Subscription")[as.character(
            type
          )]
        } else {
          type_lab[as.character(type)]
        }
      )
    # from the bottom up, each label stays clear of the one below it
    if (size == "small") {
      lab <- arrange(lab, mid) |>
        mutate(mid = accumulate(mid, \(below, own) max(own, below + 0.13 * max(long$hi))))
    }
    grid_y <- scales::breaks_extended(3)(c(0, max(long$hi)))
    grid_y <- grid_y[grid_y > 0 & grid_y < max(long$hi)]
    p <- ggplot(long, aes(pub_year, n)) +
      geom_area(aes(fill = type), colour = if (big) NA else "white", linewidth = 0.3) +
      # paler towards the year so far, whose articles are not all there yet
      (if (z > y1) {
        annotate("rect", xmin = y1, xmax = z, ymin = 0, ymax = Inf, fill = "white", alpha = 0.45)
      }) +
      (if (big) list(grid_lines(a - 0.35, z, grid_y), baseline(a - 0.35, z, linewidth = 0.45))) +
      hover_years(tips, transmute(long, pub_year, y = hi), big) +
      chart_text(
        lab,
        aes(x = z + 0.15, y = mid, label = label),
        fs,
        hjust = 0,
        lineheight = 0.85
      ) +
      scale_fill_manual(values = type_col) +
      scale_y_continuous(labels = fmt_axis) +
      theme_chapter(by_size(size, 10, 10, 10.7)) +
      theme(axis.line.x = element_blank(), axis.ticks.x = element_blank())
    if (size == "small") {
      return(
        p +
          scale_x_continuous(
            breaks = c(a, z),
            labels = year_axis,
            expand = expansion(add = c(0, 3.4))
          ) +
          scale_y_continuous(expand = expansion(mult = c(0, 0.05))) +
          coord_cartesian(clip = "off") +
          theme(
            axis.text.y = element_blank(),
            panel.grid.major = element_blank(),
            plot.margin = margin(6, 2, 2, 10)
          )
      )
    }
    # the chart area ends at the last year and the labels stand in the margin
    # beside it, so the grid lines stop at the areas and never run under a label
    p +
      scale_x_continuous(breaks = a:z, labels = year_axis) +
      scale_y_continuous(breaks = c(0, grid_y), labels = fmt_axis) +
      theme(panel.grid.major = element_blank()) +
      coord_cartesian(
        xlim = c(a - 0.35, z),
        ylim = c(0, max(long$hi) * 1.05),
        expand = FALSE,
        clip = "off"
      ) +
      theme(plot.margin = margin(6, 150, 4, 4))
  }
}

# Articles at institutions that take part in an agreement and at the others in the country,
# side by side on one scale, below each other on a phone. `d`: participation-by-year as_parts(),
# split by eligible and other articles as on the country pages,
# `run`: the agreements of the page, whose terms are grey areas, `from`: country or region
participation_chart <- function(d, run, from) {
  groups <- c(
    participating = "Participating institutions",
    other = paste("Other institutions in", from)
  )
  d <- mutate(d, group = factor(groups[institutions], groups)) |> arrange(group, pub_year)
  yy <- sort(unique(d$pub_year))
  a <- min(yy)
  z <- max(yy)
  top <- max(d$oa)
  low <- max(d$closed)
  span <- top + low
  area_top <- top + span * 0.24 # room for the names above the shares
  titles <- paste(d$group, vapply(d$pub_year, year_name, ""), sep = ", ")
  d$tooltip <- vapply(seq_len(nrow(d)), \(i) split_tip(titles[i], d[i, ]), "")
  # open access above the line, subscription below, as in split_chart()
  b <- d |> reframe(.by = group, split_bars(pick(everything())))
  # the terms stand behind the participating institutions only
  area <- run |>
    with(term_areas(start_date, end_date, term_labels(agreement_id), a - 0.5, z + 0.46)) |>
    mutate(group = factor(groups[["participating"]], groups))
  step <- scales::breaks_extended(4)(c(0, span))[2]
  grid_y <- setdiff(seq(-step * 20, step * 20, step), 0)
  grid_y <- grid_y[grid_y > -low & grid_y < top]
  one <- n_distinct(d$group) == 1
  function(size = "wide") {
    fs <- by_size(size, 3, 2.9)
    ggplot(b) +
      geom_rect(
        data = area,
        aes(xmin = from, xmax = to),
        ymin = -low - span * 0.02,
        ymax = area_top,
        fill = "#F3F3F3"
      ) +
      geom_term(
        area,
        aes(xmin = from, xmax = to, label = label),
        y = area_top - span * 0.018,
        size = fs,
        colour = ink,
        family = plot_font
      ) +
      grid_lines(a - 0.5, z + 0.36, grid_y, colour = grid_grey, alpha = NA) +
      geom_rect(
        data = filter(b, n > 0),
        aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = lo, ymax = hi, fill = part),
        colour = "white",
        linewidth = 0.2
      ) +
      baseline(a - 0.5, z + 0.36) +
      chart_text(
        d,
        aes(pub_year, oa, label = pct(share_open)),
        fs,
        vjust = -0.5,
        fontface = "bold"
      ) +
      geom_rect_interactive(
        data = d,
        aes(
          xmin = pub_year - 0.48,
          xmax = pub_year + 0.48,
          ymin = -closed,
          ymax = oa,
          tooltip = tooltip,
          data_id = paste(group, pub_year)
        ),
        fill = "transparent"
      ) +
      facet_wrap(~group, nrow = by_size(size, 1, if (one) 1 else 2), drop = TRUE, axes = "all_x") +
      scale_fill_manual(values = part_col) +
      scale_x_continuous(breaks = yy, labels = year_axis, expand = expansion(add = 0.05)) +
      scale_y_continuous(
        breaks = c(0, grid_y),
        labels = \(x) fmt_axis(abs(x)),
        limits = c(-low - span * 0.02, area_top),
        expand = expansion(0)
      ) +
      theme_chapter(10) +
      without_grid +
      theme(
        panel.spacing.x = unit(22, "pt"),
        panel.spacing.y = unit(16, "pt"),
        strip.text = element_text(size = rel(1), margin = margin(b = 6))
      )
  }
}

# Articles by publisher and publication model, the largest first. `d`: as_parts()
# with name
# `rest`: add up all others in one more bar at the end
# `link`: a bar leads to the page of its publisher, also on a phone
# `names`: names the colours above the first bar of the wide chart, on small screens a key does
publisher_chart <- function(d, n_wide = 15, rest = FALSE, link = FALSE, names = FALSE) {
  d <- arrange(d, desc(total))
  if (rest) {
    others <- slice(d, -seq_len(n_wide))
    d <- bind_rows(
      head(d, n_wide),
      others |>
        summarise(
          name = sprintf("Other publishers (%d)", n()),
          across(c(total, open, full_oa, closed, oa), sum)
        )
    )
    n_wide <- n_wide + 1
  }
  d$tooltip <- type_tip(d$name, d)
  d$page <- publisher_href(d$name)
  function(size = "wide") {
    small <- size == "small"
    leads <- link & !is.na(d$page)
    d <- mutate(
      d,
      leads = leads,
      tooltip = if_else(leads, paste0(tooltip, hint("Click to open the publisher page")), tooltip)
    )
    e <- head(d, if (small) 5 else n_wide) |> mutate(y = n() + 1 - row_number())
    fs <- by_size(size, 3, 2.9, 3.2)
    b <- e |>
      select(y, open, full_oa, closed) |>
      pivot_longer(-y, names_to = "part", values_to = "n") |>
      arrange(y, match(part, c("open", "full_oa", "closed"))) |>
      mutate(.by = y, hi = cumsum(n), lo = hi - n)
    half <- if (small) c(-0.4, -0.04) else c(-0.34, 0.34)
    p <- ggplot(b) +
      geom_rect(aes(xmin = lo, xmax = hi, ymin = y + half[1], ymax = y + half[2], fill = part)) +
      geom_rect_interactive(
        data = filter(e, !leads),
        aes(
          xmin = 0,
          xmax = max(e$total),
          ymin = y - 0.48,
          ymax = y + 0.48,
          tooltip = tooltip,
          data_id = name
        ),
        fill = "transparent"
      ) +
      geom_rect_interactive(
        data = filter(e, leads),
        aes(
          xmin = 0,
          xmax = max(e$total),
          ymin = y - 0.48,
          ymax = y + 0.48,
          tooltip = tooltip,
          data_id = name,
          onclick = sprintf("location.href=`%s`", page)
        ),
        fill = "transparent"
      ) +
      chart_text(
        e,
        aes(
          total,
          y + mean(half),
          label = paste0(pct(oa / total), if_else(y == max(y), " OA", ""))
        ),
        fs,
        hjust = -0.1,
        fontface = "bold"
      ) +
      scale_fill_manual(values = type_col) +
      theme_chapter(by_size(size, 10, 10, 10.7)) +
      without_grid
    if (small) {
      return(
        p +
          chart_text(e, aes(0, y + 0.02, label = name), fs, hjust = 0, vjust = 0) +
          scale_x_continuous(breaks = NULL, expand = expansion(mult = c(0, 0.33))) +
          scale_y_continuous(breaks = NULL, expand = expansion(add = c(0.05, 0.1))) +
          theme(plot.margin = margin(2, 2, 2, 2))
      )
    }
    names <- names && size == "wide"
    p +
      (if (names) {
        chart_text(
          filter(b, y == max(y)) |> mutate(label = type_lab[part]),
          aes(lo, y + 0.55, label = label),
          fs,
          hjust = 0,
          vjust = 0
        )
      }) +
      scale_x_continuous(
        labels = fmt_axis,
        breaks = scales::breaks_extended(by_size(size, 5, 3)),
        expand = expansion(mult = c(0, by_size(size, 0.08, 0.2)))
      ) +
      scale_y_continuous(
        breaks = e$y,
        labels = e$name,
        expand = expansion(add = c(0.1, if (names) 0.5 else 0.1))
      ) +
      theme(axis.text.y = element_text(colour = ink, hjust = 0))
  }
}
