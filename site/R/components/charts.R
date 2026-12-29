# Charts of articles per year or publisher. Each returns function(size): "wide", "narrow"
# or "small".

# A date on an axis of years, where the column of a year reaches from -0.5 to 0.5
on_axis <- function(date) as.integer(format(date, "%Y")) + (as.integer(format(date, "%j")) - 1) / 365 - 0.5

# The name of an agreement at the top of its grey area, from `xmin` to `xmax`. The width is
# known only when the chart is drawn: the first of these that fits stands there, else nothing.
# `years`: also with the term, "tf2021jisc", "2021 to 2023"
term_labels <- function(id, years = NULL) {
  p <- str_match(id, "^(.*?)(\\d{4})(.*)$")
  paste(if (!is.null(years)) paste0(id, "\n", years, "|") else "", p[, 2], p[, 3],
    if_else(p[, 4] == "", "", paste0("\n", p[, 4])), "|", p[, 2], "\n", p[, 3], p[, 4], "|", p[, 2], "\n",
    p[, 3], "|", p[, 3], sep = "")
}
GeomTerm <- ggproto("GeomTerm", Geom, required_aes = c("xmin", "xmax", "y", "label"),
  default_aes = aes(size = 3, colour = "black", family = ""), draw_key = draw_key_blank,
  draw_panel = function(data, panel_params, coord) {
    d <- coord$transform(data, panel_params)
    grid::gTree(d = d, cl = "term_labels")
  })
makeContent.term_labels <- function(x) {
  d <- x$d; pad <- grid::unit(3, "pt")
  grid::setChildren(x, do.call(grid::gList, lapply(seq_len(nrow(d)), function(i) {
    gp <- grid::gpar(fontsize = d$size[i] * .pt, fontfamily = d$family[i], col = d$colour[i], lineheight = 1)
    room <- grid::convertWidth(grid::unit(d$xmax[i] - d$xmin[i], "npc") - 2 * pad, "pt", valueOnly = TRUE)
    ways <- strsplit(d$label[i], "|", fixed = TRUE)[[1]]
    wide <- vapply(ways, \(w) grid::convertWidth(grid::grobWidth(grid::textGrob(w, gp = gp)), "pt", valueOnly = TRUE), 0)
    if (any(wide <= room)) return(grid::textGrob(ways[wide <= room][1], x = grid::unit(d$xmin[i], "npc") +
      pad, y = d$y[i], hjust = 0, vjust = 1, gp = gp))
    # the year alone may come close to the edges, then it stands in the middle
    if (tail(wide, 1) <= room + 5) grid::textGrob(tail(ways, 1), x = (d$xmin[i] + d$xmax[i]) / 2, y = d$y[i],
      hjust = 0.5, vjust = 1, gp = gp) else grid::nullGrob()
  })))
}
registerS3method("makeContent", "term_labels", makeContent.term_labels, envir = asNamespace("grid"))
geom_term <- function(data, mapping, y, ...) layer(geom = GeomTerm, stat = "identity", position = "identity",
  data = data, mapping = mapping, inherit.aes = FALSE, show.legend = FALSE, params = list(y = y, ...))

# Open above the line, closed below, per year. `start`, `end`: dates of the
# agreements on the page, as vectors, with one label each. A light grey area behind
# the columns shows the time of each, with its name and years at the top.
# `query`: makes each part clickable, see to_number()
# `h_wide`: height of the wide chart in inches, so the labels keep their spacing
# `by_type`: only by type of access, not by eligible articles; all of them are then in the
# columns agr, full_agr and covered
split_chart <- function(by_year, start = NULL, end = NULL, start_label = "agreement", query = NULL,
  h_wide = 4.2, by_type = FALSE) {
  yy <- sort(by_year$pub_year); a <- min(yy); z <- max(yy)
  long <- by_year |> select(pub_year, all_of(names(part_col))) |> pivot_longer(-pub_year, names_to = "part", values_to = "n")
  up <- long |> filter(part %in% open_parts) |> arrange(pub_year, match(part, open_parts)) |>
    mutate(.by = pub_year, hi = cumsum(n), lo = hi - n)
  down <- long |> filter(part %in% closed_parts) |> arrange(pub_year, match(part, closed_parts)) |>
    mutate(.by = pub_year, lo = -cumsum(n), hi = lo + n)
  b <- bind_rows(up, down)
  by_year$tooltip <- if (by_type) type_tip(vapply(by_year$pub_year, year_name, ""),
    select(by_year, open, full_oa, closed), stack_order) else
    vapply(seq_len(nrow(by_year)), \(i) split_tip(year_name(by_year$pub_year[i]), by_year[i, ]), "")
  top <- max(by_year$oa); low <- max(by_year$closed); span <- top + low
  step <- scales::breaks_extended(4)(c(0, span))[2]
  grid_y <- setdiff(seq(-step * 20, step * 20, step), 0)
  grid_y <- grid_y[grid_y > -low & grid_y < top]
  function(size = "wide") {
    fs <- by_size(size, 3, 2.9, 3.2); g <- span * by_size(size, 0.003, 0.003, 0.004)
    shown <- if (size == "small") filter(by_year, pub_year %in% c(a, z)) else by_year
    p <- ggplot(b)
    if (!is.null(start)) {
      y <- top + span * by_size(size, 0.21, 0.23, 0.12)  # room for the name above the shares
      # a white gap between two agreements in a row; to the edge if one runs on
      run <- tibble(from = pmax(on_axis(start), a - 0.5) + 0.02, to = pmin(on_axis(end) - 0.02, z + 0.42),
                    label = term_labels(start_label, if_else(format(start, "%Y") == format(end, "%Y"),
                      format(start, "%Y"), paste(format(start, "%Y"), "to", format(end, "%Y"))))) |> filter(to > from)
      p <- p + geom_rect(data = run, aes(xmin = from, xmax = to, ymin = -low - span * 0.02, ymax = y), fill = "#F3F3F3")
      if (size != "small") p <- p + geom_term(run, aes(xmin = from, xmax = to, label = label),
        y = y - span * 0.018, size = fs, colour = ink, family = plot_font)
    }
    p <- p +
      geom_rect(data = filter(b, n > span * 0.004),
        aes(xmin = pub_year - 0.33, xmax = pub_year + 0.33, ymin = lo + g, ymax = hi - g, fill = part)) +
      # as Datawrapper: faint grid lines over the bars, from the axis labels to the
      # last bar, and a black baseline; nothing runs on towards the labels
      (if (size != "small") annotate("segment", x = a - 0.5, xend = z + 0.33, y = grid_y, yend = grid_y,
        colour = ink, alpha = 0.12, linewidth = 0.35)) +
      annotate("segment", x = a - 0.5, xend = z + 0.33, y = 0, yend = 0, colour = ink, linewidth = 0.5) +
      geom_rect_interactive(data = by_year, aes(xmin = pub_year - 0.45, xmax = pub_year + 0.45, ymin = -closed, ymax = oa,
                                                tooltip = tooltip, data_id = pub_year), fill = "transparent") +
      (if (!is.null(query) && size == "wide") geom_rect_interactive(
        data = filter(b, n > 0) |> left_join(select(by_year, pub_year, tooltip), by = "pub_year") |>
          mutate(tooltip = paste0(tooltip, click_hint), go = to_number(query, part_column[part], year = pub_year)),
        aes(xmin = pub_year - 0.33, xmax = pub_year + 0.33, ymin = lo, ymax = hi, tooltip = tooltip,
          data_id = paste(pub_year, part), onclick = go), fill = "transparent")) +
      geom_text(data = shown, aes(pub_year, oa, label = pct(oa / total)), vjust = -0.5, fontface = "bold",
        size = fs, colour = ink, family = plot_font) +
      scale_fill_manual(values = part_col) +
      scale_y_continuous(breaks = c(0, grid_y), labels = \(x) fmt_axis(abs(x)),
        expand = expansion(mult = if (is.null(start)) c(0.02, by_size(size, 0.1, 0.1, 0.16)) else c(0, 0))) +
      theme_chapter(by_size(size, 10, 10, 10.7)) +
      theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
    if (size == "small") {
      # hue names the journal type; the card says that darker means eligible
      l <- filter(by_year, pub_year == z)
      grp <- tibble(label = c("Subscription", "Hybrid", "Fully open\naccess"),
                    y = c(-l$closed / 2, (l$agr + l$other) / 2, l$agr + l$other + (l$full_agr + l$full_other) / 2))
      if (sum(by_year$full_agr, by_year$full_other) == 0) grp <- grp[1:2, ]  # an agreement without fully open journals
      need <- span * c(0, 0.12, 0.17)[seq_len(nrow(grp))]  # room to the name below, more for two lines
      for (i in seq_len(nrow(grp))[-1]) grp$y[i] <- max(grp$y[i], grp$y[i - 1] + need[i])
      # not above the top of the chart: then down again, with the same room
      grp$y[nrow(grp)] <- min(grp$y[nrow(grp)], top + span * if (nrow(grp) == 3) 0.01 else 0.06)
      for (i in rev(seq_len(nrow(grp) - 1))) grp$y[i] <- min(grp$y[i], grp$y[i + 1] - need[i + 1])
      return(p + geom_text(data = grp, aes(x = z + 0.55, y = y, label = label), hjust = 0, lineheight = 0.85,
        size = fs, colour = ink, family = plot_font) +
        scale_x_continuous(breaks = c(a, z), expand = expansion(add = c(0.4, 3.6))) +
        theme(axis.text.y = element_blank(), plot.margin = margin(2, 2, 2, 2)))
    }
    # on a phone not all years fit; the spaces keep those that stay apart
    if (size == "narrow") return(p + scale_x_continuous(breaks = yy,
      labels = \(y) str_replace(year_axis(y), "^(\\d{4})", "\u00a0\\1\u00a0"), guide = guide_axis(check.overlap = TRUE)))
    lab <- filter(b, pub_year == z, n > 0) |> mutate(y = (lo + hi) / 2,
      label = if (by_type) c(agr = "Hybrid open access", full_agr = "Fully open access",
        covered = "Subscription")[part] else part_lab2[part], lines = 1 + str_count(label, "\n")) |> arrange(y)
    # keep labels of thin parts apart, with room between them; a colour mark
    # before each label, as in the tooltips, says which part it names
    line <- span * 4.2 / h_wide * fs / 3.5 * 0.052
    for (i in seq_len(nrow(lab))[-1]) lab$y[i] <- max(lab$y[i], lab$y[i - 1] +
      line * ((lab$lines[i] + lab$lines[i - 1]) / 2 + 0.75))
    # no label above the top of the chart: move the labels down if needed,
    # keeping the room between them
    over <- max(lab$y + line * lab$lines / 2) - top * 1.1
    if (over > 0) {
      lab$y[nrow(lab)] <- lab$y[nrow(lab)] - over
      for (i in rev(seq_len(nrow(lab) - 1))) lab$y[i] <- min(lab$y[i],
        lab$y[i + 1] - line * ((lab$lines[i] + lab$lines[i + 1]) / 2 + 0.75))
    }
    p + geom_segment(data = lab, aes(x = z + 0.47, xend = z + 0.47, y = y - line * lines * 0.42, yend = y +
      line * lines * 0.42, colour = part), linewidth = 1.1, lineend = "butt") +
      scale_colour_manual(values = part_col, guide = "none") +
      geom_text(data = lab, aes(x = z + 0.56, y = y, label = label), hjust = 0, lineheight = 0.9, size = fs,
        colour = ink, family = plot_font) +
      scale_x_continuous(breaks = yy, labels = year_axis, expand = expansion(add = c(0.1, 2.9)))
  }
}
area_chart <- function(d) {
  d <- filter(d, pub_year <= y1)
  a <- min(d$pub_year); z <- max(d$pub_year)
  long <- d |> select(pub_year, all_of(names(type_col))) |> pivot_longer(-pub_year, names_to = "type", values_to = "n") |>
    mutate(type = factor(type, names(type_col))) |> arrange(pub_year, desc(type)) |>
    mutate(.by = pub_year, hi = cumsum(n), lo = hi - n, mid = (lo + hi) / 2)
  tips <- d |> mutate(total = full_oa + open + closed, ymin = 0, ymax = total,
    tooltip = type_tip(pub_year, d, stack_order))
  function(size = "wide") {
    big <- size != "small"; fs <- by_size(size, 3, 2.9, 3.2)
    lab <- filter(long, pub_year == z, n > 0) |>
      mutate(label = if (size == "small") c(full_oa = "Fully open\naccess", open = "Hybrid",
        closed = "Subscription")[as.character(type)] else type_lab[as.character(type)])
    # from the bottom up, each label stays clear of the one below it
    if (size == "small") lab <- arrange(lab, mid) |>
      mutate(mid = accumulate(mid, \(below, own) max(own, below + 0.13 * max(long$hi))))
    # enlarged, as Datawrapper draws area charts: faint grid lines over the areas,
    # from the axis labels to the last year, a black baseline, no outlines
    grid_y <- scales::breaks_extended(3)(c(0, max(long$hi))); grid_y <- grid_y[grid_y > 0 & grid_y < max(long$hi)]
    p <- ggplot(long, aes(pub_year, n)) +
      geom_area(aes(fill = type), colour = if (big) NA else "white", linewidth = 0.3) +
      (if (big) list(
        annotate("segment", x = a - 0.35, xend = z, y = grid_y, yend = grid_y, colour = ink, alpha = 0.12, linewidth = 0.35),
        annotate("segment", x = a - 0.35, xend = z, y = 0, yend = 0, colour = ink, linewidth = 0.45))) +
      hover_years(tips, transmute(long, pub_year, y = hi), big) +
      geom_text(data = lab, aes(x = z + 0.15, y = mid, label = label), hjust = 0, lineheight = 0.85,
        size = fs, colour = ink, family = plot_font) +
      scale_fill_manual(values = type_col) +
      scale_y_continuous(labels = fmt_axis) +
      theme_chapter(by_size(size, 10, 10, 10.7)) +
      theme(axis.line.x = element_blank(), axis.ticks.x = element_blank())
    if (size == "small") return(p + scale_x_continuous(breaks = c(a, z), expand = expansion(add = c(0, 3.4))) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.05))) + coord_cartesian(clip = "off") +
      theme(axis.text.y = element_blank(), panel.grid.major = element_blank(), plot.margin = margin(6, 2, 2, 10)))
    # the chart area ends at the last year and the labels stand in the margin
    # beside it, so the grid lines stop at the areas and never run under a label
    p + scale_x_continuous(breaks = a:z) + scale_y_continuous(breaks = c(0, grid_y), labels = fmt_axis) +
      theme(panel.grid.major = element_blank()) +
      coord_cartesian(xlim = c(a - 0.35, z), ylim = c(0, max(long$hi) * 1.05), expand = FALSE, clip = "off") +
      theme(plot.margin = margin(6, 150, 4, 4))
  }
}

# Articles at institutions that take part in an agreement and at the others in the country,
# side by side on one scale, below each other on a phone. `d`: participation-by-year,
# `run`: the agreements of the page, whose terms are grey areas, `place`: country or region
participation_chart <- function(d, run, from) {
  groups <- c(participating = "Participating institutions", other = paste("Other institutions in", from))
  d <- mutate(d, group = factor(groups[institutions], groups)) |> arrange(group, pub_year)
  yy <- sort(unique(d$pub_year)); a <- min(yy); z <- max(yy); top <- max(d$articles)
  d$tooltip <- type_tip(paste(d$group, vapply(d$pub_year, year_name, ""), sep = ", "),
    select(d, open = hybrid_open, full_oa = fully_open, closed = subscription), stack_order)
  b <- d |> select(group, pub_year, open = hybrid_open, full_oa = fully_open, closed = subscription) |>
    pivot_longer(c(open, full_oa, closed), names_to = "part", values_to = "n") |>
    mutate(.by = c(group, pub_year), hi = cumsum(n), lo = hi - n)
  # the terms stand behind the participating institutions only
  area <- run |> transmute(group = factor(groups[["participating"]], groups),
    from = pmax(on_axis(start_date), a - 0.5) + 0.02, to = pmin(on_axis(end_date) - 0.02, z + 0.46),
    label = term_labels(agreement_id)) |> filter(to > from)
  grid_y <- scales::breaks_extended(4)(c(0, top)); grid_y <- grid_y[grid_y > 0 & grid_y <= top]
  one <- n_distinct(d$group) == 1
  function(size = "wide") {
    fs <- by_size(size, 3, 2.9)
    ggplot(b) +
      geom_rect(data = area, aes(xmin = from, xmax = to), ymin = 0, ymax = top * 1.3, fill = "#F3F3F3") +
      geom_term(area, aes(xmin = from, xmax = to, label = label), y = top * 1.28, size = fs, colour = ink, family = plot_font) +
      annotate("segment", x = a - 0.5, xend = z + 0.36, y = grid_y, yend = grid_y, colour = goe_grid, linewidth = 0.35) +
      geom_rect(data = filter(b, n > 0), aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = lo,
        ymax = hi, fill = part), colour = "white", linewidth = 0.2) +
      annotate("segment", x = a - 0.5, xend = z + 0.36, y = 0, yend = 0, colour = ink, linewidth = 0.5) +
      geom_text(data = d, aes(pub_year, articles, label = pct(share_open)), vjust = -0.5, fontface = "bold",
        size = fs, colour = ink, family = plot_font) +
      geom_rect_interactive(data = d, aes(xmin = pub_year - 0.48, xmax = pub_year + 0.48, ymin = 0,
        ymax = articles, tooltip = tooltip, data_id = paste(group, pub_year)), fill = "transparent") +
      facet_wrap(~group, nrow = by_size(size, 1, if (one) 1 else 2), drop = TRUE, axes = "all_x") +
      scale_fill_manual(values = type_col) +
      scale_x_continuous(breaks = yy, labels = year_axis, expand = expansion(add = 0.05)) +
      scale_y_continuous(breaks = c(0, grid_y), labels = fmt_axis, limits = c(0, top * 1.3), expand = expansion(0)) +
      theme_chapter(10) +
      theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank(),
        panel.spacing.x = unit(22, "pt"), panel.spacing.y = unit(16, "pt"),
        strip.text = element_text(size = rel(1), margin = margin(b = 6)))
  }
}

# Articles by publisher and publication model, the largest first. `d`: as_parts()
# with name
# `rest`: add up all others in one more bar at the end
# `link`: a bar leads to the page of its publisher, also on a phone
publisher_chart <- function(d, n_wide = 15, rest = FALSE, link = FALSE) {
  d <- arrange(d, desc(total))
  if (rest) {
    others <- slice(d, -seq_len(n_wide))
    d <- bind_rows(head(d, n_wide), others |> summarise(name = sprintf("Other publishers (%d)", n()),
      across(c(total, open, full_oa, closed, oa), sum)))
    n_wide <- n_wide + 1
  }
  d$tooltip <- type_tip(d$name, d)
  d$page <- publisher_href(d$name)
  function(size = "wide") {
    small <- size == "small"
    leads <- link & !is.na(d$page)
    d <- mutate(d, leads = leads, tooltip = if_else(leads, paste0(tooltip, hint("Click to open the publisher page")), tooltip))
    e <- head(d, if (small) 5 else n_wide) |> mutate(y = n() + 1 - row_number())
    fs <- by_size(size, 3, 2.9, 3.2)
    b <- e |> select(y, open, full_oa, closed) |> pivot_longer(-y, names_to = "part", values_to = "n") |>
      arrange(y, match(part, c("open", "full_oa", "closed"))) |> mutate(.by = y, hi = cumsum(n), lo = hi - n)
    half <- if (small) c(-0.4, -0.04) else c(-0.34, 0.34)
    p <- ggplot(b) +
      geom_rect(aes(xmin = lo, xmax = hi, ymin = y + half[1], ymax = y + half[2], fill = part)) +
      geom_rect_interactive(data = filter(e, !leads), aes(xmin = 0, xmax = max(e$total), ymin = y - 0.48, ymax = y + 0.48,
        tooltip = tooltip, data_id = name), fill = "transparent") +
      geom_rect_interactive(data = filter(e, leads), aes(xmin = 0, xmax = max(e$total), ymin = y - 0.48, ymax = y + 0.48,
        tooltip = tooltip, data_id = name, onclick = sprintf("location.href=`%s`", page)), fill = "transparent") +
      geom_text(data = e, aes(total, y + mean(half),
        label = paste0(pct(oa / total), if_else(y == max(y), " OA", ""))), hjust = -0.1, size = fs,
          fontface = "bold", colour = ink, family = plot_font) +
      scale_fill_manual(values = type_col) + theme_chapter(by_size(size, 10, 10, 10.7)) +
      theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
    if (small) return(p + geom_text(data = e, aes(0, y + 0.02, label = name), hjust = 0, vjust = 0, size = fs,
      colour = ink, family = plot_font) +
      scale_x_continuous(breaks = NULL, expand = expansion(mult = c(0, 0.33))) +
      scale_y_continuous(breaks = NULL, expand = expansion(add = c(0.05, 0.1))) + theme(plot.margin = margin(2, 2, 2, 2)))
    p + scale_x_continuous(labels = fmt_axis, breaks = scales::breaks_extended(by_size(size, 5, 3)),
      expand = expansion(mult = c(0, by_size(size, 0.08, 0.2)))) +
        scale_y_continuous(breaks = e$y, labels = e$name, expand = expansion(add = 0.1)) +
      theme(axis.text.y = element_text(colour = ink, hjust = 0))
  }
}
