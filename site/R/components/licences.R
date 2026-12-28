# Creative Commons licences.

# Licence mix per year as 100% columns. `d`: pub_year, group, cc_by, other_cc,
# nc_nd, none, from licence_rows(). The small chart adds the groups up. `query`: as in split_chart()
# `run`: the agreements of the page; grey areas show their terms
lic_name <- c(cc_by = "CC BY", other_cc = "Other CC licence", nc_nd = "CC BY-NC-ND", none = "No CC licence in Crossref")
lic_parts <- names(lic_name)
# `d`: a table from licences() in indicators.R
licence_rows <- function(d) d |> transmute(pub_year,
  group = factor(journal_type, c("hybrid", "fully open"), c("Hybrid journals", "Fully open journals")),
  cc_by, other_cc = cc_licensed - cc_by - cc_by_nc_nd, nc_nd = cc_by_nc_nd, none = no_licence, cc_licensed, open_access)
# Licences on a diverging scale, the same in every licence chart: CC BY
# salmon red (as in V1), the only strong colour; other CC licences and CC BY-NC-ND in soft greys.
# Panel titles in ink, so CC BY stays the only colour in the chart. Without a licence: dark grey
lic_col <- c(cc_by = "#BF5A48", other_cc = "#E6E6E6", nc_nd = "#BDBDBD", none = "#7A7A7A")
type_text <- c(`Hybrid journals` = ink, `Fully open journals` = ink)
lic_fill <- function(part) unname(lic_col[part])
licence_chart <- function(d, query = NULL, run = NULL) {
  d <- filter(d, pub_year <= y1)
  shape <- function(d) d |> pivot_longer(all_of(lic_parts), names_to = "part", values_to = "n") |>
    mutate(.by = c(pub_year, group), share = n / sum(n), hi = cumsum(share), lo = hi - share)
  a <- min(d$pub_year); z <- max(d$pub_year)
  function(size = "wide") {
    if (size == "small") d <- summarise(d, .by = pub_year, group = "All", across(all_of(lic_parts), sum))
    b <- shape(d) |> mutate(fill = lic_fill(part)); fs <- by_size(size, 3, 2.7, 3.2); last <- filter(b, pub_year == z)
    tips <- b |> summarise(.by = c(pub_year, group), tooltip = tip(paste(first(group), first(pub_year)),
      paste0(rev(tip_row(lic_name[part], comma(n), pct(share), colour = fill)[n > 0 | part != "none"]),
        collapse = ""), tip_row("Open access articles", comma(sum(n)), class = "total")))
    lab <- filter(b, part == "cc_by"); if (size == "small") lab <- filter(lab, pub_year %in% c(a, z),
      share >= 0.12)  # else the share has no room
    half <- by_size(size, 0.36, 0.42, 0.46)  # wide enough for the share
    # grey areas: the terms of the agreements `run`, a little higher than the columns
    area <- if (!is.null(run)) transmute(run, from = pmax(on_axis(start_date), a - 0.5) + 0.02,
      to = pmin(on_axis(end_date) - 0.02, z + 0.5)) |> filter(to > from)
    p <- ggplot(b) +
      (if (!is.null(run)) geom_rect(data = area, aes(xmin = from, xmax = to), ymin = -0.04, ymax = 1.1, fill = "#F3F3F3")) +
      geom_rect(aes(xmin = pub_year - half, xmax = pub_year + half, ymin = lo + 0.004, ymax = hi - 0.004, fill = fill)) +
      geom_text(data = lab, aes(pub_year, hi - 0.03, label = pct(share)), vjust = 1, colour = "white",
        fontface = "bold", size = by_size(size, 3, 2.7, 2.8) * if_else(size == "small" &
          pct(lab$share) == "100%", 0.78, 1), family = plot_font) +
      geom_rect_interactive(data = tips, aes(xmin = pub_year - 0.48, xmax = pub_year + 0.48, ymin = 0,
        ymax = 1, tooltip = tooltip, data_id = paste(group, pub_year)), fill = "transparent") +
      (if (!is.null(query) && size == "wide") geom_rect_interactive(
        data = filter(b, n > 0) |> left_join(tips, by = c("pub_year", "group")) |>
          mutate(tooltip = paste0(tooltip, click_hint),
            go = to_number(paste0(query, "&access=", if_else(group == "Hybrid journals", "hybrid", "fully"),
              "%20open%20access"), recode(part, nc_nd = "cc_by_nc_nd", none = "no_licence"), year = pub_year)),
        aes(xmin = pub_year - 0.36, xmax = pub_year + 0.36, ymin = lo, ymax = hi, tooltip = tooltip,
          data_id = paste(group, pub_year, part), onclick = go), fill = "transparent")) +
      scale_fill_identity() + scale_y_continuous(breaks = NULL,
        expand = if (is.null(run)) expansion(0.01) else expansion(add = c(0.04, 0.1))) +
      coord_cartesian(clip = "off") + theme_chapter(by_size(size, 10, 10, 10.7)) +
      theme(panel.grid.major = element_blank(), axis.line.x = element_blank(), axis.ticks.x = element_blank())
    # labels at the last year, from the top down, each at least `gap` below the one above
    apart <- \(x, gap) { o <- order(-x); y <- x[o]; for (i in seq_along(y)[-1]) y[i] <- min(y[i], y[i - 1] - gap); x[o] <- y; x }
    last <- last |> mutate(.by = group, at = apart((lo + hi) / 2, by_size(size, 0.055, 0.055, 0.09)))
    # articles without a licence have a label if they were ever more than a thin line
    if (size == "small") return(p +
      geom_text(data = filter(last, part != "none" | max(b$share[b$part == "none"]) > 0.05),
        aes(z + 0.65, at, label = c(cc_by = "CC BY", other_cc = "Other", nc_nd = "NC-ND",
          none = "No licence")[part]), hjust = 0, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = c(a, z), expand = expansion(add = c(0.1, 2.75))) + theme(plot.margin = margin(2, 2, 2, 2)))
    # panel titles in the colour of the journal type
    p <- p + facet_wrap(~group, nrow = by_size(size, 1, 2)) +
      theme(strip.text = element_blank(), panel.spacing.x = unit(26, "pt")) +
      geom_text(data = distinct(b, group), aes(a - 0.4, 1.035, label = group, colour = group), hjust = 0,
        vjust = 0, fontface = "bold", size = fs, family = plot_font) +
      scale_colour_manual(values = type_text, guide = "none")
    if (size == "narrow") return(p + scale_x_continuous(breaks = unique(d$pub_year)))
    p + geom_text(data = filter(last, as.integer(group) == max(as.integer(group)), part != "none" | n > 0),
      aes(z + 0.5, at, label = lic_name[part]), hjust = 0, size = fs, colour = ink, family = plot_font) +
      scale_x_continuous(breaks = unique(d$pub_year)) + theme(plot.margin = margin(6, 150, 4, 4))
  }
}

# Licences per year by journal type, for all publishers or the one the reader
# picks; drawn in the browser by assets/licences.js. `query`: the numbers in the data
# viewer, from viewer(). `all`: licences-by-year, `pubs`: licences-by-publisher.
# Without `pubs`, as on the page of an agreement, there is no field to pick one.
# `by`: "country" on a publisher page, where the reader picks a country
# `none`: said in place of the columns for fully open journals, if an agreement has none
licence_block <- function(query, all, pubs = NULL, n_pub = 1, by = "publisher", none = NULL) {
  if (by == "country") pubs <- mutate(select(pubs, -publisher), publisher = country)
  if (!is.null(pubs)) pubs <- filter(pubs, .by = publisher, sum(open_access) > 0)
  four <- \(d) lapply(split(d, d$pub_year), \(r) unname(colSums(licence_rows(r)[lic_parts])))
  per <- \(d) list(hybrid = four(filter(d, journal_type == "hybrid")), full = four(filter(d, journal_type == "fully open")))
  data <- compact(list(years = sort(unique(all$pub_year)), n = n_pub, by = by, link = viewer_url(query),
    col = as.list(lic_col), lab = as.list(lic_name),
    none = none, all = per(all), pubs = if (!is.null(pubs)) lapply(split(pubs, pubs$publisher), per)))
  panel <- \(id, name) tags$figure(class = "oa-fig", tags$figcaption(name),
    div(id = id, class = "oa-lic-plot", role = "img", `aria-label` = paste("CC BY share per year in", tolower(name))))
  tagList(
    div(class = "oa-lic-head",
      if (!is.null(pubs)) div(class = "oa-from", tags$label(`for` = "lic-pub", str_to_title(by)),
        # type to find a publisher or country; empty means all
        tags$input(id = "lic-pub", type = "search", list = "lic-pubs", autocomplete = "off", spellcheck = "false",
          placeholder = if (by == "country") "All countries" else sprintf("All %d publishers", n_pub)),
        tags$datalist(id = "lic-pubs", lapply(sort(names(data$pubs)), \(x) tags$option(value = x)))),
      # one legend for both panels
      div(class = "oa-lic-legend", lapply(lic_parts,
        \(k) span(tags$i(style = sprintf("background:%s", lic_col[[k]])), lic_name[[k]])))),
    div(class = "oa-lic", panel("lic-hybrid", "Hybrid journals"), panel("lic-full", "Fully open journals")),
    tags$script(type = "application/json", id = "lic-data",
      HTML(gsub("</", "<\\/", jsonlite::toJSON(data, auto_unbox = TRUE), fixed = TRUE))),
    tags$script(src = asset("licences.js"), defer = NA))
}

# Chapter 4, part 1: licence metadata gaps, laid out as in hoaddash. One table: each
# publisher with its open access share in hybrid journals by Crossref and by OpenAlex, and the
# difference, for a year. Drawn by gap.js. `d`: licences-crossref-openalex
gap_block <- function(d) {
  rows <- d |> mutate(v = paste(articles, open_crossref, open_openalex, sep = ",")) |>
    complete(publisher, pub_year = years, fill = list(v = "")) |>
    arrange(publisher, pub_year) |> summarise(.by = publisher, v = paste(v, collapse = ";")) |> deframe() |> as.list()
  field <- function(id, label, control) div(class = "oa-jf", tags$label(`for` = id, label), control)
  num <- \(w, k, title) tags$th(class = "num", style = sprintf("width:%s", w),
    tags$button(type = "button", `data-sort` = k, title))
  tagList(
    div(class = "oa-jfs oa-gap-fields",
      field("gap-search", "Publisher", tags$input(id = "gap-search", type = "search",
        placeholder = "All publishers", autocomplete = "off", spellcheck = "false")),
      field("gap-year", "Publication year", tags$select(id = "gap-year", year_options(years)))),
    div(class = "oa-chg-scroll oa-gaps", tags$table(class = "oa-chg-table", `aria-label` = "Licence metadata gaps",
      tags$thead(tags$tr(tags$th("Publisher"), num("24%", "cr", "Crossref, % OA"),
        num("24%", "ox", "OpenAlex, % OA"), num("24%", "d", "Difference"))),
      tags$tbody(id = "gap-rows"))),
    json_data("gap-data", list(years = years, pages = own_pages("publisher"),
      col = list(cr = md_col, ox = "#A6A6A6"), pubs = rows)),
    tags$script(src = asset("gap.js"), defer = NA))
}
