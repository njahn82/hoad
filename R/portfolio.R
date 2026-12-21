# Portfolio views shared by consortium.qmd and agreement.qmd: the journals an
# agreement covers, first-author countries in these journals, and the home
# country's articles. Needs src, years, y0, y1, home, min_articles and the
# helpers (R/helpers.R) and scope (R/scope.R) loaded.

country_name <- function(x) {
  coalesce(countrycode::countrycode(x, "iso2c", "country.name", warn = FALSE), x)
}

# Journal-years of a set of agreements: each covered journal in the years the
# agreement ran (`period = TRUE`), or in all years (`period = FALSE`)
covered_journals <- function(agr, period = TRUE) {
  aj <- jn_tbl(src, "agreement_journals") |>
    filter(agreement_id %in% !!agr$agreement_id) |>
    distinct(agreement_id, issn_l) |>
    collect() |>
    inner_join(select(agr, agreement_id, publisher, from, to), by = "agreement_id")
  if (!period) aj <- mutate(aj, from = min(years), to = max(years))
  aj |>
    mutate(from = pmax(from, min(years)), to = pmin(to, max(years))) |>
    filter(from <= to) |>
    mutate(n_years = to - from + 1L) |>
    uncount(n_years, .id = "k") |>
    transmute(agreement_id, issn_l, publisher, pub_year = from + k - 1L)
}

# A journal can be listed in the agreements of two publishers in the same year,
# typically when it moved from one to the other. To count it once (in totals
# and in views per publisher), keep it in each year under the publisher with
# most of its articles that year. Needed where agreements of several
# publishers are combined, as on the consortium page.
one_publisher <- function(covered) {
  multi <- covered |>
    distinct(issn_l, pub_year, publisher) |>
    filter(.by = c(issn_l, pub_year), n() > 1)
  if (nrow(multi) == 0) return(covered)
  actual <- jn_oa(src, by = c("pub_year", "issn_l", "publisher")) |>
    filter(issn_l %in% !!unique(multi$issn_l), pub_year %in% !!years) |>
    collect() |>
    summarise(.by = c(issn_l, pub_year, publisher), articles = sum(articles))
  keep <- multi |>
    left_join(actual, by = c("issn_l", "pub_year", "publisher")) |>
    arrange(issn_l, pub_year, desc(coalesce(articles, 0)), publisher) |>
    distinct(issn_l, pub_year, .keep_all = TRUE) |>
    select(issn_l, pub_year, keep = publisher)
  covered |>
    left_join(keep, by = c("issn_l", "pub_year")) |>
    mutate(publisher = coalesce(keep, publisher), .keep = "unused")
}

# Articles by first-author country, journal, year and journal type in the
# covered journal-years (full counting, as the country tables count)
portfolio_countries <- function(covered) {
  jn_oa(src, by = c("pub_year", "issn_l", "country_code", "oa_model")) |>
    filter(pub_year %in% years, !is.na(country_code)) |>
    inner_join(distinct(covered, issn_l, pub_year, portfolio_publisher = publisher),
               by = c("issn_l", "pub_year"))
}

# Per year: all articles, open access, fully open, hybrid open and hybrid closed
year_parts <- function(d) {
  d |>
    summarise(.by = pub_year,
              full_oa = sum(articles[oa_model == "full_oa"]),
              hybrid  = sum(articles_oa[oa_model == "hybrid"]),
              closed  = sum(articles[oa_model == "hybrid"]) - sum(articles_oa[oa_model == "hybrid"]),
              total   = sum(articles), oa = sum(articles_oa)) |>
    complete(pub_year = years, fill = list(full_oa = 0, hybrid = 0, closed = 0, total = 0, oa = 0)) |>
    arrange(pub_year)
}

# Columns per year: hybrid closed, hybrid open, fully open, with the open access
# share on top; `shade` marks years (e.g. the agreement period)
plot_years <- function(by_year, shade = NULL) {
  dev <- by_year |>
    transmute(pub_year, full_oa, hybrid, closed) |>
    pivot_longer(-pub_year, names_to = "part", values_to = "n") |>
    mutate(part = factor(part, c("closed", "hybrid", "full_oa")))
  tips <- by_year |>
    mutate(tooltip = tip(pub_year,
      tip_row("Fully open journals", comma(full_oa)),
      tip_row("Hybrid, open", comma(hybrid)),
      tip_row("Hybrid, closed", comma(closed)),
      tip_row("Open access", pct(oa / pmax(total, 1)), class = "total")))
  p <- ggplot(dev, aes(pub_year, n))
  if (length(shade)) {
    p <- p + annotate("rect", xmin = min(shade) - 0.45, xmax = max(shade) + 0.45, ymin = -Inf, ymax = Inf,
                      fill = "#F2F2F2") +
      annotate("text", x = min(shade) - 0.4, y = Inf, label = "agreement period", hjust = 0, vjust = 1.5,
               size = 3.2, colour = muted, family = plot_font)
  }
  p +
    geom_col(aes(fill = part), width = 0.62) +
    geom_col_interactive(data = tips, aes(pub_year, total, tooltip = tooltip, data_id = pub_year),
                         fill = "transparent", width = 0.62) +
    geom_text(data = filter(by_year, total > 0), aes(pub_year, total, label = pct(oa / total)),
              vjust = -0.5, size = 3.3, fontface = "bold", colour = ink, family = plot_font) +
    scale_fill_manual(values = pal) +
    scale_x_continuous(breaks = years) +
    scale_y_continuous(labels = fmt_axis, expand = expansion(mult = c(0, 0.12))) +
    theme_chapter(11) +
    theme(panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = track),
          axis.title = element_blank())
}

# Countries with their own agreement with these publishers, per year
agreement_countries <- function(publishers) {
  jn_tbl(src, "agreements") |>
    collect() |>
    filter(publisher %in% publishers, !is.na(country)) |>
    mutate(from = as.integer(format(start_date, "%Y")), to = as.integer(format(end_date, "%Y")),
           n_years = to - from + 1L) |>
    uncount(n_years, .id = "k") |>
    transmute(country_code = country, publisher, pub_year = from + k - 1L) |>
    distinct()
}

# One row per country in year `yr`: articles, share of the portfolio, open
# access, open access in hybrid journals, own agreement; plus the yearly series
country_summary <- function(d, publishers, yr = y1) {
  yearly <- d |>
    # hybrid first: `articles` is replaced by its sum further down
    summarise(.by = c(country_code, pub_year),
              hyb = sum(articles[oa_model == "hybrid"]), hyb_oa = sum(articles_oa[oa_model == "hybrid"]),
              full = sum(articles[oa_model == "full_oa"]),
              articles = sum(articles), oa = sum(articles_oa)) |>
    complete(country_code, pub_year = years, fill = list(hyb = 0, hyb_oa = 0, full = 0, articles = 0, oa = 0)) |>
    arrange(country_code, pub_year)
  all_yr <- sum(yearly$articles[yearly$pub_year == yr])
  own <- agreement_countries(publishers) |>
    filter(pub_year == yr) |>
    summarise(.by = country_code, agreement_with = paste(sort(unique(publisher)), collapse = ", "))
  rows <- yearly |>
    filter(pub_year == yr, articles >= min_articles) |>
    transmute(country_code, articles, share = articles / all_yr,
              oa = oa / articles, hybrid_oa = if_else(hyb > 0, hyb_oa / hyb, NA_real_)) |>
    left_join(own, by = "country_code") |>
    mutate(country = country_name(country_code),
           agreement = if_else(is.na(agreement_with), "No", "Yes"),
           home = country_code %in% home)
  list(yearly = yearly, rows = rows)
}

# Dot strip: open access share in hybrid journals per country, sized by
# articles; the home country blue and labelled, countries with their own
# agreement dark, others grey
plot_country_strip <- function(rows) {
  rows <- filter(rows, !is.na(hybrid_oa)) |>
    mutate(group = case_when(home ~ "home", agreement == "Yes" ~ "agreement", TRUE ~ "none"),
           tooltip = tip(country,
             tip_row("Articles", comma(articles)),
             tip_row("Open access in hybrid journals", pct(hybrid_oa)),
             tip_row("Own agreement", coalesce(agreement_with, "none"), class = "total")))
  med <- median(rows$hybrid_oa)
  ggplot(rows, aes(hybrid_oa, 0)) +
    annotate("segment", x = 0, xend = 1, y = 0, yend = 0, colour = track, linewidth = 0.6) +
    geom_segment(aes(x = med, xend = med, y = -0.5, yend = 0.5), colour = ref_col, linewidth = 0.8) +
    annotate("text", x = med, y = 0.62, label = paste("median", pct(med)), vjust = 0,
             size = 3.4, colour = ref_col, family = plot_font) +
    geom_point_interactive(
      data = arrange(rows, desc(articles)),
      aes(size = articles, fill = group, tooltip = tooltip, data_id = country_code),
      shape = 21, colour = "white", stroke = 0.3, alpha = 0.85) +
    geom_text(data = filter(rows, home), aes(label = country), y = -0.62, vjust = 1,
              size = 3.6, fontface = "bold", colour = ink, family = plot_font) +
    scale_fill_manual(values = c(home = pal[["hybrid"]], agreement = "#3a3a3a", none = "#BDBDBD"),
                      guide = "none") +
    scale_size(range = c(1.2, 11), guide = "none") +
    scale_x_continuous(labels = scales::label_percent(), breaks = c(0, 0.25, 0.5, 0.75, 1),
                       limits = c(0, 1), expand = expansion(add = 0.02)) +
    scale_y_continuous(limits = c(-1, 1)) +
    theme_chapter(11) +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), axis.line.y = element_blank(),
          panel.grid.major = element_blank(), axis.title = element_blank())
}

# Strip and table of the countries in a portfolio; pass `cs` if the page has
# already computed country_summary() for the same data
country_view <- function(d, publishers, yr = y1, tips = TRUE, cs = country_summary(d, publishers, yr)) {
  by_cc <- split(cs$yearly, cs$yearly$country_code)
  rows <- cs$rows
  # Tiny chart: articles per year as closed, hybrid open and fully open, each
  # row on its own scale (same form as the tables on the overview page)
  rows$trend <- vapply(seq_len(nrow(rows)), function(i) {
    d <- by_cc[[rows$country_code[i]]] |>
      transmute(pub_year, total = articles, oa, full_oa = full, hybrid = hyb_oa, closed = hyb - hyb_oa)
    spark_mix(d, rows$country[i], w = 120, tips = tips)
  }, character(1))
  pct0 <- reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US")
  tagList(
    div(class = "oa-wide-fig", chapter_girafe(plot_country_strip(rows), w = 9, h = 1.9, hover = hover_dot)),
    oa_reactable(
      select(rows, country, articles, share, oa, hybrid_oa, agreement, trend, home),
      columns = list(
        country   = reactable::colDef(name = "Country", minWidth = 180),
        articles  = reactable::colDef(name = "Articles", align = "right", width = 100, searchable = FALSE,
                                      format = reactable::colFormat(separators = TRUE, locales = "en-US")),
        share     = reactable::colDef(name = "Share", align = "right", width = 80, searchable = FALSE, format = pct0),
        oa        = reactable::colDef(name = "Open access", align = "right", width = 110, searchable = FALSE, format = pct0),
        hybrid_oa = reactable::colDef(name = "OA in hybrid", align = "right", width = 115, searchable = FALSE,
                                      format = pct0, style = list(fontWeight = 700)),
        agreement = reactable::colDef(name = "Own agreement", width = 125, searchable = FALSE),
        trend     = reactable::colDef(name = paste(y0, "to", y1), html = TRUE, vAlign = "center",
                                      sortable = FALSE, searchable = FALSE, minWidth = 135),
        home      = reactable::colDef(show = FALSE)
      ),
      sort = "articles", searchable = TRUE,
      rowStyle = reactable::JS("function(rowInfo) { return rowInfo.values.home ? {background: '#EEF5F9', fontWeight: 600} : {} }"),
      showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
      language = reactable::reactableLang(searchPlaceholder = "Search countries", pageSizeOptions = "Show {rows}")
    )
  )
}

country_key <- function() {
  key_note(Closed = pal[["closed"]], `Hybrid open` = pal[["hybrid"]], `Fully open` = pal[["full_oa"]],
           note = sprintf("Table bars: articles per year, %d to %d, scaled per row. Hover over a dot or year for the numbers.", y0, y1))
}

stat <- function(value, label) {
  div(class = "oa-stat", div(class = "oa-stat-value", value), div(class = "oa-stat-label", label))
}

site_header <- HTML('<header class="oa-site-header"><div class="oa-site-header-inner">
  <span class="oa-wordmark">HOAD</span><span class="oa-site-name">Hybrid Open Access Dashboard</span>
  <nav class="oa-nav"><a href="overveiw.html">Overview</a><a href="journals.html">Journals</a><a href="agreements.html" aria-current="page">Agreements</a></nav>
</div></header>')

# ---- Licences and metadata of the home country's articles -------------------

licence_part <- function(x) case_when(
  x == "CC BY" ~ "cc_by", x == "CC BY-NC-ND" ~ "nc_nd", TRUE ~ "other_cc"
)
licence_labels <- c(cc_by = "CC BY", other_cc = "Other CC licence", nc_nd = "CC BY-NC-ND")

# CC-licensed articles per year and licence group in the covered journal-years,
# for first authors from `cc` (NULL: all articles)
licence_years <- function(covered, cc = NULL) {
  jn_licenses(src, by = c("pub_year", "issn_l"), country = cc) |>
    filter(pub_year %in% years, !is.na(cc_license)) |>
    inner_join(distinct(covered, issn_l, pub_year, publisher), by = c("issn_l", "pub_year")) |>
    mutate(part = licence_part(cc_license)) |>
    summarise(.by = c(pub_year, publisher, part), n = sum(articles))
}
licence_mix <- function(lic) {
  lic |>
    summarise(.by = c(pub_year, part), n = sum(n)) |>
    complete(pub_year = years, part = names(licence_labels), fill = list(n = 0)) |>
    mutate(.by = pub_year, share = n / max(sum(n), 1)) |>
    # ggplot stacks the first level on top: CC BY at the bottom
    mutate(part = factor(part, c("nc_nd", "other_cc", "cc_by"))) |>
    arrange(pub_year, desc(part)) |>
    mutate(.by = pub_year, upper = cumsum(share), lower = upper - share, mid = (lower + upper) / 2)
}

metadata_items <- c(cc_license = "CC licence", affiliation = "Affiliation", orcid = "ORCID iD",
                    funder = "Funder", abstract = "Abstract")

# Metadata in Crossref per covered journal in year `yr`, first authors from `cc`
metadata_journals <- function(covered, cc, yr) {
  jn_metadata(src, by = c("pub_year", "issn_l"), country = cc) |>
    filter(pub_year == yr) |>
    inner_join(distinct(covered, issn_l, pub_year, publisher), by = c("issn_l", "pub_year")) |>
    select(issn_l, publisher, base = articles_in_crossref, all_of(paste0("articles_with_", names(metadata_items)))) |>
    pivot_longer(starts_with("articles_with_"), names_to = "item", names_prefix = "articles_with_", values_to = "n")
}

# ---- Small multiples (expandable cards, as on the overview page) -------------

# Articles per year by journal type (stacked areas, as overview panel 1)
panel_articles <- function(by_year, shade = NULL) {
  long <- by_year |>
    transmute(pub_year, full_oa, hybrid, closed) |>
    pivot_longer(-pub_year, names_to = "type", values_to = "n") |>
    mutate(type = factor(type, c("full_oa", "hybrid", "closed"))) |>
    arrange(pub_year, desc(type)) |>
    mutate(.by = pub_year, upper = cumsum(n), lower = upper - n, mid = (lower + upper) / 2)
  tips <- by_year |>
    mutate(tooltip = tip(pub_year,
      tip_row("Fully open", comma(full_oa), pct(full_oa / pmax(total, 1))),
      tip_row("Hybrid, open", comma(hybrid), pct(hybrid / pmax(total, 1))),
      tip_row("Hybrid, closed", comma(closed), pct(closed / pmax(total, 1))),
      tip_row("Total", comma(total), class = "total")),
      ymin = 0, ymax = total)
  labels <- c(full_oa = "Full OA", hybrid = "Hybrid", closed = "Closed")
  function(big = FALSE) {
    p <- ggplot(long, aes(pub_year, n))
    if (length(shade)) {
      p <- p + annotate("rect", xmin = min(shade), xmax = max(shade), ymin = -Inf, ymax = Inf, fill = "#F2F2F2")
    }
    p +
      geom_area(aes(fill = type), colour = "white") +
      hover_years(tips, transmute(long, pub_year, y = upper), big) +
      geom_text(data = filter(long, pub_year == max(years)),
                aes(x = max(years) + 0.15, y = mid, label = labels[as.character(type)]),
                hjust = 0, colour = ink, size = sz(big, 2.9, 4.6), family = plot_font) +
      scale_fill_manual(values = pal) +
      scale_x_continuous(breaks = range(years), expand = c(0, 0)) +
      scale_y_continuous(labels = fmt_axis, expand = expansion(mult = c(0, 0.05))) +
      coord_cartesian(clip = "off") +
      theme_panel(big)
  }
}

# Licence mix of CC-licensed articles per year (100% areas, as overview panel 2)
panel_licences <- function(mix) {
  tips <- mix |>
    summarise(.by = pub_year,
              tooltip = tip(first(pub_year),
                tip_row("CC BY", comma(n[part == "cc_by"]), pct(share[part == "cc_by"])),
                tip_row("Other CC licence", comma(n[part == "other_cc"]), pct(share[part == "other_cc"])),
                tip_row("CC BY-NC-ND", comma(n[part == "nc_nd"]), pct(share[part == "nc_nd"])),
                tip_row("CC-licensed", comma(sum(n)), class = "total"))) |>
    mutate(ymin = 0, ymax = 1)
  short <- c(cc_by = "CC BY", other_cc = "Other", nc_nd = "NC-ND")
  function(big = FALSE) {
    ggplot(mix, aes(pub_year, share)) +
      geom_area(aes(fill = part), colour = "white") +
      hover_years(tips, transmute(mix, pub_year, y = upper), big) +
      # labels only for slices thick enough to hold them
      geom_text(data = filter(mix, pub_year == max(years), share >= 0.07),
                aes(x = max(years) + 0.15, y = mid,
                    label = if (big) paste(short[as.character(part)], pct(share)) else short[as.character(part)]),
                hjust = 0, colour = ink, size = sz(big, 2.7, 4.6), family = plot_font) +
      scale_fill_manual(values = oc_col) +
      scale_x_continuous(breaks = range(years), expand = c(0, 0)) +
      scale_y_continuous(labels = scales::label_percent(), breaks = c(0, 0.5, 1), expand = expansion(0)) +
      coord_cartesian(clip = "off") +
      theme_panel(big)
  }
}

# Open access in hybrid journals per country (dot strip, as overview panel 3)
panel_countries <- function(rows) {
  rows <- filter(rows, !is.na(hybrid_oa)) |>
    mutate(group = case_when(home ~ "home", agreement == "Yes" ~ "agreement", TRUE ~ "none"),
           tooltip = tip(country,
             tip_row("Articles", comma(articles)),
             tip_row("Open access in hybrid journals", pct(hybrid_oa)),
             tip_row("Own agreement", coalesce(agreement_with, "none"), class = "total")))
  med <- median(rows$hybrid_oa)
  function(big = FALSE) {
    ggplot(rows, aes(hybrid_oa, 0)) +
      annotate("segment", x = 0, xend = 1, y = 0, yend = 0, colour = track, linewidth = sz(big, 0.4, 0.7)) +
      annotate("segment", x = med, xend = med, y = -0.55, yend = 0.55, colour = ref_col,
               linewidth = sz(big, 0.6, 1.1)) +
      annotate("text", x = med, y = 0.65, label = paste("median", pct(med)), vjust = 0,
               colour = ref_col, size = sz(big, 2.5, 4.2), family = plot_font) +
      geom_point_interactive(data = arrange(rows, desc(articles)),
                             aes(size = articles, fill = group, tooltip = tooltip, data_id = country_code),
                             shape = 21, colour = "white", stroke = 0.2, alpha = 0.85) +
      # home country labelled above its dot, the scale ends below the line
      geom_text(data = filter(rows, home), aes(label = country), y = 0.32, vjust = 0,
                size = sz(big, 2.6, 4.4), fontface = "bold", colour = pal[["hybrid"]], family = plot_font) +
      annotate("text", x = c(0, 1), y = -0.68, label = c("0%", "100%"), vjust = 1, hjust = c(0, 1),
               size = sz(big, 2.4, 4), colour = muted, family = plot_font) +
      scale_fill_manual(values = c(home = pal[["hybrid"]], agreement = "#3a3a3a", none = "#BDBDBD"), guide = "none") +
      scale_size(range = sz(big, c(0.5, 5), c(1.5, 13)), guide = "none") +
      scale_x_continuous(limits = c(0, 1), expand = expansion(add = 0.02)) +
      scale_y_continuous(limits = c(-1.1, 1)) +
      coord_cartesian(clip = "off") +
      theme_strip(big) +
      theme(axis.text.x = element_blank())
  }
}

# Metadata of the home country's articles (as overview panel 5): one row per
# item, one dot per journal sized by articles, a black line for all articles
panel_metadata <- function(md, titles, min_base = 25) {
  overall <- md |>
    summarise(.by = item, overall = sum(n) / sum(base)) |>
    mutate(row = factor(metadata_items[item], metadata_items))
  dots <- md |>
    filter(base >= min_base) |>
    left_join(titles, by = "issn_l") |>
    mutate(share = n / base, row = factor(metadata_items[item], metadata_items),
           tooltip = tip(coalesce(title, issn_l),
             tip_row(metadata_items[item], pct(share)),
             tip_row("Articles", comma(base), class = "total")))
  function(big = FALSE) {
    ggplot(dots, aes(share, 0)) +
      annotate("segment", x = 0, xend = 1, y = 0, yend = 0, colour = track, linewidth = sz(big, 0.4, 0.7)) +
      # Tooltips only when expanded: with ~1,000 journals they add ~0.7 MB per
      # chart, and the small dots are too tiny to hover
      (if (big) geom_point_interactive(data = arrange(dots, desc(base)),
                                       aes(size = base, tooltip = tooltip, data_id = issn_l),
                                       shape = 16, colour = dot_col, alpha = dot_alpha)
       else geom_point(data = arrange(dots, desc(base)), aes(size = base),
                       shape = 16, colour = dot_col, alpha = dot_alpha)) +
      geom_segment(data = overall, aes(x = overall, xend = overall, y = -0.6, yend = 0.6),
                   colour = ref_col, linewidth = sz(big, 0.6, 1.1)) +
      geom_text(data = if (big) overall else overall[0, ], aes(x = overall, label = paste("all", pct(overall))),
                y = 0.5, hjust = -0.08, vjust = 0, colour = ref_col, size = 4.2, family = plot_font) +
      scale_size(range = sz(big, c(0.4, 3.5), c(1.2, 9)), guide = "none") +
      facet_wrap(~row, ncol = 1) +
      scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), labels = scales::label_percent(),
                         expand = c(0, 0)) +
      scale_y_continuous(limits = c(-0.7, 0.7), expand = c(0, 0)) +
      coord_cartesian(clip = "off") +
      theme_strip(big) +
      theme(strip.text = element_text(face = "plain", size = rel(0.9), hjust = 0), strip.clip = "off")
  }
}

# Licence mix in year `yr`: the home country against all countries, per
# publisher (100% bars, as chapter 2 of the overview)
plot_licence_compare <- function(lic_home, lic_all, yr, home_name) {
  d <- bind_rows(mutate(lic_home, who = home_name), mutate(lic_all, who = "All countries")) |>
    filter(pub_year == yr) |>
    summarise(.by = c(publisher, who, part), n = sum(n)) |>
    mutate(.by = c(publisher, who), share = n / sum(n)) |>
    mutate(part = factor(part, c("cc_by", "other_cc", "nc_nd")), who = factor(who, c("All countries", home_name))) |>
    arrange(publisher, who, part) |>
    mutate(.by = c(publisher, who), xmax = cumsum(share), xmin = xmax - share,
           tooltip = tip(paste(who, publisher, sep = ", "),
                         tip_row(licence_labels[as.character(part)], comma(n), pct(share))))
  ggplot(d) +
    geom_rect_interactive(aes(xmin = xmin, xmax = xmax, ymin = as.integer(who) - 0.32, ymax = as.integer(who) + 0.32,
                              fill = part, tooltip = tooltip, data_id = paste(publisher, who, part)),
                          colour = "white", linewidth = 0.4) +
    geom_text(data = filter(d, share >= 0.08), aes(x = (xmin + xmax) / 2, y = as.integer(who), label = pct(share),
                                                    colour = if_else(part == "cc_by", "white", ink)),
              size = 3.3, fontface = "bold", family = plot_font) +
    facet_wrap(~publisher, ncol = 1) +
    scale_fill_manual(values = oc_col) +
    scale_colour_identity() +
    scale_y_continuous(breaks = 1:2, labels = levels(d$who), expand = expansion(add = 0.45)) +
    scale_x_continuous(expand = c(0, 0), labels = scales::label_percent()) +
    theme_chapter(11) +
    theme(panel.grid.major = element_blank(), axis.ticks.x = element_blank(),
          axis.text.y = element_text(colour = ink), strip.text = element_text(face = "bold", hjust = 0))
}

# ---- Institutions and articles of the agreements -----------------------------

# Articles matched to the participating institutions: the first or the
# corresponding author at an institution of the agreement (by ROR, including
# its sub-units), in the agreement's journals during its period. One row per
# agreement, article, institution and author role.
agreement_matches <- function(agr) {
  jn_tbl(src, "agreement_articles") |>
    filter(agreement_id %in% !!agr$agreement_id, pub_year %in% !!years,
           work_type %in% c("article", "review"), match_type %in% c("direct", "child")) |>
    distinct(agreement_id, ror, doi, author_role, pub_year, issn_l, oa_model, is_oa, cc_license) |>
    collect()
}

# One name per institution (agreements spell them differently; take the latest)
institution_names <- function(agr) {
  jn_tbl(src, "agreement_institutions") |>
    filter(agreement_id %in% !!agr$agreement_id) |>
    collect() |>
    arrange(desc(last_seen)) |>
    distinct(ror, .keep_all = TRUE) |>
    select(ror, inst_name)
}

inst_parts <- function(d, by) {
  d |>
    summarise(.by = all_of(by), articles = n(),
              full_oa = sum(oa_model == "full_oa"),
              hybrid  = sum(oa_model == "hybrid" & is_oa),
              closed  = sum(oa_model == "hybrid" & !is_oa),
              cc = sum(!is.na(cc_license)), cc_by = sum(cc_license %in% "CC BY"))
}
share_or_dash <- function(a, b) if_else(b > 0, pct(a / pmax(b, 1)), "–")

# Tiny chart per row, drawn in the browser from "closed,hybrid,full;..." per
# year (same form as spark_mix(), but the page stores only the numbers)
spark_js <- tags$script(HTML("
window.oaSpark = function(value, name, y0, w) {
  var d = value.split(';').map(function(s){ return s.split(',').map(Number); });
  var h = 30, gap = 4, n = d.length, bw = (w - gap * (n - 1)) / n;
  var max = Math.max.apply(null, d.map(function(r){ return r[0] + r[1] + r[2]; }).concat(1)), k = h / max;
  var esc = function(s){ return String(s).replace(/&/g, '&amp;').replace(/\"/g, '&quot;'); };
  var pc = function(a, b){ return b > 0 ? Math.round(100 * a / b) + '%' : '–'; };
  var cols = d.map(function(r, i){
    var c = r[0], hy = r[1], f = r[2], t = c + hy + f, x = (i * (bw + gap)).toFixed(1);
    var row = function(l, v, cl){ return \"<tr class='\" + (cl || '') + \"'><td>\" + l + \"</td><td class='num'>\" + v + '</td></tr>'; };
    var tip = \"<div class='oa-tip'><b>\" + name + ' ' + (y0 + i) + '</b><table>' + row('Articles', t.toLocaleString('en-US')) +
      row('Closed', pc(c, t)) + row('Hybrid open', pc(hy, t)) + row('Fully open', pc(f, t)) + row('Open access', pc(hy + f, t), 'total') + '</table></div>';
    var bars = t === 0 ? '<rect x=\"' + x + '\" y=\"' + (h - 1) + '\" width=\"' + bw.toFixed(1) + '\" height=\"1\" fill=\"#DADADA\"/>' :
      '<rect x=\"' + x + '\" y=\"0\" width=\"' + bw.toFixed(1) + '\" height=\"' + h + '\" fill=\"transparent\"/>' +
      [[c, '#DADADA'], [hy, '#4B92B7'], [f, '#DCAA5D']].reduce(function(acc, p){
        acc.s += '<rect x=\"' + x + '\" y=\"' + acc.y.toFixed(1) + '\" width=\"' + bw.toFixed(1) + '\" height=\"' + (p[0] * k).toFixed(1) + '\" fill=\"' + p[1] + '\"/>';
        acc.y += p[0] * k; return acc; }, {s: '', y: h - t * k}).s;
    return '<g data-tip=\"' + esc(tip) + '\">' + bars + '</g>';
  });
  return '<svg class=\"oa-spark\" viewBox=\"0 0 ' + w + ' ' + h + '\" width=\"' + w + '\" height=\"' + h + '\" role=\"img\" aria-label=\"Closed, hybrid and fully open by year\">' + cols.join('') + '</svg>';
};"))

# Table of the participating institutions with first-author articles; a row
# expands to the numbers per agreement (`detail = "agreement"`) or per year
institution_view <- function(m, names, agr, detail = c("agreement", "year"), trend_years = years) {
  detail <- match.arg(detail)
  first <- filter(m, author_role == "first")
  # over all agreements, each article counts once per institution
  once <- distinct(first, ror, doi, .keep_all = TRUE)
  rows <- inst_parts(once, "ror")
  trend <- inst_parts(once, c("ror", "pub_year")) |>
    complete(ror, pub_year = trend_years) |>
    mutate(across(c(full_oa, hybrid, closed), ~ coalesce(.x, 0L))) |>
    arrange(ror, pub_year) |>
    summarise(.by = ror, trend = paste(closed, hybrid, full_oa, sep = ",", collapse = ";"))
  dd <- if (detail == "agreement") {
    inst_parts(first, c("ror", "agreement_id")) |>
      inner_join(select(agr, agreement_id, publisher, from, period), by = "agreement_id") |>
      arrange(ror, publisher, from) |>
      mutate(label = paste(publisher, period))
  } else {
    inst_parts(once, c("ror", "pub_year")) |> arrange(ror, pub_year) |> mutate(label = as.character(pub_year))
  }
  details <- dd |>
    summarise(.by = ror, detail = as.character(jsonlite::toJSON(cbind(
      label, comma(articles), share_or_dash(full_oa + hybrid, articles), comma(closed), share_or_dash(cc_by, cc)))))
  tbl <- rows |>
    left_join(names, by = "ror") |>
    left_join(trend, by = "ror") |>
    left_join(details, by = "ror") |>
    transmute(institution = coalesce(inst_name, ror), articles,
              oa = (full_oa + hybrid) / articles, closed,
              cc_by = if_else(cc > 0, cc_by / cc, NA_real_), trend, detail)

  head <- jsonlite::toJSON(c(if (detail == "agreement") "Agreement" else "Year",
                             "Articles", "Open access", "Closed", "CC BY"))
  pct0 <- reactable::colFormat(percent = TRUE, digits = 0, locales = "en-US")
  num0 <- reactable::colFormat(separators = TRUE, locales = "en-US")
  tagList(
    spark_js,
    oa_reactable(
      tbl,
      columns = list(
        institution = reactable::colDef(name = "Institution", minWidth = 260),
        articles = reactable::colDef(name = "Articles", align = "right", width = 95, searchable = FALSE, format = num0),
        oa       = reactable::colDef(name = "Open access", align = "right", width = 110, searchable = FALSE,
                                     format = pct0, style = list(fontWeight = 700)),
        closed   = reactable::colDef(name = "Closed", align = "right", width = 85, searchable = FALSE, format = num0),
        cc_by    = reactable::colDef(name = "CC BY", align = "right", width = 80, searchable = FALSE, format = pct0),
        trend    = reactable::colDef(
          name = paste(min(trend_years), "to", max(trend_years)), html = TRUE, vAlign = "center",
          sortable = FALSE, searchable = FALSE, minWidth = 135,
          cell = reactable::JS(sprintf(
            "function(cell) { return oaSpark(cell.value, (cell.row || {}).institution || '', %d, %d) }",
            min(trend_years), if (length(trend_years) > 3) 120 else 60))),
        detail   = reactable::colDef(show = FALSE)
      ),
      details = reactable::colDef(
        name = "", width = 36, html = TRUE,
        details = reactable::JS(sprintf("function(rowInfo) {
          var d = JSON.parse(rowInfo.values.detail), head = %s;
          var cell = function(x, i) { return '<td' + (i ? ' class=\"num\"' : '') + '>' + (i === 2 ? '<b>' + x + '</b>' : x) + '</td>'; };
          return '<table class=\"oa-drill\"><thead><tr>' + head.map(function(x) { return '<th>' + x + '</th>'; }).join('') +
            '</tr></thead><tbody>' + d.map(function(r) { return '<tr>' + r.map(cell).join('') + '</tr>'; }).join('') + '</tbody></table>';
        }", head))),
      sort = "articles", searchable = TRUE,
      showPageSizeOptions = TRUE, pageSizeOptions = c(10, 25, 100),
      language = reactable::reactableLang(searchPlaceholder = "Search institutions", pageSizeOptions = "Show {rows}")
    )
  )
}

# Article list for the browser: one JSON file per agreement (data/), loaded by
# the Observable table in _article-list.qmd, so the page itself stays small.
# Columns are stored as arrays; journals, institutions and licences as indices.
write_article_list <- function(m, id, titles, names) {
  a <- m |>
    filter(agreement_id == id) |>
    summarise(.by = doi,
              year = first(pub_year), issn_l = first(issn_l), oa_model = first(oa_model),
              is_oa = first(is_oa), cc_license = first(cc_license),
              role = any(author_role == "first") + 2L * any(author_role == "corresponding"),
              rors = list(unique(ror))) |>
    arrange(desc(year), doi)
  jt <- sort(unique(a$issn_l))
  jn <- coalesce(titles$title[match(jt, titles$issn_l)], jt)
  inst <- sort(unique(unlist(a$rors)))
  lic <- sort(unique(na.omit(a$cc_license)))
  out <- list(
    journals = jn, institutions = coalesce(names$inst_name[match(inst, names$ror)], inst), licences = lic,
    doi = a$doi, year = a$year, journal = match(a$issn_l, jt) - 1L,
    inst = vapply(a$rors, function(r) paste(match(r, inst) - 1L, collapse = "|"), character(1)),
    role = a$role,
    access = case_when(a$oa_model == "full_oa" ~ "f", a$is_oa ~ "h", TRUE ~ "c"),
    licence = coalesce(match(a$cc_license, lic) - 1L, -1L)
  )
  dir.create("data", showWarnings = FALSE)
  path <- sprintf("data/articles-%s.json", id)
  jsonlite::write_json(out, path, auto_unbox = FALSE)
  path
}

# Chapter heading for chapters written in Markdown (the article list)
chapter_head <- function(number, kicker, title, intro) {
  tagList(div(class = "oa-kicker", paste0(number, "  ", kicker)), h2(title), p(class = "oa-intro", intro))
}
