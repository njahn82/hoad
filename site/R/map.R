# World map for the overview, one pie per country: hybrid open access, fully open access, subscription. The area of a pie stands
# for the number of articles. Needs sf, maps, countrycode, and components.R.
#
# Land is drawn without national borders, so the map takes no side in border
# questions. Pies start at the middle of a country's largest land area and are
# pushed apart until they no longer overlap, so positions are approximate.

map_crs <- "+proj=eqearth +lon_0=11"

# Position per country code, in 1000 km. maps has no polygon for a few places.
country_places <- function(codes) {
  w <- maps::map("world", plot = FALSE, fill = TRUE)
  p <- suppressWarnings(sf::st_as_sf(w, group = FALSE)) |> sf::st_make_valid()
  p$iso <- suppressWarnings(countrycode::countrycode(sub(":.*", "", p$ID), "country.name", "iso2c", custom_match = c(Kosovo = "XK")))
  p <- p[!is.na(p$iso) & p$iso %in% codes, ]
  p$area <- as.numeric(sf::st_area(p))
  p <- p |> group_by(iso) |> slice_max(area, n = 1, with_ties = FALSE) |> ungroup()
  xy <- sf::st_coordinates(suppressWarnings(sf::st_centroid(sf::st_transform(sf::st_geometry(p), map_crs))))
  # Malaysia: the peninsula, not Borneo
  by_hand <- tibble(iso = c("HK", "MO", "MY"), lon = c(114.2, 113.5, 102.2), lat = c(22.3, 22.2, 3.8)) |> filter(iso %in% codes)
  xy <- xy[!p$iso %in% by_hand$iso, ]; p <- p[!p$iso %in% by_hand$iso, ]
  extra <- sf::st_as_sf(by_hand, coords = c("lon", "lat"), crs = 4326) |> sf::st_transform(map_crs) |> sf::st_coordinates()
  d <- bind_rows(tibble(country_code = p$iso, x0 = xy[, 1] / 1e6, y0 = xy[, 2] / 1e6),
                 tibble(country_code = by_hand$iso, x0 = extra[, 1] / 1e6, y0 = extra[, 2] / 1e6))
  gone <- setdiff(codes, d$country_code)
  if (length(gone)) stop("No position for: ", paste(gone, collapse = ", "))
  d
}

land_shape <- function() {
  old <- sf::sf_use_s2(FALSE); on.exit(sf::sf_use_s2(old))
  suppressMessages(suppressWarnings(
    maps::map("world", plot = FALSE, fill = TRUE) |> sf::st_as_sf() |> filter(ID != "Antarctica") |>
      sf::st_make_valid() |> sf::st_wrap_dateline() |> sf::st_break_antimeridian(lon_0 = 11) |> sf::st_make_valid() |>
      sf::st_union() |> sf::st_transform(map_crs) |> sf::st_simplify(dTolerance = 30000)))
}
# in 1000 km, as the pies
land_1000km <- function() {
  xy <- sf::st_coordinates(sf::st_cast(land_shape(), "MULTIPOLYGON"))
  # without islands too small to see
  tibble(x = round(xy[, "X"] / 1e6, 2), y = round(xy[, "Y"] / 1e6, 2), ring = xy[, "L1"], part = xy[, "L2"]) |>
    filter(.by = c(part, ring), diff(range(x)) > 0.15 | diff(range(y)) > 0.15)
}

# Push overlapping pies apart, large ones move least; a weak pull leads back home
spread_out <- function(d, gap = 0.03, steps = 600) {
  x <- d$x0; y <- d$y0; r <- d$r + gap / 2; m <- d$r^2
  for (s in seq_len(steps)) {
    pull <- if (s < steps * 0.7) 0.02 else 0
    x <- x + (d$x0 - x) * pull; y <- y + (d$y0 - y) * pull
    dx <- outer(x, x, "-"); dy <- outer(y, y, "-"); dist <- sqrt(dx^2 + dy^2); diag(dist) <- Inf
    dist[dist < 1e-6] <- 1e-6
    over <- outer(r, r, "+") - dist; over[over < 0] <- 0
    share <- outer(m, m, \(a, b) b / (a + b))
    x <- x + rowSums(dx / dist * over * share) * 0.5; y <- y + rowSums(dy / dist * over * share) * 0.5
  }
  d$x <- x; d$y <- y; d
}

# Names in the large map, placed by hand: Europe is too crowded for a rule.
# Set for the release of 2026-11-18; look at them again after a data update.
map_labels <- tribble(~country_code, ~side, ~dx,
  "CN", "below", 0, "US", "below", 0, "IN", "below", 0, "CA", "below", 0, "AU", "below", 0, "KR", "below", 0, "JP", "right", 0,
  "GB", "left", 0, "FR", "left", 0, "ES", "below", 0, "IT", "below", 0.2, "DE", "far", 0, "TR", "above", 0, "IR", "below", 0,
  "BR", "below", 0, "ZA", "below", 0)

# On a publisher page: UK further left, clear of Ireland, and Russia if it is large there
publisher_labels <- function(large) map_labels |> mutate(dx = if_else(country_code == "GB", -0.4, dx)) |>
  bind_rows(filter(tibble(country_code = "RU", side = "below", dx = 0), country_code %in% large))

# `d`: chart-countries as_parts() with name, go (where a click leads), tooltip
# (large map) and tooltip_small. The tooltip hangs on one clear circle per
# country and not on its wedges, which keeps the page small. `r_max`: radius of the
# largest pie, `r_min`: of the smallest, both in 1000 km
map_chart <- function(d, labels = map_labels, r_max = c(wide = 1.45, small = 2.1), r_min = c(wide = 0.06, small = 0.09)) {
  land <- land_1000km(); home <- country_places(d$country_code)
  laid <- lapply(names(r_max) |> setNames(names(r_max)), \(s) d |> left_join(home, by = "country_code") |>
    mutate(r = pmax(r_max[[s]] * sqrt(total / max(total)), r_min[[s]])) |> spread_out(gap = if (s == "small") 0.02 else 0.04))
  # clockwise from the top: hybrid, fully open, subscription
  wedges <- function(e) e |> select(country_code, x, y, r, open, full_oa, closed) |>
    pivot_longer(c(open, full_oa, closed), names_to = "part", values_to = "n") |>
    mutate(.by = country_code, to = cumsum(n) / sum(n), from = to - n / sum(n)) |> filter(n > 0) |>
    mutate(id = paste(country_code, part), pts = pmap(list(x, y, r, from, to), \(x, y, r, from, to) {
      a <- 2 * pi * seq(from, to, length.out = max(3, ceiling((to - from) * if (r > 0.3) 60 else 24)))
      tibble(px = c(x, x + r * sin(a)), py = c(y, y + r * cos(a))) })) |>
    select(id, part, pts) |> unnest(pts)
  a <- 2 * pi * (0:23) / 24
  # at least a small target, so that small countries can be hit
  circles <- function(e) e |> mutate(target = pmax(r, 0.1), pts = map2(x, y, \(x, y) tibble(cx = x, cy = y, a = a))) |>
    select(country_code, tooltip, tooltip_small, go, target, pts) |> unnest(pts) |> mutate(px = cx + target * sin(a), py = cy + target * cos(a))
  function(size = "wide") {
    small <- size == "small"; e <- laid[[if (small) "small" else "wide"]]; b <- wedges(e)
    p <- ggplot() +
      geom_polygon(data = land, aes(x, y, group = paste(part, ring), subgroup = ring), fill = "#F1F1F1") +
      (if (!small) geom_segment(data = filter(e, country_code == "DE"), aes(x = x, y = y, xend = x + 2.1, yend = y - 0.04), colour = "#9A9A9A", linewidth = 0.3)) +
      geom_polygon(data = circles(mutate(e, r = r + if (small) 0.05 else 0.03)), aes(px, py, group = country_code), fill = "white") +
      geom_polygon(data = b, aes(px, py, group = id, fill = part)) +
      (if (small) geom_polygon_interactive(data = circles(e), aes(px, py, group = country_code, tooltip = tooltip_small, data_id = country_code), fill = "transparent")
       else geom_polygon_interactive(data = circles(e), aes(px, py, group = country_code, tooltip = paste0(tooltip, if_else(country_code %in% country_pages$country_code, sub("Click for the numbers", "Click for the country page", click_hint, fixed = TRUE), click_hint)), data_id = country_code, onclick = go), fill = "transparent")) +
      scale_fill_manual(values = type_col, guide = "none") +
      coord_equal(xlim = if (small) c(-12.6, 15) else c(-13.4, 16), ylim = if (small) c(-6, 8.2) else c(-5.9, 8.2), expand = FALSE, clip = "off") +
      theme_void(base_family = plot_font)
    if (small) return(p)
    lab <- e |> inner_join(labels, by = "country_code") |>
      mutate(lx = case_when(side == "left" ~ x - r - 0.08 + dx, side == "right" ~ x + r + 0.08, side == "far" ~ x + 2.18, TRUE ~ x + dx),
             ly = case_when(side %in% c("left", "right") ~ y, side == "far" ~ y - 0.04, side == "above" ~ y + r + 0.24, TRUE ~ y - r - 0.24),
             hj = case_when(side == "left" ~ 1, side %in% c("right", "far") ~ 0, TRUE ~ 0.5))
    p + geom_text(data = lab, aes(lx, ly, label = name, hjust = hj), size = 3, colour = ink, family = plot_font)
  }
}

# The map of the overview, the countries page and the publisher pages. `d`: chart-countries
# or open-access-by-country of a publisher, as_parts().
# A country leads to its page, or to its numbers in the data viewer.
hover_map <- "stroke:#1E1E1E;stroke-width:0.8px;"
# `back`: the way back from the data viewer, if not to the overview
# `question`: where the numbers are in the data viewer
country_map <- function(d, back = "", question = "chart-countries", labels = map_labels) {
  d$tooltip <- vapply(seq_len(nrow(d)), \(i) split_tip(recode(country_name(d$country_code[i]), `United States` = "USA", `United Kingdom` = "UK"), d[i, ]), "")
  d |> mutate(name = short_country(country_code),
    go = if_else(country_code %in% country_pages$country_code, sprintf("location.href=`%s`", country_href(country_code)), to_number(paste0(question, back), "share_open", country_code = country_code)),
    tooltip_small = tip(name, tip_row(type_lab[["full_oa"]], pct(full_oa / total), colour = type_col[["full_oa"]]),
      tip_row(type_lab[["open"]], pct(open / total), colour = type_col[["open"]]), tip_row(type_lab[["closed"]], pct(closed / total), colour = type_col[["closed"]]),
      tip_row("All articles", comma(total), class = "total"))) |> map_chart(labels)
}
# `what`: "articles in journals of Wiley" on a publisher page
map_note <- function(n, min_country, what = "articles") sprintf("Area: number of %s in %d, by first author. %d countries with %d or more articles. Neighbouring pies are moved apart, so positions are approximate.", what, y1, n, min_country)
