# Figure 13: a county map of a race's final margin, each county shaded by its D–R margin on a
# red–blue diverging scale centered on an even race, so the color says which party's candidate won
# the county and its depth says by how much. Final is the last snapshot on file. Counties the
# state files don't cover are grey. Skipped for races without a D–R margin
# (primaries), for feeds with statewide totals only, and for U.S. House districts. Each map is
# projected around its own state (state_counties() below), so north is up. Each county is labeled
# with its margin ("D +4.5") when the state has at most label_max counties; past that the labels
# would bury the map (Georgia has 159 counties).
# Writes outputs/fig13_county_margin_map/fig13_{race_id}_county_margin_map.png for each race
# (arguments: see R/races.R):
#   Rscript code/fig13_county_margin_map.R --race gov --state GA
#   Rscript code/fig13_county_margin_map.R --race sen,gov --state GA,PA,MI
source("setup.R")

# Margins beyond this many points either way take the darkest shade, so close counties still
# show a visible tint instead of washing out next to R +80 rural counties
margin_limit <- 50
# Most counties a map labels with their margins
label_max <- 40
# Labels on counties shaded deeper than this many points are white, the rest dark
label_dark_fill <- 40

# The feeds' county code is the county's alphabetical position in its state (add_county_names()
# in R/snapshot_tallies.R), so it maps onto usmap's county list and its FIPS codes
county_fips <- function(state) {
  usmap::countypop |>
    filter(abbr == state) |>
    arrange(county) |>
    transmute(county_cbs = str_pad(row_number(), 3, pad = "0"), fips = as.character(fips))
}

# The state's counties in an equal-area projection centered on the state itself. usmap's own
# projection is centered on the middle of the country (100°W), which tilts a single state drawn
# far from there (Georgia leans one way, Arizona the other); centered on the state, north is up.
state_counties <- function(state) {
  shapes <- usmap::us_map(regions = "counties", include = state)
  center <- shapes |>
    sf::st_union() |>
    sf::st_transform(4326) |>
    sf::st_centroid() |>
    sf::st_coordinates()
  sf::st_transform(shapes, paste0("+proj=laea +lon_0=", center[1], " +lat_0=", center[2],
                                  " +datum=WGS84 +units=m +no_defs"))
}

plot_county_margin_map <- function(x, fig_dir = figure_dir("fig13")) {
  out_file <- fresh_figure(fig_dir, figure_name("fig13", paste0(x$race_id, "_county_margin_map.png")))
  if (grepl("_\\d+$", x$race_id)) {
    message(x$race_id, ": a House district, so no figure 13")
    return(invisible(NULL))
  }
  if (!identical(x$margin_label, "D–R")) {
    message(x$race_id, ": margin isn't D–R, so no figure 13")
    return(invisible(NULL))
  }
  if (!x$has_counties || nrow(x$county_final) == 0) {
    message(x$race_id, ": statewide totals only, so no figure 13")
    return(invisible(NULL))
  }

  state <- str_sub(x$race_id, 1, 2)
  ctx <- race_context(x)
  all_fips <- county_fips(state)
  margins <- x$county_final |>
    filter(votes > 0) |>
    inner_join(all_fips, by = "county_cbs")
  if (nrow(margins) < nrow(x$county_final)) {
    message(x$race_id, ": ", nrow(x$county_final) - nrow(margins), " county codes don't match a ", state, " county")
  }

  missing <- nrow(all_fips) - nrow(margins)
  counties <- \(n) paste0(comma(n), if (n == 1) " county" else " counties")
  missing_note <- if (missing > 0) paste0("Grey: ", counties(missing), " not in the state files.")

  breaks <- c(-margin_limit, -margin_limit / 2, 0, margin_limit / 2, margin_limit)
  shapes <- state_counties(state) |>
    left_join(select(margins, fips, margin), by = "fips")
  # each label at a point inside its county (a centroid can fall outside an irregular one)
  labels <- if (nrow(shapes) <= label_max) {
    shapes |>
      filter(!is.na(margin)) |>
      # always one decimal ("R +34.0", not "R +34")
      mutate(label = if_else(round(margin, 1) == 0, "Even",
                             sprintf("%s +%.1f", if_else(margin > 0, "D", "R"), abs(margin))),
             on_dark = abs(margin) > label_dark_fill) |>
      sf::st_set_agr("constant") |>
      sf::st_point_on_surface()
  }
  if (is.null(labels)) message(x$race_id, ": ", nrow(shapes), " counties, so no margin labels")
  p <- ggplot(shapes) +
    geom_sf(aes(fill = margin), color = "white", linewidth = 0.15) +
    { if (!is.null(labels)) geom_sf_text(data = labels, aes(label = label, color = on_dark),
                                          size = 2.6, family = "StyreneB-Regular", show.legend = FALSE) } +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "#222222"), guide = "none") +
    coord_sf(datum = NA) +
    theme_medsl_map() +
    scale_fill_medsl_diverging(
      name = "Margin",
      midpoint = 0,
      limits = c(-margin_limit, margin_limit),
      breaks = breaks,
      labels = c(paste0("R +", margin_limit, " or more"), paste0("R +", margin_limit / 2), "Even",
                 paste0("D +", margin_limit / 2), paste0("D +", margin_limit, " or more")),
      oob = scales::squish,
      na.value = "#C4C4C4"
    ) +
    labs(
      title = "Final Margin by County",
      subtitle = ctx$scope,
      caption = medsl_caption(source = "state and county election websites"),  # no AP line: maps final results
      tag = missing_note
    ) +
    note_theme +
    theme(legend.position = "right", legend.key.height = unit(2.4, "lines"))

  ggsave_medsl(out_file, p, width = 8, height = 6)
  message("Wrote ", out_file)
  invisible(out_file)
}

if (sys.nframe() == 0) invisible(for_each_race(race_run(), plot_county_margin_map))
