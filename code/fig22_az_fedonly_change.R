# Figure 22: Arizona's active federal-only voters (registered to vote only in federal races) in June
# 2020 and August 2026: each county's share of active voters in both years (a), and a county map of
# the change in that share, in percentage points (b).
# The two years don't count quite the same thing: the 2020 labels cover voters without an ID or proof
# of citizenship, while Arizona's 2026 counts also take in voters without proof of address.
# Data: data/az_fedonly/az_fedonly_county_2020_2026.csv (git ignores data/), county counts of active
# voters from two statewide voter registration files:
#   2020 (records through June 26, 2020): federal-only where Status Reason starts with "Federal"
#   2026 (records through Aug. 7, 2026): federal-only where FedIDOnly or FedNoID is "Yes"
# Writes outputs/fig22_az_fedonly_change/fig22a_az_fedonly_by_county.png and fig22b_az_fedonly_change_map.png:
#   Rscript code/fig22_az_fedonly_change.R
source("setup.R")

fedonly_file <- "data/az_fedonly/az_fedonly_county_2020_2026.csv"
# Non-partisan brand colors: 2020 and decreases, 2026 and increases
color_2020 <- medsl_colors[["gold"]]
color_2026 <- medsl_colors[["purple"]]
# The map's scale runs this many points either way
change_limit <- 0.9
definition_note <- "2026 also counts voters without proof of address."
fedonly_source <- "Arizona voter registration files, 2020 and 2026"

signed <- function(x, accuracy) number(x, accuracy = accuracy, big.mark = ",", style_positive = "plus", style_negative = "minus")

read_fedonly <- function() {
  counties <- readr::read_csv(fedonly_file, show_col_types = FALSE)
  stopifnot(nrow(counties) == 15, !anyNA(counties))
  counties |>
    mutate(share_2020 = 100 * fedonly_2020 / active_2020, share_2026 = 100 * fedonly_2026 / active_2026,
           change = share_2026 - share_2020)
}

plot_fedonly_by_county <- function(counties, fig_dir = figure_dir("fig22")) {
  out_file <- fresh_figure(fig_dir, figure_name("fig22", "az_fedonly_by_county.png", panel = "a"))
  rows <- counties |>
    arrange(change) |>
    mutate(row = row_number(),
           counts = paste0(comma(fedonly_2020), " to ", comma(fedonly_2026)))
  points <- bind_rows(transmute(rows, row, year = "June 2020", share = share_2020),
                      transmute(rows, row, year = "August 2026", share = share_2026)) |>
    mutate(year = factor(year, c("June 2020", "August 2026")))
  statewide <- summarise(counties, across(c(fedonly_2020, fedonly_2026, active_2020, active_2026), sum))

  p <- ggplot(rows) +
    geom_segment(aes(x = share_2020, xend = share_2026, y = row, yend = row), color = "#C4C4C4", linewidth = 1.1) +
    geom_point(data = points, aes(share, row, color = year), size = 3) +
    geom_text(aes(x = 1.62, y = row, label = counts), hjust = 1, size = 2.9,
              family = "StyreneB-Regular", color = "#222222") +
    annotate("text", x = 1.62, y = nrow(rows) + 0.9, label = "Number of voters", hjust = 1, size = 2.9,
             family = "StyreneB-Regular", color = "#666666") +
    scale_color_manual(name = NULL, values = c(`June 2020` = color_2020, `August 2026` = color_2026)) +
    scale_x_continuous(limits = c(0, 1.62), breaks = seq(0, 1.2, 0.2), labels = \(x) paste0(number(x, 0.1), "%"),
                       expand = expansion(mult = c(0.02, 0.01))) +
    scale_y_continuous(breaks = rows$row, labels = rows$county, expand = expansion(add = c(0.6, 0.4))) +
    theme_medsl() +
    labs(
      title = "Federal-Only Voters in Arizona by County, 2020 and 2026",
      subtitle = paste0("Share of active registered voters; statewide, ",
                        percent(statewide$fedonly_2020 / statewide$active_2020, 0.01), " in 2020 and ",
                        percent(statewide$fedonly_2026 / statewide$active_2026, 0.01), " in 2026"),
      x = "Share of active voters", y = NULL,
      caption = medsl_caption(source = fedonly_source), tag = definition_note
    ) +
    note_theme +
    theme(legend.position = "top", panel.grid.major.y = element_blank())

  ggsave_medsl(out_file, p, width = 8, height = 6.5)
  message("Wrote ", out_file)
  invisible(out_file)
}

plot_fedonly_change_map <- function(counties, fig_dir = figure_dir("fig22")) {
  out_file <- fresh_figure(fig_dir, figure_name("fig22", "az_fedonly_change_map.png", panel = "b"))
  shapes <- usmap::us_map(regions = "counties", include = "AZ") |>
    mutate(county = str_remove(county, " County$")) |>
    left_join(counties, by = "county", relationship = "one-to-one")
  stopifnot(nrow(shapes) == 15, !anyNA(shapes$change), max(abs(shapes$change)) <= change_limit)
  # equal-area, centered on the state, so north is up (as in fig19)
  center <- shapes |> sf::st_union() |> sf::st_transform(4326) |> sf::st_centroid() |> sf::st_coordinates()
  shapes <- sf::st_transform(shapes, paste0("+proj=laea +lon_0=", center[1], " +lat_0=", center[2],
                                            " +datum=WGS84 +units=m +no_defs"))
  labels <- shapes |>
    mutate(label = paste0(county, "\n", signed(change, 0.01))) |>
    sf::st_set_agr("constant") |>
    sf::st_point_on_surface()
  # Greenlee is narrow: smaller type, moved into its wider north
  narrow <- labels$county == "Greenlee"

  p <- ggplot(shapes) +
    geom_sf(aes(fill = change), color = "white", linewidth = 0.3) +
    geom_sf_text(data = labels[!narrow, ], aes(label = label), size = 2.5, lineheight = 0.95,
                 family = "StyreneB-Regular", color = "#222222") +
    geom_sf_text(data = labels[narrow, ], aes(label = label), size = 1.9, lineheight = 0.95, nudge_y = 12000,
                 nudge_x = -1500, family = "StyreneB-Regular", color = "#222222") +
    coord_sf(datum = NA) +
    theme_medsl_map() +
    scale_fill_medsl_diverging(
      name = "Change (points)", midpoint = 0, low = color_2020, high = color_2026,
      limits = c(-change_limit, change_limit), breaks = seq(-0.8, 0.8, 0.4), labels = \(x) signed(x, 0.1),
      na.value = "#C4C4C4"
    ) +
    labs(
      title = "Change in Arizona Federal-Only Voters by County",
      subtitle = "Percentage-point change in share of active voters, June 2020 to August 2026",
      caption = medsl_caption(source = fedonly_source), tag = definition_note
    ) +
    note_theme +
    theme(legend.position = "right", legend.key.height = unit(2.4, "lines"))

  ggsave_medsl(out_file, p, width = 7.5, height = 7)
  message("Wrote ", out_file)
  invisible(out_file)
}

if (sys.nframe() == 0) {
  counties <- read_fedonly()
  plot_fedonly_by_county(counties)
  plot_fedonly_change_map(counties)
}
