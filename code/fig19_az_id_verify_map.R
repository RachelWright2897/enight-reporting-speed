# Figure 19: an Arizona county map of how many voters who dropped off a mail ballot on Election
# Day (Nov. 3, 2026) chose to show ID at the drop-off site instead of going through signature
# verification ("ID-verify"), as a share of all Election Day mail ballot drop-offs in the county.
# Data: data/az_id_verify/az_id_verify_2026_election_day.csv, taken from the Datawrapper chart
# (rJFyL, version 5) in Votebeat's Dec. 3, 2026 article, which built it from Arizona Secretary of
# State and, for some counties, county figures. Each county is labeled with its share.
# Writes outputs/fig19_az_id_verify_map/fig19_az_id_verify_map.png:
#   Rscript code/fig19_az_id_verify_map.R
source("setup.R")

id_verify_file <- "data/az_id_verify/az_id_verify_2026_election_day.csv"
# Labels on counties shaded deeper than this share are white, the rest dark
label_dark_fill <- 0.45

# Arizona's counties in an equal-area projection centered on the state, so north is up
# (the same projection as state_counties() in fig13)
az_counties <- function() {
  shapes <- usmap::us_map(regions = "counties", include = "AZ")
  center <- shapes |> sf::st_union() |> sf::st_transform(4326) |> sf::st_centroid() |> sf::st_coordinates()
  sf::st_transform(shapes, paste0("+proj=laea +lon_0=", center[1], " +lat_0=", center[2],
                                  " +datum=WGS84 +units=m +no_defs"))
}

plot_id_verify_map <- function(fig_dir = figure_dir("fig19")) {
  out_file <- fresh_figure(fig_dir, figure_name("fig19", "az_id_verify_map.png"))
  id_verify <- readr::read_csv(id_verify_file, col_types = readr::cols(fips = "c"))
  state <- filter(id_verify, county == "Statewide")
  counties <- filter(id_verify, county != "Statewide") |>
    mutate(share = id_verified / total_dropoffs)

  shapes <- az_counties() |> left_join(select(counties, fips, share), by = "fips")
  # each label at a point inside its county (a centroid can fall outside an irregular one)
  labels <- shapes |>
    filter(!is.na(share)) |>
    mutate(label = percent(share, accuracy = 1), on_dark = share > label_dark_fill) |>
    sf::st_set_agr("constant") |>
    sf::st_point_on_surface()

  p <- ggplot(shapes) +
    geom_sf(aes(fill = share), color = "white", linewidth = 0.15) +
    geom_sf_text(data = labels, aes(label = label, color = on_dark),
                 size = 2.8, family = "StyreneB-Regular", show.legend = FALSE) +
    scale_color_manual(values = c(`TRUE` = "white", `FALSE` = "#222222"), guide = "none") +
    coord_sf(datum = NA) +
    theme_medsl_map() +
    scale_fill_medsl_blue_c(
      name = "Share verified with ID",
      limits = c(0, 0.7), breaks = seq(0, 0.7, 0.1), labels = percent,
      oob = scales::squish, na.value = "#C4C4C4"
    ) +
    labs(
      title = "Election Day Mail Ballot Drop-Offs Verified with ID",
      subtitle = "Share of mail ballots dropped off on Nov. 3, 2026, by Arizona county",
      caption = medsl_caption(source = "Votebeat analysis of Arizona Secretary of State and county data"),
      tag = paste0("Statewide: ", comma(state$id_verified), " of ", comma(state$total_dropoffs),
                   " (", percent(state$id_verified / state$total_dropoffs, accuracy = 1), ").")
    ) +
    note_theme +
    theme(legend.position = "right", legend.key.height = unit(2.4, "lines"))

  ggsave_medsl(out_file, p, width = 7, height = 7)
  message("Wrote ", out_file)
  invisible(out_file)
}

if (sys.nframe() == 0) plot_id_verify_map()
