# Figure 20: precinct maps of the final vote in Arizona's U.S. House Districts 1 (a) and 5 (b), each
# precinct shaded by the Democratic candidate's margin over the Republican, in points of all votes
# cast in the race, write-ins and other parties included, on a red–blue scale centered on an even
# race. Precincts with no votes are grey; raise min_votes to grey out those with only a few as well (a
# few large desert precincts in District 1 have 2 to 6 votes, all for one candidate).
# District 1's city precincts are small next to its desert ones, so its map has an inset enlarging the
# Phoenix-Scottsdale area; the box on the district map marks the part enlarged.
# Data (git ignores data/):
#   data/az_house/az26_final.parquet: AZ/az26_final.parquet from the 2026-precincts repository's
#     az branch (commit 66c1eaa, Dec. 2, 2026)
#   data/az_precincts/maricopa_2026/: Maricopa County Elections' voting precincts (2026-),
#     https://services.arcgis.com/ykpntM6e3tHvzKRJ/arcgis/rest/services/Maricopa_County_Voting_Precincts_(2026_)/FeatureServer
#   data/az_precincts/pinal_2026/: Pinal County open data, VoterPrecincts,
#     https://www.arcgis.com/home/item.html?id=f9956c9a2a3b40ff946465597acf8593
# Writes outputs/fig20_az_house_precinct_map/fig20a_AZ_house_1_precinct_map.png and fig20b_AZ_house_5_...:
#   Rscript code/fig20_az_house_precinct_map.R
source("setup.R")

results_file  <- "data/az_house/az26_final.parquet"
maricopa_file <- "data/az_precincts/maricopa_2026/maricopa_precincts_2026.geojson"
pinal_file    <- "data/az_precincts/pinal_2026/VoterPrecincts.shp"
# Margins beyond this many points either way take the darkest shade
margin_limit <- 50
# Precincts with fewer votes than this are grey, as are any with no votes
min_votes <- 0

# Areas enlarged beside a district's map, by district: corners in longitude and latitude, and how many
# times the district map's scale to draw them at
insets <- list(
  `1` = list(label = "Phoenix–Scottsdale area", scale = 2.4,
             box = c(xmin = -112.12, ymin = 33.432, xmax = -111.77, ymax = 33.712))
)

# Candidates as they are named on the figures; `dem` and `rep` are the names in the results file
districts <- tibble::tribble(
  ~district, ~panel, ~dem,            ~dem_name,       ~rep,                      ~rep_name,    ~width, ~height,
  1,         "a",    "AMISH SHAH",    "Amish Shah",    "THOMAS \"JAY\" FEELY IV", "Jay Feely",  12,     5.7,
  5,         "b",    "ELIZABETH LEE", "Elizabeth Lee", "MARK LAMB",               "Mark Lamb",  8,      6.5
)

# One row per precinct in a district. Precincts are matched to boundaries by county and number;
# Pinal's names are spelled differently in its boundary file ("STV PAVILION").
house_precincts <- function(results, race) {
  votes <- results |>
    filter(office == "US HOUSE", district == sprintf("%03d", race$district)) |>
    mutate(votes = as.numeric(votes), number = as.integer(str_extract(precinct, "^\\d+")))
  stopifnot(all(c(race$dem, race$rep) %in% votes$candidate), !anyNA(votes$votes), !anyNA(votes$number))
  votes |>
    summarise(dem = sum(votes[candidate == race$dem]), rep = sum(votes[candidate == race$rep]),
              total = sum(votes), .by = c(county_name, number, precinct)) |>
    mutate(margin = if_else(total >= min_votes, 100 * (dem - rep) / total, NA_real_))
}

precinct_shapes <- function() {
  maricopa <- sf::st_read(maricopa_file, quiet = TRUE) |>
    transmute(county_name = "MARICOPA", number = as.integer(BdVal))
  pinal <- sf::st_read(pinal_file, quiet = TRUE) |>
    sf::st_transform(sf::st_crs(maricopa)) |>
    transmute(county_name = "PINAL", number = as.integer(Precinct))
  bind_rows(maricopa, pinal)
}

# The layers for a district's inset: the part of `mapped` inside the box, scaled up and moved to the
# right of the district (level with its middle), a frame around it, a matching box on the district
# map, and a label. Scaling the shapes themselves keeps the inset on the map's own color scale.
inset_layers <- function(mapped, inset) {
  crs <- sf::st_crs(mapped)
  rectangle <- \(b) sf::st_as_sfc(sf::st_bbox(b, crs = crs))
  box <- sf::st_bbox(inset$box, crs = 4326) |> sf::st_as_sfc() |> sf::st_transform(crs) |> sf::st_bbox()
  area <- sf::st_bbox(mapped)
  gap <- 0.06 * (area[["xmax"]] - area[["xmin"]])
  from <- c((box[["xmin"]] + box[["xmax"]]) / 2, (box[["ymin"]] + box[["ymax"]]) / 2)
  to <- c(area[["xmax"]] + gap + inset$scale * (box[["xmax"]] - box[["xmin"]]) / 2,
          (area[["ymin"]] + area[["ymax"]]) / 2)
  enlarge <- \(g) sf::st_set_crs((g - from) * inset$scale + to, crs)

  enlarged <- mapped |> sf::st_set_agr("constant") |> sf::st_crop(box)
  enlarged <- sf::st_set_geometry(enlarged, enlarge(sf::st_geometry(enlarged)))
  frame <- enlarge(rectangle(box))
  top <- sf::st_bbox(frame)
  list(
    geom_sf(data = enlarged, aes(fill = margin), color = "white", linewidth = 0.1),
    geom_sf(data = c(rectangle(box), frame), fill = NA, color = "#222222", linewidth = 0.35, inherit.aes = FALSE),
    annotate("text", x = top[["xmin"]], y = top[["ymax"]] + gap / 3, label = inset$label, hjust = 0, vjust = 0,
             size = 3.2, family = "StyreneB-Regular", color = "#222222")
  )
}

plot_house_precinct_map <- function(race, results, shapes, fig_dir = figure_dir("fig20")) {
  out_file <- fresh_figure(fig_dir, figure_name("fig20", paste0("AZ_house_", race$district, "_precinct_map.png"),
                                                panel = race$panel))
  precincts <- house_precincts(results, race)
  mapped <- inner_join(shapes, precincts, by = c("county_name", "number"), relationship = "one-to-one")
  if (nrow(mapped) != nrow(precincts)) stop("District ", race$district, ": precincts without a boundary")

  # equal-area, centered on the district, so north is up
  center <- mapped |> sf::st_bbox() |> sf::st_as_sfc() |> sf::st_centroid() |> sf::st_coordinates()
  mapped <- sf::st_transform(mapped, paste0("+proj=laea +lon_0=", center[1], " +lat_0=", center[2],
                                            " +datum=WGS84 +units=m +no_defs"))

  share <- \(v) percent(sum(v) / sum(precincts$total), accuracy = 0.1)
  surname <- \(name) word(name, -1)
  dem_label <- paste0(surname(race$dem_name), " (D) +")
  rep_label <- paste0(surname(race$rep_name), " (R) +")
  few <- sum(is.na(precincts$margin))
  counties <- paste(str_to_title(sort(unique(precincts$county_name))), collapse = " and ")

  inset <- insets[[as.character(race$district)]]
  p <- ggplot(mapped) +
    geom_sf(aes(fill = margin), color = "white", linewidth = 0.1) +
    { if (!is.null(inset)) inset_layers(mapped, inset) } +
    coord_sf(datum = NA) +
    theme_medsl_map() +
    scale_fill_medsl_diverging(
      name = "Margin (points)",
      midpoint = 0,
      limits = c(-margin_limit, margin_limit),
      breaks = c(-margin_limit, -margin_limit / 2, 0, margin_limit / 2, margin_limit),
      labels = c(paste0(rep_label, margin_limit, " or more"), paste0(rep_label, margin_limit / 2), "Even",
                 paste0(dem_label, margin_limit / 2), paste0(dem_label, margin_limit, " or more")),
      oob = scales::squish,
      na.value = "#C4C4C4"
    ) +
    labs(
      title = paste0("Arizona U.S. House District ", race$district, " Vote Margin by Precinct"),
      subtitle = paste0(race$dem_name, " (D), ", share(precincts$dem), "; ",
                        race$rep_name, " (R), ", share(precincts$rep)),
      caption = medsl_caption(source = paste0("Arizona Secretary of State; ", counties, " County precinct boundaries")),
      tag = if (few > 0) paste0("Grey: ", few, if (few == 1) " precinct" else " precincts",
                                if (min_votes <= 1) " with no votes." else paste0(" with fewer than ", min_votes, " votes."))
    ) +
    note_theme +
    theme(legend.position = "right", legend.key.height = unit(2.4, "lines"))

  ggsave_medsl(out_file, p, width = race$width, height = race$height)
  message("Wrote ", out_file, ": ", nrow(precincts), " precincts, ", comma(sum(precincts$total)), " votes")
  invisible(out_file)
}

if (sys.nframe() == 0) {
  results <- nanoparquet::read_parquet(results_file)
  shapes <- precinct_shapes()
  for (i in seq_len(nrow(districts))) plot_house_precinct_map(districts[i, ], results, shapes)
}
