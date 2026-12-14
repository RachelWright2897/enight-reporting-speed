# Figure 14: the Democrat's margin in each Arizona county, 2022 and 2026, for governor (Katie Hobbs,
# against Kari Lake in 2022 and Andy Biggs in 2026), Secretary of State (Adrian Fontes, against
# Mark Finchem in 2022 and Alexander Kolodin in 2026) or attorney general (Kris Mayes, against
# Abraham Hamadeh in 2022 and Warren Petersen in 2026). One row per county: an open dot at the 2022 margin, a filled dot at 2026,
# joined by a line colored by which way the county moved, with the change written beside it.
# Rows run from the biggest move toward Democrats at top to the biggest toward Republicans.
# Margin is D minus R as a share of all votes cast in the race, both years.
#
# 2022: helper_files/AZ_2022_general_{race}_county.csv, the Arizona Secretary of State's final
# county results (results.arizona.vote, election 33, upload of 2023-01-03; all_county_races file
# on cdn1.arizona.vote), which sum to the certified statewide totals. 2026: the last AZ snapshot
# on file (county_final from build_race()), not certified results.
#   Rscript code/fig14_az_gov_county_2022_vs_2026.R               # governor
#   Rscript code/fig14_az_gov_county_2022_vs_2026.R --race sos    # Secretary of State
#   Rscript code/fig14_az_gov_county_2022_vs_2026.R --race ag     # attorney general
#   Rscript code/fig14_az_gov_county_2022_vs_2026.R --race sos --folder "<dir>/26_general"   # other 2026 files
# Writes outputs/fig14_az_gov_county_2022_vs_2026/fig14_AZ_{race}_county_margin_2022_vs_2026.png
source("setup.R")

label_margin <- \(v) case_when(round(v, 1) == 0 ~ "Even", v > 0 ~ paste0("D +", abs(round(v, 1))),
                               TRUE ~ paste0("R +", abs(round(v, 1))))
label_shift <- \(v) case_when(round(v, 1) == 0 ~ "No change", v > 0 ~ sprintf("%.1f toward D", abs(v)),
                              TRUE ~ sprintf("%.1f toward R", abs(v)))

races <- list(
  gov = list(title = "Governor Margin by County, 2022 and 2026",
             subtitle = "Arizona: Hobbs (D) against Lake (R) in 2022 and Biggs (R) in 2026"),
  sos = list(title = "Secretary of State Margin by County, 2022 and 2026",
             subtitle = "Arizona: Fontes (D) against Finchem (R) in 2022 and Kolodin (R) in 2026"),
  ag = list(title = "Attorney General Margin by County, 2022 and 2026",
            subtitle = "Arizona: Mayes (D) against Hamadeh (R) in 2022 and Petersen (R) in 2026")
)
opts <- parse_flags(commandArgs(trailingOnly = TRUE), c("race", "folder"))
race <- opts$race %||% "gov"
if (!race %in% names(races)) cli::cli_abort("{.arg --race} is one of {.val {names(races)}}, not {.val {race}}.")

y2022 <- readr::read_csv(fs::path(CONFIG_DIR, paste0("AZ_2022_general_", race, "_county.csv")), show_col_types = FALSE) |>
  transmute(county, margin_2022 = 100 * (dem_votes - rep_votes) / total_votes,
            dem_2022 = dem_votes, rep_2022 = rep_votes, total_2022 = total_votes)

draw <- function(x) {
  y2026 <- x$county_final |>
    filter(votes > 0) |>
    transmute(county, margin_2026 = margin, dem_2026 = a, rep_2026 = b, total_2026 = votes)
  both <- inner_join(y2022, y2026, by = "county")
  unmatched <- union(setdiff(y2022$county, both$county), setdiff(y2026$county, both$county))
  if (length(unmatched)) cli::cli_warn("Counties in only one year, left out: {unmatched}")

  both <- both |>
    mutate(
      shift = margin_2026 - margin_2022,
      direction = factor(if_else(shift >= 0, "Toward Democrats", "Toward Republicans"),
                         levels = c("Toward Democrats", "Toward Republicans")),
      county = forcats::fct_reorder(county, shift)
    )
  statewide <- \(d, r, t) 100 * (sum(d) - sum(r)) / sum(t)
  state_note <- paste0("Statewide: ", label_margin(statewide(both$dem_2022, both$rep_2022, both$total_2022)),
                       " in 2022, ", label_margin(statewide(both$dem_2026, both$rep_2026, both$total_2026)),
                       " in 2026.")

  direction_colors <- c(`Toward Democrats` = party_colors[["Democrat"]],
                        `Toward Republicans` = party_colors[["Republican"]])

  p <- ggplot(both, aes(y = county)) +
    geom_vline(xintercept = 0, color = "#444444", linewidth = 0.4) +
    geom_segment(aes(x = margin_2022, xend = margin_2026, yend = county, color = direction), linewidth = 1) +
    geom_point(aes(x = margin_2022, shape = "2022"), size = 2.4, color = "#444444", fill = "white", stroke = 0.9) +
    geom_point(aes(x = margin_2026, shape = "2026"), size = 2.4, color = "#444444") +
    # the change, just past each row's right-hand dot
    geom_text(aes(x = pmax(margin_2022, margin_2026) + 2, label = label_shift(shift), color = direction),
              hjust = 0, size = 3, show.legend = FALSE) +
    scale_color_manual(values = direction_colors, name = "Margin moved") +
    scale_shape_manual(values = c(`2022` = 21, `2026` = 16), name = "Year") +
    scale_x_continuous(labels = label_margin, breaks = scales::breaks_pretty(n = 7),
                       expand = expansion(mult = c(0.03, 0.12))) +
    labs(
      title = races[[race]]$title,
      subtitle = races[[race]]$subtitle,
      x = "D–R margin (pp)", y = NULL,
      caption = medsl_caption(source = "Arizona Secretary of State; state and county election websites"),
      tag = paste0(state_note, "\n2026 is the last snapshot on file, not certified results.")
    ) +
    theme_medsl() +
    note_theme +
    theme(legend.position = "top", legend.box = "horizontal") +
    guides(color = guide_legend(order = 1), shape = guide_legend(order = 2))

  out_file <- fresh_figure(figure_dir("fig14"), figure_name("fig14", paste0("AZ_", race, "_county_margin_2022_vs_2026.png")))
  ggsave_medsl(out_file, p, width = 9, height = 6)
  message("Wrote ", out_file)
  invisible(both)
}

if (sys.nframe() == 0) invisible(for_each_race(race_run(c("--state", "AZ", "--race", race, if (!is.null(opts$folder)) c("--folder", opts$folder))), draw))
