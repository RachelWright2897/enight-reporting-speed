# Figure 17: maps of how soon after polls closed each state's U.S. Senate and governor race had 90% of
# its final vote reported, one map per office: figure 16's maps, with reporting in place of AP's
# call. Each state is shaded by when AP's running count of votes first reached 90% of its final
# count (AP's latest pull): within 1 hour, 1 to 4 hours, 4 to 12 hours, 12 hours to 2 days, or
# later, darker for sooner; grey with no race (gold for after 2 days). Each state's clock starts at its
# own first poll close (helper_files/{election folder}_poll_close.csv), as in figures 10 to 12 and 16.
# Reads every AP contests snapshot since election day (ap_dir(), R/ap_snapshots.R).
# Run from the repo root:
#   Rscript code/fig17_reporting_time_map.R                # U.S. Senate and governor, 90% reported
#   Rscript code/fig17_reporting_time_map.R --race gov     # one office
#   Rscript code/fig17_reporting_time_map.R --share 99     # another share of the final vote
# Writes outputs/fig17_reporting_time_map/fig17{a,b}_{race}_reporting_time_map.png, one map per office,
# and fig17_reporting_times.csv with each race's time to that share and time group.
source("setup.R")

opts <- parse_flags(commandArgs(trailingOnly = TRUE), c("race", "share"))
offices <- c(sen = "U.S. Senate", gov = "Governor")
races <- flag_list(opts$race) %||% names(offices)
if (!all(races %in% names(offices))) cli::cli_abort("{.arg --race} takes {.or {names(offices)}}.")
share_pct <- as.numeric(opts$share %||% 90)
if (is.na(share_pct) || share_pct <= 0 || share_pct > 100) cli::cli_abort("{.arg --share} is a percent, 1 to 100.")

# Counting runs longer than calling, so the bins run past figure 16's 12 hours; no race reports
# 90% at the moment polls close, so there's no "at close" bin
groups <- tibble::tribble(
  ~upper, ~group,
  1,      "Within 1 hour",
  4,      "1 to 4 hours",
  12,     "4 to 12 hours",
  48,     "12 hours to 2 days",
  Inf,    "After 2 days"
)
# figure 16's purple steps, dark for sooner, and its brand gold for the long tail
group_colors <- c("#4E4A81", "#7D76C7", "#B1AAFB", "#DDDBFB", medsl_colors[["gold"]]) |> rlang::set_names(groups$group)
no_race <- "No race"

# Every pull's count for every statewide Senate and governor race on the ballot
dir <- ap_dir()
files <- list.files(dir, paste0("^ap_contests_", ap_ts_regex, "\\.parquet$"), full.names = TRUE)
files <- files[as.Date(stringr::str_extract(basename(files), "^ap_contests_(\\d{4}_\\d{2}_\\d{2})", group = 1), "%Y_%m_%d") >=
                 as.Date(ELECTION_DATE)]
cli::cli_alert_info("Reading {length(files)} AP contests pull{?s}")
pulls <- purrr::map(files, \(f) {
  nanoparquet::read_parquet(f, col_select = c("source_race_id", "state", "office", "district", "race_name",
                                              "special", "total_votes", "fetched_at")) |>
    ap_races(races)
}, .progress = TRUE) |>
  purrr::list_rbind() |>
  dplyr::mutate(time = lubridate::with_tz(fetched_at, TZ)) |>
  dplyr::distinct(source_race_id, time, .keep_all = TRUE)

poll_close <- read_poll_close()

# When each race's count first reached share_pct of its final count (its last pull)
reporting <- pulls |>
  dplyr::arrange(time) |>
  dplyr::summarise(
    final_votes = dplyr::last(total_votes),
    reached_at = {
      hit <- time[total_votes >= share_pct / 100 * dplyr::last(total_votes) & total_votes > 0]
      if (length(hit)) min(hit) else as.POSIXct(NA, tz = TZ)
    },
    .by = c(source_race_id, office, state, race_name, special)
  ) |>
  dplyr::left_join(dplyr::select(poll_close, state, poll_close = time), by = "state") |>
  dplyr::mutate(
    hours_after_close = as.numeric(difftime(reached_at, poll_close, units = "hours")),
    group = groups$group[findInterval(hours_after_close, c(-Inf, groups$upper), left.open = TRUE)],
    group = dplyr::if_else(is.na(reached_at) | is.na(poll_close), "No count", group)
  )

no_close <- unique(reporting$state[is.na(reporting$poll_close)])
if (length(no_close)) cli::cli_warn("No poll close time for {no_close}; their races are drawn as no count.")
if (any(reporting$group == "No count")) group_colors <- c(group_colors, "No count" = medsl_colors[["olive"]])

# A state with two races for one office (a regular and a special) takes the later one, as in figure 16
by_state <- reporting |>
  dplyr::summarise(
    n = dplyr::n(),
    group = levels(factor(group, levels = names(group_colors)))[max(as.integer(factor(group, levels = names(group_colors))))],
    .by = c(office, state)
  )
if (any(by_state$n > 1)) cli::cli_inform("Two races in {by_state$state[by_state$n > 1]}: shaded by the later one.")

all_states <- tibble::tibble(state = c(state.abb, "DC"))
fill_values <- c(group_colors, "No race" = "#C4C4C4")
share_label <- paste0(share_pct, "%")

fig_dir <- figure_dir("fig17")
fs::dir_create(fig_dir)
fs::file_delete(fs::dir_ls(fig_dir, glob = "*.png"))   # an office dropped from --race shouldn't linger

for (i in seq_along(races)) {
  o <- races[i]
  office_races <- dplyr::filter(reporting, office == o)
  # legend labels carry how many races fall in each group
  n_by_group <- table(factor(office_races$group, levels = names(group_colors)))
  labels <- c(paste0(names(n_by_group), " (", n_by_group, ")"), no_race) |> rlang::set_names(names(fill_values))

  status <- all_states |>
    dplyr::left_join(dplyr::filter(by_state, office == o), by = "state") |>
    dplyr::mutate(status = factor(dplyr::coalesce(group, no_race), levels = names(fill_values)))

  p <- suppressMessages(medsl_map_categorical(
    dplyr::select(status, state, status),
    category = "status", id = "state", regions = "states",
    values = fill_values, na_label = NA, legend_title = NULL
  ) +
    scale_fill_manual(values = fill_values, labels = labels, drop = FALSE, name = NULL)) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(
      title = paste("When", offices[[o]], "Races Reached", share_label, "of the Final Vote Reported"),
      subtitle = paste0(format(as.Date(ELECTION_DATE), "%Y"), " general election, ", nrow(office_races), " races"),
      caption = medsl_caption(source = "Associated Press"),
      tag = join_notes("Hours count from each state's first poll close.",
                       paste0("Share of the final vote: AP's count against its latest pull, ",
                              format(max(pulls$time), "%b %d", tz = TZ) |> sub(pattern = " 0", replacement = " "), "."))
    ) +
    note_theme +
    theme(legend.position = "bottom")

  out_file <- fs::path(fig_dir, figure_name("fig17", paste0(o, "_reporting_time_map.png"), panel = letters[i]))
  ggsave_medsl(out_file, p, width = 8, height = 5.5)
  message("Saved ", out_file)
}

readr::write_csv(
  reporting |>
    dplyr::transmute(office, state, race_name, special, final_votes,
                     poll_close_et = format(poll_close, "%Y-%m-%d %H:%M"),
                     reached_et = format(reached_at, "%Y-%m-%d %H:%M"),
                     share = share_label,
                     hours_after_poll_close = round(hours_after_close, 2), group) |>
    dplyr::arrange(office, hours_after_poll_close),
  fs::path(fig_dir, figure_name("fig17", "reporting_times.csv")), na = ""
)
