# Figure 16: maps of how soon after polls closed the AP called each state's U.S. Senate and governor
# race, one map per office. Each state is shaded by when its race was called: at the close of
# polls, within 1 hour, 1 to 4 hours, 4 to 12 hours, or later, darker for sooner; grey with no
# race (gold for after 12 hours). Each state's clock starts at its own first poll close (helper_files/{election folder}_poll_close.csv),
# as in figures 10 to 12. Reads the latest AP contests file (ap_dir(), R/ap_snapshots.R).
# Run from the repo root:
#   Rscript code/fig16_call_time_map.R               # U.S. Senate and governor
#   Rscript code/fig16_call_time_map.R --race gov    # one office
# Writes outputs/fig16_call_time_map/fig16{a,b}_{race}_call_time_map.png, one map per office, and
# fig16_call_times.csv with each race's call time and time group.
source("setup.R")

opts <- parse_flags(commandArgs(trailingOnly = TRUE), "race")
offices <- c(sen = "U.S. Senate", gov = "Governor")
races <- flag_list(opts$race) %||% names(offices)
if (!all(races %in% names(offices))) cli::cli_abort("{.arg --race} takes {.or {names(offices)}}.")

# AP calls the races it calls "at poll close" within a few minutes of it (2 minutes at most in 2026)
at_close_minutes <- 5
groups <- tibble::tribble(
  ~upper,                ~group,
  at_close_minutes / 60, "At close of polls",
  1,                     "Within 1 hour",
  4,                     "1 to 4 hours",
  12,                    "4 to 12 hours",
  Inf,                   "After 12 hours"
)
# every other step of the purple ramp (medsl_purple), dark for sooner, so neighbors stay apart;
# races called after 12 hours in brand gold, off the ramp, as the long tail
group_colors <- c("#4E4A81", "#7D76C7", "#B1AAFB", "#DDDBFB", medsl_colors[["gold"]]) |> rlang::set_names(groups$group)
no_race <- "No race"

contests <- nanoparquet::read_parquet(file.path(ap_dir(), "ap_contests_latest.parquet"))
poll_close <- read_poll_close()

calls <- contests |>
  dplyr::filter(office %in% races) |>
  dplyr::left_join(dplyr::select(poll_close, state, poll_close = time), by = "state") |>
  dplyr::mutate(
    called_at = dplyr::if_else(called %in% TRUE, lubridate::with_tz(source_called_at, TZ), as.POSIXct(NA, tz = TZ)),
    hours_after_close = as.numeric(difftime(called_at, poll_close, units = "hours")),
    group = groups$group[findInterval(hours_after_close, c(-Inf, groups$upper), left.open = TRUE)],
    group = dplyr::if_else(is.na(called_at), "Not yet called", group)
  )

no_close <- unique(calls$state[is.na(calls$poll_close)])
if (length(no_close)) cli::cli_warn("No poll close time for {no_close}; their races are drawn as not yet called.")
calls$group[is.na(calls$poll_close)] <- "Not yet called"
if (any(calls$group == "Not yet called")) group_colors <- c(group_colors, "Not yet called" = medsl_colors[["olive"]])

# A state with two races for one office (a regular and a special) takes its later call
by_state <- calls |>
  dplyr::summarise(
    n = dplyr::n(),
    group = levels(factor(group, levels = names(group_colors)))[max(as.integer(factor(group, levels = names(group_colors))))],
    .by = c(office, state)
  )
if (any(by_state$n > 1)) cli::cli_inform("Two races in {by_state$state[by_state$n > 1]}: shaded by the later call.")

all_states <- tibble::tibble(state = c(state.abb, "DC"))
fill_values <- c(group_colors, "No race" = "#C4C4C4")

fig_dir <- figure_dir("fig16")
fs::dir_create(fig_dir)
fs::file_delete(fs::dir_ls(fig_dir, glob = "*.png"))   # an office dropped from --race shouldn't linger

for (i in seq_along(races)) {
  o <- races[i]
  office_calls <- dplyr::filter(calls, office == o)
  # legend labels carry how many races fall in each group
  n_by_group <- table(factor(office_calls$group, levels = names(group_colors)))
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
      title = paste("When the AP Called", offices[[o]], "Races After Polls Closed"),
      subtitle = paste0(format(as.Date(ELECTION_DATE), "%Y"), " general election, ", nrow(office_calls), " races"),
      caption = medsl_caption(source = "Associated Press"),
      tag = join_notes("Hours count from each state's first poll close.",
                       paste0("Calls within ", at_close_minutes, " minutes of it count as at close of polls."))
    ) +
    note_theme +
    theme(legend.position = "bottom")

  out_file <- fs::path(fig_dir, figure_name("fig16", paste0(o, "_call_time_map.png"), panel = letters[i]))
  ggsave_medsl(out_file, p, width = 8, height = 5.5)
  message("Saved ", out_file)
}

readr::write_csv(
  calls |>
    dplyr::transmute(office, state, race_name, special,
                     poll_close_et = format(poll_close, "%Y-%m-%d %H:%M"),
                     called_et = format(called_at, "%Y-%m-%d %H:%M"),
                     hours_after_poll_close = round(hours_after_close, 2), group) |>
    dplyr::arrange(office, hours_after_poll_close),
  fs::path(fig_dir, figure_name("fig16", "call_times.csv")), na = ""
)
