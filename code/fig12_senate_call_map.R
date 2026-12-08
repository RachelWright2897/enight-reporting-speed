# Figure 12: maps of the U.S. Senate races the AP had called at set times after polls closed, one
# map per time. A state is filled with the winner's party once the AP has called its race, in gold
# while the race is still uncalled, and in grey when it has no Senate race. Each state's
# clock starts at its own first poll close (helper_files/{election folder}_poll_close.csv), as in
# figures 10 and 11. Reads the latest AP contests and candidates files (ap_dir(), R/ap_snapshots.R).
# Run from the repo root:
#   Rscript code/fig12_senate_call_map.R                    # 1 hour, 4 hours, 12 hours, 36 hours
#   Rscript code/fig12_senate_call_map.R --hours 2,6,24,48  # other times, in hours after poll close
# Writes outputs/fig12_senate_call_map/fig12{a,b,c,...}_senate_called_{time}.png, one map per
# time, and fig12_senate_call_times.csv with each race's call time.
source("setup.R")

opts <- parse_flags(commandArgs(trailingOnly = TRUE), "hours")
hours <- as.numeric(flag_list(opts$hours) %||% c(1, 4, 12, 36))
if (anyNA(hours) || any(hours <= 0)) cli::cli_abort("{.arg --hours} takes positive numbers of hours, e.g. 1,4,12,36.")
if (length(hours) > length(letters)) cli::cli_abort("At most {length(letters)} times.")

# "1 hour", "12 hours", "2 days", "1 week"
time_label <- function(h) {
  unit <- dplyr::case_when(h %% 168 == 0 ~ "week", h %% 24 == 0 ~ "day", .default = "hour")
  n <- dplyr::case_when(unit == "week" ~ h / 168, unit == "day" ~ h / 24, .default = h)
  paste0(format(n, trim = TRUE), " ", unit, ifelse(n == 1, "", "s"))
}

contests <- nanoparquet::read_parquet(file.path(ap_dir(), "ap_contests_latest.parquet"))
candidates <- nanoparquet::read_parquet(file.path(ap_dir(), "ap_candidates_latest.parquet"))
poll_close <- read_poll_close()

party_lookup <- c(dem = "Democrat", rep = "Republican", ind = "Independent", grn = "Green", lib = "Libertarian")
winners <- candidates |>
  dplyr::filter(winner %in% TRUE) |>
  dplyr::distinct(source_race_id, party) |>
  dplyr::mutate(party = dplyr::coalesce(party_lookup[party], "Other"))

calls <- contests |>
  dplyr::filter(office == "sen") |>
  dplyr::left_join(winners, by = "source_race_id") |>
  dplyr::left_join(dplyr::select(poll_close, state, poll_close = time), by = "state") |>
  dplyr::mutate(
    called_at = dplyr::if_else(called %in% TRUE, lubridate::with_tz(source_called_at, TZ), as.POSIXct(NA, tz = TZ)),
    hours_after_close = as.numeric(difftime(called_at, poll_close, units = "hours"))
  )

no_close <- unique(calls$state[is.na(calls$poll_close)])
if (length(no_close)) cli::cli_warn("No poll close time for {no_close}; their races are drawn as uncalled.")

# A state with two Senate races (a regular and a special) counts as called once both are, and takes
# the winners' party if they share one
by_state <- calls |>
  dplyr::summarise(
    races = dplyr::n(),
    hours_after_close = if (anyNA(hours_after_close)) NA_real_ else max(hours_after_close),
    party = if (dplyr::n_distinct(party) == 1) dplyr::first(party) else "Other",
    .by = state
  )
if (any(by_state$races > 1)) {
  cli::cli_inform("Two Senate races in {by_state$state[by_state$races > 1]}: shown as called once both are.")
}

status_levels <- c(names(ggmedsl::party_colors), "Not yet called", "No Senate race")
used_parties <- intersect(names(ggmedsl::party_colors), by_state$party)
# Gold is the brand fill for a non-party level, but it is also Independent's color
if ("Independent" %in% used_parties) cli::cli_warn("An Independent won; \"Not yet called\" shares its gold fill.")
fill_values <- c(ggmedsl::party_colors[used_parties], "Not yet called" = medsl_colors[["gold"]],
                 "No Senate race" = "#C4C4C4")
# every state and DC, so each map's legend carries every level whether or not a state holds it
all_states <- tibble::tibble(state = c(state.abb, "DC"))

fig_dir <- figure_dir("fig12")
fs::dir_create(fig_dir)
fs::file_delete(fs::dir_ls(fig_dir, glob = "*.png"))   # a time dropped from --hours shouldn't linger

for (i in seq_along(hours)) {
  h <- hours[i]
  label <- time_label(h)
  status <- all_states |>
    dplyr::left_join(by_state, by = "state") |>
    dplyr::mutate(status = dplyr::case_when(is.na(races) ~ "No Senate race",
                                            !is.na(hours_after_close) & hours_after_close <= h ~ party,
                                            .default = "Not yet called"),
                  status = factor(status, levels = intersect(status_levels, names(fill_values))))
  n_called <- sum(!is.na(by_state$hours_after_close) & by_state$hours_after_close <= h)

  p <- medsl_map_categorical(
    dplyr::select(status, state, status),
    category = "status", id = "state", regions = "states",
    values = fill_values, na_label = NA, legend_title = NULL
  ) +
    labs(
      title = paste("U.S. Senate Races Called by the AP", stringr::str_to_title(label), "After Polls Closed"),
      subtitle = paste0(format(as.Date(ELECTION_DATE), "%Y"), " general election, ", n_called, " of ",
                        sum(by_state$races), " races called"),
      caption = medsl_caption(source = "Associated Press"),
      tag = "Hours count from each state's first poll close."
    ) +
    note_theme +
    theme(legend.position = "bottom")

  out_file <- fs::path(fig_dir, figure_name("fig12", paste0("senate_called_", gsub(" ", "_", label), ".png"),
                                            panel = letters[i]))
  ggsave_medsl(out_file, p, width = 8, height = 5.5)
  message("Saved ", out_file)
}

readr::write_csv(
  calls |>
    dplyr::transmute(state, race_name, special, winner_party = party,
                     poll_close_et = format(poll_close, "%Y-%m-%d %H:%M"),
                     called_et = format(called_at, "%Y-%m-%d %H:%M"),
                     hours_after_poll_close = round(hours_after_close, 2)) |>
    dplyr::arrange(hours_after_poll_close),
  fs::path(fig_dir, figure_name("fig12", "senate_call_times.csv")), na = ""
)
