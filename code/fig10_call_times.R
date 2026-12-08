# Figure 10: when the AP called each U.S. Senate or governor race, against when that state's first
# polls closed. Reads the latest AP contests and candidates files (ap_dir(), R/ap_snapshots.R) and
# draws one figure per office, one row per race. Run from the repo root:
#   Rscript code/fig10_call_times.R                 # U.S. Senate
#   Rscript code/fig10_call_times.R --race gov      # governor
#   Rscript code/fig10_call_times.R --race sen,gov  # both, one figure each
# Writes outputs/fig10_call_times/fig10_{race}_call_times.png, and a .csv of the call times beside each.
source("setup.R")

opts <- parse_flags(commandArgs(trailingOnly = TRUE), "race")
call_time_offices <- c(sen = "U.S. Senate", gov = "Governor's")
races <- flag_list(opts$race) %||% "sen"
bad <- setdiff(races, names(call_time_offices))
if (length(bad) > 0) cli::cli_abort("{.arg --race} takes {.val {names(call_time_offices)}}, not {.val {bad}}.")

contests <- nanoparquet::read_parquet(file.path(ap_dir(), "ap_contests_latest.parquet"))
candidates <- nanoparquet::read_parquet(file.path(ap_dir(), "ap_candidates_latest.parquet"))
poll_close <- read_poll_close()

party_lookup <- c(dem = "Democrat", rep = "Republican", ind = "Independent", grn = "Green", lib = "Libertarian")
winners <- candidates |>
  dplyr::filter(winner %in% TRUE) |>
  dplyr::distinct(source_race_id, party) |>
  dplyr::mutate(party = dplyr::coalesce(party_lookup[party], "Other"))

# Election night runs 6 PM to 4 AM ET. Races called after that, or not called, are drawn at the
# right edge with their call date.
night_start <- lubridate::ymd_hm(paste(ELECTION_DATE, "18:00"), tz = TZ)
night_end <- night_start + lubridate::hours(10)
edge <- night_end + lubridate::minutes(20)

# One office's races: state, label, party, poll_close, called_at, and where each call is drawn
call_times <- function(race) {
  contests |>
    dplyr::filter(office == race) |>
    dplyr::left_join(winners, by = "source_race_id") |>
    dplyr::left_join(dplyr::select(poll_close, state, poll_close = time), by = "state") |>
    dplyr::mutate(
      called_at = dplyr::if_else(called %in% TRUE, lubridate::with_tz(source_called_at, TZ), as.POSIXct(NA, tz = TZ)),
      party = dplyr::if_else(is.na(called_at), NA_character_, party),
      label = paste0(state.name[match(state, state.abb)], ifelse(special, " (special)", "")),
      late = is.na(called_at) | called_at > night_end,
      x_call = dplyr::if_else(late, edge, called_at),
      late_label = dplyr::case_when(
        is.na(called_at) ~ "Not called",
        late ~ gsub(" +", " ", format(called_at, "%b. %e, %l:%M %p")),
      ),
      # earliest call at the top; uncalled races last
      label = factor(label, levels = rev(label[order(is.na(called_at), called_at)]))
    )
}

plot_call_times <- function(calls, race) {
  ggplot(calls, aes(y = label)) +
    geom_segment(aes(x = poll_close, xend = x_call, yend = label), colour = "#BDBDBD", linewidth = 0.6) +
    geom_point(aes(x = poll_close, shape = "First polls close"), colour = "#666666", fill = "white", size = 2, stroke = 0.6) +
    geom_point(data = dplyr::filter(calls, !is.na(called_at)), aes(x = x_call, colour = party, shape = "AP call"), size = 2.6) +
    geom_text(
      data = dplyr::filter(calls, late), aes(x = x_call, label = late_label),
      hjust = 0, nudge_x = 900, size = 2.6, colour = "#444444", family = theme_medsl()$text$family
    ) +
    scale_colour_party(name = "Winner's party") +
    scale_shape_manual(name = NULL, values = c("First polls close" = 21, "AP call" = 16),
                       breaks = c("First polls close", "AP call")) +
    scale_x_datetime(
      breaks = seq(night_start, night_end, by = "1 hour"),
      labels = function(x) gsub("^0", "", format(x, "%I %p", tz = TZ)),
      limits = c(night_start, night_end + lubridate::hours(3)), expand = expansion(mult = c(0.01, 0))
    ) +
    guides(shape = guide_legend(order = 1, override.aes = list(colour = c("#666666", "#666666"))),
           colour = guide_legend(order = 2)) +
    labs(
      title = paste("Time the AP Called Each", call_time_offices[[race]], "Race"),
      subtitle = paste(format(as.Date(ELECTION_DATE), "%Y"), "general election, Eastern time"),
      x = "Time of AP call (ET)", y = NULL,
      caption = medsl_caption(source = "Associated Press"),
      tag = "Races called after election night sit at the right edge,\nlabeled with their call date. Open circles mark the earliest\npoll close in each state."
    ) +
    theme_medsl() +
    theme(
      legend.position = "top",
      panel.grid.major.y = element_blank(),
      axis.title.x = element_text(margin = margin(t = 6, b = 30)),
      plot.tag.position = c(0.99, 0.015),
      plot.tag = element_text(size = 7, colour = "#666666", hjust = 1, vjust = 0, lineheight = 1.1)
    )
}

fig_dir <- figure_dir("fig10")
for (race in races) {
  calls <- call_times(race)
  if (nrow(calls) == 0) {
    cli::cli_warn("AP has no {race} races; skipped.")
    next
  }
  out_file <- fresh_figure(fig_dir, figure_name("fig10", paste0(race, "_call_times.png")))
  # about a quarter inch per race, plus room for the title, legend and caption
  ggsave_medsl(out_file, plot_call_times(calls, race), width = 8, height = 2.4 + 0.16 * nrow(calls))
  readr::write_csv(
    dplyr::transmute(calls, state, race_name, winner_party = party,
                     poll_close_et = format(poll_close, "%Y-%m-%d %H:%M"),
                     called_et = format(called_at, "%Y-%m-%d %H:%M"),
                     minutes_after_poll_close = round(as.numeric(difftime(called_at, poll_close, units = "mins")))) |>
      dplyr::arrange(called_et),
    sub("\\.png$", ".csv", out_file), na = ""
  )
  message("Saved ", out_file)
}
