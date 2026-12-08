# Figure 11: how fast the AP called races in 2024 against 2026. For U.S. Senate, governor and U.S.
# House, the share of each year's races the AP had called by each hour after that state's first
# polls closed. Run from the repo root:
#   Rscript code/fig11_call_speed_2024_vs_2026.R                       # 2024 AP files in ~/Downloads
#   Rscript code/fig11_call_speed_2024_vs_2026.R --ap2024 <folder>     # folder with the 2024 files
#   Rscript code/fig11_call_speed_2024_vs_2026.R --hours 72            # x axis through 72 hours
#
# 2024 comes from AP's ap_metadata.json (office, race type, candidates) and ap_progress.json (each
# candidate's calledAt), keyed by raceID. 2026 comes from the latest AP contests and candidates
# files (ap_dir(), R/ap_snapshots.R). Both years are timed from the same clock time:
# helper_files/{ELECTION_FOLDER}_poll_close.csv (each state's first poll close), moved to 2024's
# election day. Races with fewer than two candidates are left out (AP calls them at poll close),
# as are Louisiana's 2024 non-partisan House contests. A race never called stays in the
# denominator, so a line that stops short of 100% means races still uncalled at the right edge.
# Writes one figure per office to outputs/fig11_call_speed/: fig11a_sen_, fig11b_gov_ and
# fig11c_house_call_speed_2024_vs_2026.png, and fig11_call_speed_2024_vs_2026.csv of every race.
source("setup.R")

opts <- parse_flags(commandArgs(trailingOnly = TRUE), c("ap2024", "hours"))
ap2024_dir <- opts$ap2024 %||% "~/Downloads"
max_hours <- as.numeric(opts$hours %||% 48)

offices <- c(sen = "U.S. Senate", gov = "Governor", house = "U.S. House")
years <- c("2024", "2026")
election_2024 <- as.Date("2024-11-05")

# Each state's first poll close: this year's file, moved to the 2024 election day for 2024
poll_close <- read_poll_close() |> dplyr::select(state, close_2026 = time)
poll_close$close_2024 <- poll_close$close_2026 - lubridate::days(as.Date(ELECTION_DATE) - election_2024)

# --- 2024: AP JSON -------------------------------------------------------------
meta <- jsonlite::read_json(fs::path_expand(fs::path(ap2024_dir, "ap_metadata.json")))
progress <- jsonlite::read_json(fs::path_expand(fs::path(ap2024_dir, "ap_progress.json")))

office_2024 <- c("U.S. Senate" = "sen", "Governor" = "gov", "U.S. House" = "house")
calls_2024 <- purrr::imap(meta, \(m, id) {
  if (!m$officeName %in% names(office_2024) || !m$raceType %in% c("General", "Special General")) return(NULL)
  winner <- purrr::keep(progress[[id]]$candidates, \(cand) identical(cand$winner, "X"))
  called <- if (length(winner)) winner[[1]]$calledAt else NA_character_
  tibble::tibble(
    year = "2024", race_id = id, state = m$statePostal, office = office_2024[[m$officeName]],
    district = m$seatNum %||% NA_character_, special = m$raceType == "Special General",
    candidates = length(m$candidates),
    called_at = lubridate::with_tz(lubridate::ymd_hms(called, quiet = TRUE), TZ)
  )
}) |>
  purrr::list_rbind()

# --- 2026: AP clean files ------------------------------------------------------
contests <- nanoparquet::read_parquet(file.path(ap_dir(), "ap_contests_latest.parquet"))
n_candidates <- nanoparquet::read_parquet(file.path(ap_dir(), "ap_candidates_latest.parquet")) |>
  dplyr::count(source_race_id, name = "candidates")
calls_2026 <- contests |>
  dplyr::filter(office %in% names(offices)) |>
  dplyr::left_join(n_candidates, by = "source_race_id") |>
  dplyr::transmute(
    year = "2026", race_id = source_race_id, state, office, district = as.character(district), special,
    candidates = dplyr::coalesce(candidates, 0L),
    called_at = dplyr::if_else(called %in% TRUE, lubridate::with_tz(source_called_at, TZ), as.POSIXct(NA, tz = TZ))
  )

# --- Hours from first poll close to the call -----------------------------------
calls <- dplyr::bind_rows(calls_2024, calls_2026) |>
  dplyr::filter(candidates >= 2) |>
  dplyr::left_join(poll_close, by = "state") |>
  dplyr::mutate(
    poll_close = dplyr::if_else(year == "2024", close_2024, close_2026),
    hours = as.numeric(difftime(called_at, poll_close, units = "hours"))
  ) |>
  dplyr::select(-close_2024, -close_2026)

no_close <- unique(calls$state[is.na(calls$poll_close)])
if (length(no_close)) cli::cli_warn("No poll close time for {no_close}; their races are left out.")
calls <- dplyr::filter(calls, !is.na(poll_close))

# Races in each office-year, for each figure's subtitle
counts <- dplyr::count(calls, office, year)

# Share of each office-year's races called by each minute; uncalled races never count as called
grid <- seq(0, max_hours, by = 1 / 60)
curves <- calls |>
  dplyr::summarise(
    share = list(purrr::map_dbl(grid, \(g) mean(!is.na(hours) & hours <= g))),
    .by = c(office, year)
  ) |>
  dplyr::mutate(hours = list(grid)) |>
  tidyr::unnest(c(hours, share))

# right-edge labels; two years within 6 points of each other are pulled apart so they don't overlap
ends <- curves |>
  dplyr::filter(hours == max(hours)) |>
  dplyr::mutate(
    close = abs(diff(range(share))) < 0.06,
    label_y = dplyr::if_else(close, share + dplyr::if_else(year == "2024", 0.035, -0.035), share),
    .by = office
  )
year_colors <- c("2024" = medsl_colors[["gold"]], "2026" = medsl_colors[["purple"]])

fig_dir <- figure_dir("fig11")
fs::dir_create(fig_dir)
fs::file_delete(fs::dir_ls(fig_dir, glob = "*.png"))   # e.g. the old single three-panel figure

for (i in seq_along(offices)) {
  o <- names(offices)[i]
  n <- counts$n[counts$office == o]
  p <- ggplot(dplyr::filter(curves, office == o), aes(hours, share, colour = year)) +
    geom_step(linewidth = 0.8) +
    geom_text(data = dplyr::filter(ends, office == o), aes(y = label_y, label = scales::percent(share, accuracy = 1)),
              hjust = 0, nudge_x = max_hours * 0.015, size = 2.6, show.legend = FALSE,
              family = theme_medsl()$text$family) +
    scale_colour_manual(values = year_colors, name = NULL) +
    scale_x_continuous(breaks = seq(0, max_hours, by = if (max_hours <= 24) 2 else 6),
                       expand = expansion(mult = c(0.01, 0.06))) +
    scale_y_continuous(labels = scales::percent, breaks = seq(0, 1, 0.25)) +
    coord_cartesian(ylim = c(0, 1), clip = "off") +
    labs(
      title = paste("Share of", offices[[o]], "Races Called by the AP, 2024 and 2026"),
      subtitle = paste0("General elections, ", n[1], " races in 2024 and ", n[2], " in 2026"),
      x = "Hours after first poll close", y = "Share of races called",
      caption = medsl_caption(source = "Associated Press"),
      tag = paste0("Uncontested races are left out. Right-edge labels are the share called by ", max_hours, " hours.")
    ) +
    theme_medsl() +
    note_theme +
    theme(legend.position = "top")

  out_file <- fs::path(fig_dir, figure_name("fig11", paste0(o, "_call_speed_2024_vs_2026.png"), panel = letters[i]))
  ggsave_medsl(out_file, p, width = 8, height = 4.5)
  message("Saved ", out_file)
}

readr::write_csv(
  calls |>
    dplyr::transmute(year, office, state, district, special, race_id,
                     poll_close_et = format(poll_close, "%Y-%m-%d %H:%M"),
                     called_et = format(called_at, "%Y-%m-%d %H:%M"),
                     hours_after_poll_close = round(hours, 2)) |>
    dplyr::arrange(year, office, hours_after_poll_close),
  fs::path(fig_dir, figure_name("fig11", "call_speed_2024_vs_2026.csv")), na = ""
)
