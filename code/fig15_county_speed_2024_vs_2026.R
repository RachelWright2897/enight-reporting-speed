# Figure 15: how fast the same counties counted in 2024 and 2026. For each county with
# timestamped snapshots in both years' clean files, the share of that year's final vote in the
# files at each pull, by hours since the state's polls closed.
#
# 2024 comes from ENR_2024_PATH (config.R), the older cbs-enr schema (race_name, jurisdiction,
# vote_mode, precinct_total); 2026 from this election's clean files. Only five states have 2024
# snapshots: Georgia and North Carolina statewide (every county), and a few counties in Arizona,
# Michigan and Pennsylvania (COUNTY_SPEED below). The contests differ by year, since the share is
# of each year's own final count: 2024 is the U.S. Senate race (the presidential race in Georgia and
# North Carolina, whose 2024 files have no Senate race), 2026 the U.S. Senate or governor race.
#
#   Rscript code/fig15_county_speed_2024_vs_2026.R                 # every state, cached series if any
#   Rscript code/fig15_county_speed_2024_vs_2026.R --cache off     # reread every snapshot (slow)
#   Rscript code/fig15_county_speed_2024_vs_2026.R --hours 12      # fig15b at 12 hours, not 4
#   Rscript code/fig15_county_speed_2024_vs_2026.R --state GA,NC   # only these states; file names get _GA_NC
#
# Writes to outputs/fig15_county_speed_2024_vs_2026/:
#   fig15a_county_share_reported_2024_vs_2026.png  share of the final vote reported over time, one
#                                                  panel per named county plus Georgia and North
#                                                  Carolina statewide
#   fig15b_GA_NC_share_at_{h}h_2024_vs_2026.png     every Georgia and North Carolina county's share at
#                                                  {h} hours, 2024 against 2026
#   fig15_county_speed_2024_vs_2026.csv            every county and year: final votes, hours to 50%,
#                                                  90% and 99%, share at 1, 4, 12, 48 and 168 hours
# The per-county series is cached in outputs/cache/fig15_county_series.parquet.
source("setup.R")
library(ggplot2)
library(scales)
library(ggmedsl)

medsl_fonts(dpi = 300)

opts <- parse_flags(commandArgs(trailingOnly = TRUE), c("cache", "hours", "state"))
scatter_hours <- as.numeric(opts$hours %||% 4)

# counties NA: every county in the state's statewide feed. Pima (AZ) has 2024 files too, but they
# hold no votes until 7:34 PM ET on Nov 6, though Pima reported on election night, so it's left out.
COUNTY_SPEED <- tibble::tribble(
  ~state, ~counties,                         ~race_2024,  ~contest_2026,
  "GA",   NA,                                "President", "sen",
  "NC",   NA,                                "President", "sen",
  "AZ",   "maricopa",                        "Senate",    "gov",
  "MI",   "eaton,ingham,macomb,oakland",     "Senate",    "sen",
  "PA",   "allegheny,delaware,philadelphia", "Senate",    "gov"
)
# --state keeps only some states; their figures and table get a _{states} suffix so the full set stays
pick_states <- if (is.null(opts$state)) NULL else toupper(flag_list(opts$state))
if (!is.null(pick_states)) {
  unknown <- setdiff(pick_states, COUNTY_SPEED$state)
  if (length(unknown)) cli::cli_abort("{.arg --state} takes {.or {COUNTY_SPEED$state}}, not {unknown}.")
  COUNTY_SPEED <- dplyr::filter(COUNTY_SPEED, state %in% pick_states)
}
state_suffix <- if (is.null(pick_states)) "" else paste0("_", paste(COUNTY_SPEED$state, collapse = "_"))
with_suffix <- \(file) sub("(\\.[a-z]+)$", paste0(state_suffix, "\\1"), file)

election_2024 <- as.Date("2024-11-05")
benchmark_hours <- c(1, 4, 12, 48, 168)
# Years are non-partisan series: fig11's pair, so the two years look alike in every figure
year_colors <- c("2024" = medsl_colors[["gold"]], "2026" = medsl_colors[["purple"]])

key <- \(x) gsub("[^a-z]", "", tolower(x))
file_time <- \(f) ymd_hms(str_extract(basename(f), ts_regex), tz = TZ)

#' Timestamped parquet files of one feed: the statewide feed ({ST}_{timestamp}) when county is
#' NA, else that county's ({ST}_{county}_{timestamp}, any case)
feed_files <- function(dir, state, county = NA) {
  stem <- if (is.na(county)) state else paste0(state, "_", county)
  list.files(dir, paste0("^", stem, "_", ts_regex, "\\.parquet$"), full.names = TRUE, ignore.case = TRUE)
}

#' One 2024 snapshot: votes by county in race_2024 (over- and undervotes left out)
read_2024 <- function(f, race) {
  # a few files hold a county's raw precinct export instead (Pima's of 2025-03-25)
  if (!"race_name" %in% nanoparquet::read_parquet_schema(f)$name) {
    cli::cli_alert_warning("Skipping {basename(f)}: not in the snapshot schema")
    return(NULL)
  }
  nanoparquet::read_parquet(f, col_select = c("race_name", "jurisdiction", "vote_mode", "precinct_total")) |>
    filter(race_name == race, vote_mode != "Overvote/Undervote") |>
    # Maricopa's files store counts as text
    summarise(votes = sum(as.numeric(precinct_total), na.rm = TRUE), .by = jurisdiction) |>
    transmute(county = jurisdiction, votes, time = file_time(f))
}

#' One 2026 snapshot: votes by county in contest. A statewide feed names counties by their CBS
#' code (the county's alphabetical index in the state, as in add_county_names()); a county
#' feed by its file name.
read_2026 <- function(f, state, contest, county = NA) {
  d <- read_snapshot_file(f) |> filter(.data$contest == .env$contest)
  if (!is.na(county)) {
    return(tibble(county = tools::toTitleCase(county), votes = sum(d$votes, na.rm = TRUE), time = file_time(f)))
  }
  names <- usmap::countypop |>
    filter(abbr == state) |>
    arrange(county) |>
    transmute(code = str_pad(row_number(), 3, pad = "0"),
              county = str_remove(county, " (County|Parish|Borough|Census Area|Municipality)$"))
  d |>
    mutate(code = str_split_i(geo, "_", 2)) |>
    summarise(votes = sum(votes, na.rm = TRUE), .by = code) |>
    left_join(names, by = "code") |>
    transmute(county = coalesce(county, paste("County", code)), votes, time = file_time(f))
}

#' Every pull from election day on for one state and year, one row per county x pull. A named
#' county is read from its own feed where it has one, else from the state's statewide feed
#' (Arizona's 2026 files are statewide, its 2024 files by county).
read_state_year <- function(row, year) {
  counties <- if (is.na(row$counties)) NULL else flag_list(row$counties)
  dir <- if (year == "2024") {
    file.path(ENR_2024_PATH, row$state, "clean")
  } else {
    # the first of the CBS and MEDSL election folders that exists, as race_run() picks
    roots <- c(CBS_DATA_PATH, MEDSL_DATA_PATH)
    dirs <- file.path(roots[nzchar(roots)], ELECTION_FOLDER)
    file.path(dirs[fs::dir_exists(dirs)][1], row$state, "clean")
  }
  start <- if (year == "2024") election_2024 else as.Date(ELECTION_DATE)
  feeds <- if (is.null(counties)) NA_character_ else counties
  own <- !is.na(feeds) & purrr::map_int(feeds, \(c) length(feed_files(dir, row$state, c))) > 0
  feeds <- unique(c(feeds[own], if (!all(own)) NA_character_))

  out <- purrr::map(feeds, \(c) {
    files <- feed_files(dir, row$state, c)
    files <- files[as.Date(file_time(files), tz = TZ) >= start]
    cli::cli_alert_info("{row$state} {if (is.na(c)) 'statewide' else c} {year}: {length(files)} pull{?s}")
    purrr::map(files, \(f) if (year == "2024") read_2024(f, row$race_2024) else read_2026(f, row$state, row$contest_2026, c),
               .progress = TRUE)
  }) |>
    purrr::list_flatten() |>
    purrr::list_rbind()
  if (!is.null(counties)) out <- filter(out, key(county) %in% key(counties))
  mutate(out, state = row$state, year = year)
}

#' A county's running total, one pull for each new high from poll close on. The last pull is
#' taken as the final count. Dropped:
#'   - pulls before polls closed: none of these states report earlier, so votes there are test data
#'     or a mis-stamped copy
#'   - pulls more than broken_drop above the final, an overcount: Georgia's 2024 pulls of Nov 7-18
#'     repeat many precincts' totals in every vote-method row, up to 2.6 times the certified total
#'   - pulls that don't set a new high: resets to zero, partial scrapes, and replays. Michigan's and
#'     Pennsylvania's 2024 folders hold copies of the night's pulls stamped 5 hours early or late
#'     (Eaton's 9:20 PM pull is also filed at 4:20 PM and 2:20 AM, Allegheny's 8:00 PM pull at
#'     1:00 AM); every copy's file name or internal timestamp agrees the earliest one after poll
#'     close is the real time, and that's the one a new high keeps. A step line drawn from these
#'     is the same one the full series would draw, less the dips.
clean_series <- function(s, close) {
  s <- arrange(s, time) |> filter(time >= close)
  if (nrow(s) == 0) return(s)
  s <- filter(s, votes <= (1 + broken_drop) * last(votes))
  filter(s, votes > dplyr::lag(cummax(votes), default = -1))
}

# --- Read (or reuse) every county's series ----------------------------------------------------
cache_file <- cache_dir("fig15_county_series.parquet")
if (file.exists(cache_file) && !identical(opts$cache, "off")) {
  cli::cli_alert_info("Reusing {cache_file}; --cache off rereads the snapshots")
  series <- nanoparquet::read_parquet(cache_file) |> mutate(time = with_tz(time, TZ))
} else {
  # each state and year is kept as it's read, so a failure part way doesn't mean rereading the rest
  part_dir <- cache_dir("fig15_parts")
  fs::dir_create(part_dir)
  series <- purrr::map(seq_len(nrow(COUNTY_SPEED)), \(i) {
    purrr::map(c("2024", "2026"), \(y) {
      part <- fs::path(part_dir, paste0(COUNTY_SPEED$state[i], "_", y, ".parquet"))
      if (file.exists(part) && !identical(opts$cache, "off")) return(nanoparquet::read_parquet(part))
      d <- read_state_year(COUNTY_SPEED[i, ], y)
      nanoparquet::write_parquet(d, part)
      d
    }) |> purrr::list_rbind()
  }) |> purrr::list_rbind()
  # a --state run reads only some states, so it leaves the full cache (and the parts) alone
  if (is.null(pick_states)) {
    nanoparquet::write_parquet(series, cache_file)
    fs::dir_delete(part_dir)
  }
}

# only the counties COUNTY_SPEED names now (the cache may hold ones since left out)
wanted <- COUNTY_SPEED |>
  mutate(county_key = purrr::map(counties, \(c) if (is.na(c)) NA_character_ else key(flag_list(c)))) |>
  tidyr::unnest(county_key) |>
  select(state, county_key)
series <- series |>
  filter(state %in% wanted$state) |>
  filter(key(county) %in% wanted$county_key[wanted$state == state[1]] | all(is.na(wanted$county_key[wanted$state == state[1]])),
         .by = state)

close <- read_poll_close() |> select(state, close_2026 = time)
close$close_2024 <- close$close_2026 - lubridate::days(as.Date(ELECTION_DATE) - election_2024)
close_for <- \(state, year) {
  r <- close[close$state == state, ]
  if (year == "2024") r$close_2024 else r$close_2026
}

# match county names across years ("DeKalb" / "Dekalb", "St. Clair" / "St Clair"), keeping 2026's
series <- series |>
  mutate(county_key = key(county)) |>
  mutate(county = coalesce(county[year == "2026"][1], county[1]), .by = c(state, county_key)) |>
  summarise(votes = sum(votes), .by = c(state, county, county_key, year, time)) |>
  group_by(state, county, year)
pulls_before <- count(ungroup(series), state, year, name = "before")
series <- series |>
  group_modify(\(s, k) clean_series(s, close_for(k$state, k$year))) |>
  ungroup()
dropped_pulls <- count(series, state, year, name = "after") |>
  left_join(pulls_before, by = c("state", "year")) |>
  filter(after < before)
for (i in seq_len(nrow(dropped_pulls))) {
  cli::cli_alert_info("{dropped_pulls$state[i]} {dropped_pulls$year[i]}: dropped {dropped_pulls$before[i] - dropped_pulls$after[i]} county pull{?s} (before poll close, above the final count, or no new high)")
}

both <- series |> distinct(state, county, year) |> count(state, county) |> filter(n == 2)
dropped <- series |> distinct(state, county) |> anti_join(both, by = c("state", "county"))
if (nrow(dropped)) cli::cli_alert_warning("In one year only, left out: {paste(dropped$state, dropped$county)}")

shares <- series |>
  semi_join(both, by = c("state", "county")) |>
  left_join(close, by = "state") |>
  mutate(final = last(votes, order_by = time), .by = c(state, county, year)) |>
  filter(final > 0) |>
  mutate(close = if_else(year == "2024", close_2024, close_2026),
         hours = as.numeric(difftime(time, close, units = "hours")),
         share = votes / final) |>
  select(state, county, year, time, hours, votes, final, share)

# --- Table: every county and year ------------------------------------------------------------
hours_to <- \(h, s, p) if (any(s >= p)) min(h[s >= p]) else NA_real_
share_at <- \(h, s, at) if (any(h <= at)) s[max(which(h <= at))] else 0
contest_of <- \(state, year) {
  r <- COUNTY_SPEED[match(state, COUNTY_SPEED$state), ]
  if_else(year == "2024", r$race_2024, c(sen = "Senate", gov = "Governor")[r$contest_2026])
}
table <- shares |>
  arrange(time) |>
  summarise(
    final_votes = first(final), pulls = n(),
    hours_to_50 = hours_to(hours, share, 0.5), hours_to_90 = hours_to(hours, share, 0.9),
    hours_to_99 = hours_to(hours, share, 0.99),
    !!!rlang::set_names(lapply(benchmark_hours, \(b) rlang::expr(share_at(hours, share, !!b))),
                        paste0("share_at_", benchmark_hours, "h")),
    .by = c(state, county, year)
  ) |>
  mutate(contest = contest_of(state, year), .after = year) |>
  arrange(state, county, year)

fig_dir <- figure_dir("fig15")
fs::dir_create(fig_dir)
readr::write_csv(mutate(table, across(where(is.double), \(x) round(x, 3))),
                 fs::path(fig_dir, with_suffix(figure_name("fig15", "county_speed_2024_vs_2026.csv"))))

caption <- medsl_caption(source = "state and county election websites")
# which contest each year, built from COUNTY_SPEED so a --state run names only its own states
contest_phrase <- \(contests, labels) {
  by <- split(COUNTY_SPEED$state, contests)
  paste(purrr::imap_chr(by, \(st, c) paste(labels[[c]], "in", knitr::combine_words(st))), collapse = "; ")
}
contest_note <- paste0("2024: ", contest_phrase(COUNTY_SPEED$race_2024, c(President = "president", Senate = "U.S. Senate")),
                       ". 2026: ", contest_phrase(COUNTY_SPEED$contest_2026, c(sen = "U.S. Senate", gov = "governor")), ".\n",
                       "Share of each year's final count in the results files.")
note_theme <- theme(plot.tag.position = c(0.99, 0.015),
                    plot.tag = element_text(size = 7, colour = "#666666", hjust = 1, vjust = 0, lineheight = 1.1))

# --- 15a: share reported over time, named counties and the two statewide feeds ----------------
state_names <- c(GA = "Georgia", NC = "North Carolina")
# a state's running total at each of its pulls: every county's last count carried forward, since a
# county's series keeps only the pulls that raised it
state_total <- function(d) {
  grid <- sort(unique(d$hours))
  carried <- purrr::map(split(d, d$county), \(c) {
    c <- arrange(c, hours)
    i <- findInterval(grid, c$hours)
    ifelse(i == 0, 0, c$votes[pmax(i, 1)])
  })
  tibble(hours = grid, votes = Reduce(`+`, carried), final = sum(d$final[!duplicated(d$county)]),
         counties = length(carried))
}
statewide <- shares |>
  filter(state %in% names(state_names)) |>
  group_by(state, year) |>
  group_modify(\(d, k) state_total(d)) |>
  ungroup() |>
  mutate(share = votes / final, panel = paste0(state_names[state], ", all ", counties, " counties"))
named <- shares |>
  filter(!state %in% names(state_names)) |>
  mutate(panel = paste0(county, " County, ", state))
lines <- bind_rows(statewide, named) |> filter(hours >= 0)
panel_order <- c(unique(statewide$panel), sort(unique(named$panel)))
lines <- mutate(lines, panel = factor(panel, levels = panel_order))

hour_breaks <- c(0, 1, 2, 4, 8, 12, 24, 48, 96, 168, 336)
p_a <- ggplot(lines, aes(hours, share, color = year)) +
  geom_step(linewidth = 0.8) +
  facet_wrap(~panel, ncol = min(4, length(panel_order))) +
  scale_color_manual(values = year_colors, name = NULL) +
  scale_x_continuous(trans = pseudo_log_trans(sigma = 1, base = 10), breaks = hour_breaks,
                     labels = \(h) ifelse(h >= 24, paste0(h / 24, "d"), h)) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  coord_cartesian(xlim = c(0, 336)) +
  labs(title = "Share of Final Vote Reported After Polls Closed, 2024 and 2026",
       subtitle = if (nrow(named)) "Counties with results files in both years" else
         paste("Every county in", knitr::combine_words(state_names[COUNTY_SPEED$state])),
       x = "Hours since polls closed (log scale; d = days)", y = "Share of final vote reported",
       caption = caption, tag = contest_note) +
  theme_medsl() +
  note_theme +
  theme(legend.position = "top", panel.spacing.x = unit(1.2, "lines"),
        axis.text.x = element_text(size = 7), plot.margin = margin(10, 10, 24, 10))
n_rows <- ceiling(length(panel_order) / 4)
ggsave_medsl(fresh_figure(fig_dir, with_suffix(figure_name("fig15", "county_share_reported_2024_vs_2026.png", panel = "a"))),
             p_a, width = if (length(panel_order) < 4) 4 + 3.2 * length(panel_order) else 11, height = 2.5 + 2.75 * n_rows)

# --- 15b: every Georgia and North Carolina county at one benchmark, 2024 against 2026 ----------
# (a --state run without either state has no 15b)
if (any(names(state_names) %in% COUNTY_SPEED$state)) {
at <- shares |>
  filter(state %in% names(state_names)) |>
  arrange(time) |>
  summarise(share = share_at(hours, share, scatter_hours), final = first(final), .by = c(state, county, year)) |>
  tidyr::pivot_wider(names_from = year, values_from = c(share, final)) |>
  mutate(state_name = state_names[state], change = share_2026 - share_2024)
# the counties that moved most each way, named
labeled <- at |>
  filter(final_2026 >= quantile(final_2026, 0.5), .by = state) |>
  slice_max(abs(change), n = 5, by = state) |>
  mutate(text = paste0(county, " (", comma(final_2026, scale = 1e-3, accuracy = 1), "K)"))
hours_label <- paste(scatter_hours, if (scatter_hours == 1) "hour" else "hours")
p_b <- ggplot(at, aes(share_2024, share_2026)) +
  geom_abline(slope = 1, intercept = 0, color = "#444444", linewidth = 0.4, linetype = "dashed") +
  geom_point(aes(size = final_2026), color = medsl_colors[["navy"]], alpha = 0.55) +
  ggrepel::geom_text_repel(data = labeled, aes(label = text), family = theme_medsl()$text$family, size = 2.6,
                           color = "#444444", seed = 1, min.segment.length = 0, box.padding = 0.6,
                           force = 3, max.overlaps = Inf, direction = "y", hjust = 0,
                           # down from points near the top, up from points near the bottom
                           nudge_y = ifelse(labeled$share_2026 > 0.5, -0.12, 0.12),
                           xlim = c(0.04, 0.96), ylim = c(0.04, 0.92)) +
  facet_wrap(~state_name) +
  scale_size_area(max_size = 6, labels = label_number(scale_cut = cut_short_scale()), name = "2026 votes") +
  scale_x_continuous(labels = percent, limits = c(0, 1)) +
  scale_y_continuous(labels = percent, limits = c(0, 1)) +
  coord_equal() +
  labs(title = paste("Share of Final Vote Reported", tools::toTitleCase(hours_label), "After Polls Closed by County"),
       subtitle = paste(knitr::combine_words(state_names[intersect(names(state_names), COUNTY_SPEED$state)]), "counties, 2024 and 2026"),
       x = paste("Share reported", hours_label, "after polls closed, 2024"),
       y = paste("Share reported", hours_label, "after polls closed, 2026"),
       caption = caption,
       tag = paste0("Above the dashed line: further along in 2026. Named: the five counties of above-median size\n",
                    "that changed most, in each state (2026 votes). 2024: presidential race; 2026: U.S. Senate race.")) +
  theme_medsl() +
  note_theme +
  theme(legend.position = "right", plot.margin = margin(10, 10, 24, 10))
b_states <- intersect(names(state_names), COUNTY_SPEED$state)
ggsave_medsl(fresh_figure(fig_dir, figure_name("fig15", paste0(paste(b_states, collapse = "_"), "_share_at_", scatter_hours, "h_2024_vs_2026.png"), panel = "b")),
             p_b, width = 10, height = 6)
}

# --- Summary in the console ---------------------------------------------------------------------
table |>
  summarise(counties = n(), median_hours_to_90 = median(hours_to_90, na.rm = TRUE),
            median_share_at_4h = median(share_at_4h), .by = c(state, year)) |>
  print()
cli::cli_alert_success("Wrote figure 15 to {fig_dir}")
