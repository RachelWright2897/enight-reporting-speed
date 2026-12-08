# Rewrites the 2024 general's clean files (ENR_2024_PATH in config.R: the older cbs-enr schema
# with race_name, jurisdiction, precinct_id, vote_mode, precinct_total) in this election's schema
# (contest, method, geo, votes), so the race scripts in code/ can read 2024 too. One contest at a
# time; the copies go to outputs/data/enr_2024/24_general/{ST}/clean/.
#
#   Rscript code/convert_2024_files.R --state GA --race pres
#
# Then run a race script against them, for example figure 5:
#   CBS_DATA_PATH=outputs/data/enr_2024 CBS_ELECTION_FOLDER=24_general ELECTION_DATE=2024-11-05 \
#     AP_CLEAN_PATH=none Rscript code/fig05_method_counted.R --state GA --race pres
# (helper_files/24_general_poll_close.csv gives 2024's poll close; there are no 2024 AP snapshots
# in the 2026 layout, so AP_CLEAN_PATH=none leaves AP's percent off the caption.)
#
# Pulls whose total runs more than broken_drop above the last pull, or where a vote method's count
# falls back, are dropped (see below): Georgia's
# Nov 7-18 2024 pulls repeat precinct totals across method rows (up to 2.6 times the certified count).
source("setup.R")

opts <- parse_flags(commandArgs(trailingOnly = TRUE), c("state", "race"))
states <- flag_list(opts$state, upper = TRUE) %||% cli::cli_abort("Give {.arg --state}, e.g. {.code --state GA}.")
contest <- opts$race %||% "pres"
race_names <- c(pres = "President", sen = "Senate", gov = "Governor")
if (!contest %in% names(race_names)) cli::cli_abort("{.arg --race} takes {.or {names(race_names)}}.")

methods <- c("Election Day" = "eday", "Early Voting" = "early", "Absentee/Mail" = "mail", "Provisional" = "prov")
parties <- c(Democrat = "dem", Democratic = "dem", Republican = "rep", Libertarian = "lib", Green = "grn")
out_root <- fs::path(OUTPUT_DIR, "data", "enr_2024", "24_general")

for (st in states) {
  src <- fs::path(ENR_2024_PATH, st, "clean")
  files <- fs::dir_ls(src, regexp = paste0("/", st, "_", ts_regex, "\\.parquet$"))
  if (!length(files)) { cli::cli_alert_warning("No statewide {st} files in {src}"); next }
  cli::cli_alert_info("{st}: reading {length(files)} file{?s}")

  pulls <- purrr::map(files, \(f) {
    if (!"race_name" %in% nanoparquet::read_parquet_schema(f)$name) return(NULL)
    d <- nanoparquet::read_parquet(f, col_select = c("race_name", "candidate_name", "candidate_party",
                                                     "jurisdiction", "precinct_id", "vote_mode", "precinct_total"))
    d <- d[!is.na(d$race_name) & d$race_name == race_names[[contest]], ]
    if (!nrow(d)) return(NULL)
    d$time <- lubridate::ymd_hms(stringr::str_extract(basename(f), ts_regex), tz = TZ)
    d
  }) |> purrr::compact()
  if (!length(pulls)) { cli::cli_alert_warning("{st}: no {race_names[[contest]]} race in the files"); next }

  # Two kinds of broken pull. (1) The total runs past the last pull's (Georgia's from Nov 7, 3:40 PM,
  # repeat precinct totals across method rows). (2) A method's count falls back from what earlier
  # pulls had by more than 5% of the vote: Georgia's Jan 2025 file has the right total but not the right split by method
  # (2.4M early in-person votes against 3.7M on election night).
  by_method <- purrr::map(pulls, \(d) tapply(as.numeric(d$precinct_total), d$vote_mode, sum, na.rm = TRUE))
  totals <- purrr::map_dbl(by_method, sum)
  keep <- totals <= (1 + broken_drop) * dplyr::last(totals)
  over <- sum(!keep)
  high <- c()
  for (i in which(keep)) {
    m <- by_method[[i]]
    seen <- high[names(m)]
    # a method falling back by more than 5% of the whole vote; smaller moves between methods are
    # counties reclassifying ballots (North Carolina moved ~86K from absentee to early on Nov 8, 2024)
    if (any(!is.na(seen) & seen - m > 0.05 * totals[i])) { keep[i] <- FALSE; next }
    high[names(m)] <- pmax(dplyr::coalesce(seen, 0), m)
  }
  if (over) cli::cli_alert_info("{st}: dropped {over} pull{?s} above the last pull's total ({format(dplyr::last(totals), big.mark = ',')} votes)")
  if (sum(!keep) > over) cli::cli_alert_info("{st}: dropped {sum(!keep) - over} pull{?s} where a vote method's count fell back")
  last_kept <- max(which(keep))
  cli::cli_alert_info("{st}: last pull kept {format(pulls[[last_kept]]$time[1], '%b %d %H:%M')}, {round(100 * totals[last_kept] / dplyr::last(totals), 1)}% of the last file's total")

  # geo as this election's files write it: {st}_{county number, alphabetical}_{precinct}
  counties <- sort(unique(unlist(purrr::map(pulls, \(d) unique(d$jurisdiction)))))
  out_dir <- fs::path(out_root, st, "clean")
  if (fs::dir_exists(out_dir)) fs::file_delete(fs::dir_ls(out_dir, glob = "*.parquet"))
  fs::dir_create(out_dir)
  for (d in pulls[keep]) {
    out <- tibble::tibble(
      state = st, election = as.Date("2024-11-05"), jurisdiction = tolower(st), contest = contest,
      district = NA_integer_, candidate = tolower(d$candidate_name),
      party = dplyr::coalesce(parties[d$candidate_party], "oth"),
      time = d$time, stage = 5L,
      method = dplyr::coalesce(methods[d$vote_mode], "other"),
      geo = paste0(tolower(st), "_", sprintf("%03d", match(d$jurisdiction, counties)), "_", d$precinct_id),
      votes = as.numeric(d$precinct_total)
    )
    nanoparquet::write_parquet(out, fs::path(out_dir, paste0(st, "_", format(d$time[1], "%Y_%m_%d_%H_%M_%S"), ".parquet")))
  }
  cli::cli_alert_success("{st}: wrote {sum(keep)} {contest} pull{?s} to {out_dir}")
}
