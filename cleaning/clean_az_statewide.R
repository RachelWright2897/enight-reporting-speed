# Clean a local Arizona Enhanced Voting export for every statewide candidate race, with enightdata's own
# Arizona cleaner (scrape_az), the same way clean_az.R does. general_contest() recognizes only governor,
# U.S. Senate and U.S. House, so the other statewide offices are added here:
#   sos Secretary of State, ag Attorney General, treas State Treasurer,
#   supt Superintendent of Public Instruction, mine State Mine Inspector,
#   corpcom Corporation Commissioner (vote for 2)
# Ballot measures, judicial retention, legislative and U.S. House races are left out.
# enightdata's code is sourced from the local checkout; only cbs_county_id() is stood in for.
#
#   Rscript cleaning/clean_az_statewide.R <export.json> data/az_final
# writes <out_root>/AZ/clean/AZ_{timestamp}.parquet and .csv, the layout the reporting-speed
# scripts read with --folder <out_root>.
#
# The export is https://app.enhancedvoting.com/cdn/results/Arizona/export-110326GeneralElection.json,
# the data behind https://app.enhancedvoting.com/results/public/Arizona/elections/110326GeneralElection
args <- commandArgs(trailingOnly = TRUE)
src <- args[1]; out_root <- args[2]
if (is.na(src) || is.na(out_root)) stop("Usage: Rscript cleaning/clean_az_statewide.R <export.json> <out_root>")
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(purrr); library(lubridate)
  library(glue); library(tibble)
})
repo <- path.expand("~/Desktop/repositories/enightdata/R")
for (f in c("aaa.R", "general.R", "general-platforms.R", "scrapers.R", "scrape-az.R")) {
  sys.source(file.path(repo, f), envir = globalenv())
}
scratch <- tempfile("ev_"); dir.create(scratch)
the$path_dropbox <- scratch          # scrape_ev copies the "download" here, not to Dropbox
the$election_folder <- "ev"
the$election_date <- "2026-11-03"

# CBS county codes: each county's alphabetical index within the state
az_counties <- c("Apache", "Cochise", "Coconino", "Gila", "Graham", "Greenlee", "La Paz", "Maricopa",
                 "Mohave", "Navajo", "Pima", "Pinal", "Santa Cruz", "Yavapai", "Yuma")
cbs_county_id <- function(state, county) {
  sprintf("%03d", match(.county_key(county), .county_key(az_counties)))
}

# Timestamp exactly as ev_timestamp(): createdAt, floored to the second, in ET
created <- jsonlite::fromJSON(src)$createdAt
ts <- created |> ymd_hms() |> floor_date("second") |> with_tz("America/New_York") |>
  format("%Y_%m_%d_%H_%M_%S")

# Keep governor and the other statewide offices; drop everything else general_contest() keeps
statewide_offices <- c(
  "secretary of state" = "sos", "attorney general" = "ag", "state treasurer" = "treas",
  "superintendent of public instruction" = "supt", "state mine inspector" = "mine",
  "corporation commissioner" = "corpcom"
)
orig_contest <- general_contest
general_contest <- function(race_name) {
  out <- orig_contest(race_name)
  x <- str_squish(tolower(race_name))
  case_when(
    out %in% "gov" ~ "gov",
    x %in% names(statewide_offices) ~ unname(statewide_offices[x]),
    .default = NA_character_
  )
}
# Governor uses enightdata's own candidate list (it splits the running-mate ticket); candidates in the
# other races fall back to format_candidate() and the export's party, which match_candidate() does itself.
d <- scrape_ev(state = "AZ", path = paste0("file://", normalizePath(src)), timestamp = ts) |>
  filter(!is.na(.data$vote_mode)) |>
  mutate(vote_mode = az_method(.data$vote_mode)) |>
  clean_general_ev("AZ", ts, candidates = .az_candidates)

stopifnot(setequal(names(d), the$columns), nrow(d) > 0, !any(str_detect(d$geo, "_NA_")),
          setequal(unique(d$contest), c("gov", unname(statewide_offices))))
dups <- count(d, across(-"votes")) |> filter(n > 1)
stopifnot(nrow(dups) == 0)
print(summarise(d, votes = sum(votes), .by = c(contest, candidate, party)) |> arrange(contest, -votes), n = Inf)
print(count(d, method, stage))

out_dir <- file.path(out_root, "AZ", "clean")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
out <- file.path(out_dir, paste0("AZ_", ts, ".parquet"))
nanoparquet::write_parquet(d, out)
data.table::fwrite(d, sub("parquet$", "csv", out))
cat("WROTE", out, "\n")
