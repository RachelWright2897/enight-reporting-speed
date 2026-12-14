# Clean a local AZ Enhanced Voting export with enightdata's own AZ cleaner (scrape_az), plus
# Secretary of State and Attorney General, which general_contest() does not recognize. enightdata's code is sourced
# from the local checkout; only enightmodels::cbs_counties (not installed) is stood in for.
#   Rscript cleaning/clean_az.R <export.json> <out_dir>
# writes <out_dir>/AZ_{timestamp}.parquet and .csv (the Nov 19 snapshot is in data/az_2026_11_19/AZ/clean)
args <- commandArgs(trailingOnly = TRUE)
src <- args[1]; scratch <- args[2]
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(purrr); library(lubridate)
  library(glue); library(tibble)
})
repo <- path.expand("~/Desktop/repositories/enightdata/R")
for (f in c("aaa.R", "general.R", "general-platforms.R", "scrapers.R", "scrape-az.R")) {
  sys.source(file.path(repo, f), envir = globalenv())
}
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

# Add Secretary of State and Attorney General to the contests the cleaner keeps
orig_contest <- general_contest
general_contest <- function(race_name) {
  out <- orig_contest(race_name)
  x <- str_squish(tolower(race_name))
  case_when(
    !is.na(out) ~ out,
    x %in% "secretary of state" ~ "sos",
    x %in% "attorney general" ~ "ag",
    .default = NA_character_
  )
}
cands <- bind_rows(.az_candidates, tribble(
  ~pattern, ~candidate, ~party, ~contest, ~district,
  "\\bfontes\\b", "fontes, adrian", "dem", "sos", NA_integer_,
  "\\bkolodin\\b", "kolodin, alexander", "rep", "sos", NA_integer_,
  "\\bcollier\\b", "collier, duwayne", "oth", "sos", NA_integer_,
  "\\bmayes\\b", "mayes, kris", "dem", "ag", NA_integer_,
  "\\bpetersen\\b", "petersen, warren", "rep", "ag", NA_integer_
))

d <- scrape_ev(state = "AZ", path = paste0("file://", normalizePath(src)), timestamp = ts) |>
  filter(!is.na(.data$vote_mode)) |>
  mutate(vote_mode = az_method(.data$vote_mode)) |>
  clean_general_ev("AZ", ts, candidates = cands)

stopifnot(setequal(names(d), the$columns), nrow(d) > 0, !any(str_detect(d$geo, "_NA_")))
dups <- count(d, across(-"votes")) |> filter(n > 1)
stopifnot(nrow(dups) == 0)
print(count(d, contest, district, candidate, party) |> as_tibble(), n = Inf)
print(count(d, method, stage))
out <- file.path(scratch, paste0("AZ_", ts, ".parquet"))
nanoparquet::write_parquet(d, out)
data.table::fwrite(d, sub("parquet$", "csv", out))
cat("WROTE", out, "\n")
