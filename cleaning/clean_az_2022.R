# Arizona 2022 general, U.S. Senate, governor, Secretary of State and Attorney General, from the Secretary of State's results site
# (results.arizona.vote, election 33), standardized to the enightdata clean schema:
#   state, election, jurisdiction, contest, district, candidate, party, time, stage, method, geo, votes
#
# The site publishes vote methods only statewide (PollingPlaceVotes, EarlyVotes, ProvisionalVotes),
# and county results only as totals. So it writes two files that each sum cleanly:
#   AZ_2022_general_{timestamp}.parquet/.csv          statewide x method, geo az_000_statewide
#   AZ_2022_general_county_{timestamp}.parquet/.csv   county totals, method "all", geo az_{cbs}_county
# EarlyVotes are every early ballot, mailed or cast in person, so they are coded "adv" (all
# pre-election-day ballots), not "early" (early in-person only) or "mail".
#   Rscript cleaning/clean_az_2022.R [out_dir]      # out_dir defaults to data/az_2022
suppressPackageStartupMessages({ library(dplyr); library(purrr); library(stringr); library(lubridate) })
out_dir <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(out_dir)) out_dir <- "data/az_2022"

base <- "https://cdn1.arizona.vote/data/33/0/"
get_json <- \(f) jsonlite::fromJSON(paste0(base, f), simplifyVector = FALSE)
index <- get_json("election_33_0.json")
upload <- index$uploadId
# The site's timestamps carry no zone; Arizona time (MST, no daylight saving) is assumed
time <- ymd_hms(index$timeStamp, tz = "America/Phoenix") |> floor_date("second") |> with_tz("America/New_York")
ts <- format(time, "%Y_%m_%d_%H_%M_%S")

contests <- c("U.S. Senator" = "sen", "Governor" = "gov", "Secretary of State" = "sos", "Attorney General" = "ag")
# "Hobbs, Katie (DEM)" -> "hobbs, katie", "dem"; nicknames dropped ('Hamadeh, Abraham "Abe"')
cand_name <- \(x) tolower(str_squish(str_remove_all(str_remove(x, "\\s*\\([A-Z]+\\)$"), '"[^"]*"')))
cand_party <- \(x) {
  p <- tolower(str_match(x, "\\(([A-Z]+)\\)$")[, 2])
  case_when(p %in% c("dem", "rep") ~ p, p %in% "ind" ~ "ind", .default = "oth")
}
# CBS county codes: each county's alphabetical index within the state
az_counties <- c("Apache", "Cochise", "Coconino", "Gila", "Graham", "Greenlee", "La Paz", "Maricopa",
                 "Mohave", "Navajo", "Pima", "Pinal", "Santa Cruz", "Yavapai", "Yuma")
schema <- \(d) d |>
  mutate(state = "AZ", election = as.Date("2022-11-08"), jurisdiction = "az", district = NA_integer_,
         time = .env$time, stage = 6L) |>
  select(state, election, jurisdiction, contest, district, candidate, party, time, stage, method, geo, votes)

races <- keep(get_json(paste0("all_races_33_0_en_", upload, ".json")), \(r) r$ContestName %in% names(contests))
statewide <- map(races, \(r) map(r$Choices, \(ch) tibble(
  contest = contests[[r$ContestName]], candidate = cand_name(ch$ChoiceName), party = cand_party(ch$ChoiceName),
  method = c("eday", "adv", "prov"),
  votes = as.numeric(c(ch$PollingPlaceVotes, ch$EarlyVotes, ch$ProvisionalVotes)),
  total = as.numeric(ch$ChoiceTotalVotes), maricopa = as.numeric(ch$MaricopaVotes)
)) |> list_rbind()) |> list_rbind()

# The methods must add up to each candidate's total (MaricopaVotes is a catch-all, 0 here)
check <- summarise(statewide, s = sum(votes), total = first(total), maricopa = first(maricopa), .by = c(contest, candidate))
stopifnot(all(check$s == check$total), all(check$maricopa == 0))
statewide <- statewide |> mutate(geo = "az_000_statewide") |> schema()

county <- get_json(paste0("all_county_races_33_0_en_", upload, ".json")) |>
  keep(\(r) r$ContestName %in% names(contests)) |>
  map(\(r) tibble(contest = contests[[r$ContestName]], county = r$CountyName,
                  candidate = cand_name(r$ChoiceName), party = cand_party(r$ChoiceName),
                  votes = as.numeric(r$ChoiceTotalVotes))) |>
  list_rbind() |>
  mutate(method = "all", geo = sprintf("az_%03d_county", match(county, az_counties)))
stopifnot(!any(is.na(county$geo)))
# county totals must add up to the statewide totals
stopifnot(all.equal(
  arrange(summarise(county, v = sum(votes), .by = c(contest, candidate)), contest, candidate),
  arrange(summarise(statewide, v = sum(votes), .by = c(contest, candidate)), contest, candidate)
))
county <- schema(county)

write_both <- \(d, name) {
  f <- file.path(out_dir, paste0(name, "_", ts, ".parquet"))
  nanoparquet::write_parquet(d, f)
  data.table::fwrite(d, sub("parquet$", "csv", f))
  message("Wrote ", f, " (and .csv), ", nrow(d), " rows")
}
write_both(statewide, "AZ_2022_general")
write_both(county, "AZ_2022_general_county")
print(as.data.frame(summarise(statewide, votes = sum(votes), .by = c(contest, candidate, method))))
