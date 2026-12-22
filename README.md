# enight-reporting

How often precincts report on election night, how far interim counts sit from the
final result, and whether those swings track reporting speed or vote method. Reads
the timestamped snapshots that cbs-enr writes from enightdata scrapes:
`{dropbox}/{election_folder}/{STATE}/clean/{STATE}_{county}_{timestamp}.parquet`.
Nothing is written back to Dropbox.

## Layout

```
config.R        settings: election date and folder, data paths, county figures to draw
setup.R         sourced by every script: config.R, then every file in R/
R/              helper functions only (reading snapshots and AP, race loop, shared figure code)
code/           one script per figure, named by figure number (see Figures below)
helper_files/   poll close times, election dates and excluded races, per election folder
cleaning/       scripts that clean Arizona results into the snapshot schema (see Arizona data below)
data/           cleaned input files those scripts write (git ignores it):
  az_2022/        2022 general, statewide by method and county totals (figure 9a)
  az_2026_11_19/  one 2026 snapshot, Nov 19, with Secretary of State and Attorney General
  az_final/       final 2026 results (Nov 23) for all seven statewide races
  az_house/       final 2026 precinct results, copied from 2026-precincts' `az` branch (figure 20)
  az_precincts/   2026 precinct boundaries from Maricopa and Pinal counties (figure 20)
  az_fedonly/     county counts of federal-only voters, June 2020 and August 2026 (figure 22)
outputs/        everything code/ writes (git ignores it):
  {id}_{name}/    one folder per figure script, every file in it starting with the figure id
  data/           tables one script writes for others to read
  cache/          state kept between runs (figure 2's county histories)
```

## Figures

A figure's number names its script, its output folder and the start of every file it writes:
`code/fig04_running_margin.R` writes `outputs/fig04_running_margin/fig04_AZ_gov_running_margin.png`.
When one script draws several figures, each gets a letter (`fig03a`, `fig03b`). `fig` numbers are the
reporting-speed paper's figures; `ec` numbers are the early-count article's. The list lives in
`FIGURES` in `R/figure_helpers.R`. To renumber a figure, change it there and rename the script.

| Figure | Script | Shows | Source |
|---|---|---|---|
| fig01a, fig01b | `fig01_reporting_speed.R` | Votes (a) and share (b) reported by hour since poll close, per state | AP |
| fig02 | `fig02_county_reporting_speed.R` | One county's votes reported over the night, by vote method | county files |
| fig03a–c | `fig03_compare_states.R` | Cross-state comparison: speed, big moves and lead changes (a); share reported by benchmark, one figure per office (b); share vs. shift (c) | state files |
| fig04 | `fig04_running_margin.R` | Race-wide running margin against the final result, statewide races by default; `--race house` for every U.S. House district, `house_1` for one | state files |
| fig05 | `fig05_method_counted.R` | Share of each vote method's ballots counted over the night | state files |
| fig06 | `fig06_method_running_margin.R` | Running margin within each vote method | state files |
| fig07a | `fig07a_method_margin_by_county.R` | Final margin by method, race-wide and in the 20 largest counties | state files |
| fig07b | `fig07b_method_margin_by_race.R` | Final margin by method for several of a state's races | state files |
| fig08 | `fig08_race_timeline.R` | Vote count updates by race, per state | AP (or `--source state`) |
| fig09a | `fig09a_az_method_2022_vs_2026.R` | Arizona's vote methods, 2022 against 2026 | state files |
| fig09b | `fig09b_candidate_votes_by_method.R` | Top two candidates' final votes by method | state files |
| fig10 | `fig10_call_times.R` | When AP called each U.S. Senate (default) or governor race (`--race gov`), against first poll close | AP |
| fig11a–c | `fig11_call_speed_2024_vs_2026.R` | Share of U.S. Senate, governor and U.S. House races AP had called by each hour after first poll close, 2024 against 2026, one figure per office | AP (2024 from AP JSON) |
| fig12a–d | `fig12_senate_call_map.R` | Map of U.S. Senate races AP had called at 1 hour, 4 hours, 12 hours and 36 hours after first poll close, by winner's party | AP |
| fig13 | `fig13_county_margin_map.R` | County map of a race's final D–R margin, red–blue diverging around an even race | state files |
| fig14 | `fig14_az_gov_county_2022_vs_2026.R` | The Democrat's margin in each Arizona county for governor, Secretary of State or attorney general, 2022 against 2026, and the change | Arizona Secretary of State (2022), state files (2026) |
| fig15a, fig15b | `fig15_county_speed_2024_vs_2026.R` | Share of the final vote reported by hours after poll close, 2024 against 2026: named counties and Georgia and North Carolina statewide (a); every Georgia and North Carolina county at 4 hours (b) | 2024 and 2026 state files |
| fig16a, fig16b | `fig16_call_time_map.R` | Map of when AP called each U.S. Senate (a) and governor (b) race: at poll close, within 1 hour, 1 to 4, 4 to 12 or after 12 hours | AP |
| fig17a, fig17b | `fig17_reporting_time_map.R` | Map of when each U.S. Senate (a) and governor (b) race reached 90% of its final vote in AP's count: within 1 hour, 1 to 4, 4 to 12, 12 hours to 2 days or after 2 days | AP |
| fig18 | `fig18_method_mix_2024_vs_2026.R` | Share of Georgia's and North Carolina's votes by voting method, 2024 (president) against 2026 (U.S. Senate) | State files |
| fig19 | `fig19_az_id_verify_map.R` | Map of the share of each Arizona county's Election Day mail ballot drop-offs verified with ID instead of signature | Votebeat (`data/az_id_verify/`) |
| fig20a, fig20b | `fig20_az_house_precinct_map.R` | Precinct maps of the final margin in Arizona's U.S. House Districts 1 (a) and 5 (b) | 2026-precincts (`data/az_house/`), county precinct boundaries (`data/az_precincts/`) |
| fig21 | `fig21_az_votes_by_method.R` | Share of Arizona's 2026 general election votes cast early, on election day and provisionally, in the statewide race with the most votes (governor), alone and beside the same race in 2022 | `data/az_final/`, `data/az_2022/` |
| fig22a, fig22b, fig22c | `fig22_az_fedonly_change.R` | Arizona's active federal-only voters, June 2020 against August 2026: share of each county's active voters (a) and a map of the change (b); the Secretary of State's counts, inactive voters included, 2022 general election against 2026 (c) | Arizona voter registration files, counted by county; Secretary of State federal-only reports, from 2026-epc (`data/az_fedonly/`) |
| ec01 | `ec01_margin_direction.R` | Early against final margin, 1 and 4 hours after close | `data/margin_direction/` |
| ec02 | `ec02_late_moves.R` | How many races moved toward each party, and by how much | `data/margin_direction/` |
| ec03 | `ec03_early_swing.R` | First hours' running margin for a few races | state files, else AP |
| ec04a, ec04b | `ec04_early_leads.R` | Distance from the final margin by hour (a); final margin by method (b) | state files, else AP |

`code/data_margin_direction.R` draws no figure. It writes `outputs/data/margin_direction/races.csv`
and `states.csv` for ec01 and ec02, so run it before them.

## Running it

Run every script from this folder. Data is read from `CBS_DATA_PATH` if set, else
`MEDSL_DATA_PATH` (default `~/Dropbox-MIT/Rachel Wright/medsl-enr`); set either in
`~/.Renviron`. Each script writes to its own folder in `outputs/` and replaces its own last figures,
except figures 1 and 8, whose file names carry the latest AP pull's time, so each run adds new files
beside the old ones.

**Margin figures** from the state and county snapshots. Options: `--state` (postal codes,
default every state), `--race` (default `all`, every statewide office; or `sen`, `gov`, `house`
for every U.S. House district the state's files hold, `house_17` for one; comma-separate several),
and `--folder` (an election folder other than the configured one):

```bash
Rscript code/fig04_running_margin.R --race house --state AZ                # running race margin
Rscript code/fig05_method_counted.R --state GA                             # share of each method counted, per state
Rscript code/fig05_method_counted.R --state GA --race sen                  # the same for one race
Rscript code/fig05_method_counted.R --state GA --race sen --start 1 --end 6   # 1 to 6 hours after polls close
Rscript code/fig05_method_counted.R --state AZ,GA,PA --benchmarks         # the same shares at each benchmark, states stacked
Rscript code/fig05_method_counted.R --state GA --race sen --benchmarks --through 2026-11-06   # each method against its count on Nov 6 (Georgia later folds 41% of the vote into a not-split row)
Rscript code/fig06_method_running_margin.R --race sen,gov                  # running margin by method
Rscript code/fig07a_method_margin_by_county.R --race sen                   # final margin by method: race-wide, and by county
Rscript code/fig07b_method_margin_by_race.R --state AZ --race gov,sos,house_1   # final margin by method across races
Rscript code/fig13_county_margin_map.R --race gov --state GA               # county map of the final margin
Rscript code/fig14_az_gov_county_2022_vs_2026.R                           # AZ governor margin by county, 2022 vs 2026
Rscript code/fig14_az_gov_county_2022_vs_2026.R --race sos --folder "<dir>/26_general"   # the same for Secretary of State
Rscript code/fig14_az_gov_county_2022_vs_2026.R --race ag --folder "<dir>/26_general"    # the same for attorney general
Rscript code/fig21_az_votes_by_method.R                                    # AZ votes by method, 2026 general, and 2022 vs 2026
Rscript code/fig03_compare_states.R                                        # cross-state comparison
Rscript code/fig06_method_running_margin.R --race gov --state VA           # Virginia's governor race
Rscript code/fig04_running_margin.R --race house_17 --state NY             # New York's 17th
Rscript code/fig04_running_margin.R --folder "<dropbox>/26_primaries" --race gov
```

The older positional form (folder, contest, states) still works:
`Rscript code/fig04_running_margin.R "<dropbox>/26_general" sen GA,PA`.

House figures are named by race, e.g. `fig06_TX_house_7_method_running_margin.png`; figure 7a's race-wide
graph is `fig07a_{race}_method_margin_districtwide.png`. The House comparison goes to
`outputs/fig03_compare_states/house/`, beside the statewide one. Figure 5 without `--race` is per state,
counting ballots across every contest (House included); with `--race` it uses that race's own votes
by method and is named by race, e.g. `fig05_GA_sen_method_counted.png`. Figure 5 also takes `--start` and `--end`
for the period drawn (default polls close to 3 days after), in the race timeline's forms: hours
after polls close (`6`), a time on election day (`21:00`) or a date and time (`2026-11-06`,
`"2026-11-06 21:00"`); `--end last` runs through the last snapshot. A windowed figure's file name
ends `_{start}_to_{end}`. With `--benchmarks`, figure 5 instead reads each method's share counted off
at figure 3b's benchmarks (1 hour, 4 hours, 12 hours, 2 days, 1 week after polls close) and draws them
as dots, one row per method and one panel per state (or race, with `--race`), all in one figure:
`fig05_AZ_GA_PA_method_counted_benchmarks.png`, or `fig05_{n}_states_...` past four. As in figure 3b,
a method's dots stop at its first benchmark with 99% counted; a benchmark before the files' first
snapshot gets no dot rather than 0%. `--start` and `--end` don't apply to it. Figures 6 and 7a are skipped for
races whose sources don't split votes by method, and 7a for race-wide-only feeds.

Figure 13 draws one county map per race, `fig13_{race}_county_margin_map.png`: each county shaded
by its final D–R margin on the red–blue diverging scale, white at an even race, with margins past
50 points either way (`margin_limit` in the script) in the darkest shade. Counties the state files
don't cover are grey, with a note giving how many. In states with at most 40 counties (`label_max`),
each county is labeled with its margin ("D +4.5"); larger states (Georgia's 159) are left unlabeled.
Each map uses an equal-area projection centered on its own state, so north is up; usmap's national
projection, centered at 100°W, would tilt states far from there.
It is skipped for races without a D–R margin (primaries), for feeds with statewide totals only, and
for U.S. House districts, since a county split between districts can't be shaded for one of them.

Figure 14 (`Rscript code/fig14_az_gov_county_2022_vs_2026.R`, or `--race sos` / `--race ag`) compares the
Democrat's D–R margin in each Arizona county in 2022 and 2026: for governor, Katie Hobbs against Kari Lake,
then Andy Biggs; for Secretary of State, Adrian Fontes against Mark Finchem, then Alexander Kolodin; for
attorney general, Kris Mayes against Abraham Hamadeh, then Warren Petersen. Counties
are ordered by how far they moved, with the statewide margins in a note. The 2022 counts are in
`helper_files/AZ_2022_general_{gov,sos,ag}_county.csv`, taken from the Arizona Secretary of State's final county
results (results.arizona.vote, election 33; the `all_county_races_33_0_en_10080.json` file on
cdn1.arizona.vote). They sum to the site's final statewide totals, which are the certified canvass; for attorney general
that is before the December 2022 recount, which narrowed Mayes's statewide lead from 511 votes to 280
(a change of a few hundred votes, too small to show in the figure). 2026 is the last AZ snapshot on file.
Figure 14 takes only `--race` (`gov`, the default, `sos` or `ag`) and `--folder`; it always draws Arizona.
The pipeline's AZ clean files hold governor and House only, so `--race sos` and `--race ag` need `--folder` pointing
at an election folder whose `AZ/clean/` has a snapshot with that race in it, such as
the Nov 19 file cleaned from the state's export (`AZ_2026_11_19_17_37_26`). Figures are written to
`outputs/fig14_az_gov_county_2022_vs_2026/fig14_AZ_{race}_county_margin_2022_vs_2026.png`.

Figure 15 (`Rscript code/fig15_county_speed_2024_vs_2026.R`) compares how fast the same counties
counted in 2024 and 2026, as each year's share of its own final count in the files. 2024's clean
files are read from `ENR_2024_PATH` (config.R; default the `24_general` folder in Dropbox-MIT), which
has timestamped snapshots for only five states: Georgia and North Carolina statewide, Maricopa (AZ;
Pima's 2024 files hold no votes until the day after the election), Eaton, Ingham, Macomb and Oakland (MI), and Allegheny, Delaware and Philadelphia (PA).
The contest is 2024's U.S. Senate race (the presidential race in Georgia and North Carolina, whose
2024 files have no Senate race) and 2026's U.S. Senate race (governor in Arizona and Pennsylvania).
Reading every snapshot takes a while, so the series is cached in
`outputs/cache/fig15_county_series.parquet`; `--cache off` rereads them. `--state GA,NC` draws only those states, with a `_GA_NC` suffix on figure 15a
and the CSV so the full set stays. `--hours 12` draws figure
15b at 12 hours instead of 4. It also writes `fig15_county_speed_2024_vs_2026.csv`: every county and
year's final votes, hours to 50%, 90% and 99% reported, and share reported at 1, 4, 12, 48 and 168 hours.

**2024 races in the 2026 scripts.** `code/convert_2024_files.R` rewrites one 2024 contest's clean files
(`ENR_2024_PATH`, the older cbs-enr schema) in this election's schema, to `outputs/data/enr_2024/24_general/`.
It drops pulls whose total runs past the last pull's, or where a vote method's count falls back
(Georgia's from Nov 7, 3:40 PM, and its Jan 2025 file). Then point a race script at that folder:

```bash
Rscript code/convert_2024_files.R --state GA --race pres
```

```bash
CBS_ELECTION_FOLDER=24_general ELECTION_DATE=2024-11-05 AP_CLEAN_PATH=none Rscript code/fig05_method_counted.R --folder "$PWD/outputs/data/enr_2024/24_general" --state GA --race pres
```

`helper_files/24_general_poll_close.csv` gives 2024's poll close for Georgia and North Carolina. With no
2024 AP snapshots in the 2026 layout, `AP_CLEAN_PATH=none` leaves AP's percent off the caption.


**From the AP feed** (`{folder}/networks/ap/clean/`, or `AP_CLEAN_PATH`):

```bash
Rscript code/fig01_reporting_speed.R         # votes and share reported by hour since poll close, per state
Rscript code/fig01_reporting_speed.R house   # the same for every U.S. House district
Rscript code/fig08_race_timeline.R           # vote count updates by race, per state
Rscript code/fig08_race_timeline.R house     # the same with one lane per U.S. House district
Rscript code/fig08_race_timeline.R --state GA --race gov --start 19:00 --end "2026-11-04 01:00"
Rscript code/fig08_race_timeline.R --race house_1,house_5 --state AZ --start 0 --end 72   # hours after poll close
Rscript code/fig10_call_times.R                 # when AP called each U.S. Senate race
Rscript code/fig10_call_times.R --race sen,gov  # Senate and governor, one figure each
Rscript code/fig11_call_speed_2024_vs_2026.R    # share of races AP had called by each hour, 2024 against 2026
Rscript code/fig11_call_speed_2024_vs_2026.R --ap2024 <folder> --hours 72   # 2024 files elsewhere, longer axis
Rscript code/fig12_senate_call_map.R             # Senate races called at 1 hour, 4 hours, 12 hours and 36 hours
Rscript code/fig12_senate_call_map.R --hours 2,6,24,48   # other times, in hours after poll close
Rscript code/fig16_call_time_map.R               # when AP called each Senate and governor race, one map per office
Rscript code/fig17_reporting_time_map.R          # when each Senate and governor race reached 90% of its final vote
Rscript code/fig17_reporting_time_map.R --share 99   # another share of the final vote
Rscript code/fig18_method_mix_2024_vs_2026.R     # GA and NC votes by method, 2024 against 2026
```

`fig10_call_times.R` writes `outputs/fig10_call_times/fig10_{race}_call_times.png` and a `.csv` of
the call times beside it. Races called after 4 AM ET, or not called, sit at the right edge with their date.

`fig11_call_speed_2024_vs_2026.R` reads 2024 from AP's `ap_metadata.json` and `ap_progress.json`
(`--ap2024`, default `~/Downloads`) and 2026 from the latest AP clean files. Both years are timed
from the same clock time, each state's first poll close in `helper_files/{election folder}_poll_close.csv`,
moved to 2024's election day. Uncontested races and Louisiana's 2024 non-partisan House contests are left out;
races not yet called stay in the denominator. `--hours` sets the x axis (default 48). It writes
one figure per office to `outputs/fig11_call_speed/` (`fig11a_sen_`, `fig11b_gov_` and `fig11c_house_call_speed_2024_vs_2026.png`) and `fig11_call_speed_2024_vs_2026.csv` with each race's poll close,
call time and hours to call.

`fig12_senate_call_map.R` draws one map per time (`fig12a`, `fig12b`, ... in `--hours` order, e.g.
`fig12b_senate_called_4_hours.png`). A state takes its winner's party color once AP has called its race
within that many hours of the state's first poll close, gold while it is uncalled, and grey with no
Senate race. A state with two Senate races counts as called once both are. It also writes
`fig12_senate_call_times.csv` with each race's poll close, call time and hours to call.

`fig16_call_time_map.R` draws `fig16a_sen_call_time_map.png` and `fig16b_gov_call_time_map.png`
(`--race gov` for one). Each state is shaded by how soon after its first poll close AP called the
race: at close of polls (within 5 minutes, `at_close_minutes` in the script), within 1 hour, 1 to 4
hours or 4 to 12 hours on the purple ramp, darker for sooner, and after 12 hours in gold. The legend
gives each group's count of races. It also writes `fig16_call_times.csv`.

`fig17_reporting_time_map.R` draws the same maps for counting instead of calling:
`fig17a_sen_reporting_time_map.png` and `fig17b_gov_reporting_time_map.png` (`--race gov` for one).
Each state is shaded by how soon after its first poll close AP's running count first reached 90% of
the race's final vote (`--share`; the final vote is AP's latest pull): within 1 hour, 1 to 4, 4 to 12
hours or 12 hours to 2 days on the purple ramp, and after 2 days in gold. It reads every AP contests
pull since election day and writes `fig17_reporting_times.csv` with each race's time to that share.

`fig18_method_mix_2024_vs_2026.R` reads the converted 2024 files, so run
`Rscript code/convert_2024_files.R --state GA,NC --race pres` first. Each state-year is its last pull
with a clean split by method; Georgia 2026 stops before Nov 6, when its feed folds precincts into a
not-split row. It writes `fig18_GA_NC_method_mix_2024_vs_2026.png` and `fig18_method_mix_2024_vs_2026.csv`.

`fig08_race_timeline.R` options: `--state` (postal codes), `--race` (AP office codes such as `sen,gov`,
or `house` / `house_7`), and `--start` / `--end` (an ET time, or hours after the state's polls
closed). A windowed figure is saved as `fig08_{ST}_race_timeline_{start}_to_{end}.png`.

House reporting speed goes to `outputs/fig01_reporting_speed/{ST}/house/`, and the House timeline to
`outputs/fig08_race_timeline/{ST}/fig08_{ST}_house_race_timeline_{timestamp}.png`.

**County reporting**: `Rscript code/fig02_county_reporting_speed.R` draws each row of
`COUNTY_REPORTING` (`config.R`) as one graph per vote method (election day, early, mail, and for
a whole county all methods), e.g. `outputs/fig02_county_reporting_speed/NY/fig02_NY_westchester_reporting_gov_mail.png`.
A row with a district (NY, westchester, house, 17) draws the county's precincts in that House
district. It keeps each county's history between passes in `outputs/cache/county_history/`.
`--state` and `--race` narrow it to some of those rows; `--county` draws counties that aren't in
`COUNTY_REPORTING` (one state, and `--race` required, House races with a district):

```bash
Rscript code/fig02_county_reporting_speed.R --state NY --race house_17
Rscript code/fig02_county_reporting_speed.R --state NY --county westchester,putnam --race gov
```

**Early-count article** (state files where they cover the statewide count, else AP):

```bash
Rscript code/data_margin_direction.R   # tables for ec01 and ec02; run first
Rscript code/ec01_margin_direction.R
Rscript code/ec02_late_moves.R
Rscript code/ec03_early_swing.R --state VA,NJ,WI --race sen,gov
Rscript code/ec04_early_leads.R
```

If the snapshots' `election` column is wrong (it records the configured date at
scrape time), put the real dates in `helper_files/{election folder}_dates.csv`
(`state,election`). `helper_files/26_primaries_dates.csv` is there for the 2026 primaries.

Cleaning applied while reading: snapshots before election day are dropped; rows
repeated within a pull are removed (CA Orange listed 110,250 rows twice on June 8); a
pull identical to a later pull, with lower totals in between, is dropped as
mislabeled (TX Harris has a May 26 01:04 file that is really the May 27 01:04 pull); a
feed that drops to zero is treated as a reset and its earlier pulls are dropped; a single
pull more than 2% below its feed's earlier peak is dropped as a broken scrape (partial
pages, or pulls that moved votes between precincts, as CA Orange did June 15-16);
missing votes count as 0.

## Arizona data

The Dropbox clean files for Arizona have only governor and U.S. House. The scripts in
`cleaning/` fill the gaps, writing to `data/`, which git ignores. Each run sources the
cleaner from a local `~/Desktop/repositories/enightdata` checkout.

| Script | Source | Writes |
|---|---|---|
| `cleaning/clean_az_2022.R` | Arizona Secretary of State results site, 2022 general | `data/az_2022/` (figure 9a's 2022 input) |
| `cleaning/clean_az.R` | one Enhanced Voting export | a snapshot with Secretary of State and Attorney General added (`data/az_2026_11_19/`) |
| `cleaning/clean_az_statewide.R` | the final Enhanced Voting export (`https://app.enhancedvoting.com/cdn/results/Arizona/export-110326GeneralElection.json`) | all seven statewide races, Nov 23 (`data/az_final/`) |

The 2026 folders follow the `{STATE}/clean/` layout, so pass the folder above `AZ` to any
script, for example:

```
Rscript code/fig13_county_margin_map.R --state AZ --race sos --folder data/az_final
```

Every figure shows Arizona's early ballots as one method, "Early (mail and in-person)"
(`combine_az_early()` in `R/snapshot_tallies.R`). The clean files split them into `mail` and
`early`, but `early` is the state's "Early A.R.S. 16-579" column: mail ballots handed in with ID at
a voting location, which only Maricopa County reports separately, not early in-person voting. The
state doesn't separate in-person early ballots from mail.

Contest codes in `data/az_final` are `gov`, `sos`, `ag`, `treas`, `supt`, `mine` and
`corpcom`. Each folder holds one snapshot, so it works for figure 13 but not for the
figures that track the count over time.

## Definitions

- **Report**: a snapshot where any candidate x method count in a precinct differs
  from the previous snapshot. Changes between two scrapes collapse into one report.
- **Final**: the last snapshot on file, not certified results.
- **Margin**: D minus R when both parties are on the ballot, otherwise first minus
  second place in the final count.

## Cross-state comparison, figure 3 (`outputs/fig03_compare_states/`)

`code/fig03_compare_states.R` compares every race it builds (with `house`, every
U.S. House district, in `outputs/fig03_compare_states/house/`). Swing here is frequency, on the
race-wide running margin, counted once 5% of the final vote is in:

- **Big moves**: snapshots where the margin moved more than 1 point from the previous snapshot.
- **Lead changes**: times the leader in the running count switched.
- **Speed**: hours from the race's first results (1% of the final vote) to 90% reported.

| File | Contents |
|---|---|
| `fig03a_speed_moves_leads_by_race.png` | All three measures for every race, fastest at top |

**Benchmarks after poll close**, following Shaikh and Stewart, "Why the Wait?" (2026): at 1
hour, 4 hours, 12 hours, 2 days and 1 week after polls close, the share of the final
vote reported and the shift in two-party share from its final value (in a general,
the Republican share, so a positive shift is a blue shift still to come; in a primary,
the eventual winner's share). Poll close times (Eastern) go in
`helper_files/{election folder}_poll_close.csv`; without one, a race's clock starts at its
first results. For states that span two time zones the earlier close is used. A benchmark before
a race's first snapshot counts as 0% reported, so a feed that starts late (Minnesota's first 2026
file is from 5 hours after polls closed, already at 99%) shows 0% at the early benchmarks.

| File | Contents |
|---|---|
| `fig03b_{office}_share_reported_by_benchmark.png` | Share reported at each benchmark, by race; one figure per office (`gov`, `sen`). A race's dots stop at its first benchmark with 99% reported (`done_share` in `R/compare.R`) |
| `fig03c_share_vs_distance_by_benchmark.png` | Share reported against absolute shift at 1, 4 and 12 hours |

Races whose margin isn't meaningful can be listed in `helper_files/{election folder}_exclude.csv`
(`race_id,reason`); they stay in the table but are left off the figures.
