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
| fig03a–c | `fig03_compare_states.R` | Cross-state comparison: speed, big moves and lead changes (a); share reported by benchmark (b); share vs. shift (c) | state files |
| fig04 | `fig04_running_margin.R` | Race-wide running margin against the final result | state files |
| fig05 | `fig05_method_counted.R` | Share of each vote method's ballots counted over the night | state files |
| fig06 | `fig06_method_running_margin.R` | Running margin within each vote method | state files |
| fig07a | `fig07a_method_margin_by_county.R` | Final margin by method, race-wide and in the 20 largest counties | state files |
| fig07b | `fig07b_method_margin_by_race.R` | Final margin by method for several of a state's races | state files |
| fig08 | `fig08_race_timeline.R` | Vote count updates by race, per state | AP (or `--source state`) |
| fig09a | `fig09a_az_method_2022_vs_2026.R` | Arizona's vote methods, 2022 against 2026 | state files |
| fig09b | `fig09b_candidate_votes_by_method.R` | Top two candidates' final votes by method | state files |
| ec01 | `ec01_margin_direction.R` | Early against final margin, 1 and 4 hours after close | `data/margin_direction/` |
| ec02 | `ec02_late_moves.R` | How many races moved toward each party, and by how much | `data/margin_direction/` |
| ec03 | `ec03_early_swing.R` | First hours' running margin for a few races | state files, else AP |
| ec04a, ec04b | `ec04_early_leads.R` | Distance from the final margin by hour (a); final margin by method (b) | state files, else AP |

`code/data_margin_direction.R` draws no figure. It writes `outputs/data/margin_direction/races.csv`
and `states.csv` for ec01 and ec02, so run it before them.

## Running it

Run every script from this folder. Data is read from `CBS_DATA_PATH` if set, else
`MEDSL_DATA_PATH` (default `~/Dropbox-MIT/Rachel Wright/medsl-enr`); set either in
`~/.Renviron`. Each script writes to its own folder in `outputs/` and replaces its own last figures.

**Margin figures** from the state and county snapshots. Options: `--state` (postal codes,
default every state), `--race` (default `all`, every statewide office; or `sen`, `gov`, `house`
for every U.S. House district the state's files hold, `house_17` for one; comma-separate several),
and `--folder` (an election folder other than the configured one):

```bash
Rscript code/fig04_running_margin.R --race house --state AZ                # running race margin
Rscript code/fig05_method_counted.R --state GA                             # share of each method counted, per state
Rscript code/fig05_method_counted.R --state GA --race sen                  # the same for one race
Rscript code/fig05_method_counted.R --state GA --race sen --start 1 --end 6   # 1 to 6 hours after polls close
Rscript code/fig06_method_running_margin.R --race sen,gov                  # running margin by method
Rscript code/fig07a_method_margin_by_county.R --race sen                   # final margin by method: race-wide, and by county
Rscript code/fig07b_method_margin_by_race.R --state AZ --race gov,sos,house_1   # final margin by method across races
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
ends `_{start}_to_{end}`. Figures 6 and 7a are skipped for
races whose sources don't split votes by method, and 7a for race-wide-only feeds.

**From the AP feed** (`{folder}/networks/ap/clean/`, or `AP_CLEAN_PATH`):

```bash
Rscript code/fig01_reporting_speed.R         # votes and share reported by hour since poll close, per state
Rscript code/fig01_reporting_speed.R house   # the same for every U.S. House district
Rscript code/fig08_race_timeline.R           # vote count updates by race, per state
Rscript code/fig08_race_timeline.R house     # the same with one lane per U.S. House district
Rscript code/fig08_race_timeline.R --state GA --race gov --start 19:00 --end "2026-11-04 01:00"
Rscript code/fig08_race_timeline.R --race house_1,house_5 --state AZ --start 0 --end 72   # hours after poll close
```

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
first results. For states that span two time zones the earlier close is used.

| File | Contents |
|---|---|
| `fig03b_share_reported_by_benchmark.png` | Share reported at each benchmark, by race |
| `fig03c_share_vs_distance_by_benchmark.png` | Share reported against absolute shift at 1, 4 and 12 hours |

Races whose margin isn't meaningful can be listed in `helper_files/{election folder}_exclude.csv`
(`race_id,reason`); they stay in the table but are left off the figures.
