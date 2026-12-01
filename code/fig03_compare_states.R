# Figure 3: cross-state comparison of every statewide race in an election folder (compare_states() in
# R/compare.R). The per-race figures are the fig*.R scripts beside this one.
#
# Usage (from the repo root; options as in R/races.R):
#   Rscript code/fig03_compare_states.R                          # CBS (else MEDSL) folder from config.R
#   Rscript code/fig03_compare_states.R --race gov               # one contest
#   Rscript code/fig03_compare_states.R --state GA,PA
#   Rscript code/fig03_compare_states.R --race house             # every U.S. House district
#   Rscript code/fig03_compare_states.R --folder "<dropbox>/26_primaries"
#
# Writes fig03a, fig03b and fig03c to outputs/fig03_compare_states/ for statewide races ("all", the
# default), and outputs/fig03_compare_states/{contest}/ for anything else (e.g. .../house/ for every
# U.S. House district), replacing that folder's last figures.
source("setup.R")

run <- race_run()
races <- for_each_race(run)
out_dir <- figure_dir("fig03")
if (!identical(run$contest, "all")) out_dir <- file.path(out_dir, paste(run$contest, collapse = "_"))
tryCatch(compare_states(races, out_dir, run$folder, CONFIG_DIR),
         error = \(e) cli::cli_alert_danger("Comparison skipped: {conditionMessage(e)}"))
