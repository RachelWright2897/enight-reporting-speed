ELECTION_DATE   = Sys.getenv("ELECTION_DATE", "2026-11-03")
ELECTION_FOLDER = Sys.getenv("CBS_ELECTION_FOLDER", "26_general")

# CBS-MIT Election Data Dropbox (live) and the MEDSL copy (backup), each holding
# {ELECTION_FOLDER}/{STATE}/clean/ and {ELECTION_FOLDER}/networks/ap/clean/. Set either in
# ~/.Renviron; MEDSL_DATA_PATH defaults to the synced medsl-enr folder in Dropbox-MIT.
CBS_DATA_PATH   = Sys.getenv("CBS_DATA_PATH")
MEDSL_DATA_PATH = Sys.getenv("MEDSL_DATA_PATH", path.expand("~/Dropbox-MIT/Rachel Wright/medsl-enr"))

# AP clean files. Unset: ap_dir() falls back to {CBS or MEDSL}/{ELECTION_FOLDER}/networks/ap/clean.
if (nzchar(Sys.getenv("AP_CLEAN_PATH"))) AP_CLEAN_PATH = Sys.getenv("AP_CLEAN_PATH")

# CBS county clean files, one folder per state; fig02_county_reporting_speed.R fills in {ST}. Falls back to
# the CBS / MEDSL folders above when this one has no county files.
COUNTY_CLEAN_PATH = Sys.getenv("COUNTY_CLEAN_PATH", "/d/research/medsl-enr/26_general/{ST}/clean")

# The 2024 general's clean files ({ST}/clean/{ST}[_{County}]_{timestamp}.parquet, the older
# cbs-enr schema), for figure 15's 2024 against 2026 county comparison. Set ENR_2024_PATH in
# ~/.Renviron to read them from elsewhere.
ENR_2024_PATH = Sys.getenv("ENR_2024_PATH", path.expand("~/Library/CloudStorage/Dropbox-MIT/Rachel Wright/24_general"))

# Everything the scripts in code/ write (git ignores outputs/): each figure script writes to
# outputs/{figure id}_{name}/ (FIGURES in R/figure_helpers.R), tables for other scripts go to
# outputs/data/, and state kept between runs (fig02's county histories) to outputs/cache/.
OUTPUT_DIR  = "outputs"
CONFIG_DIR  = "helper_files"

