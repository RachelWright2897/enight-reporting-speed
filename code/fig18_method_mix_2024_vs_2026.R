# Figure 18: how Georgia's and North Carolina's votes split by voting method in 2024 and 2026, as
# a share of each year's total in the top-of-ticket race: the presidential race in 2024 (the only
# statewide race in those states' 2024 files), the U.S. Senate race in 2026.
#
# 2024 reads the converted files in outputs/data/enr_2024/24_general/{ST}/clean/, so run the
# converter first:
#   Rscript code/convert_2024_files.R --state GA,NC --race pres
#   Rscript code/fig18_method_mix_2024_vs_2026.R
#
# Each state-year is its last pull with a clean split by method. Georgia's 2026 feed folds 927
# precincts into one not-split-by-method row from Nov 6 (see figure 5's --through), so 2026 Georgia
# stops at its last pull before Nov 6; what is already folded in by then is drawn as not split.
# North Carolina's 2024 feed moved about 86,000 votes from absentee to early on Nov 8, a
# reclassification rather than a break, so it runs to the last file.
#
# Writes outputs/fig18_method_mix_2024_vs_2026/fig18_GA_NC_method_mix_2024_vs_2026.png and
# fig18_method_mix_2024_vs_2026.csv (votes and share by state, year and method).
source("setup.R")
library(ggplot2)
library(ggmedsl)

medsl_fonts(dpi = 300)

roots <- c(CBS_DATA_PATH, MEDSL_DATA_PATH)
dir_2026 <- file.path(roots[nzchar(roots)], "26_general")
dir_2026 <- dir_2026[dir.exists(dir_2026)][1]
if (is.na(dir_2026)) cli::cli_abort("No 26_general folder under CBS_DATA_PATH or MEDSL_DATA_PATH.")
dir_2024 <- fs::path(OUTPUT_DIR, "data", "enr_2024", "24_general")

feeds <- tibble::tribble(
  ~state, ~year, ~contest, ~through,
  "GA",   2024,  "pres",   NA,
  "NC",   2024,  "pres",   NA,
  "GA",   2026,  "sen",    "2026-11-06",
  "NC",   2026,  "sen",    NA
)

mix <- purrr::pmap(feeds, \(state, year, contest, through) {
  dir <- fs::path(if (year == 2024) dir_2024 else dir_2026, state, "clean")
  if (!fs::dir_exists(dir)) cli::cli_abort("No {state} {year} files in {dir}; see the header for the converter.")
  files <- snapshot_files(dir)
  if (!is.na(through)) {
    stamps <- lubridate::ymd_hms(stringr::str_extract(basename(files), ts_regex), tz = TZ)
    files <- files[stamps < as.POSIXct(through, tz = TZ)]
  }
  last_file <- dplyr::last(files)
  d <- nanoparquet::read_parquet(last_file, col_select = c("contest", "method", "votes"))
  d <- d[d$contest == contest, ]
  tibble::tibble(state, year, contest, method = as.character(d$method), votes = as.numeric(d$votes)) |>
    dplyr::summarise(votes = sum(votes, na.rm = TRUE), .by = c(state, year, contest, method)) |>
    dplyr::mutate(share = votes / sum(votes),
                  pull = lubridate::ymd_hms(stringr::str_extract(basename(last_file), ts_regex), tz = TZ))
}) |> purrr::list_rbind()

method_levels <- intersect(c("early", "eday", "mail", "prov", "all"), unique(mix$method))
mix <- mix |>
  dplyr::mutate(
    method = factor(method, levels = method_levels),
    state_name = state.name[match(state, state.abb)],
    year = factor(year, levels = c(2026, 2024))   # y runs bottom up, so 2024 sits on top
  )

fills <- method_colors[method_levels]
fills[["all"]] <- "#C4C4C4"   # not split: missing a method, so the lab's missing-data grey
labels <- method_labels[method_levels]

p <- ggplot(mix, aes(x = share, y = year, fill = method)) +
  geom_col(width = 0.68, position = position_stack(reverse = TRUE)) +
  geom_text(
    aes(label = ifelse(share >= 0.03, scales::percent(share, accuracy = 1), "")),
    position = position_stack(vjust = 0.5, reverse = TRUE),
    family = "StyreneB-Regular", size = 3.2, colour = "white"
  ) +
  facet_wrap(~state_name, ncol = 1) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1.0001), expand = expansion(mult = c(0, 0.01))) +
  scale_fill_manual(values = fills, labels = labels, name = NULL) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(
    title = "Votes by Voting Method in Georgia and North Carolina",
    subtitle = "Presidential race in 2024, U.S. Senate race in 2026",
    x = "Share of total votes", y = NULL,
    caption = medsl_caption(source = "state election websites"),
    tag = join_notes(
      "Shares under 3% are unlabeled; provisional ballots are under 1% in each.",
      "Georgia 2026 is as of Nov 5, before the feed folded more precincts into one not-split row."
    )
  ) +
  theme_medsl() +
  note_theme +
  theme(legend.position = "top", panel.grid.major.y = element_blank(),
        strip.clip = "off", plot.margin = margin(8, 18, 8, 8))

fig_dir <- figure_dir("fig18")
fs::dir_create(fig_dir)
out_file <- fs::path(fig_dir, figure_name("fig18", "GA_NC_method_mix_2024_vs_2026.png"))
ggsave_medsl(out_file, p, width = 8, height = 4.6)
message("Saved ", out_file)

readr::write_csv(
  mix |>
    dplyr::transmute(state, year = as.character(year), contest, method = as.character(method), votes,
                     share = round(share, 4), as_of_et = format(pull, "%Y-%m-%d %H:%M")) |>
    dplyr::arrange(state, year, method),
  fs::path(fig_dir, figure_name("fig18", "method_mix_2024_vs_2026.csv"))
)
