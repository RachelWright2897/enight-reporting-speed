# Figure 21: how Arizona voters cast their ballots in the 2026 general election: the share of votes
# cast early, on election day and by provisional ballot, measured in the statewide race with the
# most votes. Every candidate and write-in counts. The race is picked from the file; Corporation
# Commissioner's votes are halved for the comparison because each voter could choose two.
#
# "Early" combines the state's three early columns, in the clean files as "mail" (Early Voting and
# Late Early) and "early" (Early A.R.S. 16-579). The last is not early in-person voting: it is mail
# ballots handed in with ID at a voting location, which only Maricopa County reports separately. The
# state doesn't separate mail from in-person early ballots.
#   Rscript code/fig21_az_votes_by_method.R
#   Rscript code/fig21_az_votes_by_method.R --file path/to/AZ_....parquet
# Writes, in outputs/fig21_az_votes_by_method/:
#   fig21_AZ_votes_by_method.png                 2026 alone
#   fig21_AZ_votes_by_method_2022_vs_2026.png    the same race in the 2022 and 2026 generals
# The 2022 counts are the general election file cleaning/clean_az_2022.R writes. It leaves out write-ins,
# which the state doesn't split by method for 2022; 2026 includes them (under 0.1% of votes).
source("setup.R")

opts <- parse_flags(commandArgs(trailingOnly = TRUE), "file")
# cleaning/clean_az_statewide.R writes this: every statewide race, from the state's Nov 23 export
file <- opts$file %||% "data/az_final/AZ/clean/AZ_2026_11_23_17_14_55.parquet"

office_names <- c(gov = "governor", sos = "Secretary of State", ag = "attorney general", treas = "treasurer",
                  supt = "superintendent of public instruction", mine = "mine inspector",
                  corpcom = "Corporation Commissioner")
seats <- c(corpcom = 2)  # votes each voter could cast, where more than one
bar_labels <- c(adv = "Early (mail and in-person)", eday = "Election day", prov = "Provisional")
bar_colors <- c(
  adv  = medsl_colors[["gold"]],   # Early (mail and in-person)
  eday = medsl_colors[["green"]],    # Election day
  prov = medsl_colors[["purple"]]      # Provisional
)

votes <- nanoparquet::read_parquet(file) |>
  mutate(across(where(is.factor), as.character), votes = as.numeric(votes)) |>
  filter(contest %in% names(office_names)) |>
  mutate(method = if_else(method %in% c("early", "mail"), "adv", method))

races <- votes |>
  summarise(votes = sum(votes), .by = contest) |>
  mutate(voters = votes / coalesce(unname(seats[contest]), 1)) |>
  arrange(desc(voters))
print(as.data.frame(races))
top <- races$contest[1]

d <- votes |>
  filter(contest == top) |>
  summarise(votes = sum(votes), .by = method) |>
  mutate(share = votes / sum(votes), method = factor(method, levels = rev(names(bar_labels))))
stopifnot(setequal(as.character(d$method), names(bar_labels)))

p <- ggplot(d, aes(share, method)) +
  geom_col(aes(fill = method), width = 0.65) +
  geom_text(aes(label = percent(share, accuracy = 0.1)), hjust = -0.2, size = 3.6,
            family = "StyreneB-Regular", color = "#222222") +
  scale_fill_manual(values = bar_colors, guide = "none") +
  scale_y_discrete(labels = bar_labels) +
  scale_x_continuous(labels = percent, limits = c(0, 1), breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = c(0, 0.03))) +
  labs(
    title = "Votes Cast by Method in the 2026 Arizona General Election",
    x = "Share of votes", y = NULL,
    caption = medsl_caption(source = "Arizona Secretary of State"),
    tag = paste0("Votes for ", office_names[[top]], ", the race with the most voters.")
  ) +
  theme_medsl() +
  note_theme +
  theme(panel.grid.major.y = element_blank())

out_file <- fresh_figure(figure_dir("fig21"), figure_name("fig21", "AZ_votes_by_method.png"))
ggsave_medsl(out_file, p, width = 8, height = 3.6)
message("Wrote ", out_file)
print(as.data.frame(arrange(d, desc(votes))))

# The same race in 2022, beside 2026: one panel per method, one bar per year
file_2022 <- "data/az_2022/AZ_2022_general_2023_01_03_17_49_09.parquet"
d_2022 <- nanoparquet::read_parquet(file_2022) |>
  mutate(across(where(is.factor), as.character), votes = as.numeric(votes)) |>
  filter(contest == top) |>
  summarise(votes = sum(votes), .by = method) |>
  mutate(share = votes / sum(votes))
stopifnot(setequal(d_2022$method, names(bar_labels)))

both <- bind_rows(`2022` = d_2022, `2026` = mutate(d, method = as.character(method)), .id = "year") |>
  mutate(year = factor(year, levels = c("2026", "2022")), method = factor(method, levels = names(bar_labels)))

p_both <- ggplot(both, aes(share, year)) +
  geom_col(aes(fill = method), width = 0.75) +
  # white behind the shares, so a gridline doesn't run through them
  geom_label(aes(x = share + 0.008, label = percent(share, accuracy = 0.1)), hjust = 0, size = 3.6,
             family = "StyreneB-Regular", color = "#222222", fill = "white", border.color = NA,
             label.padding = unit(0.12, "lines")) +
  facet_grid(rows = vars(method), switch = "y", labeller = as_labeller(bar_labels)) +
  scale_fill_manual(values = bar_colors, guide = "none") +
  scale_x_continuous(labels = percent, limits = c(0, 1), breaks = seq(0, 1, 0.25),
                     expand = expansion(mult = c(0, 0.03))) +
  labs(
    title = "Votes Cast by Method in Arizona General Elections",
    subtitle = "2022 and 2026",
    x = "Share of votes", y = NULL,
    caption = medsl_caption(source = "Arizona Secretary of State"),
    tag = paste0("Votes for ", office_names[[top]], " in each year. 2022 excludes write-ins.")
  ) +
  theme_medsl() +
  note_theme +
  theme(panel.grid.major.y = element_blank(), panel.spacing.y = unit(0.8, "lines"),
        strip.placement = "outside", strip.background = element_blank(), strip.clip = "off",
        strip.text.y.left = element_text(angle = 0, hjust = 1, size = rel(0.9)))

out_both <- fresh_figure(figure_dir("fig21"), figure_name("fig21", "AZ_votes_by_method_2022_vs_2026.png"))
ggsave_medsl(out_both, p_both, width = 8, height = 4.4)
message("Wrote ", out_both)
print(as.data.frame(arrange(both, method, desc(year))))
