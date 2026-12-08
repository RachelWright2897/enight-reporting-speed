source("setup.R")
library(ggplot2); library(ggmedsl)
medsl_fonts(dpi = 300)
b <- readr::read_csv("drafts/data/bench.csv", show_col_types = FALSE) |>
  filter(shift_measure == "Republican share", share_reported > 0, !startsWith(race_id, "CO_"), hours %in% c(1, 4)) |>
  mutate(office = c(sen = "Senate", gov = "Governor")[sub(".*_", "", race_id)],
         label = paste(substr(race_id, 1, 2), office),
         # shift = R share then minus final; negative = count was more Democratic than final
         direction = case_when(shift < -1 ~ "More Democratic than final", shift > 1 ~ "More Republican than final",
                               TRUE ~ "Within 1 point"),
         direction = factor(direction, levels = c("More Democratic than final", "More Republican than final", "Within 1 point")),
         panel = factor(paste(benchmark, "after polls closed"), levels = c("1 hour after polls closed", "4 hours after polls closed")))
order <- b |> filter(hours == 1) |> arrange(desc(shift)) |> pull(label)
b <- b |> mutate(label = factor(label, levels = unique(c(setdiff(label, order), order))))
cols <- c(`More Democratic than final` = party_colors[["Democrat"]], `More Republican than final` = party_colors[["Republican"]],
          `Within 1 point` = medsl_colors[["gold"]])
n <- nlevels(droplevels(b$label)); h <- 2.5 + 0.18 * n
p <- ggplot(b, aes(-shift, label, color = direction)) +
  geom_vline(xintercept = 0, color = "#444444", linewidth = 0.4) +
  geom_segment(aes(x = 0, xend = -shift, yend = label), linewidth = 0.6, color = "#C4C4C4") +
  geom_point(size = 2.2) +
  facet_wrap(~panel, nrow = 1) +
  scale_color_manual(values = cols, name = "Running count was", drop = FALSE) +
  scale_x_continuous(breaks = seq(-10, 20, 5), labels = \(v) ifelse(v == 0, "0", ifelse(v > 0, paste0("D +", v), paste0("R +", abs(v))))) +
  labs(title = "Distance of the Running Count From the Final Two-Party Share",
       subtitle = paste(n, "U.S. Senate and governor races, 2026 general election"),
       x = "Running count's two-party share minus final (pp)", y = NULL,
       caption = medsl_caption(source = "state and county election websites"),
       tag = "Two-party D–R contests only; Colorado left out pending a check of its margin sign.\nNo dot: no count in the files by that time.") +
  theme_medsl() +
  theme(legend.position = "top", plot.tag.position = c(0.99, 0.12 / h),
        plot.tag = element_text(size = 7, colour = "#666666", hjust = 1, vjust = 0), plot.margin = margin(10, 10, 30, 10))
ggsave_medsl("drafts/2026_early_count_shift.png", p, width = 9, height = h)
