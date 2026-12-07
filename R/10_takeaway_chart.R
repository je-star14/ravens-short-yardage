# One-chart takeaway: the blocking in front of Henry vs Henry's own tackle-breaking, as league
# percentiles on one axis, 2018-2026. Run after 09_outside_line_metrics.R.

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggthemes)
  library(nflreadr)
})

BLOCK <- "#257de0"   # categorical slot 1 (blue)
HENRY <- "#f47230"   # categorical slot 2 (orange)
INK <- "#222222"
MUTED <- "#666666"

team <- fread("outputs/team_rb_contact_metrics.csv")
espn <- fread(file.path("data", "external", "espn_run_block_win_rate.csv"))

# Henry's broken tackles per carry as a percentile among qualifying RBs each season.
s <- as.data.table(load_pfr_advstats(2018:2026, stat_type = "rush", summary_level = "season"))
s <- s[pos == "RB" & !is.na(brk_tkl)]
s[, min_att := fifelse(season == 2026, 100, 150)]   # 2026 is a partial season
s <- s[att >= min_att]
s[, brk_rate := brk_tkl / att]
s[, brk_pct := frank(brk_rate) / .N, by = season]
henry <- s[pfr_id == "HenrDe00", .(season, team = tm, brk_per100 = 100 * brk_rate, brk_pct)]

blk <- merge(henry[, .(season, team)], team[, .(posteam, season, ybc_pct)],
             by.x = c("team", "season"), by.y = c("posteam", "season"))
d <- rbind(blk[, .(season, team, series = "Blocking in front of him", pct = 100 * ybc_pct)],
           henry[, .(season, team, series = "Henry breaking tackles", pct = 100 * brk_pct)])
d[, series := factor(series, levels = c("Blocking in front of him", "Henry breaking tackles"))]
cat("Chart data:\n"); print(dcast(d, season + team ~ series, value.var = "pct"), digits = 3)
print(henry, digits = 3)

# Collapse the Titans years into one average point: the year-to-year zigzag hides the story.
d[, period := fifelse(season <= 2023, "Titans\n2018-23 avg", as.character(season))]
p_dat <- d[, .(pct = mean(pct)), by = .(period, series)]
p_dat[, x := match(period, c("Titans\n2018-23 avg", "2024", "2025", "2026"))]
cat("\nPlotted values:\n"); print(dcast(p_dat, period ~ series, value.var = "pct"), digits = 3)

espn_avg_titans <- round(mean(espn[posteam == "TEN", rbwr_rank]))
espn_lab <- data.table(x = 1:4, label = c(sprintf("ESPN run block\navg rank %d", espn_avg_titans),
                                          sprintf("ESPN run block\nrank %d", espn[season == 2024, rbwr_rank]),
                                          sprintf("ESPN run block\nrank %d", espn[season == 2025, rbwr_rank]),
                                          sprintf("ESPN run block\nrank %d", espn[season == 2026, rbwr_rank])))
val_lab <- copy(p_dat)
val_lab[, vjust := fifelse(series == "Blocking in front of him", -1.1, 2)]
# Where the two points sit close together, push labels apart in the direction of each line.
val_lab[x == 1 & series == "Henry breaking tackles", vjust := -1.1]
val_lab[x == 1 & series == "Blocking in front of him", vjust := 2]
val_lab[x == 2 & series == "Henry breaking tackles", vjust := -1.1]
val_lab[x == 2 & series == "Blocking in front of him", vjust := 2]

ends <- p_dat[x == 4]
p <- ggplot(p_dat, aes(x, pct, colour = series)) +
  annotate("rect", xmin = 1.5, xmax = 4.45, ymin = -Inf, ymax = Inf, fill = "#5A45B5", alpha = 0.06) +
  annotate("text", x = 1, y = 106, label = "TITANS", colour = MUTED, size = 3.6, fontface = "bold") +
  annotate("text", x = 3, y = 106, label = "RAVENS", colour = MUTED, size = 3.6, fontface = "bold") +
  geom_hline(yintercept = 50, colour = "#BDBDBD", linewidth = 0.4) +
  annotate("text", x = 0.62, y = 52.5, label = "league average", hjust = 0, colour = MUTED, size = 3) +
  geom_line(linewidth = 1.3, lineend = "round") +
  geom_point(size = 4, stroke = 1.4, fill = "white", shape = 21) +
  geom_text(data = val_lab, aes(label = round(pct), vjust = vjust), size = 3.6, colour = INK,
            fontface = "bold", show.legend = FALSE) +
  geom_text(data = espn_lab, aes(x, -9, label = label), inherit.aes = FALSE, size = 2.9,
            colour = MUTED, lineheight = 0.95) +
  geom_text(data = ends, aes(label = series), hjust = 0, nudge_x = 0.12, size = 3.7, fontface = "bold",
            colour = INK, show.legend = FALSE) +
  annotate("text", x = 2.55, y = 70, hjust = 0, size = 3.4, colour = INK, lineheight = 1.1,
           label = "2025: blocking still top 10%,\nHenry's tackle-breaking falls\nfrom best in the league to 24th pct") +
  scale_colour_manual(values = c(`Blocking in front of him` = BLOCK, `Henry breaking tackles` = HENRY)) +
  scale_x_continuous(breaks = 1:4, labels = c("Titans\n2018-23 avg", "2024", "2025", "2026"),
                     limits = c(0.6, 5.2)) +
  scale_y_continuous(limits = c(-15, 108), breaks = c(0, 25, 50, 75, 100)) +
  labs(title = "The blocking got better in Baltimore. Henry's power didn't last",
       subtitle = "League percentile, 100 = best. Blocking = team yards before first contact per RB carry. Henry = broken tackles per carry among RBs",
       x = NULL, y = "League percentile", colour = NULL,
       caption = paste("Broken tackles and yards before contact: Pro Football Reference via nflverse. ESPN Run Block Win Rate rank of 32 teams (Titans avg = 2020-23; formula changed in 2026).",
                       "All carries, regular season; 2026 through week 12 (RBs with 100+ carries; 150+ in full seasons). Titans average includes 2021, when Henry missed 9 games injured.", sep = "\n")) +
  theme_fivethirtyeight(base_size = 12) +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = NA),
        legend.background = element_rect(fill = "white", colour = NA),
        legend.key = element_rect(fill = "white", colour = NA),
        legend.position = "top", legend.justification = "left",
        panel.grid.major = element_line(colour = "#E5E5E5", linewidth = 0.4),
        panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", size = 16, colour = INK),
        plot.subtitle = element_text(size = 10.5, colour = MUTED),
        plot.caption = element_text(size = 8.5, colour = MUTED, hjust = 0),
        axis.title.y = element_text(size = 10, colour = MUTED))
ggsave("outputs/fig4_blocking_vs_henry_power.png", p, width = 11, height = 6.2, dpi = 200)
