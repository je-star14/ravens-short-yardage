# Model 1 chart, Henry era only: Ravens stuff rate and conversion rate on 3rd/4th-and-short runs
# next to what an average team would do on the same snaps. Run after 19_henry_era_sy.R.

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggthemes)
})
INK <- "#222222"; MUTED <- "#666666"; BAL <- "#5A45B5"; AVG <- "#BDBDBD"
ord <- function(x) paste0(x, ifelse(x %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[(x %% 10) + 1]))

b <- fread("outputs/henry_era_sy34_ravens.csv")
long <- rbind(
  b[, .(season, metric = "Stuffed (no gain or a loss)", who = "Ravens", rate = stuffs / runs,
        lab = sprintf("%d of %d\n%s of 32", stuffs, runs, ord(stuff_rank)))],
  b[, .(season, metric = "Stuffed (no gain or a loss)", who = "Average team, same snaps", rate = x_stuffs / runs,
        lab = sprintf("about %d", round(x_stuffs)))],
  b[, .(season, metric = "Converted (first down or TD)", who = "Ravens", rate = convs / runs,
        lab = sprintf("%d of %d\n%s of 32", convs, runs, ord(conv_rank)))],
  b[, .(season, metric = "Converted (first down or TD)", who = "Average team, same snaps", rate = x_convs / runs,
        lab = sprintf("about %d", round(x_convs)))]
)
long[, who := factor(who, levels = c("Ravens", "Average team, same snaps"))]
long[, metric := factor(metric, levels = c("Stuffed (no gain or a loss)", "Converted (first down or TD)"))]
long[, season := factor(season)]

p <- ggplot(long, aes(season, rate, fill = who)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.66) +
  geom_text(aes(label = lab), position = position_dodge(width = 0.72), vjust = -0.25, size = 3.2,
            colour = INK, lineheight = 0.95) +
  facet_wrap(~metric) +
  scale_fill_manual(values = c(Ravens = BAL, `Average team, same snaps` = AVG), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, 1.02),
                     breaks = seq(0, 1, 0.25), expand = c(0, 0)) +
  labs(title = "Since Henry arrived: good in 2024, average in 2025, near the bottom in 2026",
       subtitle = "Ravens 3rd and 4th-and-short designed runs (2 yards or less to go, anywhere on the field). Purple = what the Ravens did.\nGrey = what an average team would do on exactly the same snaps. Ranks compare all 32 teams on the gap between the two",
       x = NULL, y = "Share of 3rd/4th-and-short runs",
       caption = paste("Average team, from all 3,010 league 3rd/4th-and-short designed runs in 2024-26. Stuffs: a model using down, distance, field position, defenders",
                       "in the box, personnel, shotgun, score, time and pass likelihood. Conversions: the league rate for the same down, yards to go and goal-line status",
                       "(the fuller model added nothing). Neither knows the team or the runner. 2026 through week 12. Data: nflverse play-by-play.", sep = "\n")) +
  theme_fivethirtyeight(base_size = 12) +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = NA),
        legend.background = element_rect(fill = "white", colour = NA),
        legend.key = element_rect(fill = "white", colour = NA),
        legend.position = "top", legend.justification = "left",
        panel.grid.major = element_line(colour = "#E5E5E5", linewidth = 0.4), panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", size = 15, colour = INK),
        plot.subtitle = element_text(size = 10.5, colour = MUTED),
        plot.caption = element_text(size = 8.5, colour = MUTED, hjust = 0),
        axis.title.y = element_text(size = 10, colour = MUTED),
        axis.text.x = element_text(size = 12, face = "bold", colour = INK),
        strip.text = element_text(face = "bold", size = 12, colour = INK))
ggsave("outputs/fig10_henry_era_short_yardage.png", p, width = 11, height = 6, dpi = 200)
