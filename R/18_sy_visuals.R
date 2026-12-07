# Charts for Model 1 (are the Ravens stuffed too often?) and Model 2 (whose fault?).
# Run after 15_sy_detect.R and 16_sy_blame.R.

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggthemes)
})

INK <- "#222222"; MUTED <- "#666666"
ERA <- c(`2016-18` = "#BDBDBD", `2019-23: Lamar, before Henry` = "#257de0", `2024-26: Henry` = "#5A45B5")

theme_538w <- function() {
  theme_fivethirtyeight(base_size = 12) +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          legend.background = element_rect(fill = "white", colour = NA),
          legend.key = element_rect(fill = "white", colour = NA),
          legend.position = "top", legend.justification = "left",
          panel.grid.major = element_line(colour = "#E5E5E5", linewidth = 0.4),
          plot.title = element_text(face = "bold", size = 16, colour = INK),
          plot.subtitle = element_text(size = 10.5, colour = MUTED),
          plot.caption = element_text(size = 8.5, colour = MUTED, hjust = 0),
          axis.title = element_text(size = 10, colour = MUTED),
          strip.text = element_text(face = "bold", size = 11, colour = INK))
}
ord <- function(x) paste0(x, ifelse(x %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[(x %% 10) + 1]))

# ---- Chart 7: Ravens extra stuffs vs an average team, by season -------------------------
b <- fread("outputs/sy34_ravens_by_season.csv")
b[, era := fcase(season <= 2018, "2016-18", season <= 2023, "2019-23: Lamar, before Henry", default = "2024-26: Henry")]
b[, era := factor(era, levels = names(ERA))]
b[, lab := sprintf("%d of %d\n%s", stuffs, runs, ord(stuff_rank))]
p7 <- ggplot(b, aes(season, extra_stuffs, fill = era)) +
  geom_hline(yintercept = 0, colour = "#9E9E9E", linewidth = 0.5) +
  geom_col(width = 0.62) +
  geom_text(aes(label = lab, vjust = fifelse(extra_stuffs >= 0, -0.2, 1.15)), size = 3.1, colour = INK, lineheight = 0.95) +
  annotate("text", x = 2015.6, y = 0.35, label = "average team in the same spots", hjust = 0, size = 3, colour = MUTED) +
  scale_fill_manual(values = ERA, name = NULL) +
  scale_x_continuous(breaks = 2016:2026) +
  scale_y_continuous(limits = c(-8, 5.5), breaks = seq(-8, 4, 2)) +
  labs(title = "From one of the hardest teams to stuff, to average, to bottom four",
       subtitle = "Ravens 3rd and 4th-and-short designed runs (2 yards or less, anywhere on the field). Bars = stuffs minus what an\naverage team would suffer in the same spots. Below zero = fewer stuffs than average. Labels: stuffs, runs, rank of 32",
       x = NULL, y = "Extra stuffs vs average team",
       caption = paste("Expected stuffs: model trained on 10,536 league 3rd/4th-and-short runs (2016-2026) using down, distance, field position, defenders in the box,",
                       "personnel, shotgun, score, time and pass likelihood; it does not know the team or runner. 2026 through week 12. Data: nflverse play-by-play.", sep = "\n")) +
  theme_538w() + theme(axis.title.y = element_text())
ggsave("outputs/fig7_ravens_extra_stuffs_by_season.png", p7, width = 11, height = 5.8, dpi = 200)

# ---- Chart 8: where the extra stuffs came from ------------------------------------------
pooled <- fread("outputs/sy34_blame_pooled.csv")
long <- melt(pooled, id.vars = c("period", "runs", "stuffs", "expected", "extra"),
             measure.vars = c("runner", "qb", "line_on_field", "team_blocking_design", "defence", "luck"),
             variable.name = "part", value.name = "stuffs_caused")
long[, part := factor(part, levels = rev(c("runner", "qb", "line_on_field", "team_blocking_design", "defence", "luck")),
                      labels = rev(c("Ball carrier", "QB on the field", "Linemen on the field",
                                     "Rest of blocking + play design", "Defence faced", "Luck / unexplained")))]
long[, period := factor(period, levels = c("Ravens 2019-23", "Ravens 2024-26"),
                        labels = c(sprintf("2019-23: %d stuffs, %.0f expected (%d runs)", pooled$stuffs[1], pooled$expected[1], pooled$runs[1]),
                                   sprintf("2024-26: %d stuffs, %.0f expected (%d runs)", pooled$stuffs[2], pooled$expected[2], pooled$runs[2])))]
long[, sign := fifelse(stuffs_caused >= 0, "More stuffs", "Fewer stuffs")]
p8 <- ggplot(long, aes(stuffs_caused, part, fill = sign)) +
  geom_vline(xintercept = 0, colour = "#9E9E9E", linewidth = 0.5) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%+.1f", stuffs_caused), hjust = fifelse(stuffs_caused >= 0, -0.2, 1.2)),
            size = 3.5, colour = INK) +
  facet_wrap(~period) +
  scale_fill_manual(values = c(`More stuffs` = "#f47230", `Fewer stuffs` = "#257de0"), name = NULL) +
  scale_x_continuous(limits = c(-7.5, 4), breaks = seq(-6, 4, 2)) +
  labs(title = "The ball carrier explains most of the change. The line barely registers",
       subtitle = "Ravens 3rd/4th-and-short runs. Each bar: stuffs that part of the play caused (+) or saved (-) compared with league average",
       x = "Stuffs caused vs league average", y = NULL,
       caption = paste("Mixed model on all 135,890 league designed runs (2016-2026), with extra short-yardage terms for each runner and team-season.",
                       "Each part is switched to league average in turn and the drop in expected stuffs is summed. Linemen: cross-fitted ratings of the",
                       "players on the field (no on-field data for 2026). Luck = actual stuffs minus the full model's expectation.", sep = "\n")) +
  theme_538w() + theme(axis.title.x = element_text(), axis.text.y = element_text(size = 11, colour = INK))
ggsave("outputs/fig8_who_caused_the_stuffs.png", p8, width = 11, height = 5.6, dpi = 200)

# ---- Chart 9: who made the tackle ------------------------------------------------------
who <- fread("outputs/sy34_who_made_stop.csv")[group %in% c("League 2016-26", "Ravens 2019-23", "Ravens 2024-26")]
who[, other := 1 - dl - lb - db]
wl <- melt(who, id.vars = c("group", "n"), measure.vars = c("dl", "lb", "db", "other"), variable.name = "tackler", value.name = "share")
wl[, tackler := factor(tackler, levels = c("dl", "lb", "db", "other"),
                       labels = c("Defensive lineman", "Linebacker", "Defensive back", "Unknown"))]
wl <- wl[share > 0.005]
wl[, group := factor(sprintf("%s\n(%d stuffs)", group, n), levels = rev(sprintf("%s\n(%d stuffs)", who$group, who$n)))]
p9 <- ggplot(wl, aes(share, group, fill = tackler)) +
  geom_col(width = 0.6, position = position_stack(reverse = TRUE), colour = "white", linewidth = 0.6) +
  geom_text(aes(label = paste0(round(100 * share), "%")), position = position_stack(vjust = 0.5, reverse = TRUE),
            size = 3.4, colour = "white", fontface = "bold") +
  scale_fill_manual(values = c(`Defensive lineman` = "#257de0", Linebacker = "#f47230", `Defensive back` = "#00b894",
                               Unknown = "#BDBDBD"), name = NULL) +
  scale_x_continuous(labels = function(x) paste0(round(100 * x), "%"), expand = c(0, 0)) +
  labs(title = "Ravens stuffs since 2024 come from linebackers, not linemen",
       subtitle = "Who made the tackle on 3rd/4th-and-short stuffs. A lineman making the stop usually means a blocker was beaten at the line",
       x = NULL, y = NULL,
       caption = "First credited tackler (solo, assisted or tackle for loss), position from season rosters. Small samples for the Ravens. Data: nflverse play-by-play.") +
  theme_538w() + theme(axis.text.y = element_text(size = 10.5, colour = INK))
ggsave("outputs/fig9_who_made_the_stop.png", p9, width = 11, height = 4.6, dpi = 200)
