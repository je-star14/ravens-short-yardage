# Chart for the Bayesian Model 2 (R/32_model2_bayes.R): where the Ravens' 3rd/4th-and-short stuffs came from,
# each source as a posterior median with a 90% credible interval, Lamar-before-Henry era v Henry era.
# Output: outputs/fig12_bayes_stuff_sources.png

suppressPackageStartupMessages({ library(data.table); library(ggplot2); library(ggthemes) })
INK <- "#222222"; MUTED <- "#666666"
ERA <- c(`2019-23: Lamar, before Henry` = "#257de0", `2024-26: Henry` = "#5A45B5")
theme_538w <- function() {
  theme_fivethirtyeight(base_size = 12) +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          legend.background = element_rect(fill = "white", colour = NA),
          legend.key = element_rect(fill = "white", colour = NA),
          panel.grid.major = element_line(colour = "#E5E5E5", linewidth = 0.4),
          plot.title = element_text(face = "bold", size = 16, colour = INK),
          plot.subtitle = element_text(size = 10.5, colour = MUTED),
          plot.caption = element_text(size = 8.5, colour = MUTED, hjust = 0),
          axis.title = element_text(size = 10, colour = MUTED),
          strip.text = element_text(face = "bold", size = 11, colour = INK))
}

p <- fread(file.path("outputs", "model2_bayes_pooled.csv"))
p[, era := fifelse(period == "Ravens 2019-23", names(ERA)[1], names(ERA)[2])]
labs_part <- c(runner = "Running back", qb = "Quarterback", team_blocking_design = "Team blocking and design",
               line_on_field = "Linemen on the field", defense = "Opposing defense", luck = "Luck")
p[, part_lab := factor(labs_part[part], levels = rev(labs_part))]
p[, era := factor(era, levels = names(ERA))]

g <- ggplot(p, aes(x = est, y = part_lab, colour = era)) +
  geom_vline(xintercept = 0, colour = "#9E9E9E", linewidth = 0.5) +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0, orientation = "y", linewidth = 1.1, position = position_dodge(width = 0.6)) +
  geom_point(size = 3.2, position = position_dodge(width = 0.6)) +
  annotate("text", x = -9.5, y = 6.45, label = "fewer stuffs", hjust = 0, size = 3.2, colour = MUTED) +
  annotate("text", x = 5.5, y = 6.45, label = "more stuffs", hjust = 1, size = 3.2, colour = MUTED) +
  scale_colour_manual(values = ERA, name = NULL) +
  scale_x_continuous(breaks = seq(-10, 6, 2)) +
  coord_cartesian(xlim = c(-11, 7), clip = "off") +
  labs(title = "Lamar is the one sure thing in the Ravens' short yardage",
       subtitle = paste0("Stuffs caused by each source on 3rd/4th-and-short designed runs, compared with average.\n",
                         "Dot = best estimate. Line = 90% range. Only the quarterback's range stays clear of zero in both eras."),
       x = "Stuffs caused, compared with average (negative = fewer stuffs)", y = NULL,
       caption = paste0("Bayesian hierarchical model (Stan via brms) on 135,890 designed runs, 2016-2026 through week 12. ",
                        "2019-23: 220 runs. 2024-26: 113 runs.\nData: nflverse play-by-play.")) +
  theme_538w() + theme(axis.title.x = element_text(), axis.text.y = element_text(size = 11, colour = INK),
                       legend.position = "top", legend.justification = "left", plot.title.position = "plot", plot.caption.position = "plot")
ggsave(file.path("outputs", "fig12_bayes_stuff_sources.png"), g, width = 11, height = 6.2, dpi = 200)
cat("Saved outputs/fig12_bayes_stuff_sources.png\n")
