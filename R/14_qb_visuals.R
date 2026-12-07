# Charts for the QB run-game and Lamar analyses. Run after 12_team_red_zone.R and 13_qb_run_game.R.

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggthemes)
})

INK <- "#222222"; MUTED <- "#666666"
LAMAR <- "#5A45B5"; BACKUP <- "#BDBDBD"; DOT <- "#257de0"; HILITE <- "#f47230"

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

# ---- Chart 5: does a mobile QB help the run game? -------------------------------------
q <- fread("outputs/qb_run_game_effects.csv")
named <- c("Lamar Jackson", "Jalen Hurts", "Josh Allen", "Justin Fields", "Patrick Mahomes", "Jared Goff",
           "Dak Prescott", "Kyler Murray", "Jayden Daniels", "Joe Burrow", "Tom Brady", "Kirk Cousins",
           "Daniel Jones", "Caleb Williams", "Bo Nix", "Drew Brees")
long <- rbind(q[, .(qb_name, rb_carries, effect = effect_per100, x = qb_runs_per100,
                    panel = "Mobility: QB runs per 100 plays")],
              q[, .(qb_name, rb_carries, effect = effect_per100, x = pass_epa_per_db,
                    panel = "Passing: EPA per dropback")])
long[, panel := factor(panel, levels = c("Mobility: QB runs per 100 plays", "Passing: EPA per dropback"))]
long[, lab := fifelse(qb_name %in% named, qb_name, NA_character_)]
long[, hl := qb_name %in% c("Lamar Jackson", "Jalen Hurts", "Josh Allen")]
r_tab <- long[, .(r = cov.wt(cbind(x, effect), wt = rb_carries, cor = TRUE)$cor[1, 2]), by = panel]
r_tab[, label := sprintf("weighted r = %.2f", r)]

p5 <- ggplot(long, aes(x, effect)) +
  geom_hline(yintercept = 0, colour = "#BDBDBD", linewidth = 0.4) +
  geom_smooth(aes(weight = rb_carries), method = "lm", se = FALSE, colour = MUTED, linewidth = 0.8,
              linetype = "solid", formula = y ~ x) +
  geom_point(aes(size = rb_carries, colour = hl), alpha = 0.75, stroke = 0) +
  ggrepel::geom_text_repel(aes(label = lab), size = 2.9, colour = INK, na.rm = TRUE, min.segment.length = 0.2,
                           segment.colour = "#9E9E9E", segment.size = 0.3, box.padding = 0.35,
                           max.overlaps = Inf, seed = 4) +
  geom_text(data = r_tab, aes(x = -Inf, y = Inf, label = label), hjust = -0.1, vjust = 1.5,
            size = 3.6, colour = INK, fontface = "bold", inherit.aes = FALSE) +
  facet_wrap(~panel, scales = "free_x") +
  scale_colour_manual(values = c(`TRUE` = HILITE, `FALSE` = DOT), guide = "none") +
  scale_size_area(max_size = 6, guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(title = "QBs do lift the run game, but passing explains it better than running",
       subtitle = "Each dot is a QB (300+ RB carries with him on the field, 2016-2026). Up = RB runs gain more EPA with him on the field,\nafter the back, the team-season (line, scheme, coach) and the defence are accounted for. Orange = Jackson, Hurts, Allen",
       x = NULL, y = "EPA added per 100 RB carries",
       caption = paste("Mixed model on 123,598 RB designed runs. QB effects are shrunk towards average; split-half r = 0.53, so they are repeatable.",
                       "Holding passing fixed, each extra QB run per 100 plays adds about 0.07 EPA per 100 RB carries: a small, unclear effect. Data: nflverse play-by-play.", sep = "\n")) +
  theme_538w() + theme(axis.title.y = element_text())
ggsave("outputs/fig5_qb_run_game_effect.png", p5, width = 11, height = 6.2, dpi = 200)

# ---- Chart 6: Ravens with Lamar vs with a backup, 2024-26 -------------------------------
split <- fread("outputs/ravens_rz_sy_by_qb.csv")
hw <- fread("outputs/henry_with_without_lamar.csv")
h_all <- hw[, .(epa = weighted.mean(epa, carries), carries = sum(carries)), by = qb]
h_all[, qb := fifelse(qb == "Lamar", "Lamar", "Backup QBs")]
c6 <- rbind(
  split[, .(qb, metric = paste0(metric, "\nvs average team (per 100)"), value = over_x_per100, n)],
  h_all[, .(qb, metric = "Henry EPA per 100 carries", value = 100 * epa, n = carries)]
)
c6[, metric := factor(metric, levels = c("Red zone TD rate\nvs average team (per 100)",
                                         "Short-yardage conversion\nvs average team (per 100)",
                                         "Henry EPA per 100 carries"))]
c6[, qb := factor(qb, levels = c("Lamar", "Backup QBs"))]
unit <- c("trips", "snaps", "carries")[as.integer(c6$metric)]
c6[, lab := sprintf("%+.1f\n(%d %s)", value, n, unit)]
cat("Chart 6 data:\n"); print(c6)

p6 <- ggplot(c6, aes(qb, value, fill = qb)) +
  geom_hline(yintercept = 0, colour = "#9E9E9E", linewidth = 0.5) +
  geom_col(width = 0.55) +
  geom_text(aes(label = lab, vjust = fifelse(value >= 0, -0.25, 1.15)), size = 3.4, colour = INK, lineheight = 0.95) +
  facet_wrap(~metric, scales = "free_y") +
  scale_y_continuous(expand = expansion(mult = c(0.25, 0.3))) +
  scale_fill_manual(values = c(Lamar = LAMAR, `Backup QBs` = BACKUP), guide = "none") +
  labs(title = "The Ravens are a different offence without Lamar",
       subtitle = "Baltimore 2024-26. Lamar started 33 of 46 games (17 of 17, 12 of 17, 4 of 12 in 2026)",
       x = NULL, y = NULL,
       caption = "Red zone and short yardage: all plays, compared with an average team in the same spots (field position, down, distance, score, time).\nHenry: all designed runs; EPA already accounts for down, distance and field position. Data: nflverse play-by-play.") +
  theme_538w() + theme(axis.text.x = element_text(size = 11, face = "bold", colour = INK))
ggsave("outputs/fig6_ravens_with_without_lamar.png", p6, width = 11, height = 5.4, dpi = 200)
