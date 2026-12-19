# Henry in short yardage: Titans (2016-23) vs Ravens (2024-), raw and against expectation,
# with game-level bootstrap intervals, plus the Ravens' team-level picture.

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(nflreadr)
})

sy <- readRDS(file.path(PROC, "sy_runs.rds"))
players <- readRDS(file.path(RAW, "players.rds"))
henry_id <- players[display_name == "Derrick Henry" & position == "RB", gsis_id][1]
cat("Henry gsis id:", henry_id, "\n")

summ <- function(d) d[, .(
  carries = .N, conv = mean(converted), x_conv = mean(x_converted),
  coe = mean(converted - x_converted), stuff = mean(stuffed), x_stuff = mean(x_stuffed),
  soe = mean(stuffed - x_stuffed), epa = mean(epa, na.rm = TRUE),
  ypc = mean(yards_gained), box = mean(box, na.rm = TRUE)
)]

boot_game <- function(d, stat, B = 2000, seed = 7) {
  set.seed(seed)
  games <- split(seq_len(nrow(d)), d$game_id)
  vapply(seq_len(B), function(i) {
    idx <- unlist(games[sample(length(games), replace = TRUE)], use.names = FALSE)
    stat(d[idx])
  }, numeric(1))
}
ci <- function(x) quantile(x, c(0.05, 0.95))

h <- sy[rusher_player_id == henry_id]
h[, stint := fifelse(posteam == "BAL", "Ravens", fifelse(posteam == "TEN", "Titans", posteam))]

# 1. Combined stints, overall and by situation.
by_stint <- h[, summ(.SD), by = stint]
by_stint_sit <- h[, summ(.SD), by = .(stint, situation)][order(situation, stint)]
cat("\nHenry by stint:\n"); print(by_stint, digits = 3)
cat("\nHenry by stint and situation:\n"); print(by_stint_sit, digits = 3)

# 2. Bootstrap: Ravens minus Titans, conversion over expected and stuff over expected.
coe_fun <- function(d) mean(d$converted - d$x_converted)
soe_fun <- function(d) mean(d$stuffed - d$x_stuffed)
diff_boot <- function(fun) {
  b_bal <- boot_game(h[stint == "Ravens"], fun, seed = 11)
  b_ten <- boot_game(h[stint == "Titans"], fun, seed = 12)
  d <- b_bal - b_ten
  data.table(ravens = mean(b_bal), titans = mean(b_ten), diff = mean(d),
             lo90 = ci(d)[1], hi90 = ci(d)[2], p_ravens_worse = mean(d < 0))
}
boot_tab <- rbind(diff_boot(coe_fun)[, metric := "conversion over expected"],
                  diff_boot(soe_fun)[, metric := "stuff over expected (negative = good)"])
boot_tab[metric != "conversion over expected", p_ravens_worse := 1 - p_ravens_worse]
cat("\nRavens minus Titans (game bootstrap, 90% interval):\n"); print(boot_tab, digits = 3)

# 3. Year by year with intervals.
by_season <- h[, {
  s <- summ(.SD)
  b <- boot_game(.SD, coe_fun, B = 1000, seed = season)
  cbind(s, coe_lo = ci(b)[1], coe_hi = ci(b)[2])
}, by = .(season, stint)][order(season)]
cat("\nHenry by season:\n"); print(by_season, digits = 3)

# 4. League context: RBs with enough short-yardage carries in each era.
rb_rank <- function(seasons, min_n) {
  r <- sy[role == "RB" & season %in% seasons,
          .(carries = .N, conv = mean(converted), coe = mean(converted - x_converted),
            soe = mean(stuffed - x_stuffed), team = paste(unique(posteam), collapse = "/")),
          by = .(rusher_player_id, rusher_player_name)][carries >= min_n]
  r[, coe_rank := frank(-coe)][, soe_rank := frank(soe)][order(coe_rank)]
}
rb_ravens_era <- rb_rank(2024:2026, 40)
rb_titans_era <- rb_rank(2016:2023, 80)
cat("\nRB conversion over expected 2024-26 (min 40 carries),", nrow(rb_ravens_era), "backs:\n")
print(rb_ravens_era[rusher_player_id == henry_id | coe_rank <= 5], digits = 3)
cat("\nRB conversion over expected 2016-23 (min 80 carries),", nrow(rb_titans_era), "backs:\n")
print(rb_titans_era[rusher_player_id == henry_id | coe_rank <= 5], digits = 3)

# 5. Ravens team level: all designed runs, split by who carried it.
team_season <- sy[, .(carries = .N, conv = mean(converted), coe = mean(converted - x_converted),
                      stuff = mean(stuffed), soe = mean(stuffed - x_stuffed)),
                  by = .(posteam, season)]
team_season[, coe_rank := frank(-coe), by = season]
team_season[, soe_rank := frank(soe), by = season]
cat("\nRavens and Titans team short-yardage runs by season (rank of 32):\n")
print(team_season[posteam %in% c("BAL", "TEN")][order(posteam, season)], digits = 3)
bal_split <- sy[posteam == "BAL" & season >= 2024,
                .(carries = .N, conv = mean(converted), coe = mean(converted - x_converted),
                  stuff = mean(stuffed)), by = .(season, carrier = fifelse(role == "QB", "QB", "non-QB"))]
cat("\nRavens 2024- by carrier:\n"); print(bal_split[order(season, carrier)], digits = 3)

# 6. NGS season context: expected rush yards and box counts (all carries, not only short yardage).
ngs <- tryCatch(as.data.table(load_nextgen_stats(stat_type = "rushing"))[
  player_gsis_id == henry_id & week == 0,
  .(season, team = team_abbr, carries = rush_attempts, efficiency,
    pct_8plus_box = percent_attempts_gte_eight_defenders, time_to_los = avg_time_to_los,
    ryoe_per_att = rush_yards_over_expected_per_att, expected_ypc = expected_rush_yards / rush_attempts)
], error = function(e) NULL)
if (!is.null(ngs)) { cat("\nNGS season context:\n"); print(ngs[order(season)], digits = 3) }

dir.create("outputs", showWarnings = FALSE)
fwrite(by_stint, "outputs/henry_by_stint.csv")
fwrite(by_stint_sit, "outputs/henry_by_stint_situation.csv")
fwrite(by_season, "outputs/henry_by_season.csv")
fwrite(boot_tab, "outputs/henry_bootstrap_diff.csv")
fwrite(rb_ravens_era, "outputs/rb_coe_2024_2026.csv")
fwrite(rb_titans_era, "outputs/rb_coe_2016_2023.csv")
fwrite(team_season, "outputs/team_season_short_yardage.csv")
if (!is.null(ngs)) fwrite(ngs, "outputs/henry_ngs_context.csv")

p <- ggplot(by_season, aes(season, coe * 100, colour = stint)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_pointrange(aes(ymin = coe_lo * 100, ymax = coe_hi * 100)) +
  geom_text(aes(label = carries), vjust = -1.2, size = 3, show.legend = FALSE) +
  scale_colour_manual(values = c(Titans = "#4B92DB", Ravens = "#241773")) +
  scale_x_continuous(breaks = 2016:2026) +
  labs(title = "Derrick Henry short-yardage conversion over expected",
       subtitle = "3rd/4th and 2 or less, plus ball at the 2 or closer. Bars: 90% game bootstrap. Labels: carries",
       x = NULL, y = "Conversion over expected (percentage points)", colour = NULL) +
  theme_minimal(base_size = 11)
ggsave("outputs/henry_coe_by_season.png", p, width = 9, height = 5, dpi = 150)
