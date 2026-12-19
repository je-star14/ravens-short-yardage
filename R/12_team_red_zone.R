# Team-level: do the Ravens under-convert in the red zone and in short yardage, all play
# types (runs and passes), compared with what an average team would do in the same spots?
#
# Red zone: every drive that reaches the opponent's 20. Outcome = touchdown on the drive.
#   Expected TD from the first red-zone snap: field position, down, distance, score, time,
#   win probability, season.
# Short yardage: every 3rd / 4th and 2 or less snap, run or pass. Outcome = first down or TD.
#   Expected from down, distance, field position, score, time, win probability, season.
#   Play type is NOT an input: choosing run vs pass is part of what the offense does.
# Expectations are out of fold (folds grouped by game). Teams are compared by the gap between
# actual and expected, and by how often an average team would do as badly (simulation).

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages(library(data.table))
source(file.path("R", "models.R"))

p <- readRDS(file.path(PROC, "plays_qb.rds"))
p <- p[(is.na(qb_kneel) | qb_kneel == 0) & (is.na(qb_spike) | qb_spike == 0) &
         (is.na(aborted_play) | aborted_play == 0)]

oof_glm <- function(d, formula, k = CV_FOLDS, seed = CV_SEED) {
  f <- game_folds(d$game_id, k, seed)
  out <- numeric(nrow(d))
  for (i in seq_len(k)) {
    m <- glm(formula, data = d[f != i], family = binomial())
    out[f == i] <- predict(m, d[f == i], type = "response")
  }
  out
}

sim_share_as_bad <- function(p_exp, actual, B = 10000) {
  # share of average-team replays that do as badly or worse than the actual total
  mean(vapply(seq_len(B), function(i) sum(runif(length(p_exp)) < p_exp), numeric(1)) <= actual)
}

# ---- Red zone trips -------------------------------------------------------------------
rz <- p[yardline_100 <= 20]
setorder(rz, game_id, posteam, fixed_drive, play_id)
trips <- rz[, .SD[1], by = .(game_id, posteam, fixed_drive)]
trips[, td := as.integer(fixed_drive_result == "Touchdown")]
trips[, season_f := factor(season)]
trips[, x_td := oof_glm(trips, td ~ splines::ns(yardline_100, 3) + factor(down) + log1p(ydstogo) +
                          goal_to_go + score_differential + game_seconds_remaining + wp + season_f)]
cat("Red zone trips:", nrow(trips), "| TD rate", round(mean(trips$td), 3),
    "| log loss", round(log_loss(trips$td, trips$x_td), 4), "vs base",
    round(log_loss(trips$td, rep(mean(trips$td), nrow(trips))), 4), "\n")

# ---- Short yardage, all plays ---------------------------------------------------------
sy <- p[down %in% 3:4 & ydstogo <= SY_MAX_TOGO]
sy[, conv := as.integer((first_down == 1 | touchdown == 1) &
                          (is.na(fumble_lost) | fumble_lost == 0) &
                          (is.na(interception) | interception == 0))]
sy[, conv := fifelse(is.na(conv), 0L, conv)]
sy[, season_f := factor(season)]
sy[, x_conv := oof_glm(sy, conv ~ factor(down) * ydstogo + splines::ns(yardline_100, 4) +
                         score_differential + game_seconds_remaining + wp + season_f)]
cat("Short-yardage snaps:", nrow(sy), "| conversion", round(mean(sy$conv), 3),
    "| log loss", round(log_loss(sy$conv, sy$x_conv), 4), "vs base",
    round(log_loss(sy$conv, rep(mean(sy$conv), nrow(sy))), 4), "\n")

# ---- Team-season summaries ------------------------------------------------------------
team_tab <- function(d, y, x, label) {
  t <- d[, .(n = .N, actual = sum(get(y)), expected = sum(get(x))), by = .(posteam, season)]
  t[, `:=`(rate = actual / n, x_rate = expected / n, over_x_per100 = 100 * (actual - expected) / n,
           missed_vs_avg = expected - actual)]
  t[, rank := frank(-over_x_per100, ties.method = "min"), by = season]
  t[, metric := label]
  t[]
}
set.seed(11)
rz_team <- team_tab(trips, "td", "x_td", "Red zone TD rate")
sy_team <- team_tab(sy, "conv", "x_conv", "Short-yardage conversion")
bal <- rbind(rz_team, sy_team)[posteam == "BAL" & season >= 2019][order(metric, season)]
bal[, share_avg_team_as_bad := mapply(function(s, m) {
  d <- if (m == "Red zone TD rate") trips[posteam == "BAL" & season == s] else sy[posteam == "BAL" & season == s]
  yv <- if (m == "Red zone TD rate") d$td else d$conv
  xv <- if (m == "Red zone TD rate") d$x_td else d$x_conv
  sim_share_as_bad(xv, sum(yv))
}, season, metric)]
cat("\nRavens vs an average team in the same spots (rank of 32, 1 = best):\n")
print(bal[, .(metric, season, n, rate = round(rate, 3), x_rate = round(x_rate, 3),
              over_x_per100 = round(over_x_per100, 1), missed_vs_avg = round(missed_vs_avg, 1), rank,
              share_avg_team_as_bad = round(share_avg_team_as_bad, 2))])

# ---- Ravens 2024-26 split by who played QB --------------------------------------------
lamar <- "00-0034796"
qb_split <- function(d, y, x, label) {
  d[posteam == "BAL" & season >= 2024, .(n = .N, rate = mean(get(y)), x_rate = mean(get(x)),
                                          over_x_per100 = 100 * mean(get(y) - get(x))),
    by = .(qb = fifelse(qb_id == lamar, "Lamar", "Backup QBs"))][, metric := label][]
}
split_tab <- rbind(qb_split(trips, "td", "x_td", "Red zone TD rate"),
                   qb_split(sy, "conv", "x_conv", "Short-yardage conversion"))
cat("\nRavens 2024-26 by QB on the field:\n"); print(split_tab, digits = 3)
sy_mix <- sy[posteam == "BAL" & season >= 2024, .(snaps = .N, run_share = mean(play_type == "run"),
                                                  qb_run_share = mean(rusher_player_id %in% lamar)),
             by = .(season, qb = fifelse(qb_id == lamar, "Lamar", "Backup QBs"))]
cat("\nShort-yardage play mix:\n"); print(sy_mix[order(season, qb)], digits = 2)

fwrite(rbind(rz_team, sy_team), "outputs/team_red_zone_short_yardage.csv")
fwrite(bal, "outputs/ravens_red_zone_short_yardage.csv")
fwrite(split_tab, "outputs/ravens_rz_sy_by_qb.csv")
saveRDS(list(trips = trips[, .(game_id, posteam, season, qb_id, td, x_td)],
             sy = sy[, .(game_id, play_id, posteam, season, qb_id, conv, x_conv, play_type)]),
        file.path(PROC, "rz_sy_team.rds"))
