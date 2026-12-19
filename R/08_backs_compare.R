# Henry vs the other Ravens backs behind the same line, on all RB runs (2024-26).
# Raw stuff rates are unfair if the other backs get lighter boxes or passing-down looks,
# so each carry is compared with its expected stuff rate for that spot (down, distance,
# field position, box count, personnel, shotgun, score, time, pass likelihood).

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages(library(data.table))
source(file.path("R", "features.R"))
source(file.path("R", "models.R"))

runs <- readRDS(file.path(PROC, "runs.rds"))
rb <- runs[role == "RB"]
rb[, goal_line := as.integer(yardline_100 <= SY_GOAL_YARDLINE)]
rb[, qb_carry := 0L]
rb[n_ol < 5, n_ol := NA_integer_]
folds <- game_folds(rb$game_id, CV_FOLDS, CV_SEED)
rb[, x_stuffed := NA_real_]
for (f in 1:5) {
  rb[folds == f, x_stuffed := fit_predict("xgboost", rb[folds != f], rb[folds == f],
                                          "stuffed", MODEL_FEATURES)$test]
}

saveRDS(rb[, .(game_id, play_id, x_stuffed)], file.path(PROC, "rb_all_xstuff.rds"))

henry_id <- "00-0032764"
b <- rb[posteam == "BAL" & season >= 2024]
b[, back := fifelse(rusher_player_id == henry_id, "Henry", "Other RBs")]

tab <- b[, .(carries = .N, box = mean(box, na.rm = TRUE),
             box_8plus = mean(box >= 8, na.rm = TRUE), pass_prob = mean(xpass, na.rm = TRUE),
             shotgun = mean(shotgun), yds_to_go = mean(ydstogo),
             stuff = mean(stuffed), x_stuff = mean(x_stuffed),
             stuff_over_x = mean(stuffed - x_stuffed)), by = .(season, back)][order(season, back)]
cat("Ravens RB runs, all downs:\n"); print(tab, digits = 2)

cat("\nOther backs by name:\n")
print(b[back != "Henry", .(carries = .N, box = mean(box, na.rm = TRUE),
                           pass_prob = mean(xpass, na.rm = TRUE), shotgun = mean(shotgun),
                           stuff = mean(stuffed), x_stuff = mean(x_stuffed)),
        by = rusher_player_name][order(-carries)][1:6], digits = 2)

# Average-back simulation: replay each group's carries 10,000 times with each carry's
# expected stuff probability.
set.seed(3)
sim_tab <- b[, {
  sims <- replicate(10000, sum(runif(.N) < x_stuffed))
  .(carries = .N, actual_stuffs = sum(stuffed), avg_back_median = median(sims),
    share_avg_back_does_better = mean(sims < sum(stuffed)))
}, by = .(season, back)][order(season, back)]
cat("\nAverage-back simulation (stuffs):\n"); print(sim_tab, digits = 3)

fwrite(tab, "outputs/ravens_backs_compare.csv")
fwrite(sim_tab, "outputs/ravens_backs_simulation.csv")
