# MODEL 1 - Is it true? Do the Ravens get stuffed on 3rd / 4th and short more than they should?
#
# Plays: every designed run (RB, QB, anyone; no scrambles) on 3rd or 4th down with 2 yards or
# fewer to go, anywhere on the field, regular season 2016-2026, all 32 teams.
# Expected: a model trained on every one of those league plays gives each snap a probability
# of being stuffed (no gain or a loss) and of converting (first down or TD), from what is known
# before the snap: down, distance, field position, defenders in the box, linemen / tight ends /
# backs on the field, shotgun, score, time, win probability, how likely a pass was, season.
# It does NOT know the team, the runner, whether the QB keeps it, or who is blocking, so the
# expectation is "an average team in this exact spot".
# Out of fold: each play's probability comes from a model that never saw that game.
# Result per team-season: actual stuffs - expected stuffs ("extra stuffs"), rank of 32, and
# how often an average team would be stuffed this often (10,000 simulated seasons).

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages(library(data.table))
source(file.path("R", "models.R"))

runs <- readRDS(file.path(PROC, "runs.rds"))
sy <- runs[down %in% 3:4 & ydstogo <= SY_MAX_TOGO]
sy[, goal_line := as.integer(yardline_100 <= SY_GOAL_YARDLINE)]
sy[n_ol < 5, n_ol := NA_integer_]
feats <- c("down", "ydstogo", "yardline_100", "goal_line", "box", "n_ol", "n_te", "n_rb", "shotgun",
           "score_differential", "game_seconds_remaining", "wp", "xpass", "season")
cat("3rd/4th-and-short designed runs, 2016-2026:", nrow(sy), "\n")

# Compare a logistic baseline with xgboost on identical game-grouped folds; keep the better.
pick <- function(target) {
  res <- compare_models(sy, target, feats = feats, k = CV_FOLDS, seed = CV_SEED, models = c("base_rate", "logistic", "xgboost"))
  print(res$metrics[, .(model, log_loss = round(log_loss, 4), auc = round(auc, 3))])
  best <- res$metrics[model != "base_rate"][which.min(log_loss), model]
  cat("->", target, "uses", best, "\n")
  list(p = res$oof[, best], model = best)
}
cat("\nExpected stuff model:\n"); st <- pick("stuffed")
cat("\nExpected conversion model:\n"); cv <- pick("converted")
sy[, `:=`(x_stuff = st$p, x_conv = cv$p)]

# Average-team simulation: replay a team-season's snaps 10,000 times, each snap stuffed with its
# own expected probability; share of replays with at least as many stuffs as really happened.
sims <- 10000L
share_as_bad <- function(p, actual, high_is_bad = TRUE) {
  tot <- vapply(seq_len(sims), function(i) sum(runif(length(p)) < p), numeric(1))
  if (high_is_bad) mean(tot >= actual) else mean(tot <= actual)
}

set.seed(2016)
team <- sy[, .(runs = .N, stuffs = sum(stuffed), x_stuffs = sum(x_stuff),
               convs = sum(converted), x_convs = sum(x_conv)), by = .(posteam, season)]
team[, `:=`(extra_stuffs = stuffs - x_stuffs, extra_stuffs_per100 = 100 * (stuffs - x_stuffs) / runs,
            missed_convs = x_convs - convs, conv_over_x_per100 = 100 * (convs - x_convs) / runs)]
team[, stuff_rank := frank(extra_stuffs_per100, ties.method = "min"), by = season]   # 1 = fewest extra stuffs
team[, conv_rank := frank(-conv_over_x_per100, ties.method = "min"), by = season]

bal <- team[posteam == "BAL"][order(season)]
bal[, avg_team_stuffed_this_often := mapply(function(s, a) {
  d <- sy[posteam == "BAL" & season == s]; share_as_bad(d$x_stuff, a, TRUE)
}, season, stuffs)]
bal[, era := fifelse(season >= 2024, "Henry", fifelse(season >= 2019, "Lamar starter, pre-Henry", "Before"))]
cat("\nRavens 3rd/4th-and-short runs vs an average team (rank of 32: 1 = best):\n")
print(bal[, .(season, era, runs, stuffs, x_stuffs = round(x_stuffs, 1), extra_stuffs = round(extra_stuffs, 1),
              stuff_rank, convs, x_convs = round(x_convs, 1), missed_convs = round(missed_convs, 1), conv_rank,
              avg_team_stuffed_this_often = round(avg_team_stuffed_this_often, 3))])

# Pooled eras, and the league's best and worst in the Henry years.
era_tab <- bal[season >= 2019, .(runs = sum(runs), stuffs = sum(stuffs), x_stuffs = sum(x_stuffs),
                                 extra_per100 = 100 * (sum(stuffs) - sum(x_stuffs)) / sum(runs),
                                 conv_over_x_per100 = 100 * (sum(convs) - sum(x_convs)) / sum(runs)), by = era]
cat("\nRavens by era:\n"); print(era_tab, digits = 3)
lg <- team[season >= 2024, .(runs = sum(runs), extra_per100 = 100 * (sum(stuffs) - sum(x_stuffs)) / sum(runs)),
           by = posteam][order(extra_per100)]
lg[, rank := .I]
cat("\nAll teams 2024-26 pooled, extra stuffs per 100 short-yardage runs (1 = fewest):\n")
print(lg[rank <= 3 | rank >= 30 | posteam == "BAL"], digits = 3)

# Who carried it for Baltimore?
players <- readRDS(file.path(RAW, "players.rds"))
carrier <- sy[posteam == "BAL" & season >= 2019, .(
  runs = .N, stuffs = sum(stuffed), x_stuffs = round(sum(x_stuff), 1), extra = round(sum(stuffed - x_stuff), 1),
  convs = sum(converted), x_convs = round(sum(x_conv), 1)),
  by = .(season, carrier = fifelse(rusher_player_id == "00-0032764", "Henry",
                          fifelse(role == "QB", "QB", "Other RBs")))][order(season, carrier)]
cat("\nRavens by ball carrier:\n"); print(carrier)

fwrite(team, "outputs/sy34_team_seasons.csv")
fwrite(bal, "outputs/sy34_ravens_by_season.csv")
fwrite(carrier, "outputs/sy34_ravens_by_carrier.csv")
fwrite(lg, "outputs/sy34_league_2024_2026.csv")
saveRDS(sy, file.path(PROC, "sy34_runs.rds"))
