# Henry era only (2024-26). Ravens on 3rd / 4th and short (2 yards or less, anywhere on the
# field), designed runs, against an average team in the same spots in the same seasons.
#
# MODEL 1 - Is it true they get stuffed too often?
#   Trained on every 3rd/4th-and-short designed run by all 32 teams, 2024-26. For each snap it
#   predicts, from what is known before the snap only (down, distance, field position, defenders
#   in the box, linemen / tight ends / backs on the field, shotgun, score, time, win probability,
#   how likely a pass was, season):
#     - chance of a stuff (no gain or a loss)        - chance of converting (first down or TD)
#     - expected yards                               - expected EPA
#   It never sees the team, runner, QB or blockers, so it describes an average team in that spot.
#   Each play is scored by a model that never saw that game (5 folds grouped by game).
#   Ravens totals are compared with the sum of those expectations, and each Ravens season is
#   replayed 10,000 times with an average team to say how unusual the result was.
#
# MODEL 2 - Who is responsible, on each measure?
#   Mixed models on all 2024-26 league designed runs (every down, for enough data), with extra
#   short-yardage terms for each runner and team-season:
#     outcome ~ expected (offset) + short-yardage flag + on-field line rating
#               + (1 + short yardage | runner at team) + (1 | QB on the field)
#               + (1 + short yardage | offense team-season) + (1 | defense team-season)
#   Outcomes: stuff (logistic), EPA per run and yards over expected (linear). Conversion is
#   modelled on 3rd/4th-and-short runs only, since it is not defined on other downs.
#   Each Ravens 3rd/4th-and-short run is then re-scored with one part at league average at a
#   time; the change, summed, is what that part contributed. The rest is luck.

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(xgboost)
  library(Matrix)
  library(glmnet)
  library(lme4)
})
source(file.path("R", "features.R"))
source(file.path("R", "models.R"))

runs <- readRDS(file.path(PROC, "runs.rds"))
p <- readRDS(file.path(PROC, "plays_qb.rds"))
rosters <- readRDS(raw_file("rosters", PART_SEASONS))
henry <- "00-0032764"

d <- runs[season >= 2024]
d <- merge(d, p[, .(game_id, play_id, qb_id)], by = c("game_id", "play_id"), all.x = TRUE)
d[is.na(qb_id), qb_id := "unknown"]
d[, goal_line := as.integer(yardline_100 <= SY_GOAL_YARDLINE)]
d[n_ol < 5, n_ol := NA_integer_]
d[, sy34 := as.integer(down %in% 3:4 & ydstogo <= SY_MAX_TOGO)]
d[, stint := paste(rusher_player_id, posteam, sep = "_")]
d[, yards := pmin(pmax(yards_gained, -10), 30)]   # cap long runs so one breakaway does not dominate
feats <- c("down", "ydstogo", "yardline_100", "goal_line", "box", "n_ol", "n_te", "n_rb", "shotgun",
           "score_differential", "game_seconds_remaining", "wp", "xpass", "season")

# ---- Expected values, out of fold --------------------------------------------------------
xgb_reg_oof <- function(dd, target, k = CV_FOLDS, seed = CV_SEED) {
  f <- game_folds(dd$game_id, k, seed); out <- numeric(nrow(dd))
  for (i in seq_len(k)) {
    tr <- dd[f != i]; set.seed(seed)
    g <- unique(tr$game_id); inner <- tr$game_id %in% sample(g, round(0.15 * length(g)))
    dtr <- xgb.DMatrix(as.matrix(tr[!inner, ..feats]), label = tr[[target]][!inner])
    dva <- xgb.DMatrix(as.matrix(tr[inner, ..feats]), label = tr[[target]][inner])
    m <- xgb.train(params = list(objective = "reg:squarederror", eta = 0.03, max_depth = 3, subsample = 0.8,
                                 colsample_bytree = 0.8, min_child_weight = 20),
                   data = dtr, nrounds = 2000, evals = list(val = dva), early_stopping_rounds = 100, verbose = 0)
    out[f == i] <- predict(m, xgb.DMatrix(as.matrix(dd[f == i, ..feats])))
  }
  out
}
sy <- d[sy34 == 1]
cat("League 3rd/4th-and-short designed runs, 2024-26:", nrow(sy), "\n")
pick <- function(target) {
  res <- compare_models(sy, target, feats = feats, k = CV_FOLDS, seed = CV_SEED, models = c("base_rate", "logistic", "xgboost"))
  # The simple baseline (rate by situation and yards to go) is allowed to win: with ~3,000 plays
  # the extra pre-snap context can overfit.
  best <- res$metrics[which.min(log_loss), model]
  cat(target, ": base", round(res$metrics[model == "base_rate", log_loss], 4), "| logistic",
      round(res$metrics[model == "logistic", log_loss], 4), "| xgboost",
      round(res$metrics[model == "xgboost", log_loss], 4), "-> using", best, "\n")
  res$oof[, best]
}
sy[, x_stuff := pick("stuffed")]
sy[, x_conv := pick("converted")]
sy[, x_yards := xgb_reg_oof(sy, "yards")]
sy[, x_epa := xgb_reg_oof(sy, "epa")]

# ---- MODEL 1: Ravens by season -----------------------------------------------------------
sims <- 10000L
sim_share <- function(prob, actual, more_is_bad) {
  tot <- vapply(seq_len(sims), function(i) sum(runif(length(prob)) < prob), numeric(1))
  if (more_is_bad) mean(tot >= actual) else mean(tot <= actual)
}
team <- sy[, .(runs = .N, stuffs = sum(stuffed), x_stuffs = sum(x_stuff), convs = sum(converted), x_convs = sum(x_conv),
               epa = mean(epa), x_epa = mean(x_epa), ryoe = mean(yards - x_yards)), by = .(posteam, season)]
team[, `:=`(stuff_rate = stuffs / runs, x_stuff_rate = x_stuffs / runs, conv_rate = convs / runs, x_conv_rate = x_convs / runs,
            epa_over_x = epa - x_epa)]
team[, `:=`(stuff_rank = frank((stuffs - x_stuffs) / runs, ties.method = "min"),
            conv_rank = frank(-(convs - x_convs) / runs, ties.method = "min"),
            epa_rank = frank(-epa_over_x, ties.method = "min"),
            ryoe_rank = frank(-ryoe, ties.method = "min")), by = season]
set.seed(24)
bal <- team[posteam == "BAL"][order(season)]
bal[, avg_team_stuffed_this_often := mapply(function(s, a) sim_share(sy[posteam == "BAL" & season == s, x_stuff], a, TRUE), season, stuffs)]
bal[, avg_team_converted_this_rarely := mapply(function(s, a) sim_share(sy[posteam == "BAL" & season == s, x_conv], a, FALSE), season, convs)]
pool <- sy[posteam == "BAL", .(season = "2024-26", runs = .N, stuffs = sum(stuffed), x_stuffs = sum(x_stuff),
                               convs = sum(converted), x_convs = sum(x_conv), epa = mean(epa), x_epa = mean(x_epa),
                               ryoe = mean(yards - x_yards))]
lg_pool <- sy[, .(runs = .N, extra = (sum(stuffed) - sum(x_stuff)) / .N), by = posteam][order(extra)][, rank := .I]
cat("\nMODEL 1 - Ravens 3rd/4th-and-short designed runs vs an average team (ranks of 32, 1 = best):\n")
print(bal[, .(season, runs, stuffs, x_stuffs = round(x_stuffs, 1), stuff_rank, avg_team_stuffed_this_often = round(avg_team_stuffed_this_often, 3),
              convs, x_convs = round(x_convs, 1), conv_rank, avg_team_converted_this_rarely = round(avg_team_converted_this_rarely, 3),
              epa = round(epa, 3), x_epa = round(x_epa, 3), epa_rank, ryoe = round(ryoe, 2), ryoe_rank)])
cat("Pooled 2024-26:\n"); print(pool, digits = 3)
cat("Pooled stuff rank of 32:", lg_pool[posteam == "BAL", rank], "\n")

by_carrier <- sy[posteam == "BAL", .(runs = .N, stuffs = sum(stuffed), x_stuffs = round(sum(x_stuff), 1),
                                     convs = sum(converted), x_convs = round(sum(x_conv), 1),
                                     epa = round(mean(epa), 3), x_epa = round(mean(x_epa), 3), ryoe = round(mean(yards - x_yards), 2)),
                 by = .(carrier = fifelse(rusher_player_id == henry, "Henry", fifelse(role == "QB", "QB", "Other RBs")))]
cat("\nBy ball carrier, 2024-26:\n"); print(by_carrier)

# ---- MODEL 2: decomposition on four measures ----------------------------------------------
# Expected values for all 2024-26 designed runs (needed as the baseline in the mixed models).
d[, x_stuff_all := NA_real_]
fo <- game_folds(d$game_id, CV_FOLDS, CV_SEED)
for (i in 1:5) d[fo == i, x_stuff_all := fit_predict("xgboost", d[fo != i], d[fo == i], "stuffed", feats)$test]
d[, x_yards_all := xgb_reg_oof(d, "yards")]
d[, x_epa_all := xgb_reg_oof(d, "epa")]
d[, off := qlogis(pmin(pmax(x_stuff_all, 1e-4), 1 - 1e-4))]

# Cross-fitted on-field line rating (2024-25; no on-field data for 2026).
ol_ids <- unique(rosters[position == "OL", gsis_id])
d[, ol := ol_on_field(offense_players, ol_ids)]
d[, has_ol := lengths(ol) >= 4]
d[, half := as.integer(factor(game_id)) %% 2L]
d[, ol_rating := NA_real_]
for (h in 0:1) {
  tr <- d[has_ol == TRUE & half == h]
  X <- lineman_design(tr$ol, tr$rusher_player_id, tr$def_season, tr$season)
  pf <- ifelse(grepl("^season:", colnames(X)), 0, 1)
  cvf <- cv.glmnet(X, tr$stuffed, family = "binomial", offset = tr$off, alpha = 0, penalty.factor = pf,
                   foldid = game_folds(tr$game_id, CV_FOLDS, CV_SEED))
  b <- as.matrix(coef(cvf, s = "lambda.min"))[, 1]
  bol <- b[grepl("^ol:", names(b))]; names(bol) <- sub("^ol:", "", names(bol))
  idx <- which(d$has_ol & d$half != h)
  d[idx, ol_rating := vapply(ol, function(x) sum(bol[x], na.rm = TRUE), numeric(1))]
}
d[, ol_z := fifelse(is.na(ol_rating), 0, ol_rating / sd(ol_rating, na.rm = TRUE))]
d[, ol_missing := as.integer(is.na(ol_rating))]

ctrl_g <- glmerControl(optimizer = "bobyqa", calc.derivs = FALSE)
ctrl_l <- lmerControl(calc.derivs = FALSE)
rhs <- "sy34 + ol_z + ol_missing + (1 + sy34 | stint) + (1 | qb_id) + (1 + sy34 | team_season) + (1 | def_season)"
m_stuff <- glmer(as.formula(paste("stuffed ~ 1 + offset(off) +", rhs)), data = d, family = binomial(), nAGQ = 0, control = ctrl_g)
d[, epa_res := epa - x_epa_all]
d[, yds_res := yards - x_yards_all]
m_epa <- lmer(as.formula(paste("epa_res ~ 1 +", rhs)), data = d, control = ctrl_l)
m_yds <- lmer(as.formula(paste("yds_res ~ 1 +", rhs)), data = d, control = ctrl_l)
# Conversion: 3rd/4th-and-short only.
s2 <- merge(d[sy34 == 1], sy[, .(game_id, play_id, x_conv)], by = c("game_id", "play_id"))
s2[, offc := qlogis(pmin(pmax(x_conv, 1e-4), 1 - 1e-4))]
m_conv <- glmer(converted ~ 1 + offset(offc) + ol_z + ol_missing + (1 | stint) + (1 | qb_id) + (1 | team_season) + (1 | def_season),
                data = s2, family = binomial(), nAGQ = 0, control = ctrl_g)

parts <- function(m, x, sy_slope = TRUE) {
  re <- ranef(m); fe <- fixef(m)
  g <- function(term, lev, col) { r <- re[[term]]; if (!col %in% colnames(r)) return(0)
    v <- r[match(lev, rownames(r)), col]; fifelse(is.na(v), 0, v) }
  s <- if (sy_slope) x$sy34 else 0
  data.table(runner = g("stint", x$stint, "(Intercept)") + s * g("stint", x$stint, "sy34"),
             qb = g("qb_id", x$qb_id, "(Intercept)"),
             line = fe["ol_z"] * x$ol_z,
             team = g("team_season", x$team_season, "(Intercept)") + s * g("team_season", x$team_season, "sy34"),
             defense = g("def_season", x$def_season, "(Intercept)"),
             base = fe["(Intercept)"] + (if ("sy34" %in% names(fe)) fe["sy34"] * s else 0) + fe["ol_missing"] * x$ol_missing)
}
decomp_bin <- function(m, x, y, offset_col, sy_slope = TRUE) {
  pt <- parts(m, x, sy_slope); eta <- x[[offset_col]] + rowSums(pt); pf <- plogis(eta)
  ctb <- function(col) sum(pf - plogis(eta - pt[[col]]))
  data.table(actual = sum(x[[y]]), expected = sum(plogis(x[[offset_col]])),
             runner = ctb("runner"), qb = ctb("qb"), line = ctb("line"), team = ctb("team"), defense = ctb("defense"),
             luck = sum(x[[y]]) - sum(pf))
}
decomp_lin <- function(m, x, y, xcol) {
  pt <- parts(m, x)
  data.table(actual = mean(x[[y]]), expected = mean(x[[xcol]]),
             runner = mean(pt$runner), qb = mean(pt$qb), line = mean(pt$line), team = mean(pt$team),
             defense = mean(pt$defense), luck = mean(x[[y]] - x[[xcol]] - rowSums(pt)))
}
bsy <- d[posteam == "BAL" & sy34 == 1]
bs2 <- s2[posteam == "BAL"]
out <- rbindlist(list(
  bsy[, decomp_bin(m_stuff, .SD, "stuffed", "off"), by = season][, measure := "Stuffs (count)"],
  bs2[, decomp_bin(m_conv, .SD, "converted", "offc", FALSE), by = season][, measure := "Conversions (count)"],
  bsy[, decomp_lin(m_epa, .SD, "epa", "x_epa_all"), by = season][, measure := "EPA per run"],
  bsy[, decomp_lin(m_yds, .SD, "yards", "x_yards_all"), by = season][, measure := "Yards per run"]
), fill = TRUE)
out_pool <- rbindlist(list(
  decomp_bin(m_stuff, bsy, "stuffed", "off")[, measure := "Stuffs (count)"],
  decomp_bin(m_conv, bs2, "converted", "offc", FALSE)[, measure := "Conversions (count)"],
  decomp_lin(m_epa, bsy, "epa", "x_epa_all")[, measure := "EPA per run"],
  decomp_lin(m_yds, bsy, "yards", "x_yards_all")[, measure := "Yards per run"]
))
henry_only <- rbindlist(list(
  decomp_bin(m_stuff, bsy[rusher_player_id == henry], "stuffed", "off")[, measure := "Stuffs (count)"],
  decomp_bin(m_conv, bs2[rusher_player_id == henry], "converted", "offc", FALSE)[, measure := "Conversions (count)"],
  decomp_lin(m_epa, bsy[rusher_player_id == henry], "epa", "x_epa_all")[, measure := "EPA per run"],
  decomp_lin(m_yds, bsy[rusher_player_id == henry], "yards", "x_yards_all")[, measure := "Yards per run"]
))
cat("\nMODEL 2 - Ravens 3rd/4th-and-short runs, 2024-26 pooled (", nrow(bsy), "runs). Columns = contribution vs league average:\n")
print(out_pool[, c("measure", "actual", "expected", "runner", "qb", "line", "team", "defense", "luck")], digits = 2)
cat("\nBy season:\n"); print(out[, c("measure", "season", "actual", "expected", "runner", "qb", "line", "team", "defense", "luck")][order(measure, season)], digits = 2)
cat("\nHenry's own carries (", nrow(bsy[rusher_player_id == henry]), "runs):\n")
print(henry_only[, c("measure", "actual", "expected", "runner", "qb", "line", "team", "defense", "luck")], digits = 2)
cat("\nLine-rating coefficients (per SD of on-field line rating; stuffs on log-odds, others in EPA / yards):\n")
print(round(c(stuff = fixef(m_stuff)["ol_z"], conv = fixef(m_conv)["ol_z"], epa = fixef(m_epa)["ol_z"], yards = fixef(m_yds)["ol_z"]), 3))

fwrite(team, "outputs/henry_era_sy34_team.csv")
fwrite(bal, "outputs/henry_era_sy34_ravens.csv")
fwrite(by_carrier, "outputs/henry_era_sy34_by_carrier.csv")
fwrite(out, "outputs/henry_era_model2_by_season.csv")
fwrite(out_pool, "outputs/henry_era_model2_pooled.csv")
fwrite(henry_only, "outputs/henry_era_model2_henry.csv")
