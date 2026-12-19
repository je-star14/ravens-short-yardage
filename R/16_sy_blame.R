# MODEL 2 - Whose fault? Split the Ravens' extra 3rd/4th-and-short stuffs into the runner, the
# linemen on the field, the rest of the team's blocking and play design, the QB, the defense,
# and luck.
#
# Short-yardage samples are tiny (about 40 Ravens snaps a season), so every effect is learned
# from ALL designed runs in the league (2016-2026, about 136,000), with an extra term that lets
# each runner and each team-season be different in short yardage specifically.
#
# Step 1  Expected stuff for every designed run from the pre-snap situation only (no team,
#         runner, QB or linemen), out of fold. This is the "average team" baseline.
# Step 2  Line strength on each play: the sum of the five (or six) on-field linemen's ratings
#         from a ridge model (adjusted plus-minus). Cross-fitted: ratings learned on odd games
#         score even games and vice versa, so a play never rates its own linemen.
#         NGS on-field data stops after 2025, so 2026 has no lineman rating.
# Step 3  Mixed-effects logistic model:
#           stuffed ~ offset(logit expected) + short-yardage flag + line strength
#                     + (1 + short-yardage | runner at team) + (1 | QB on the field)
#                     + (1 + short-yardage | offense team-season) + (1 | defense team-season)
#         Random effects are shrunk towards average, more for small samples.
# Step 4  For each Ravens 3rd/4th-and-short run, switch each part off in turn (set it to league
#         average) and see how much the stuff probability falls. Summed over the season, that is
#         how many extra stuffs each part caused. Whatever the model cannot explain is luck.
# Also    Who made the tackle on Ravens stuffs: a defensive lineman (usually a blocker beaten at
#         the line) or a linebacker / defensive back (often an unblocked or second-level player).

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(Matrix)
  library(glmnet)
  library(lme4)
  library(nflreadr)
})
source(file.path("R", "features.R"))
source(file.path("R", "models.R"))

runs <- readRDS(file.path(PROC, "runs.rds"))
p <- readRDS(file.path(PROC, "plays_qb.rds"))
rosters <- readRDS(raw_file("rosters", PART_SEASONS))
players <- readRDS(file.path(RAW, "players.rds"))
henry <- "00-0032764"

d <- merge(runs, p[, .(game_id, play_id, qb_id)], by = c("game_id", "play_id"), all.x = TRUE)
d[, goal_line := as.integer(yardline_100 <= SY_GOAL_YARDLINE)]
d[n_ol < 5, n_ol := NA_integer_]
d[, sy34 := as.integer(down %in% 3:4 & ydstogo <= SY_MAX_TOGO)]
d[, stint := paste(rusher_player_id, posteam, sep = "_")]
d[is.na(qb_id), qb_id := "unknown"]

# ---- Step 1: expected stuff, situation only ---------------------------------------------
feats <- c("down", "ydstogo", "yardline_100", "goal_line", "box", "n_ol", "n_te", "n_rb", "shotgun",
           "score_differential", "game_seconds_remaining", "wp", "xpass", "season")
folds <- game_folds(d$game_id, CV_FOLDS, CV_SEED)
d[, x_stuff := NA_real_]
for (f in 1:5) d[folds == f, x_stuff := fit_predict("xgboost", d[folds != f], d[folds == f], "stuffed", feats)$test]
cat("Designed runs:", nrow(d), "| expected-stuff log loss", round(log_loss(d$stuffed, d$x_stuff), 4),
    "vs base", round(log_loss(d$stuffed, rep(mean(d$stuffed), nrow(d))), 4), "\n")
d[, off := qlogis(pmin(pmax(x_stuff, 1e-4), 1 - 1e-4))]

# ---- Step 2: cross-fitted line strength --------------------------------------------------
ol_ids <- unique(rosters[position == "OL", gsis_id])
d[, ol := ol_on_field(offense_players, ol_ids)]
d[, has_ol := lengths(ol) >= 4]
d[, half := as.integer(factor(game_id)) %% 2L]
d[, ol_strength := NA_real_]
for (h in 0:1) {
  tr <- d[has_ol == TRUE & half == h]
  X <- lineman_design(tr$ol, tr$rusher_player_id, tr$def_season, tr$season)
  pf <- ifelse(grepl("^season:", colnames(X)), 0, 1)
  cvf <- cv.glmnet(X, tr$stuffed, family = "binomial", offset = tr$off, alpha = 0, penalty.factor = pf,
                   foldid = game_folds(tr$game_id, CV_FOLDS, CV_SEED))
  b <- as.matrix(coef(cvf, s = "lambda.min"))[, 1]
  bol <- b[grepl("^ol:", names(b))]; names(bol) <- sub("^ol:", "", names(bol))
  idx <- which(d$has_ol & d$half != h)
  d[idx, ol_strength := vapply(ol, function(x) sum(bol[x], na.rm = TRUE), numeric(1))]
}
sdo <- sd(d$ol_strength, na.rm = TRUE)
d[, ol_z := fifelse(is.na(ol_strength), 0, ol_strength / sdo)]   # positive = MORE stuffs (weaker line)
d[, ol_missing := as.integer(is.na(ol_strength))]
cat("Line strength available on", round(mean(!d$ol_missing), 3), "of runs | SD (log-odds)", round(sdo, 3), "\n")
saveRDS(d[, .(game_id, play_id, season, posteam, rusher_player_id, stuffed, x_stuff, off, sy34, ol_z, ol_missing,
              stint, qb_id, team_season, def_season)], file.path(PROC, "model2_frame.rds"))   # for R/32 (Bayesian refit)

# ---- Step 3: mixed model -----------------------------------------------------------------
m <- glmer(stuffed ~ 1 + offset(off) + sy34 + ol_z + ol_missing + (1 + sy34 | stint) + (1 | qb_id) +
             (1 + sy34 | team_season) + (1 | def_season),
           data = d, family = binomial(), nAGQ = 0,
           control = glmerControl(optimizer = "bobyqa", calc.derivs = FALSE))
cat("\nFixed effects:\n"); print(round(fixef(m), 3))
cat("Random-effect SDs (log-odds):\n"); print(as.data.table(VarCorr(m))[is.na(var2), .(grp, var1, sd = round(sdcor, 3))])

re <- ranef(m)
get_re <- function(term, lev, col) { r <- re[[term]]; v <- r[match(lev, rownames(r)), col]; fifelse(is.na(v), 0, v) }
d[, `:=`(
  c_runner = get_re("stint", stint, "(Intercept)") + sy34 * get_re("stint", stint, "sy34"),
  c_team   = get_re("team_season", team_season, "(Intercept)") + sy34 * get_re("team_season", team_season, "sy34"),
  c_qb     = get_re("qb_id", qb_id, "(Intercept)"),
  c_def    = get_re("def_season", def_season, "(Intercept)"),
  c_line   = fixef(m)["ol_z"] * ol_z
)]
d[, eta_full := off + fixef(m)["(Intercept)"] + fixef(m)["sy34"] * sy34 + fixef(m)["ol_missing"] * ol_missing +
    c_runner + c_team + c_qb + c_def + c_line]

# ---- Step 4: decompose the Ravens' extra stuffs ------------------------------------------
# Part's contribution = sum over plays of P(full) - P(full with that part set to average).
# Whatever is left between actual stuffs and the full model's stuffs is luck / unexplained.
decomp <- function(x) {
  pf <- plogis(x$eta_full)
  part <- function(col) sum(pf - plogis(x$eta_full - x[[col]]))
  data.table(runs = nrow(x), stuffs = sum(x$stuffed), expected = sum(x$x_stuff),
             extra = sum(x$stuffed) - sum(x$x_stuff),
             runner = part("c_runner"), line_on_field = part("c_line"), team_blocking_design = part("c_team"),
             qb = part("c_qb"), defense = part("c_def"),
             luck = sum(x$stuffed) - sum(pf))
}
bal_sy <- d[posteam == "BAL" & sy34 == 1 & season >= 2019]
tab <- bal_sy[, decomp(.SD), by = season][order(season)]
tab_henry <- d[rusher_player_id == henry & sy34 == 1, decomp(.SD), by = .(team = posteam)]
pooled <- rbind(bal_sy[season <= 2023, decomp(.SD)][, period := "Ravens 2019-23"],
                bal_sy[season >= 2024, decomp(.SD)][, period := "Ravens 2024-26"])
cat("\nRavens 3rd/4th-and-short runs: where the extra stuffs came from (stuffs; + = caused more):\n")
print(tab, digits = 2)
cat("\nPooled:\n"); print(pooled, digits = 2)
cat("\nHenry's own 3rd/4th-and-short carries, by team:\n"); print(tab_henry, digits = 2)

# Henry-specific: his short-yardage runner effect by stint, as stuff probability points.
base <- mean(d[sy34 == 1, x_stuff])
st <- re$stint[grepl(henry, rownames(re$stint)), ]
st$pts_all <- plogis(qlogis(base) + st[, "(Intercept)"]) - base
st$pts_sy <- plogis(qlogis(base) + st[, "(Intercept)"] + st[, "sy34"]) - base
cat("\nHenry runner effect on stuff probability at a typical short-yardage snap (negative = fewer stuffs):\n")
print(round(st, 4))

# ---- Who made the stop? ------------------------------------------------------------------
tk <- rbindlist(lapply(SEASONS, function(s) {
  x <- as.data.table(load_pbp(s))
  x[, .(game_id, play_id, tk1 = fcoalesce(solo_tackle_1_player_id, tackle_with_assist_1_player_id,
                                         assist_tackle_1_player_id, tackle_for_loss_1_player_id))]
}))
pos <- unique(rbind(rosters[, .(gsis_id, position)], players[, .(gsis_id, position)]), by = "gsis_id")
stuffs <- merge(d[stuffed == 1 & sy34 == 1, .(game_id, play_id, posteam, season, rusher_player_id)], tk,
                by = c("game_id", "play_id"))
stuffs <- merge(stuffs, pos[, .(tk1 = gsis_id, tk_pos = position)], by = "tk1", all.x = TRUE)
stuffs[, tk_group := fcase(tk_pos %in% c("DL", "DT", "DE", "NT"), "Defensive lineman",
                           tk_pos %in% c("LB", "ILB", "OLB", "MLB"), "Linebacker",
                           tk_pos %in% c("DB", "CB", "S", "FS", "SS"), "Defensive back",
                           default = "Other / unknown")]
who <- rbind(
  stuffs[, .(group = "League 2016-26", n = .N, dl = mean(tk_group == "Defensive lineman"),
             lb = mean(tk_group == "Linebacker"), db = mean(tk_group == "Defensive back"))],
  stuffs[posteam == "BAL" & season %between% c(2019, 2023), .(group = "Ravens 2019-23", n = .N,
         dl = mean(tk_group == "Defensive lineman"), lb = mean(tk_group == "Linebacker"), db = mean(tk_group == "Defensive back"))],
  stuffs[posteam == "BAL" & season >= 2024, .(group = "Ravens 2024-26", n = .N,
         dl = mean(tk_group == "Defensive lineman"), lb = mean(tk_group == "Linebacker"), db = mean(tk_group == "Defensive back"))],
  stuffs[rusher_player_id == henry & posteam == "TEN", .(group = "Henry at Titans", n = .N,
         dl = mean(tk_group == "Defensive lineman"), lb = mean(tk_group == "Linebacker"), db = mean(tk_group == "Defensive back"))],
  stuffs[rusher_player_id == henry & posteam == "BAL", .(group = "Henry at Ravens", n = .N,
         dl = mean(tk_group == "Defensive lineman"), lb = mean(tk_group == "Linebacker"), db = mean(tk_group == "Defensive back"))]
)
cat("\nWho made the tackle on 3rd/4th-and-short stuffs (share of stuffs):\n"); print(who, digits = 2)

fwrite(tab, "outputs/sy34_blame_by_season.csv")
fwrite(pooled, "outputs/sy34_blame_pooled.csv")
fwrite(tab_henry, "outputs/sy34_blame_henry.csv")
fwrite(who, "outputs/sy34_who_made_stop.csv")
