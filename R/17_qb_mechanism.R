# Reworking the QB run-game model, and testing the mechanisms behind it.
#
# Problem with the first version (13_qb_run_game.R): most QBs start every game for one team,
# so "QB on the field" and "offense team-season" move together. The mixed model then splits
# credit between them by shrinkage, and great offenses (Brees in New Orleans, Goff under
# Campbell) hand some team credit to their QB. That is why pocket passers ranked so high.
#
# Fix 1  Team-season FIXED effects: every team-season gets its own baseline, so a QB is only
#        compared with the other QBs who played behind the same line, in the same scheme, that
#        same season (injuries, benchings). QBs who were never replaced get no separate rating.
# Fix 2  Mechanisms, each tested within team-season:
#        (a) Box count: do defenses put fewer men in the box against this QB?
#        (b) Defensive backs: do they play more DBs (nickel / dime) against this QB?
#        (c) Mediation: how much of each QB's effect on RB runs disappears once box count and
#            DBs are held fixed? If it disappears, the QB helps by changing the defense.
#        (d) Option threat: a mobile QB should mainly help shotgun / pistol runs (where he can
#            keep it), not under-centre runs. The QB's shotgun-minus-under-centre effect is
#            compared with how often he runs.

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(lme4)
  library(nflreadr)
})

runs <- readRDS(file.path(PROC, "runs.rds"))
p <- readRDS(file.path(PROC, "plays_qb.rds"))
players <- readRDS(file.path(RAW, "players.rds"))
qnames <- players[, .(qb_id = gsis_id, qb_name = display_name)]

dp_cache <- raw_file("participation_defense", PART_SEASONS)
if (!file.exists(dp_cache)) {
  dp <- rbindlist(lapply(PART_SEASONS, function(s) {
    x <- as.data.table(load_participation(s))
    keep <- intersect(c("nflverse_game_id", "play_id", "defense_personnel", "defenders_in_box"), names(x))
    x[, ..keep]
  }), fill = TRUE)
  saveRDS(dp, dp_cache)
}
dp <- readRDS(dp_cache)
dp[, n_db := as.integer(sub(".*?([0-9]+) DB.*", "\\1", defense_personnel))]
dp[!grepl("DB", defense_personnel), n_db := NA_integer_]

rb <- runs[role == "RB"]
rb <- merge(rb, p[, .(game_id, play_id, qb_id)], by = c("game_id", "play_id"))
rb <- merge(rb, dp[, .(game_id = nflverse_game_id, play_id = as.numeric(play_id), n_db)],
            by = c("game_id", "play_id"), all.x = TRUE)
rb <- rb[!is.na(epa) & !is.na(qb_id)]

# QB profile: mobility and passing quality, career.
prof <- p[, .(plays = .N,
              qb_runs = sum((play_type == "run" & rusher_player_id == qb_id) | (qb_scramble == 1 & rusher_player_id == qb_id), na.rm = TRUE),
              designed = sum(play_type == "run" & rusher_player_id == qb_id & (is.na(qb_scramble) | qb_scramble == 0), na.rm = TRUE),
              dropbacks = sum(qb_dropback == 1, na.rm = TRUE), db_epa = sum(epa[qb_dropback == 1], na.rm = TRUE)), by = qb_id]
prof[, `:=`(qb_runs_per100 = 100 * qb_runs / plays, designed_per100 = 100 * designed / plays,
            pass_epa_per_db = db_epa / pmax(dropbacks, 1))]
prof <- merge(prof, qnames, by = "qb_id", all.x = TRUE)

# Only QBs who shared a team-season with another QB can be compared within team-season.
share <- rb[, .(n = .N), by = .(team_season, qb_id)][n >= 25]
multi <- share[, .(k = .N), by = team_season][k >= 2, team_season]
w <- rb[team_season %in% multi & qb_id %in% share[team_season %in% multi, qb_id]]
cat("RB runs in team-seasons with 2+ QBs:", nrow(w), "| team-seasons:", length(multi),
    "| QBs:", uniqueN(w$qb_id), "\n")

fit_qb <- function(formula, data) {
  m <- lmer(formula, data = data, REML = TRUE, control = lmerControl(calc.derivs = FALSE))
  r <- ranef(m)$qb_id
  list(m = m, eff = data.table(qb_id = rownames(r), eff = r[, 1]))
}
# Within team-season QB effect on RB EPA (team-season fixed).
f0 <- fit_qb(epa ~ factor(team_season) + (1 | qb_id) + (1 | rusher_player_id) + (1 | def_season), w)
# Mediation: same model with box count and defensive backs held fixed.
wm <- w[!is.na(box) & !is.na(n_db)]
f0m <- fit_qb(epa ~ factor(team_season) + (1 | qb_id) + (1 | rusher_player_id) + (1 | def_season), wm)
f1m <- fit_qb(epa ~ factor(team_season) + box + factor(pmin(n_db, 7)) + (1 | qb_id) + (1 | rusher_player_id) +
                (1 | def_season), wm)
sd_qb <- function(f) as.data.table(VarCorr(f$m))[grp == "qb_id", sdcor]
cat("\nQB effect SD on RB EPA, within team-season:", round(sd_qb(f0), 4), "\n")
cat("Same plays, before / after holding box count and DBs fixed:", round(sd_qb(f0m), 4), "->", round(sd_qb(f1m), 4), "\n")

# Compare with the first (between-team) version.
old <- fread("outputs/qb_run_game_effects.csv")[, .(qb_id, old_effect100 = effect_per100, rb_carries)]
cmp <- merge(f0$eff[, .(qb_id, within_effect100 = 100 * eff)], old, by = "qb_id")
cmp <- merge(cmp, f1m$eff[, .(qb_id, after_box_db100 = 100 * eff)], by = "qb_id", all.x = TRUE)
cmp <- merge(cmp, prof[, .(qb_id, qb_name, qb_runs_per100, designed_per100, pass_epa_per_db)], by = "qb_id")
nm <- c("Lamar Jackson", "Jalen Hurts", "Josh Allen", "Tom Brady", "Drew Brees", "Jared Goff", "Patrick Mahomes",
        "Dak Prescott", "Aaron Rodgers", "Kyler Murray", "Justin Fields", "Joe Burrow", "Kirk Cousins", "Russell Wilson")
cat("\nBetween-team vs within-team QB effect (EPA per 100 RB carries):\n")
print(cmp[qb_name %in% nm][order(-within_effect100), .(qb_name, old_effect100 = round(old_effect100, 2),
      within_effect100 = round(within_effect100, 2), after_box_db100 = round(after_box_db100, 2),
      qb_runs_per100 = round(qb_runs_per100, 1), pass_epa_per_db = round(pass_epa_per_db, 3))])
cat("Correlation between-team vs within-team effects:", round(cor(cmp$old_effect100, cmp$within_effect100), 3), "\n")

# (a)/(b) Do defenses change against the QB? Box count and DBs, within team-season, same situation.
wb <- w[!is.na(box)]
mbox <- lmer(box ~ factor(team_season) + factor(down) + pmin(ydstogo, 15) + splines::ns(yardline_100, 3) +
               shotgun + n_te + score_differential + (1 | qb_id) + (1 | def_season), data = wb,
             control = lmerControl(calc.derivs = FALSE))
wd <- w[!is.na(n_db)]
mdb <- lmer(n_db ~ factor(team_season) + factor(down) + pmin(ydstogo, 15) + splines::ns(yardline_100, 3) +
              shotgun + n_te + n_wr + score_differential + (1 | qb_id) + (1 | def_season), data = wd,
            control = lmerControl(calc.derivs = FALSE))
bx <- data.table(qb_id = rownames(ranef(mbox)$qb_id), box_eff = ranef(mbox)$qb_id[, 1])
db <- data.table(qb_id = rownames(ranef(mdb)$qb_id), db_eff = ranef(mdb)$qb_id[, 1])
def_resp <- merge(merge(bx, db, by = "qb_id", all = TRUE), prof, by = "qb_id")
def_resp <- merge(def_resp, w[, .(rb_carries = .N), by = qb_id], by = "qb_id")
cat("\nQB effect SD on box count:", round(as.data.table(VarCorr(mbox))[grp == "qb_id", sdcor], 3),
    "| on DBs:", round(as.data.table(VarCorr(mdb))[grp == "qb_id", sdcor], 3), "\n")
cat("Box effect ~ passing + mobility (weighted):\n")
print(summary(lm(box_eff ~ pass_epa_per_db + qb_runs_per100, data = def_resp, weights = rb_carries))$coefficients, digits = 3)
cat("DB effect ~ passing + mobility (weighted):\n")
print(summary(lm(db_eff ~ pass_epa_per_db + qb_runs_per100, data = def_resp, weights = rb_carries))$coefficients, digits = 3)

# (d) Option threat: QB-specific shotgun effect on RB runs.
mopt <- lmer(epa ~ factor(team_season) + shotgun + (1 + shotgun | qb_id) + (1 | rusher_player_id) + (1 | def_season),
             data = w, control = lmerControl(calc.derivs = FALSE))
ro <- ranef(mopt)$qb_id
opt <- data.table(qb_id = rownames(ro), gun_extra100 = 100 * ro[, "shotgun"])
opt <- merge(merge(opt, prof, by = "qb_id"), w[, .(rb_carries = .N, gun_share = mean(shotgun)), by = qb_id], by = "qb_id")
cat("\nShotgun-minus-under-centre QB effect ~ designed QB runs per 100 + passing (weighted):\n")
print(summary(lm(gun_extra100 ~ designed_per100 + pass_epa_per_db, data = opt, weights = rb_carries))$coefficients, digits = 3)
cat("Correlation with designed QB runs per 100:", round(cov.wt(opt[, .(gun_extra100, designed_per100)], wt = opt$rb_carries, cor = TRUE)$cor[1, 2], 3), "\n")
print(opt[qb_name %in% nm][order(-gun_extra100), .(qb_name, gun_extra100 = round(gun_extra100, 2),
      designed_per100 = round(designed_per100, 1), rb_carries)])

fwrite(cmp, "outputs/qb_effects_between_vs_within.csv")
fwrite(def_resp, "outputs/qb_defensive_response.csv")
fwrite(opt, "outputs/qb_option_threat.csv")
