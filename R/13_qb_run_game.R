# Does the quarterback make the running back better? Three designs, strongest last:
#   A. Henry with Lamar vs with a backup (2024-26), against expectation.
#   B. League-wide mixed model on every RB designed run, 2016-2026:
#        RB EPA ~ (1 | QB on the field) + (1 | rusher) + (1 | offense team-season) + (1 | defense team-season)
#      The QB effect = how much better RB runs go with that QB on the field, after the back,
#      the team-season (line, scheme, coach) and the defense. Then: is that effect linked to
#      QB mobility, once QB passing quality is allowed for?
#   C. Within team-season natural experiment: same line, same backs, same coaches, different
#      QB (injuries, benchings). Does the RB run game improve when the more mobile QB plays?

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(lme4)
})

runs <- readRDS(file.path(PROC, "runs.rds"))
xst <- readRDS(file.path(PROC, "rb_all_xstuff.rds"))
p <- readRDS(file.path(PROC, "plays_qb.rds"))
players <- readRDS(file.path(RAW, "players.rds"))
qb_name <- players[, .(qb_id = gsis_id, qb_name = display_name)]
lamar <- "00-0034796"; henry <- "00-0032764"

rb <- runs[role == "RB"]
rb <- merge(rb, xst, by = c("game_id", "play_id"), all.x = TRUE)
rb <- merge(rb, p[, .(game_id, play_id, qb_id)], by = c("game_id", "play_id"))
rb <- rb[!is.na(qb_id) & !is.na(epa)]
cat("RB designed runs with QB assigned:", nrow(rb), "\n")

# ---- QB mobility and passing quality (career, 2016-2026) --------------------------------
on_field <- p[, .(plays = .N,
                  designed = sum(play_type == "run" & rusher_player_id == qb_id & (is.na(qb_scramble) | qb_scramble == 0), na.rm = TRUE),
                  scrambles = sum(qb_scramble == 1 & rusher_player_id == qb_id, na.rm = TRUE),
                  qb_rush_epa = sum(epa[rusher_player_id == qb_id], na.rm = TRUE),
                  dropbacks = sum(qb_dropback == 1, na.rm = TRUE),
                  db_epa = sum(epa[qb_dropback == 1], na.rm = TRUE)), by = qb_id]
on_field[, `:=`(qb_runs_per100 = 100 * (designed + scrambles) / plays,
                designed_per100 = 100 * designed / plays,
                rush_epa_per100 = 100 * qb_rush_epa / plays,
                pass_epa_per_db = db_epa / pmax(dropbacks, 1))]
on_field <- merge(on_field, qb_name, by = "qb_id", all.x = TRUE)

# ---- A. Henry with and without Lamar ---------------------------------------------------
h <- rb[rusher_player_id == henry & posteam == "BAL"]
h[, qb := fifelse(qb_id == lamar, "Lamar", "Backup QB")]
a_tab <- h[, .(carries = .N, epa = mean(epa), success = mean(success, na.rm = TRUE),
               ypc = mean(yards_gained), stuff = mean(stuffed), x_stuff = mean(x_stuffed, na.rm = TRUE),
               box = mean(box, na.rm = TRUE), box_8plus = mean(box >= 8, na.rm = TRUE)),
           by = .(season, qb)][order(season, qb)]
a_all <- h[, .(carries = .N, epa = mean(epa), success = mean(success, na.rm = TRUE),
               ypc = mean(yards_gained), stuff = mean(stuffed), x_stuff = mean(x_stuffed, na.rm = TRUE),
               box = mean(box, na.rm = TRUE), box_8plus = mean(box >= 8, na.rm = TRUE)), by = qb]
cat("\nA. Henry, all carries, with Lamar vs a backup QB:\n"); print(a_all, digits = 3)
print(a_tab, digits = 3)
sy_h <- h[!is.na(situation), .(carries = .N, conv = mean(converted), stuff = mean(stuffed)), by = qb]
cat("Henry short-yardage carries by QB:\n"); print(sy_h, digits = 3)

# ---- B. League mixed model ------------------------------------------------------------
m_epa <- lmer(epa ~ 1 + (1 | qb_id) + (1 | rusher_player_id) + (1 | team_season) + (1 | def_season),
              data = rb, REML = TRUE)
vc <- as.data.table(VarCorr(m_epa))[, .(term = grp, sd = sdcor)]
cat("\nB. Spread of each source on RB EPA per carry (SD):\n"); print(vc, digits = 3)
re <- ranef(m_epa, condVar = TRUE)$qb_id
qb_eff <- data.table(qb_id = rownames(re), qb_effect = re[, 1])
qb_eff <- merge(qb_eff, rb[, .(rb_carries = .N), by = qb_id], by = "qb_id")
qb_eff <- merge(qb_eff, on_field, by = "qb_id")
q <- qb_eff[rb_carries >= 300]
q[, effect_per100 := 100 * qb_effect]   # EPA added per 100 RB carries
cat("QBs with 300+ RB carries on the field:", nrow(q), "\n")

# Is the QB effect linked to mobility, holding passing quality fixed? Weighted by carries.
fit_mob <- lm(effect_per100 ~ qb_runs_per100 + pass_epa_per_db, data = q, weights = rb_carries)
fit_rush <- lm(effect_per100 ~ rush_epa_per100 + pass_epa_per_db, data = q, weights = rb_carries)
cat("\nQB effect ~ QB runs per 100 plays + passing EPA per dropback:\n"); print(summary(fit_mob)$coefficients, digits = 3)
cat("R2:", round(summary(fit_mob)$r.squared, 3), "\n")
cat("\nQB effect ~ QB rushing EPA per 100 plays + passing EPA:\n"); print(summary(fit_rush)$coefficients, digits = 3)
cat("Correlation, QB effect vs QB runs per 100 plays:", round(cor(q$effect_per100, q$qb_runs_per100), 3), "\n")

# Split-half: is a QB's effect on the run game repeatable? Odd vs even games.
rb[, half := fifelse(as.integer(factor(game_id)) %% 2 == 1, "A", "B")]
half_eff <- rbindlist(lapply(c("A", "B"), function(hh) {
  m <- lmer(epa ~ 1 + (1 | qb_id) + (1 | rusher_player_id) + (1 | team_season) + (1 | def_season),
            data = rb[half == hh])
  r <- ranef(m)$qb_id
  data.table(qb_id = rownames(r), eff = r[, 1], half = hh)
}))
hw <- dcast(half_eff, qb_id ~ half, value.var = "eff")[qb_id %in% q$qb_id]
cat("Split-half r of QB run-game effect (QBs with 300+ carries):", round(cor(hw$A, hw$B, use = "complete.obs"), 3), "\n")

top <- q[order(-effect_per100)][, .(qb_name, rb_carries, effect_per100 = round(effect_per100, 2),
                                    qb_runs_per100 = round(qb_runs_per100, 1),
                                    pass_epa_per_db = round(pass_epa_per_db, 3))]
cat("\nTop 12 QB run-game effects (EPA per 100 RB carries):\n"); print(head(top, 12))
cat("\nNamed QBs:\n")
print(top[qb_name %in% c("Lamar Jackson", "Josh Allen", "Jalen Hurts", "Patrick Mahomes", "Justin Fields",
                         "Kyler Murray", "Daniel Jones", "Jayden Daniels", "Joe Burrow", "Jared Goff",
                         "Tom Brady", "Kirk Cousins", "Ryan Tannehill", "Caleb Williams", "Bo Nix")])

# ---- C. Within team-season natural experiment -----------------------------------------
ts_qb <- rb[, .(carries = .N, epa = mean(epa), stuff_over_x = mean(stuffed - x_stuffed, na.rm = TRUE),
                box = mean(box, na.rm = TRUE)), by = .(team_season, qb_id)][carries >= 40]
ts_qb <- merge(ts_qb, on_field[, .(qb_id, qb_runs_per100, pass_epa_per_db, qb_name)], by = "qb_id")
pairs <- ts_qb[, if (.N >= 2) {
  o <- .SD[order(-carries)][1:2]          # the two QBs with the most RB carries that season
  hi <- which.max(o$qb_runs_per100); lo <- 3 - hi
  .(mobile_qb = o$qb_name[hi], other_qb = o$qb_name[lo],
    d_mobility = o$qb_runs_per100[hi] - o$qb_runs_per100[lo],
    d_pass = o$pass_epa_per_db[hi] - o$pass_epa_per_db[lo],
    d_epa100 = 100 * (o$epa[hi] - o$epa[lo]), d_stuff100 = 100 * (o$stuff_over_x[hi] - o$stuff_over_x[lo]),
    d_box = o$box[hi] - o$box[lo], w = min(o$carries))
}, by = team_season]
cat("\nC. Team-seasons with two QBs (40+ RB carries each):", nrow(pairs), "\n")
fit_c <- lm(d_epa100 ~ d_mobility + d_pass, data = pairs, weights = w)
fit_cbox <- lm(d_box ~ d_mobility + d_pass, data = pairs, weights = w)
fit_cst <- lm(d_stuff100 ~ d_mobility + d_pass, data = pairs, weights = w)
cat("RB EPA per 100 carries ~ mobility gap + passing gap:\n"); print(summary(fit_c)$coefficients, digits = 3)
cat("Defenders in box ~ mobility gap + passing gap:\n"); print(summary(fit_cbox)$coefficients, digits = 3)
cat("RB stuffs over expected per 100 ~ mobility gap + passing gap:\n"); print(summary(fit_cst)$coefficients, digits = 3)
cat("Weighted mean RB EPA gain with the more mobile QB (per 100 carries):",
    round(weighted.mean(pairs$d_epa100, pairs$w), 2), "| mean mobility gap", round(weighted.mean(pairs$d_mobility, pairs$w), 2), "\n")
print(pairs[team_season %like% "^BAL_"], digits = 3)

fwrite(a_tab, "outputs/henry_with_without_lamar.csv")
fwrite(q, "outputs/qb_run_game_effects.csv")
fwrite(pairs, "outputs/qb_within_team_pairs.csv")
fwrite(vc, "outputs/qb_run_game_variance.csv")
saveRDS(list(fit_mob = fit_mob, fit_c = fit_c, fit_cbox = fit_cbox), file.path(PROC, "qb_models.rds"))
