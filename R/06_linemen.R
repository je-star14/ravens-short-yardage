# Lineman-level model: adjusted plus-minus for offensive linemen on RB runs.
# outcome ~ offset(logit expected) + sum(linemen on field) + rusher + defense team-season + season
# fitted as a ridge logistic regression (glmnet, alpha = 0), lambda chosen by game-grouped CV.
# Participation data lists the players on the field for 2016-2025, so 2026 is not covered.
#
# Three fits:
#   A. all RB runs, outcome = stuffed (most data; stuffs are where the line shows most)
#   B. short-yardage RB runs, outcome = converted
#   C. short-yardage RB runs, outcome = stuffed
# Then: is a lineman's effect repeatable (odd vs even weeks)? And how good were the lines in
# front of Henry, measured by the linemen actually on the field for each of his carries?

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(Matrix)
  library(glmnet)
  library(ggplot2)
})
source(file.path("R", "features.R"))
source(file.path("R", "models.R"))

runs <- readRDS(file.path(PROC, "runs.rds"))
sy <- readRDS(file.path(PROC, "sy_runs.rds"))
rosters <- readRDS(raw_file("rosters", PART_SEASONS))
players <- readRDS(file.path(RAW, "players.rds"))
henry_id <- players[display_name == "Derrick Henry" & position == "RB", gsis_id][1]
ol_ids <- unique(rosters[position == "OL", gsis_id])
ol_names <- unique(rosters[position == "OL", .(gsis_id, full_name)], by = "gsis_id")

# Expected stuff for every RB run (out of fold, game-grouped), from pre-snap context only.
rb <- runs[role == "RB" & season <= 2025 & !is.na(offense_players)]
rb[, goal_line := as.integer(yardline_100 <= SY_GOAL_YARDLINE)]
rb[, qb_carry := 0L]
rb[n_ol < 5, n_ol := NA_integer_]
folds <- game_folds(rb$game_id, CV_FOLDS, CV_SEED)
rb[, x_stuffed := NA_real_]
for (f in 1:5) {
  p <- fit_predict("xgboost", rb[folds != f], rb[folds == f], "stuffed", MODEL_FEATURES)$test
  rb[folds == f, x_stuffed := p]
}
cat("All-runs expected-stuff log loss:", round(log_loss(rb$stuffed, rb$x_stuffed), 4),
    "vs base rate", round(log_loss(rb$stuffed, rep(mean(rb$stuffed), nrow(rb))), 4), "\n")

rb_sy <- sy[role == "RB" & season <= 2025]
rb_sy <- merge(rb_sy, runs[, .(game_id, play_id, offense_players)], by = c("game_id", "play_id"),
               all.x = TRUE, suffixes = c(".old", ""))
rb_sy <- rb_sy[!is.na(offense_players)]

fit_apm <- function(d, target, xcol, lambda = NULL, seed = CV_SEED) {
  ol <- ol_on_field(d$offense_players, ol_ids)
  keep <- lengths(ol) >= 4
  d <- d[keep]; ol <- ol[keep]
  X <- lineman_design(ol, d$rusher_player_id, d$def_season, d$season)
  y <- d[[target]]
  off <- qlogis(pmin(pmax(d[[xcol]], 1e-4), 1 - 1e-4))
  pf <- ifelse(grepl("^season:", colnames(X)), 0, 1)
  if (is.null(lambda)) {
    cvf <- cv.glmnet(X, y, family = "binomial", offset = off, alpha = 0, penalty.factor = pf,
                     foldid = game_folds(d$game_id, CV_FOLDS, seed), type.measure = "deviance")
    lambda <- cvf$lambda.min
    # Out-of-sample gain over the offset-only model (largest lambda ~ all effects shrunk to 0).
    gain <- 1 - min(cvf$cvm) / cvf$cvm[1]
  } else {
    cvf <- NULL; gain <- NA_real_
  }
  fit <- glmnet(X, y, family = "binomial", offset = off, alpha = 0, penalty.factor = pf,
                lambda = lambda)
  b <- as.matrix(coef(fit))[, 1]
  snaps <- Matrix::colSums(X)
  list(coef = data.table(term = names(b), b = b, snaps = c(NA, snaps[names(b)[-1]])),
       lambda = lambda, cv_gain = gain, base = mean(y), d = d, ol = ol)
}

fits <- list(
  A_all_stuffed = fit_apm(rb, "stuffed", "x_stuffed"),
  B_sy_converted = fit_apm(rb_sy, "converted", "x_converted"),
  C_sy_stuffed = fit_apm(rb_sy, "stuffed", "x_stuffed")
)
cat("\nOut-of-sample deviance gain from adding linemen, runners and defenses:\n")
print(sapply(fits, function(f) round(100 * f$cv_gain, 3)))

# Repeatability: refit each half (odd / even weeks) at the full-data lambda, correlate
# lineman effects for linemen with enough snaps in both halves.
split_half <- function(d, target, xcol, lambda, min_snaps) {
  a <- fit_apm(d[week %% 2 == 1], target, xcol, lambda)$coef
  b <- fit_apm(d[week %% 2 == 0], target, xcol, lambda)$coef
  m <- merge(a[term %like% "^ol:"], b[term %like% "^ol:"], by = "term", suffixes = c("_a", "_b"))
  m <- m[snaps_a >= min_snaps & snaps_b >= min_snaps]
  data.table(linemen = nrow(m), split_half_r = cor(m$b_a, m$b_b))
}
rep_tab <- rbind(
  split_half(rb, "stuffed", "x_stuffed", fits$A_all_stuffed$lambda, 300)[, fit := "A_all_stuffed"],
  split_half(rb_sy, "converted", "x_converted", fits$B_sy_converted$lambda, 40)[, fit := "B_sy_converted"],
  split_half(rb_sy, "stuffed", "x_stuffed", fits$C_sy_stuffed$lambda, 40)[, fit := "C_sy_stuffed"]
)
cat("\nAre lineman effects repeatable? (odd vs even weeks)\n"); print(rep_tab, digits = 3)

# Henry's carries: line strength = sum of the on-field linemen's effects, per carry.
line_strength <- function(fit) {
  b <- fit$coef[term %like% "^ol:", setNames(b, sub("^ol:", "", term))]
  s <- vapply(fit$ol, function(p) sum(b[p], na.rm = TRUE), numeric(1))
  fit$d[, .(posteam, season, rusher_player_id, strength = s)]
}
strength_tab <- rbindlist(lapply(names(fits), function(nm) {
  ls <- line_strength(fits[[nm]])
  ts <- ls[, .(strength = mean(strength), carries = .N), by = .(posteam, season)]
  ts[, pct := frank(strength) / .N, by = season]
  h <- ls[rusher_player_id == henry_id, .(henry_carries = .N, henry_line = mean(strength)), by = .(posteam, season)]
  merge(ts, h, by = c("posteam", "season"))[, fit := nm]
}))
# For stuffs, a negative strength is good. Flip the percentile so 1 = best line in every fit.
strength_tab[fit != "B_sy_converted", pct := 1 - pct + 1 / 32]
cat("\nLine strength in front of Henry (league percentile among team-seasons, 1 = best):\n")
print(dcast(strength_tab, posteam + season ~ fit, value.var = "pct")[order(season)], digits = 2)

era <- strength_tab[, .(mean_pct = mean(pct)), by = .(fit, era = fifelse(posteam == "BAL", "Ravens 2024-25", "Titans 2016-23"))]
cat("\nAverage line percentile by era:\n"); print(dcast(era, era ~ fit, value.var = "mean_pct"), digits = 2)

# Individual linemen on Henry's teams (fit A has the most data).
a <- fits$A_all_stuffed
ol_coef <- a$coef[term %like% "^ol:"][, gsis_id := sub("^ol:", "", term)]
ol_coef[, pts := logit_to_pts(b, a$base)]
ol_coef[, pct := 1 - frank(b) / .N]  # 1 = fewest stuffs allowed
ol_coef <- merge(ol_coef, ol_names, by = "gsis_id", all.x = TRUE)
henry_ol <- unique(rbindlist(lapply(seq_along(a$ol), function(i) {
  if (a$d$rusher_player_id[i] != henry_id) return(NULL)
  data.table(gsis_id = a$ol[[i]], team = a$d$posteam[i], season = a$d$season[i])
})))
henry_ol_snaps <- henry_ol[, .(seasons = paste(range(season), collapse = "-")), by = .(gsis_id, team)]
ol_tab <- merge(henry_ol_snaps, ol_coef[, .(gsis_id, full_name, snaps, pts, pct)], by = "gsis_id")
ol_tab <- ol_tab[snaps >= 300][order(team, pts)]
cat("\nLinemen in front of Henry (all RB runs, stuff effect in percentage points, negative = good):\n")
print(ol_tab[, .(team, full_name, seasons, run_snaps = snaps, stuff_pts = round(100 * pts, 2), pct = round(pct, 2))])

henry_rb <- rbindlist(lapply(names(fits), function(nm) {
  f <- fits[[nm]]
  f$coef[term == paste0("rb:", henry_id), .(fit = nm, b, pts = logit_to_pts(b, f$base))]
}))
cat("\nHenry's own runner effect in each fit (career, after his linemen):\n"); print(henry_rb, digits = 3)

fwrite(rbindlist(lapply(names(fits), function(nm) fits[[nm]]$coef[, fit := nm])), "outputs/lineman_apm_coefs.csv")
fwrite(rep_tab, "outputs/lineman_repeatability.csv")
fwrite(strength_tab, "outputs/henry_line_strength.csv")
fwrite(ol_tab, "outputs/henry_linemen.csv")

ls_all <- line_strength(fits$A_all_stuffed)[, .(strength = mean(strength)), by = .(posteam, season)]
ls_all[, group := fifelse(posteam == "BAL" & season >= 2024, "Ravens 2024-25",
                  fifelse(posteam == "TEN" & season <= 2023, "Titans 2016-23", "Other"))]
p <- ggplot(ls_all, aes(season, -100 * logit_to_pts(strength, fits$A_all_stuffed$base))) +
  geom_jitter(data = ls_all[group == "Other"], width = 0.15, colour = "grey75", size = 1) +
  geom_point(data = ls_all[group != "Other"], aes(colour = group), size = 3) +
  scale_colour_manual(values = c(`Titans 2016-23` = "#4B92DB", `Ravens 2024-25` = "#241773")) +
  scale_x_continuous(breaks = 2016:2025) +
  labs(title = "Run-blocking strength of the linemen on the field",
       subtitle = "Sum of on-field linemen's ridge effects on stuff rate, all RB runs. Higher = fewer stuffs",
       x = NULL, y = "Stuffs prevented per 100 runs vs average line", colour = NULL) +
  theme_minimal(base_size = 11)
ggsave("outputs/line_strength_by_team_season.png", p, width = 9, height = 5, dpi = 150)
