# Model 2, refitted as a full Bayesian hierarchical model (Stan via brms + cmdstanr, NUTS, 4 chains x 2 threads).
# Same structure as the lme4 fit in R/16_sy_blame.R:
#   stuffed ~ offset(logit expected) + short-yardage flag + line strength
#             + (1 + short-yardage | runner at team) + (1 | QB on the field)
#             + (1 + short-yardage | offense team-season) + (1 | defense team-season)
# Differences from lme4: the spreads (SDs) of every level are estimated with their uncertainty instead
# of fixed at a single best value, weakly informative priors steady the small groups, and the Ravens
# blame split (runner, line, team blocking and design, QB, defense, luck) is computed on every
# posterior draw, so each part gets a best estimate and a 90% interval.
# Input: data/processed/model2_frame.rds (written by R/16_sy_blame.R)
# Outputs: outputs/model2_bayes_sds.csv, outputs/model2_bayes_pooled.csv, outputs/model2_bayes_by_season.csv,
#          outputs/model2_bayes_henry.csv, outputs/model2_bayes_fit.rds
# Set PILOT=1 in the environment for a short timing run.

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({ library(data.table); library(brms) })
options(brms.backend = "cmdstanr")
if (!requireNamespace("cmdstanr", quietly = TRUE)) stop("cmdstanr is needed: see How to run in the README")
pilot <- Sys.getenv("PILOT") == "1"
henry <- "00-0032764"

d <- readRDS(file.path(PROC, "model2_frame.rds"))
cat("Designed runs:", nrow(d), "\n")

t0 <- Sys.time()
fit <- brm(stuffed ~ 1 + offset(off) + sy34 + ol_z + ol_missing + (1 + sy34 | stint) + (1 | qb_id) +
             (1 + sy34 | team_season) + (1 | def_season),
           data = d, family = bernoulli(), chains = BAYES$chains, cores = BAYES$chains, threads = threading(2),
           iter = if (pilot) 100 else BAYES$iter, warmup = if (pilot) 50 else BAYES$warmup, seed = BAYES$seed,
           refresh = if (pilot) 10 else 50,
           prior = c(prior(normal(0, 1), class = Intercept), prior(normal(0, 1), class = b)))
mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
cat(sprintf("Fit: %.1f min, max Rhat %.3f, min n_eff ratio %.2f\n", mins, max(rhat(fit), na.rm = TRUE),
            min(neff_ratio(fit), na.rm = TRUE)))
if (pilot) quit(save = "no")
saveRDS(fit, file.path("outputs", "model2_bayes_fit.rds"))

# ---- Spreads of each source, next to lme4 -----------------------------------------------------
vc <- VarCorr(fit, summary = FALSE)
sds <- do.call(cbind, lapply(names(vc), function(g) { m <- vc[[g]]$sd; colnames(m) <- paste(g, colnames(m)); m }))
sd_tab <- data.table(term = colnames(sds), sd = apply(sds, 2, median),
                     lo = apply(sds, 2, quantile, 0.05), hi = apply(sds, 2, quantile, 0.95))
cat("\nSpread of each source (SD, log-odds; posterior median and 90% interval):\n"); print(sd_tab, digits = 3)

# ---- Blame split on every draw ------------------------------------------------------------------
fx <- fixef(fit, summary = FALSE)
colnames(fx)[colnames(fx) == "Intercept"] <- "(Intercept)"
re <- ranef(fit, summary = FALSE)
get_b <- function(g, t, l) {                      # draws x rows; levels the model never saw get 0
  m0 <- re[[g]][, , if (t == "(Intercept)") "Intercept" else t]
  j <- match(l, colnames(m0))
  m <- m0[, pmax(j, 1L), drop = FALSE]; m[, is.na(j)] <- 0; m
}
set.seed(16)
keep <- sample.int(nrow(fx), 800)
decomp <- function(x) {
  k <- keep
  sy <- matrix(x$sy34, length(k), nrow(x), byrow = TRUE)
  c_runner <- get_b("stint", "(Intercept)", x$stint)[k, , drop = FALSE] + sy * get_b("stint", "sy34", x$stint)[k, , drop = FALSE]
  c_team <- get_b("team_season", "(Intercept)", x$team_season)[k, , drop = FALSE] +
    sy * get_b("team_season", "sy34", x$team_season)[k, , drop = FALSE]
  c_qb <- get_b("qb_id", "(Intercept)", x$qb_id)[k, , drop = FALSE]
  c_def <- get_b("def_season", "(Intercept)", x$def_season)[k, , drop = FALSE]
  c_line <- outer(fx[k, "ol_z"], x$ol_z)
  eta <- matrix(x$off, length(k), nrow(x), byrow = TRUE) + fx[k, "(Intercept)"] + outer(fx[k, "sy34"], x$sy34) +
    outer(fx[k, "ol_missing"], x$ol_missing) + c_runner + c_team + c_qb + c_def + c_line
  pf <- plogis(eta)
  part <- function(cc) rowSums(pf - plogis(eta - cc))
  draws <- data.table(runner = part(c_runner), line_on_field = part(c_line), team_blocking_design = part(c_team),
                      qb = part(c_qb), defense = part(c_def), luck = sum(x$stuffed) - rowSums(pf))
  long <- melt(draws, measure.vars = names(draws), variable.name = "part")
  cbind(data.table(runs = nrow(x), stuffs = sum(x$stuffed), expected = round(sum(x$x_stuff), 1)),
        long[, .(est = median(value), lo = quantile(value, 0.05), hi = quantile(value, 0.95)), by = part])
}
bal_sy <- d[posteam == "BAL" & sy34 == 1 & season >= 2019]
pooled <- rbind(cbind(period = "Ravens 2019-23", decomp(bal_sy[season <= 2023])),
                cbind(period = "Ravens 2024-26", decomp(bal_sy[season >= 2024])))
by_season <- rbindlist(lapply(sort(unique(bal_sy$season)), function(y) cbind(season = y, decomp(bal_sy[season == y]))))
henry_tab <- rbindlist(lapply(c("TEN", "BAL"), function(t) cbind(team = t, decomp(d[rusher_player_id == henry & sy34 == 1 & posteam == t]))))

# Henry's runner effect at a typical short-yardage snap, as stuff probability points.
base <- mean(d[sy34 == 1, x_stuff])
hen <- rbindlist(lapply(c("TEN", "BAL"), function(t) {
  st <- paste0(henry, "_", t)
  b0 <- get_b("stint", "(Intercept)", st)[, 1]; b1 <- get_b("stint", "sy34", st)[, 1]
  v <- 100 * (plogis(qlogis(base) + b0 + b1) - base)
  data.table(team = t, pts_sy = median(v), lo = quantile(v, 0.05), hi = quantile(v, 0.95), p_worse_than_avg = mean(v > 0))
}))

cat("\nRavens 3rd/4th-and-short: where the extra stuffs came from (stuffs; + = caused more):\n"); print(pooled, digits = 2)
cat("\nHenry's own 3rd/4th-and-short carries:\n"); print(henry_tab, digits = 2)
cat("\nHenry runner effect at a typical short-yardage snap (stuff % points; + = more stuffs than an average back):\n")
print(hen, digits = 3)

fwrite(sd_tab, file.path("outputs", "model2_bayes_sds.csv"))
fwrite(pooled, file.path("outputs", "model2_bayes_pooled.csv"))
fwrite(by_season, file.path("outputs", "model2_bayes_by_season.csv"))
fwrite(rbind(henry_tab, fill = TRUE), file.path("outputs", "model2_bayes_henry.csv"))
fwrite(hen, file.path("outputs", "model2_bayes_henry_effect.csv"))
