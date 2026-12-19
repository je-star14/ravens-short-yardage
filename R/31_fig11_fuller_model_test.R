# Test: can the fuller fig 1-style model (situation, box, personnel, score, clock), trained on all
# short-yardage designed runs since 2016, replace fig 11's simple situation rates (2024-26 only)?
# Every 2024-26 play is scored out of fold: its game's fold is held out, and all pre-2024 plays are
# always in training. Compared on the same 2024-26 plays by log loss and Brier score.
# Output: outputs/fig11_model_test_metrics.csv, outputs/fig11_model_test_ravens.csv

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({ library(data.table) })
source(file.path("R", "features.R"))
source(file.path("R", "models.R"))

runs <- readRDS(file.path(PROC, "runs.rds"))
d <- prep_model_frame(runs[!is.na(situation)])           # same play set as fig 11 (R/25), all seasons
d[, goal_line := as.integer(yardline_100 <= SY_GOAL_YARDLINE)]           # as R/25
feats <- MODEL_FEATURES
cat("All short-yardage designed runs:", nrow(d), " of which 2024-26:", d[season >= 2024, .N], "\n")

recent <- which(d$season >= 2024)
folds <- game_folds(d$game_id[recent], CV_FOLDS, CV_SEED)
models <- c("base_rate_2024_26", "base_rate_2016_26", "logistic_2024_26", "logistic_2016_26", "xgboost_2016_26")

score <- function(target) {
  oof <- matrix(NA_real_, length(recent), length(models), dimnames = list(NULL, models))
  for (f in 1:5) {
    te <- d[recent[folds == f]]
    tr_recent <- d[recent[folds != f]]
    tr_all <- rbind(d[season < 2024], tr_recent)
    rate <- function(tr) {
      r <- tr[, .(p = mean(get(target))), by = .(situation, ydstogo)]
      p <- r[te, on = .(situation, ydstogo), p]; p[is.na(p)] <- mean(tr[[target]]); p
    }
    oof[folds == f, "base_rate_2024_26"] <- rate(tr_recent)
    oof[folds == f, "base_rate_2016_26"] <- rate(tr_all)
    oof[folds == f, "logistic_2024_26"]  <- fit_predict("logistic", tr_recent, te, target, feats)$test
    oof[folds == f, "logistic_2016_26"]  <- fit_predict("logistic", tr_all, te, target, feats)$test
    oof[folds == f, "xgboost_2016_26"]   <- fit_predict("xgboost", tr_all, te, target, feats)$test
  }
  y <- d[[target]][recent]
  list(oof = oof, metrics = rbindlist(lapply(models, function(m)
    data.table(target = target, model = m, log_loss = log_loss(y, oof[, m]), brier = brier(y, oof[, m]),
               auc = auc(y, oof[, m])))))
}
conv <- score("converted"); stuf <- score("stuffed")
metrics <- rbind(conv$metrics, stuf$metrics)
metrics[, vs_current := log_loss - log_loss[model == "base_rate_2024_26"], by = target]
cat("\nOut-of-fold on 2024-26 plays (lower log loss = better; vs_current < 0 beats fig 11's model):\n")
print(metrics[, .(target, model, log_loss = round(log_loss, 4), vs_current = round(vs_current, 4),
                  brier = round(brier, 4), auc = round(auc, 3))])
fwrite(metrics, file.path("outputs", "fig11_model_test_metrics.csv"))

# Ravens numbers under the current model and the best fuller model per target.
best <- function(m) m[model != "base_rate_2024_26" & model != "base_rate_2016_26"][which.min(log_loss), model]
bc <- best(conv$metrics); bs <- best(stuf$metrics)
r <- d[recent, .(posteam, season, converted, stuffed)]
r[, `:=`(xc_cur = conv$oof[, "base_rate_2024_26"], xs_cur = stuf$oof[, "base_rate_2024_26"],
         xc_new = conv$oof[, bc], xs_new = stuf$oof[, bs])]
team <- r[, .(runs = .N, conv = 100 * mean(converted), stuff = 100 * mean(stuffed),
              xc_cur = 100 * mean(xc_cur), xc_new = 100 * mean(xc_new),
              xs_cur = 100 * mean(xs_cur), xs_new = 100 * mean(xs_new)), by = .(posteam, season)]
team[, `:=`(cgap_cur = conv - xc_cur, cgap_new = conv - xc_new, sgap_cur = stuff - xs_cur, sgap_new = stuff - xs_new)]
team[, `:=`(crank_cur = frank(-cgap_cur, ties.method = "min"), crank_new = frank(-cgap_new, ties.method = "min"),
            srank_cur = frank(sgap_cur, ties.method = "min"), srank_new = frank(sgap_new, ties.method = "min")), by = season]
bal <- team[posteam == "BAL"][order(season)]
cat("\nRavens, current (simple rates) vs fuller model (conv:", bc, " stuff:", bs, "):\n")
print(bal[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 1) else x)])
fwrite(bal, file.path("outputs", "fig11_model_test_ravens.csv"))
