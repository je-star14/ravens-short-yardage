# Fit and compare expected-conversion and expected-stuff models on every league
# short-yardage designed run, then keep the best model's out-of-fold predictions.
# Output: data/processed/sy_runs.rds, outputs/model_metrics.csv, outputs/calibration_*.csv

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages(library(data.table))
source(file.path("R", "models.R"))

dir.create("outputs", showWarnings = FALSE)
runs <- readRDS(file.path(PROC, "runs.rds"))
sy <- prep_model_frame(runs[!is.na(situation) & role %in% c("RB", "QB", "other")])
cat("Short-yardage designed runs:", nrow(sy), "\n")

all_metrics <- list()
for (target in c("converted", "stuffed")) {
  cat("\n== target:", target, "==\n")
  res <- compare_models(sy, target, k = CV_FOLDS, seed = CV_SEED)
  print(res$metrics)
  # Stability: the same comparison with two more fold seeds.
  extra <- rbindlist(lapply(2:3, function(s) compare_models(sy, target, seed = s)$metrics[, seed := s]))
  stab <- rbind(res$metrics[, seed := 1], extra)[, .(ll_mean = mean(log_loss), ll_sd = sd(log_loss)), by = model]
  cat("Log loss across 3 fold seeds:\n")
  print(stab)
  m <- merge(res$metrics[, !"seed"], stab, by = "model")[, target := target]
  all_metrics[[target]] <- m

  best <- m[model != "base_rate"][which.min(log_loss), model]
  cat("Best model:", best, "\n")
  sy[, paste0("x_", target) := res$oof[, best]]
  sy[, paste0("x_", target, "_logistic") := res$oof[, "logistic"]]
  sy[, paste0("x_", target, "_model") := best]
  for (mm in colnames(res$oof)) {
    fwrite(calibration_table(sy[[target]], res$oof[, mm])[, model := mm],
           file.path("outputs", sprintf("calibration_%s_%s.csv", target, mm)))
  }
}
fwrite(rbindlist(all_metrics), file.path("outputs", "model_metrics.csv"))

# Feature importance from a full-data xgboost fit (gain), for the write-up.
for (target in c("converted", "stuffed")) {
  d <- sy
  fit <- fit_predict("xgboost", d, d[1:10], target, MODEL_FEATURES)$fit
  imp <- as.data.table(xgb.importance(model = fit))
  fwrite(imp, file.path("outputs", sprintf("importance_%s.csv", target)))
  cat("\nTop features for", target, ":\n")
  print(head(imp[, .(Feature, Gain = round(Gain, 3))], 8))
}

saveRDS(sy, file.path(PROC, "sy_runs.rds"))
