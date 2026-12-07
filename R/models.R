# Expected-outcome models for short-yardage runs. Everything is fitted out of fold with
# folds grouped by game, so plays from one game never sit in both train and test.

suppressPackageStartupMessages({
  library(data.table)
  library(xgboost)
  library(lightgbm)
  library(ranger)
})

# Pre-snap context only. Nothing that names the runner, team or opponent, so the
# expectation is "an average team in this spot".
MODEL_FEATURES <- c("down", "ydstogo", "yardline_100", "goal_line", "box", "n_ol", "n_te",
                    "n_rb", "shotgun", "score_differential", "game_seconds_remaining",
                    "wp", "xpass", "season", "qb_carry")

prep_model_frame <- function(sy) {
  d <- copy(as.data.table(sy))
  d[, goal_line := as.integer(situation == "goal_line")]
  d[, qb_carry := as.integer(role == "QB")]
  # A handful of personnel strings give 1-3 linemen (data errors); treat as missing.
  d[n_ol < 5, n_ol := NA_integer_]
  d
}

# Median imputation plus missing flags, for the models that cannot take NA.
# Medians come from the training rows only.
impute_frame <- function(train, test, cols) {
  tr <- copy(train[, ..cols])
  te <- copy(test[, ..cols])
  for (c in cols) {
    if (anyNA(tr[[c]]) || anyNA(te[[c]])) {
      med <- median(tr[[c]], na.rm = TRUE)
      if (is.na(med)) med <- 0
      tr[, paste0(c, "_miss") := as.integer(is.na(get(c)))]
      te[, paste0(c, "_miss") := as.integer(is.na(get(c)))]
      set(tr, which(is.na(tr[[c]])), c, med)
      set(te, which(is.na(te[[c]])), c, med)
    }
  }
  list(train = tr, test = te)
}

game_folds <- function(game_id, k = 5, seed = 1) {
  set.seed(seed)
  g <- unique(game_id)
  f <- sample(rep(seq_len(k), length.out = length(g)))
  f[match(game_id, g)]
}

log_loss <- function(y, p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
brier <- function(y, p) mean((p - y)^2)
auc <- function(y, p) {
  r <- rank(p)
  n1 <- sum(y == 1)
  n0 <- sum(y == 0)
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

fit_predict <- function(model, train, test, target, feats, seed = 1) {
  y <- train[[target]]
  if (model == "logistic") {
    im <- impute_frame(train, test, feats)
    tr <- cbind(im$train, .y = y)
    fit <- glm(.y ~ ., data = tr, family = binomial())
    return(list(test = predict(fit, im$test, type = "response"),
                train = predict(fit, im$train, type = "response")))
  }
  if (model == "random_forest") {
    im <- impute_frame(train, test, feats)
    tr <- cbind(im$train, .y = factor(y, levels = c(0, 1)))
    fit <- ranger(.y ~ ., data = tr, probability = TRUE, num.trees = 500,
                  min.node.size = 50, mtry = 4, seed = seed)
    return(list(test = predict(fit, im$test)$predictions[, "1"],
                train = predict(fit, im$train)$predictions[, "1"]))
  }
  # Boosted trees: inner 15% of training games held out for early stopping.
  set.seed(seed)
  g <- unique(train$game_id)
  inner <- train$game_id %in% sample(g, round(0.15 * length(g)))
  xtr <- as.matrix(train[!inner, ..feats])
  xva <- as.matrix(train[inner, ..feats])
  xte <- as.matrix(test[, ..feats])
  xall <- as.matrix(train[, ..feats])
  if (model == "xgboost") {
    dtr <- xgb.DMatrix(xtr, label = y[!inner])
    dva <- xgb.DMatrix(xva, label = y[inner])
    fit <- xgb.train(params = list(objective = "binary:logistic", eval_metric = "logloss",
                                   eta = 0.03, max_depth = 3, subsample = 0.8,
                                   colsample_bytree = 0.8, min_child_weight = 20),
                     data = dtr, nrounds = 2000, evals = list(val = dva),
                     early_stopping_rounds = 100, verbose = 0)
    return(list(test = predict(fit, xgb.DMatrix(xte)), train = predict(fit, xgb.DMatrix(xall)),
                fit = fit))
  }
  if (model == "lightgbm") {
    dtr <- lgb.Dataset(xtr, label = y[!inner])
    dva <- lgb.Dataset.create.valid(dtr, xva, label = y[inner])
    fit <- lgb.train(params = list(objective = "binary", metric = "binary_logloss",
                                   learning_rate = 0.03, num_leaves = 8, min_data_in_leaf = 50,
                                   feature_fraction = 0.8, bagging_fraction = 0.8,
                                   bagging_freq = 1, seed = seed, verbose = -1),
                     data = dtr, nrounds = 2000, valids = list(val = dva),
                     early_stopping_rounds = 100, verbose = -1)
    return(list(test = predict(fit, xte), train = predict(fit, xall)))
  }
  stop("unknown model: ", model)
}

#' Out-of-fold predictions for each model. Returns predictions plus a metrics table
#' with train vs test log loss (the overfitting gap).
compare_models <- function(d, target, feats = MODEL_FEATURES, k = 5, seed = 1,
                           models = c("base_rate", "logistic", "random_forest",
                                      "xgboost", "lightgbm")) {
  folds <- game_folds(d$game_id, k, seed)
  oof <- matrix(NA_real_, nrow(d), length(models), dimnames = list(NULL, models))
  train_ll <- setNames(numeric(length(models)), models)
  for (f in seq_len(k)) {
    tr <- d[folds != f]
    te <- d[folds == f]
    for (m in models) {
      if (m == "base_rate") {
        # Situation-only baseline: rate by situation and yards to go in training folds.
        rates <- tr[, .(p = mean(get(target))), by = .(situation, ydstogo)]
        p <- rates[te, on = .(situation, ydstogo), p]
        p[is.na(p)] <- mean(tr[[target]])
        oof[folds == f, m] <- p
        next
      }
      res <- fit_predict(m, tr, te, target, feats, seed)
      oof[folds == f, m] <- res$test
      train_ll[m] <- train_ll[m] + log_loss(tr[[target]], res$train) / k
    }
  }
  y <- d[[target]]
  metrics <- rbindlist(lapply(models, function(m) data.table(
    model = m, log_loss = log_loss(y, oof[, m]), brier = brier(y, oof[, m]),
    auc = auc(y, oof[, m]), train_log_loss = if (m == "base_rate") NA_real_ else train_ll[m]
  )))
  metrics[, overfit_gap := log_loss - train_log_loss]
  list(oof = oof, metrics = metrics, folds = folds)
}

calibration_table <- function(y, p, bins = 10) {
  dt <- data.table(y = y, p = p)
  dt[, bin := cut(p, breaks = unique(quantile(p, seq(0, 1, length.out = bins + 1))),
                  include.lowest = TRUE)]
  dt[, .(pred = mean(p), obs = mean(y), n = .N), by = bin][order(pred)]
}
