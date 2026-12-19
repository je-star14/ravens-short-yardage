cfg_file <- file.path("..", "..", "config.yml")

load_constants <- function() {
  old <- setwd(file.path("..", ".."))
  on.exit(setwd(old))
  env <- new.env()
  sys.source(file.path("R", "config.R"), envir = env)
  env
}

test_that("config.yml loads and has every setting the scripts use", {
  cfg <- config::get(file = cfg_file)
  expect_true(all(c("seasons", "short_yardage", "cv", "bayes", "paths") %in% names(cfg)))
  expect_true(all(c("first", "last", "last_participation", "first_ftn") %in% names(cfg$seasons)))
  expect_true(all(c("max_togo", "goal_yardline") %in% names(cfg$short_yardage)))
  expect_true(all(c("chains", "iter", "warmup", "seed") %in% names(cfg$bayes)))
})

test_that("config.yml values are in sensible ranges", {
  cfg <- config::get(file = cfg_file)
  s <- cfg$seasons
  expect_true(s$first <= s$last_participation && s$last_participation <= s$last)
  expect_true(s$first <= s$first_ftn && s$first_ftn <= s$last)
  expect_gte(cfg$short_yardage$max_togo, 1)
  expect_gte(cfg$short_yardage$goal_yardline, 1)
  expect_gte(cfg$cv$folds, 2)
  expect_gt(cfg$bayes$iter, cfg$bayes$warmup)
})

test_that("R/config.R builds the constants and raw file names", {
  env <- load_constants()
  expect_equal(env$SEASONS, 2016:2026)
  expect_equal(env$PART_SEASONS, 2016:2025)
  expect_equal(env$FTN_SEASONS, 2022:2026)
  expect_equal(c(env$SY_MAX_TOGO, env$SY_GOAL_YARDLINE, env$CV_FOLDS, env$CV_SEED), c(2, 2, 5, 1))
  expect_equal(basename(env$raw_file("pbp", env$SEASONS)), "pbp_2016_2026.rds")
  expect_equal(basename(env$raw_file("rosters", env$PART_SEASONS)), "rosters_2016_2025.rds")
})

test_that("the configured short-yardage definition matches sy_situation's defaults", {
  env <- load_constants()
  source(file.path("..", "..", "R", "features.R"), local = TRUE)
  expect_identical(sy_situation(c(3, 4, 1, 3), c(2, 3, 5, 1), c(40, 40, 2, 1),
                                env$SY_MAX_TOGO, env$SY_GOAL_YARDLINE),
                   sy_situation(c(3, 4, 1, 3), c(2, 3, 5, 1), c(40, 40, 2, 1)))
})
