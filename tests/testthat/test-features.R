source(file.path("..", "..", "R", "features.R"))

test_that("aly_weight follows the 120 / 100 / 50 / 0 bands", {
  expect_equal(aly_weight(c(-2, 0, 3, 4, 7, 10, 25)),
               c(-2.4, 0, 3, 4, 5.5, 7, 7))
  expect_true(is.na(aly_weight(NA)))
})

test_that("sy_situation labels 3rd / 4th and short and gives goal line priority", {
  s <- sy_situation(down = c(3, 4, 3, 1, 2, 3, NA),
                    ydstogo = c(2, 1, 3, 10, 1, 1, 1),
                    yardline_100 = c(40, 50, 40, 2, 30, 1, 1))
  expect_equal(s, c("third_short", "fourth_short", NA, "goal_line", NA, "goal_line", NA))
})

test_that("sy_situation thresholds can be changed", {
  expect_equal(sy_situation(3, 3, 40, max_togo = 3), "third_short")
  expect_equal(sy_situation(1, 5, 5, goal_yardline = 5), "goal_line")
  expect_identical(sy_situation(integer(0), integer(0), integer(0)), character(0))
})

test_that("is_converted needs a TD, or a first down on 3rd / 4th, and no lost fumble", {
  expect_equal(is_converted(down = c(3, 4, 1, 1, 3, 3),
                            first_down_rush = c(1, 0, 1, 1, 1, NA),
                            rush_touchdown = c(0, 1, 0, 1, 0, 0),
                            fumble_lost = c(0, 0, 0, 0, 1, 0)),
               c(1L, 1L, 0L, 1L, 0L, 0L))
})

test_that("is_designed_run drops scrambles, aborted plays and missing carriers", {
  expect_equal(is_designed_run(c("run", "run", "run", "pass", "run"),
                               c(0, 1, 0, 0, NA),
                               c(0, 0, 1, 0, 0),
                               c("a", "b", "c", "d", "")),
               c(TRUE, FALSE, FALSE, FALSE, FALSE))
})

test_that("rusher_role groups RB and FB, keeps QB, flags unknown", {
  expect_equal(rusher_role(c("RB", "FB", "QB", "WR", NA)),
               c("RB", "RB", "QB", "other", "unknown"))
})

test_that("parse_personnel reads counts and defaults OL to 5", {
  p <- parse_personnel(c("6 OL, 2 RB, 2 TE, 0 WR", "1 RB, 1 TE, 3 WR", NA))
  expect_equal(p$n_ol, c(6L, 5L, NA))
  expect_equal(p$n_te, c(2L, 1L, NA))
  expect_equal(p$n_wr, c(0L, 3L, NA))
})

test_that("count_ol counts linemen in a positions string", {
  expect_equal(count_ol(c("QB;T;G;C;G;T;RB;TE;WR;WR;WR", "QB;T;T;G;C;G;T;RB;TE;TE;FB", NA)),
               c(5L, 6L, 0L))
})

test_that("ol_on_field keeps only linemen and handles missing lists", {
  out <- ol_on_field(c("a;b;q;c", NA, "b;b;z"), ol_ids = c("a", "b", "c"))
  expect_equal(out, list(c("a", "b", "c"), character(0), "b"))
})

test_that("lineman_design builds one indicator column per lineman, rusher, defence, season", {
  X <- lineman_design(list(c("a", "b"), "b", character(0)),
                      rusher = c("h", "h", "j"), def_season = c("PIT_2024", "CLE_2024", "PIT_2024"),
                      season = c(2024, 2024, 2025))
  expect_equal(dim(X), c(3, 2 + 2 + 2 + 2))
  expect_equal(unname(as.matrix(X[, c("ol:a", "ol:b")])), matrix(c(1, 0, 0, 1, 1, 0), 3))
  expect_equal(unname(Matrix::rowSums(X[, grep("^rb:", colnames(X))])), c(1, 1, 1))
  expect_equal(unname(X[3, "season:2025"]), 1)
})

test_that("logit_to_pts matches the worked example and is zero at zero", {
  expect_equal(round(logit_to_pts(0.25, 0.2), 3), 0.043)
  expect_equal(logit_to_pts(0, 0.35), 0)
})

test_that("build_runs keeps regular-season designed runs and adds outcomes", {
  pbp <- data.table(
    game_id = "g1", play_id = 1:4, season = 2024, season_type = c("REG", "REG", "REG", "POST"),
    posteam = "BAL", defteam = "PIT", down = c(3, 4, 1, 3), ydstogo = c(1, 1, 10, 1),
    yardline_100 = c(40, 30, 60, 40), play_type = c("run", "run", "pass", "run"),
    qb_scramble = 0, aborted_play = 0, rusher_player_id = c("h", "h", NA, "h"),
    yards_gained = c(0, 3, 5, 2), first_down_rush = c(0, 1, 0, 1),
    rush_touchdown = 0, fumble_lost = 0
  )
  r <- build_runs(pbp)
  expect_equal(nrow(r), 2)
  expect_equal(r$converted, c(0L, 1L))
  expect_equal(r$stuffed, c(1L, 0L))
  expect_equal(r$situation, c("third_short", "fourth_short"))
})

test_that("build_runs copes with no qualifying plays", {
  pbp <- data.table(game_id = "g", play_id = 1, season = 2024, season_type = "POST",
                    play_type = "run", qb_scramble = 0, aborted_play = 0,
                    rusher_player_id = "x")
  expect_equal(nrow(build_runs(pbp)), 0)
})
