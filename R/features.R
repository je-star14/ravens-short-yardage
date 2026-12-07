# Feature code for the short-yardage project. Pure functions, imported by the analysis
# scripts and by tests/testthat. Keep anything that touches files out of here.

suppressPackageStartupMessages(library(data.table))

# Columns read from the NFL Savant CSVs (they carry ~390 columns; we need these).
PBP_COLS <- c(
  "game_id", "play_id", "season", "season_type", "week", "posteam", "defteam",
  "qtr", "down", "ydstogo", "yardline_100", "goal_to_go", "game_seconds_remaining",
  "score_differential", "play_type", "qb_scramble", "aborted_play", "shotgun",
  "rusher_player_id", "rusher_player_name", "yards_gained", "first_down_rush",
  "rush_touchdown", "fumble_lost", "epa", "success", "run_location", "run_gap",
  "xpass", "wp", "spread_line", "home_team"
)

#' Football Outsiders style adjusted line yards for one carry.
#' Losses count 120%, yards 0-4 count 100%, yards 5-10 count 50%, beyond 10 count 0.
#' Example: a 7-yard run = 4 + 0.5 * 3 = 5.5; a 2-yard loss = -2.4.
aly_weight <- function(yards) {
  yards <- as.numeric(yards)
  out <- ifelse(yards < 0, 1.2 * yards,
                pmin(yards, 4) + 0.5 * pmax(0, pmin(yards, 10) - 4))
  out
}

#' Label short-yardage situations.
#' third_short / fourth_short: 3rd or 4th down with <= max_togo to go.
#' goal_line: ball at or inside the goal_yardline (any down). Goal line takes priority
#' when both apply (e.g. 3rd and goal at the 1).
#' Returns NA for plays that are none of these.
sy_situation <- function(down, ydstogo, yardline_100, max_togo = 2, goal_yardline = 2) {
  out <- rep(NA_character_, length(down))
  short <- !is.na(down) & !is.na(ydstogo) & ydstogo <= max_togo
  out[short & down == 3] <- "third_short"
  out[short & down == 4] <- "fourth_short"
  gl <- !is.na(yardline_100) & !is.na(down) & yardline_100 <= goal_yardline
  out[gl] <- "goal_line"
  out
}

#' A designed run: a run play, not a scramble, not aborted, with a named ball carrier.
is_designed_run <- function(play_type, qb_scramble, aborted_play, rusher_player_id) {
  !is.na(play_type) & play_type == "run" &
    (is.na(qb_scramble) | qb_scramble == 0) &
    (is.na(aborted_play) | aborted_play == 0) &
    !is.na(rusher_player_id) & rusher_player_id != ""
}

#' Did the carry do its job? A touchdown, or a first down on 3rd / 4th down.
#' A lost fumble is never a conversion. On 1st / 2nd down at the goal line only a
#' touchdown counts.
is_converted <- function(down, first_down_rush, rush_touchdown, fumble_lost) {
  td <- !is.na(rush_touchdown) & rush_touchdown == 1
  fd <- !is.na(first_down_rush) & first_down_rush == 1 & !is.na(down) & down %in% 3:4
  lost <- !is.na(fumble_lost) & fumble_lost == 1
  as.integer((td | fd) & !lost)
}

#' Map a roster position to a ball-carrier role.
rusher_role <- function(position) {
  out <- rep("other", length(position))
  out[position %in% c("RB", "FB", "HB")] <- "RB"
  out[position == "QB"] <- "QB"
  out[is.na(position)] <- "unknown"
  out
}

#' Parse an NGS personnel string such as "6 OL, 2 RB, 2 TE, 0 WR" or "1 RB, 1 TE, 3 WR".
#' OL defaults to 5 when not listed. Returns a data.table with n_ol, n_rb, n_te, n_wr.
parse_personnel <- function(x) {
  grab <- function(pos, default) {
    pat <- paste0("([0-9]+) ", pos)
    v <- rep(default, length(x))
    hit <- !is.na(x) & grepl(pat, x)
    v[hit] <- as.integer(sub(paste0(".*?", pat, ".*"), "\\1", x[hit], perl = TRUE))
    v[is.na(x) | x == ""] <- NA_integer_
    v
  }
  data.table(n_ol = grab("OL", 5L), n_rb = grab("RB", 0L),
             n_te = grab("TE", 0L), n_wr = grab("WR", 0L))
}

#' Count offensive linemen on the field from an NGS positions string ("QB;T;G;C;G;T;RB;...").
count_ol <- function(offense_positions) {
  vapply(strsplit(ifelse(is.na(offense_positions), "", offense_positions), ";"),
         function(p) sum(p %in% c("T", "G", "C", "OT", "OG", "OL")), integer(1))
}

#' Offensive linemen on the field for each play.
#' offense_players: ";"-separated gsis ids. ol_ids: character vector of ids that are
#' linemen (from season rosters). Returns a list of character vectors, one per play.
ol_on_field <- function(offense_players, ol_ids) {
  lapply(strsplit(ifelse(is.na(offense_players), "", offense_players), ";", fixed = TRUE),
         function(p) unique(p[p %in% ol_ids]))
}

#' Sparse design matrix for an adjusted plus-minus style model.
#' One column per lineman (1 if on the field), per rusher, per defence team-season, and per
#' season (fixed effects). Rows are plays.
lineman_design <- function(ol_list, rusher, def_season, season) {
  stopifnot(length(ol_list) == length(rusher), length(rusher) == length(def_season))
  n <- length(ol_list)
  block <- function(groups_list, prefix) {
    lens <- lengths(groups_list)
    lev <- sort(unique(unlist(groups_list)))
    if (length(lev) == 0) return(Matrix::Matrix(0, n, 0, sparse = TRUE))
    Matrix::sparseMatrix(i = rep(seq_len(n), lens),
                         j = match(unlist(groups_list), lev), x = 1,
                         dims = c(n, length(lev)),
                         dimnames = list(NULL, paste0(prefix, lev)))
  }
  cbind(block(ol_list, "ol:"), block(as.list(rusher), "rb:"),
        block(as.list(def_season), "def:"), block(as.list(as.character(season)), "season:"))
}

#' Turn a log-odds effect into percentage points at a base rate.
#' Example: base 0.20, effect +0.25 -> plogis(qlogis(0.2) + 0.25) - 0.2 = +0.043.
logit_to_pts <- function(b, base) plogis(qlogis(base) + b) - base

#' Build the play-level run table: every designed run, with short-yardage labels,
#' outcomes and pre-snap context. Short-yardage filtering is left to the caller so
#' the same table also serves the all-runs O-line metrics.
build_runs <- function(pbp, part = NULL, ftn = NULL, players = NULL,
                       max_togo = 2, goal_yardline = 2) {
  pbp <- as.data.table(pbp)
  runs <- pbp[season_type == "REG" &
                is_designed_run(play_type, qb_scramble, aborted_play, rusher_player_id)]
  if (nrow(runs) == 0) return(runs)

  runs[, situation := sy_situation(down, ydstogo, yardline_100, max_togo, goal_yardline)]
  runs[, converted := is_converted(down, first_down_rush, rush_touchdown, fumble_lost)]
  runs[, stuffed := as.integer(yards_gained <= 0)]
  runs[, aly := aly_weight(yards_gained)]
  runs[, team_season := paste(posteam, season, sep = "_")]
  runs[, def_season := paste(defteam, season, sep = "_")]

  if (!is.null(players)) {
    pos <- as.data.table(players)[, .(rusher_player_id = gsis_id, position)]
    pos <- unique(pos, by = "rusher_player_id")
    runs <- merge(runs, pos, by = "rusher_player_id", all.x = TRUE)
    runs[, role := rusher_role(position)]
  }

  if (!is.null(part)) {
    p <- as.data.table(part)[, .(game_id = nflverse_game_id, play_id = as.numeric(play_id),
                                 box_ngs = defenders_in_box, offense_personnel,
                                 offense_positions, offense_players)]
    runs[, play_id := as.numeric(play_id)]
    runs <- merge(runs, unique(p, by = c("game_id", "play_id")),
                  by = c("game_id", "play_id"), all.x = TRUE)
    pers <- parse_personnel(runs$offense_personnel)
    runs[, c("n_ol", "n_rb", "n_te", "n_wr") := pers]
    # Positions string is the more reliable OL count where it exists.
    ol2 <- count_ol(runs$offense_positions)
    use <- which(!is.na(runs$offense_positions) & ol2 >= 5)
    set(runs, use, "n_ol", ol2[use])
  }

  if (!is.null(ftn)) {
    f <- as.data.table(ftn)[, .(game_id = nflverse_game_id, play_id = as.numeric(nflverse_play_id),
                                box_ftn = n_defense_box, is_qb_sneak)]
    runs[, play_id := as.numeric(play_id)]
    runs <- merge(runs, unique(f, by = c("game_id", "play_id")),
                  by = c("game_id", "play_id"), all.x = TRUE)
  }

  if ("box_ngs" %in% names(runs) || "box_ftn" %in% names(runs)) {
    b1 <- if ("box_ngs" %in% names(runs)) runs$box_ngs else NA_real_
    b2 <- if ("box_ftn" %in% names(runs)) runs$box_ftn else NA_real_
    runs[, box := fifelse(!is.na(b1), as.numeric(b1), as.numeric(b2))]
  }
  runs[]
}
