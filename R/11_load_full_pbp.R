# Wider play-by-play extract for the red zone and QB analyses: every offensive play (not only
# runs), with passer ids, drive results and the QB on the field.
# Output: data/raw/pbp_full_2016_2026.rds and data/processed/plays_qb.rds

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(nflreadr)
})

cols <- c("game_id", "play_id", "season", "season_type", "week", "posteam", "defteam", "fixed_drive",
          "fixed_drive_result", "qtr", "down", "ydstogo", "yardline_100", "goal_to_go", "play_type",
          "pass", "rush", "qb_dropback", "qb_scramble", "qb_kneel", "qb_spike", "passer_player_id",
          "passer_player_name", "rusher_player_id", "rusher_player_name", "epa", "success",
          "first_down", "touchdown", "yards_gained", "fumble_lost", "interception", "sack",
          "score_differential", "game_seconds_remaining", "wp", "xpass", "shotgun", "aborted_play",
          "two_point_attempt", "penalty")

cache <- raw_file("pbp_full", SEASONS)
if (file.exists(cache)) {
  pbp <- readRDS(cache)
} else {
  pbp <- rbindlist(lapply(SEASONS, function(s) {
    d <- as.data.table(load_pbp(s))
    d[, intersect(cols, names(d)), with = FALSE]
  }), fill = TRUE)
  saveRDS(pbp, cache)
}

players <- readRDS(file.path(RAW, "players.rds"))
qb_ids <- players[position == "QB", gsis_id]

# QB on the field for every play: the passer on dropbacks, the ball carrier on QB runs, then
# carried forward (and back, for a team's first plays) within each team-game.
p <- pbp[season_type == "REG" & !is.na(posteam) & !is.na(down) & play_type %in% c("run", "pass")]
setorder(p, game_id, posteam, play_id)
p[, qb_raw := fifelse(!is.na(passer_player_id), passer_player_id,
                      fifelse(rusher_player_id %in% qb_ids, rusher_player_id, NA_character_))]
# Last observation carried forward, then next observation carried backward for leading NAs.
fill_dir <- function(x) {
  idx <- ifelse(is.na(x), NA_integer_, seq_along(x))
  idx <- nafill(nafill(idx, "locf"), "nocb")
  x[idx]
}
p[, qb_id := fill_dir(qb_raw), by = .(game_id, posteam)]
p[, qb_raw := NULL]

# Game QB = the QB on the field for most of the team's plays that game.
gq <- p[, .N, by = .(game_id, posteam, qb_id)][order(-N)][, .SD[1], by = .(game_id, posteam)]
p <- merge(p, gq[, .(game_id, posteam, game_qb = qb_id)], by = c("game_id", "posteam"), all.x = TRUE)
p <- merge(p, players[, .(qb_id = gsis_id, qb_name = display_name)], by = "qb_id", all.x = TRUE)

cat("Plays:", nrow(p), "| QB assigned:", round(mean(!is.na(p$qb_id)), 4), "\n")
saveRDS(p, file.path(PROC, "plays_qb.rds"))

# Quick check: who played QB for Baltimore, 2024-26?
print(unique(p[posteam == "BAL" & season >= 2024, .(season, week, game_qb)])[
  , .(games = .N), by = .(season, game_qb)][
  players[, .(game_qb = gsis_id, name = display_name)], on = "game_qb", nomatch = 0][order(season, -games)])
