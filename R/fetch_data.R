# Fetch the supplementary nflverse tables that the NFL Savant play-by-play CSVs do not carry.
# The play-by-play itself is downloaded from NFL Savant (https://nflsavant.com/about) as
# data/raw/pbp-YYYY.csv - see README.
#
# participation (NGS via nflverse): box count, personnel, on-field players, pressure. 2016-2025.
# ftn charting: QB sneak flag, box count. 2022 onwards.
# players: gsis id -> position, to tell RB carries from QB carries.

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(nflreadr)
  library(data.table)
})

raw_dir <- RAW
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

part <- rbindlist(lapply(PART_SEASONS, function(s) {
  d <- as.data.table(load_participation(s))
  d[, season := s]
  keep <- c("nflverse_game_id", "play_id", "season", "offense_formation", "offense_personnel",
            "defenders_in_box", "offense_players", "offense_positions", "n_offense")
  d[, intersect(keep, names(d)), with = FALSE]
}), fill = TRUE)
saveRDS(part, raw_file("participation", PART_SEASONS))

ftn <- rbindlist(lapply(FTN_SEASONS, function(s) {
  d <- tryCatch(as.data.table(load_ftn_charting(s)), error = function(e) NULL)
  if (is.null(d)) return(NULL)
  keep <- c("nflverse_game_id", "nflverse_play_id", "season", "n_defense_box", "is_qb_sneak",
            "qb_location", "n_offense_backfield")
  d[, intersect(keep, names(d)), with = FALSE]
}), fill = TRUE)
saveRDS(ftn, raw_file("ftn", FTN_SEASONS))

# rosters: position OL identifies the linemen on the field (R/06, R/16, R/19).
rosters <- as.data.table(load_rosters(PART_SEASONS))[, .(season, team, gsis_id, full_name, position)]
saveRDS(rosters, raw_file("rosters", PART_SEASONS))

players <- as.data.table(load_players())[, .(gsis_id, display_name, position, position_group)]
saveRDS(players, file.path(raw_dir, "players.rds"))

cat("participation:", nrow(part), "| ftn:", nrow(ftn), "| rosters:", nrow(rosters), "| players:", nrow(players), "\n")
