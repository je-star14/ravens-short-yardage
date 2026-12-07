# Fetch the supplementary nflverse tables that the NFL Savant play-by-play CSVs do not carry.
# The play-by-play itself is downloaded from NFL Savant (https://nflsavant.com/about) as
# data/raw/pbp-YYYY.csv - see README.
#
# participation (NGS via nflverse): box count, personnel, on-field players, pressure. 2016-2025.
# ftn charting: QB sneak flag, box count. 2022 onwards.
# players: gsis id -> position, to tell RB carries from QB carries.

suppressPackageStartupMessages({
  library(nflreadr)
  library(data.table)
})

raw_dir <- file.path("data", "raw")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

part <- rbindlist(lapply(2016:2025, function(s) {
  d <- as.data.table(load_participation(s))
  d[, season := s]
  keep <- c("nflverse_game_id", "play_id", "season", "offense_formation", "offense_personnel",
            "defenders_in_box", "offense_players", "offense_positions", "n_offense")
  d[, intersect(keep, names(d)), with = FALSE]
}), fill = TRUE)
saveRDS(part, file.path(raw_dir, "participation_2016_2025.rds"))

ftn <- rbindlist(lapply(2022:2026, function(s) {
  d <- tryCatch(as.data.table(load_ftn_charting(s)), error = function(e) NULL)
  if (is.null(d)) return(NULL)
  keep <- c("nflverse_game_id", "nflverse_play_id", "season", "n_defense_box", "is_qb_sneak",
            "qb_location", "n_offense_backfield")
  d[, intersect(keep, names(d)), with = FALSE]
}), fill = TRUE)
saveRDS(ftn, file.path(raw_dir, "ftn_2022_2026.rds"))

players <- as.data.table(load_players())[, .(gsis_id, display_name, position, position_group)]
saveRDS(players, file.path(raw_dir, "players.rds"))

cat("participation:", nrow(part), "| ftn:", nrow(ftn), "| players:", nrow(players), "\n")
