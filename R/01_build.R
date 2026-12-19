# Build the play-level run table from nflverse play-by-play plus supplements.
# The play-by-play is the same nflfastR data that NFL Savant republishes as CSVs
# (https://nflsavant.com/about), loaded directly with nflreadr because it is ~6x smaller.
# Output: data/processed/runs.rds (every regular-season designed run, 2016 onwards).

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(nflreadr)
})
source(file.path("R", "features.R"))

raw <- RAW
out <- PROC
dir.create(out, recursive = TRUE, showWarnings = FALSE)

pbp_cache <- raw_file("pbp", SEASONS)
if (file.exists(pbp_cache)) {
  pbp <- readRDS(pbp_cache)
} else {
  pbp <- rbindlist(lapply(SEASONS, function(s) {
    d <- as.data.table(load_pbp(s))
    cat(s, nrow(d), "plays\n")
    d[, intersect(PBP_COLS, names(d)), with = FALSE]
  }), fill = TRUE)
  saveRDS(pbp, pbp_cache)
}

part <- readRDS(raw_file("participation", PART_SEASONS))
ftn <- readRDS(raw_file("ftn", FTN_SEASONS))
players <- readRDS(file.path(raw, "players.rds"))

runs <- build_runs(pbp, part, ftn, players, max_togo = SY_MAX_TOGO, goal_yardline = SY_GOAL_YARDLINE)

# Data checks: duplicates, coverage of the joined context.
stopifnot(!anyDuplicated(runs[, .(game_id, play_id)]))
cat("\nDesigned runs:", nrow(runs), "\n")
print(runs[, .(runs = .N, short_yardage = sum(!is.na(situation)),
               box_cov = round(mean(!is.na(box)), 3),
               pers_cov = round(mean(!is.na(n_ol)), 3),
               role_cov = round(mean(role != "unknown"), 3)), by = season][order(season)])

saveRDS(runs, file.path(out, "runs.rds"))
