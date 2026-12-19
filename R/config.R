# Reads config.yml from the project root and sets the constants the scripts use.
# Every script that reads data sources this file.

CFG <- config::get(file = "config.yml")

SEASONS      <- CFG$seasons$first:CFG$seasons$last
PART_SEASONS <- CFG$seasons$first:CFG$seasons$last_participation
FTN_SEASONS  <- CFG$seasons$first_ftn:CFG$seasons$last

SY_MAX_TOGO      <- CFG$short_yardage$max_togo
SY_GOAL_YARDLINE <- CFG$short_yardage$goal_yardline

CV_FOLDS <- CFG$cv$folds
CV_SEED  <- CFG$cv$seed
BAYES    <- CFG$bayes

RAW  <- CFG$paths$raw
PROC <- CFG$paths$processed
OUT  <- CFG$paths$outputs

# Raw file names carry their seasons, so changing a season range in config.yml
# never reuses a cached file built for different seasons.
raw_file <- function(stem, seasons) file.path(RAW, sprintf("%s_%d_%d.rds", stem, min(seasons), max(seasons)))
