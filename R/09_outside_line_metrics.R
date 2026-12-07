# Outside checks on the line: yards before contact (Pro Football Reference, via nflverse)
# and ESPN Run Block Win Rate (NGS tracking, hand-copied from ESPN's annual leaderboards
# into data/external/espn_run_block_win_rate.csv with source links).
#
# Yards before contact (YBC) per carry is the most blocking-driven public number: how far the
# runner gets before a defender first touches him. It still includes the runner's vision and
# the play design, so it is not a pure line stat. Yards after contact (YAC) and broken tackles
# lean towards the runner.
# Both are all-carry, season-level figures: neither can be cut to short yardage only.

suppressPackageStartupMessages({
  library(data.table)
  library(nflreadr)
})

season_tab <- as.data.table(load_pfr_advstats(2018:2026, stat_type = "rush", summary_level = "season"))
week_tab <- as.data.table(load_pfr_advstats(2018:2026, stat_type = "rush", summary_level = "week"))
week_tab <- week_tab[game_type == "REG"]

# Position from the season table (weekly rows carry none); RBs only.
rb_ids <- unique(season_tab[pos %in% c("RB", "FB"), pfr_id])
w <- week_tab[pfr_player_id %in% rb_ids]
henry_pfr <- "HenrDe00"

# Team RB yards before / after contact per carry, from weekly rows so traded players count
# for the right team.
team <- w[, .(carries = sum(carries, na.rm = TRUE),
              ybc_att = sum(rushing_yards_before_contact, na.rm = TRUE) / sum(carries, na.rm = TRUE),
              yac_att = sum(rushing_yards_after_contact, na.rm = TRUE) / sum(carries, na.rm = TRUE)),
          by = .(posteam = team, season)][carries >= 150]
team[, ybc_pct := frank(ybc_att) / .N, by = season]
team[, yac_pct := frank(yac_att) / .N, by = season]

# Henry vs the other backs on his team, same line, same season.
split <- w[team %in% c("TEN", "BAL"), .(
  carries = sum(carries, na.rm = TRUE),
  ybc_att = sum(rushing_yards_before_contact, na.rm = TRUE) / sum(carries, na.rm = TRUE),
  yac_att = sum(rushing_yards_after_contact, na.rm = TRUE) / sum(carries, na.rm = TRUE),
  brk_tkl_per100 = 100 * sum(rushing_broken_tackles, na.rm = TRUE) / sum(carries, na.rm = TRUE)
), by = .(posteam = team, season, back = fifelse(pfr_player_id == henry_pfr, "Henry", "Other RBs"))]
split <- split[(posteam == "TEN" & season <= 2023) | (posteam == "BAL" & season >= 2024)][order(season, back)]

espn <- fread(file.path("data", "external", "espn_run_block_win_rate.csv"))

henry <- dcast(split, posteam + season ~ back, value.var = c("carries", "ybc_att", "yac_att", "brk_tkl_per100"))
out <- merge(henry, team[, .(posteam, season, team_ybc_pct = ybc_pct)], by = c("posteam", "season"), all.x = TRUE)
out <- merge(out, espn[, .(posteam, season, rbwr, rbwr_rank)], by = c("posteam", "season"), all.x = TRUE)
setorder(out, season)

cat("Henry vs other backs, yards before / after contact per carry (all carries, regular season):\n")
print(out[, .(posteam, season, henry_carries = carries_Henry, henry_ybc = ybc_att_Henry,
              others_ybc = `ybc_att_Other RBs`, henry_yac = yac_att_Henry, others_yac = `yac_att_Other RBs`,
              henry_brk100 = brk_tkl_per100_Henry, team_ybc_pct = round(team_ybc_pct, 2),
              espn_rbwr = rbwr, espn_rank = rbwr_rank)], digits = 2)

fwrite(out, "outputs/outside_line_metrics.csv")
fwrite(team, "outputs/team_rb_contact_metrics.csv")
