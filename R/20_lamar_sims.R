# "How unusual" figures for the with / without Lamar chart (fig6): replay the Ravens' red-zone
# trips and short-yardage snaps 10,000 times with an average team, using each trip's / snap's
# expected probability from 12_team_red_zone.R.

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages(library(data.table))
x <- readRDS(file.path(PROC, "rz_sy_team.rds"))
lamar <- "00-0034796"
sims <- 10000L
set.seed(46)
f <- function(d, y, p) {
  tot <- vapply(seq_len(sims), function(i) sum(runif(nrow(d)) < d[[p]]), numeric(1))
  a <- sum(d[[y]])
  data.table(n = nrow(d), actual = a, expected = round(sum(d[[p]]), 1),
             share_avg_team_at_least_this_good = mean(tot >= a), share_avg_team_this_bad_or_worse = mean(tot <= a))
}
rz <- x$trips[posteam == "BAL" & season >= 2024]
sy <- x$sy[posteam == "BAL" & season >= 2024]
out <- rbind(
  f(rz[qb_id == lamar], "td", "x_td")[, `:=`(what = "Red zone TDs", qb = "Lamar")],
  f(rz[qb_id != lamar], "td", "x_td")[, `:=`(what = "Red zone TDs", qb = "Backups")],
  f(sy[qb_id == lamar], "conv", "x_conv")[, `:=`(what = "Short-yardage conversions", qb = "Lamar")],
  f(sy[qb_id != lamar], "conv", "x_conv")[, `:=`(what = "Short-yardage conversions", qb = "Backups")]
)
print(out)
fwrite(out, "outputs/ravens_lamar_sims.csv")
