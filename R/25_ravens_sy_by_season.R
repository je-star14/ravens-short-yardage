# Ravens short yardage by season, 2024-26, INCLUDING goal-line carries, against an average team.
# Short yardage = designed run on 3rd/4th and 2 or less, or at the opponent's 2 or closer (same
# definition as fig 1). Every Ravens ball carrier counts (team level, Henry not singled out).
# The average team comes from a fuller model trained on every league short-yardage designed run
# since 2016 (situation, field position, box, personnel, QB carry, score, clock; nothing about the
# team or runner). Each 2024-26 play is scored out of fold: its game is held out, and all pre-2024
# plays are always in training. Logistic regression for conversions, XGBoost for stuffs, the best
# of each in R/31_fig11_fuller_model_test.R (both beat the earlier 2024-26 situation rates).
# Earlier version (simple rates): outputs/*_simple_rates.*
# Output: outputs/ravens_sy_by_season.csv, outputs/fig11_ravens_sy_by_season.png

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(xgboost)
  library(ggplot2)
  library(ggthemes)
})
source(file.path("R", "features.R"))
source(file.path("R", "models.R"))

runs <- readRDS(file.path(PROC, "runs.rds"))
all <- prep_model_frame(runs[!is.na(situation)])
all[, goal_line := as.integer(yardline_100 <= SY_GOAL_YARDLINE)]
feats <- MODEL_FEATURES
recent <- which(all$season >= 2024)
cat("League short-yardage designed runs since 2016:", nrow(all), " scored (2024-26):", length(recent), "
")

folds <- game_folds(all$game_id[recent], CV_FOLDS, CV_SEED)
oof <- function(model, target) {
  p <- numeric(length(recent))
  for (f in 1:5) {
    te <- all[recent[folds == f]]
    tr <- rbind(all[season < 2024], all[recent[folds != f]])
    p[folds == f] <- fit_predict(model, tr, te, target, feats)$test
  }
  p
}
d <- all[recent]
d[, x_conv := oof("logistic", "converted")]
d[, x_stuff := oof("xgboost", "stuffed")]

team <- d[, .(runs = .N, convs = sum(converted), x_convs = sum(x_conv), stuffs = sum(stuffed), x_stuffs = sum(x_stuff)),
          by = .(posteam, season)]
team[, `:=`(conv_rate = 100 * convs / runs, x_conv_rate = 100 * x_convs / runs,
            stuff_rate = 100 * stuffs / runs, x_stuff_rate = 100 * x_stuffs / runs)]
team[, `:=`(conv_gap = conv_rate - x_conv_rate, stuff_gap = stuff_rate - x_stuff_rate)]
team[, `:=`(conv_rank = frank(-conv_gap, ties.method = "min"), stuff_rank = frank(stuff_gap, ties.method = "min")), by = season]
bal <- team[posteam == "BAL"][order(season)]
by_sit <- d[posteam == "BAL", .(runs = .N, convs = sum(converted), x_convs = round(sum(x_conv), 1),
                                stuffs = sum(stuffed), x_stuffs = round(sum(x_stuff), 1)), by = .(season, situation)][order(season, situation)]
cat("Ravens by season (rates in %, 1 decimal place):\n")
print(bal[, .(season, runs, convs, x_convs = round(x_convs, 1), conv_rate = round(conv_rate, 1), x_conv_rate = round(x_conv_rate, 1),
              conv_gap = round(conv_gap, 1), conv_rank, stuffs, x_stuffs = round(x_stuffs, 1), stuff_rate = round(stuff_rate, 1),
              x_stuff_rate = round(x_stuff_rate, 1), stuff_gap = round(stuff_gap, 1), stuff_rank)])
cat("\nRavens by season and situation:\n"); print(by_sit)
fwrite(bal, file.path("outputs", "ravens_sy_by_season.csv"))

# ---- Static chart (landscape, same style as fig 10) ----------------------------------------
BAL <- "#5A45B5"; AVG <- "#BDBDBD"; INK <- "#222222"; MUTED <- "#666666"
ord <- function(x) paste0(x, ifelse(x %% 100 %in% 11:13, "th", c("th", "st", "nd", "rd", rep("th", 6))[(x %% 10) + 1]))
f1 <- function(x) formatC(x, format = "f", digits = 1)
pts <- function(x) paste0(ifelse(x >= 0, "+", ""), f1(x), " pts")
mc <- "Converted (first down or TD)"; ms <- "Stuffed (no gain or a loss)"
long <- rbind(
  bal[, .(season, metric = mc, who = "Ravens", rate = conv_rate,
          xlab = sprintf("%d\n%d of %d\n%s  |  %s of 32", season, convs, runs, pts(conv_gap), ord(conv_rank)))],
  bal[, .(season, metric = mc, who = "Average team, same snaps", rate = x_conv_rate, xlab = NA_character_)],
  bal[, .(season, metric = ms, who = "Ravens", rate = stuff_rate,
          xlab = sprintf("%d\n%d of %d\n%s  |  %s of 32", season, stuffs, runs, pts(stuff_gap), ord(stuff_rank)))],
  bal[, .(season, metric = ms, who = "Average team, same snaps", rate = x_stuff_rate, xlab = NA_character_)]
)
long[, xlab := xlab[who == "Ravens"], by = .(season, metric)]   # one axis label per season and panel
long[, who := factor(who, levels = c("Ravens", "Average team, same snaps"))]
long[, metric := factor(metric, levels = c(mc, ms))]
long[, lab := paste0(f1(rate), "%")]

p <- ggplot(long, aes(xlab, rate, fill = who)) +
  geom_col(position = position_dodge(width = 0.76), width = 0.7) +
  geom_text(aes(label = lab, group = who), position = position_dodge(width = 0.76), vjust = -0.4, size = 3.6,
            fontface = "bold", colour = INK) +
  facet_wrap(~metric, scales = "free_x") +
  scale_fill_manual(values = c(Ravens = BAL, `Average team, same snaps` = AVG), name = NULL) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 105), breaks = seq(0, 100, 25), expand = c(0, 0)) +
  labs(title = "Ravens in short yardage since 2024: top 3 in 2024, near the bottom in 2026",
       subtitle = "Designed runs on 3rd/4th and 2 or less, or at the opponent's 2 or closer, by every Ravens ball carrier.\nPurple = the Ravens. Grey = an average team on exactly the same snaps. Rank of 32 is the gap between the two (1st = best)",
       x = NULL, y = NULL,
       caption = paste(sprintf("Average team: a model trained on %s league short-yardage designed runs since 2016 (down, distance, field position, box count, personnel,", format(nrow(all), big.mark = ",")),
                       "QB carry, score and time), scoring each play on games it never saw. It does not know the team or runner.",
                       "2026 through week 12. Data: nflverse play-by-play.", sep = "\n")) +
  theme_fivethirtyeight(base_size = 12) +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        panel.background = element_rect(fill = "white", colour = NA),
        legend.background = element_rect(fill = "white", colour = NA),
        legend.key = element_rect(fill = "white", colour = NA),
        legend.position = "top", legend.justification = "left",
        panel.grid.major = element_line(colour = "#E5E5E5", linewidth = 0.4), panel.grid.major.x = element_blank(),
        plot.title = element_text(face = "bold", size = 15, colour = INK),
        plot.subtitle = element_text(size = 10.5, colour = MUTED),
        plot.caption = element_text(size = 8.5, colour = MUTED, hjust = 0),
        axis.text.x = element_text(size = 10.5, colour = INK, lineheight = 1.05),
        strip.text = element_text(face = "bold", size = 12, colour = INK))
ggsave(file.path("outputs", "fig11_ravens_sy_by_season.png"), p, width = 11, height = 6.4, dpi = 200)
cat("Saved outputs/fig11_ravens_sy_by_season.png\n")
