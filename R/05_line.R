# Which free O-line metrics are worth using? Test them rather than assume them.
# For each team-season, compute line metrics on RB runs in odd weeks (half A) and even weeks
# (half B). A useful metric is (1) repeatable: half A predicts half A's own metric in half B,
# and (2) predictive: half A predicts short-yardage conversion over expected in half B.
# Then: does adjusted line yards add anything once stuff rate is known?

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
})

runs <- readRDS(file.path(PROC, "runs.rds"))
sy <- readRDS(file.path(PROC, "sy_runs.rds"))

rb_all <- runs[role == "RB"]
rb_all[, half := fifelse(week %% 2 == 1, "A", "B")]
rb_sy <- sy[role == "RB"]
rb_sy[, half := fifelse(week %% 2 == 1, "A", "B")]

line <- rb_all[, .(stuff_rate = mean(stuffed), aly = mean(aly), ypc = mean(yards_gained),
                   epa = mean(epa, na.rm = TRUE), n_all = .N), by = .(team_season, half)]
syh <- rb_sy[, .(sy_conv = mean(converted), sy_coe = mean(converted - x_converted),
                 sy_soe = mean(stuffed - x_stuffed), n_sy = .N), by = .(team_season, half)]
h <- merge(line, syh, by = c("team_season", "half"), all.x = TRUE)
w <- dcast(h, team_season ~ half, value.var = setdiff(names(h), c("team_season", "half")))

metrics <- c("stuff_rate", "aly", "ypc", "epa", "sy_conv", "sy_coe", "sy_soe")
sb <- function(r) 2 * r / (1 + r)  # Spearman-Brown: split-half r -> full-season reliability
val <- rbindlist(lapply(metrics, function(m) {
  a <- w[[paste0(m, "_A")]]; b <- w[[paste0(m, "_B")]]
  ya <- w$sy_coe_A; yb <- w$sy_coe_B
  rep_r <- cor(a, b, use = "complete.obs")
  # predictive: A -> B and B -> A, averaged, so the metric and target never share plays
  pred_r <- mean(c(cor(a, yb, use = "complete.obs"), cor(b, ya, use = "complete.obs")))
  data.table(metric = m, split_half_r = rep_r, season_reliability = sb(rep_r),
             predicts_other_half_sy_coe = pred_r)
}))
cat("Team-season metric validation (", nrow(w), "team-seasons):\n")
print(val, digits = 3)

# Incremental value of ALY over stuff rate for predicting the other half's short-yardage COE.
stack <- rbind(w[, .(y = sy_coe_B, stuff = stuff_rate_A, aly = aly_A, ypc = ypc_A, n = n_sy_B)],
               w[, .(y = sy_coe_A, stuff = stuff_rate_B, aly = aly_B, ypc = ypc_B, n = n_sy_A)])
stack <- stack[complete.cases(stack)]
m0 <- lm(y ~ stuff, data = stack, weights = n)
m1 <- lm(y ~ stuff + aly, data = stack, weights = n)
cat("\nDoes ALY add to stuff rate? (weighted by short-yardage carries)\n")
print(anova(m0, m1))
cat("R2 stuff only:", round(summary(m0)$r.squared, 4), " | stuff + ALY:", round(summary(m1)$r.squared, 4), "\n")
cat("Correlation stuff rate vs ALY (team-season halves):", round(cor(stack$stuff, stack$aly), 3), "\n")

# Henry's lines: full-season metrics and league percentile, on all RB runs and on non-Henry RB runs.
players <- readRDS(file.path(RAW, "players.rds"))
henry_id <- players[display_name == "Derrick Henry" & position == "RB", gsis_id][1]
full <- rb_all[, .(stuff_rate = mean(stuffed), aly = mean(aly), n = .N), by = .(posteam, season)]
full[, stuff_pct := frank(-stuff_rate) / .N, by = season]  # higher pct = better (fewer stuffs)
full[, aly_pct := frank(aly) / .N, by = season]
other <- rb_all[rusher_player_id != henry_id,
                .(stuff_rate_other_rbs = mean(stuffed), aly_other_rbs = mean(aly), n_other = .N),
                by = .(posteam, season)]
henry_lines <- merge(full, other, by = c("posteam", "season"))[
  (posteam == "TEN" & season %between% c(2016, 2023)) | (posteam == "BAL" & season >= 2024)][order(season)]
cat("\nHenry's teams - all RB runs, league percentile (1 = best):\n")
print(henry_lines, digits = 3)

fwrite(val, "outputs/line_metric_validation.csv")
fwrite(henry_lines, "outputs/henry_lines_by_season.csv")

p <- ggplot(melt(val[, .(metric, `Repeatable (split-half r)` = split_half_r,
                         `Predicts other-half SY COE` = predicts_other_half_sy_coe)], id.vars = "metric"),
            aes(reorder(metric, value), value, fill = variable)) +
  geom_col(position = "dodge") + coord_flip() +
  scale_fill_manual(values = c("#2a6f97", "#e07a5f")) +
  labs(title = "Which line metrics carry signal?", x = NULL, y = "Correlation", fill = NULL,
       subtitle = "Team-season odd vs even weeks, RB runs, 2016-2026") +
  theme_minimal(base_size = 11) + theme(legend.position = "bottom")
ggsave("outputs/line_metric_validation.png", p, width = 8, height = 5, dpi = 150)
