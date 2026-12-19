# Separate the runner from the line. Mixed-effects logistic model on every RB
# short-yardage carry in the league:
#   outcome ~ offset(logit expected) + (1 | runner-team stint) + (1 | offense team-season)
#             + (1 | defense team-season)
# The team-season term absorbs blocking plus scheme (and QB run threat); the runner term is
# what the back adds beyond that. Henry at TEN and at BAL are separate runner levels, so we
# can ask whether he changed, and the TEN / BAL team-seasons are identified partly through
# the other backs' carries. Random effects shrink small samples toward zero.

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(lme4)
  library(ggplot2)
})

sy <- readRDS(file.path(PROC, "sy_runs.rds"))
players <- readRDS(file.path(RAW, "players.rds"))
henry_id <- players[display_name == "Derrick Henry" & position == "RB", gsis_id][1]

rb <- sy[role == "RB"]
rb[, stint := paste(rusher_player_id, posteam, sep = "_")]
eps <- 1e-4

fit_one <- function(target) {
  x <- pmin(pmax(rb[[paste0("x_", target)]], eps), 1 - eps)
  rb[, .off := qlogis(x)]
  f <- as.formula(paste(target, "~ 1 + offset(.off) + (1 | stint) + (1 | team_season) + (1 | def_season)"))
  m <- glmer(f, data = rb, family = binomial(),
             control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
  base <- mean(x)
  re <- ranef(m, condVar = TRUE)
  to_pts <- function(b) plogis(qlogis(base) + b) - base
  tidy <- function(term) {
    r <- re[[term]]
    se <- sqrt(attr(r, "postVar")[1, 1, ])
    data.table(term = term, level = rownames(r), b = r[, 1], se = se,
               pts = to_pts(r[, 1]), lo = to_pts(r[, 1] - 1.645 * se), hi = to_pts(r[, 1] + 1.645 * se))
  }
  effects <- rbindlist(lapply(names(re), tidy))
  effects[, target := target]
  effects[, pct := frank(pts) / .N, by = term]
  vc <- as.data.table(VarCorr(m))[, .(term = grp, sd = sdcor)][, target := target]
  list(model = m, effects = effects, vc = vc, fixed = fixef(m))
}

out <- lapply(c("converted", "stuffed"), fit_one)
effects <- rbindlist(lapply(out, `[[`, "effects"))
vc <- rbindlist(lapply(out, `[[`, "vc"))

cat("Spread of each source (SD on the log-odds scale) - bigger = matters more:\n")
print(vc, digits = 3)
cat("\nIntercept (should be near 0 if the expected model is calibrated):\n")
print(sapply(out, function(o) o$fixed), digits = 3)

henry <- effects[term == "stint" & level %like% henry_id]
cat("\nHenry stint effects (percentage points vs average back, 90% interval; pct = league percentile):\n")
print(henry[, .(target, level, pts = round(100 * pts, 1), lo = round(100 * lo, 1),
                hi = round(100 * hi, 1), pct = round(pct, 2))])

teams <- effects[term == "team_season" & (level %like% "^BAL_202[4-6]" | level %like% "^TEN_20(1[6-9]|2[0-3])")]
cat("\nTeam-season (blocking + scheme) effects for Henry's teams:\n")
print(teams[order(target, level), .(target, level, pts = round(100 * pts, 1), lo = round(100 * lo, 1),
                                    hi = round(100 * hi, 1), pct = round(pct, 2))])

# Pooled stint comparison of the team-season effects, carry-weighted.
w <- rb[, .N, by = team_season]
pool <- merge(teams, w, by.x = "level", by.y = "team_season")
pool[, era := fifelse(level %like% "^BAL", "Ravens 2024-", "Titans 2016-23")]
cat("\nCarry-weighted team-season effect by era (percentage points):\n")
print(pool[, .(effect = round(100 * weighted.mean(pts, N), 1), mean_pct = round(weighted.mean(pct, N), 2)),
           by = .(target, era)])

fwrite(effects, "outputs/mixed_effects.csv")
fwrite(vc, "outputs/mixed_variance_components.csv")

conv_ts <- effects[term == "team_season" & target == "converted"]
conv_ts[, highlight := fifelse(level %like% "^BAL_202[4-6]", "Ravens 2024-",
                       fifelse(level %like% "^TEN_20(1[6-9]|2[0-3])", "Titans 2016-23", "Other"))]
conv_ts[, x := frank(pts, ties.method = "first")]
p <- ggplot(conv_ts, aes(x = x, y = 100 * pts, colour = highlight)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_point(data = function(d) d[highlight == "Other"], size = 0.8) +
  geom_pointrange(data = function(d) d[highlight != "Other"], aes(ymin = 100 * lo, ymax = 100 * hi)) +
  scale_colour_manual(values = c(Other = "grey75", `Titans 2016-23` = "#4B92DB", `Ravens 2024-` = "#241773")) +
  labs(title = "Team-season short-yardage effect on RB carries (blocking + scheme)",
       subtitle = "Mixed model, after the runner and the defense are accounted for. 90% intervals",
       x = "Team-seasons, sorted", y = "Conversion effect (percentage points)", colour = NULL) +
  theme_minimal(base_size = 11) + theme(axis.text.x = element_blank())
ggsave("outputs/team_season_effects.png", p, width = 9, height = 5, dpi = 150)
