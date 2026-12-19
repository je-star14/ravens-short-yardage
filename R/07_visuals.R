# Presentation graphics: two charts (538 style, ggthemes) and one gt table (gt_theme_538).
# Run after 03_henry.R, 04_mixed.R, 05_line.R and 06_linemen.R.

source(file.path("R", "config.R"))   # seasons, paths and model settings from config.yml
suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(ggthemes)
  library(gt)
  library(gtExtras)
})

TEN <- "#4B92DB"   # Titans blue
BAL <- "#5A45B5"   # Ravens purple, lightened so it passes the palette lightness check
EXP <- "#BDBDBD"   # expected (neutral grey)
INK <- "#222222"
MUTED <- "#666666"

theme_538w <- function() {
  theme_fivethirtyeight(base_size = 12) +
    theme(plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          legend.background = element_rect(fill = "white", colour = NA),
          legend.key = element_rect(fill = "white", colour = NA),
          panel.grid.major = element_line(colour = "#E5E5E5", linewidth = 0.4),
          plot.title = element_text(face = "bold", size = 16, colour = INK),
          plot.subtitle = element_text(size = 11, colour = MUTED),
          plot.caption = element_text(size = 9, colour = MUTED, hjust = 0),
          axis.title = element_text(size = 10, colour = MUTED))
}

sy <- readRDS(file.path(PROC, "sy_runs.rds"))
players <- readRDS(file.path(RAW, "players.rds"))
henry_id <- players[display_name == "Derrick Henry" & position == "RB", gsis_id][1]
h <- sy[rusher_player_id == henry_id & posteam %in% c("TEN", "BAL")]
h[, stint := factor(fifelse(posteam == "TEN", "Titans 2016-23", "Ravens 2024-26"),
                    levels = c("Ravens 2024-26", "Titans 2016-23"))]

# ---- Chart 1: expected vs actual conversion --------------------------------------------
c1 <- h[, .(carries = .N, made = sum(converted), conv = mean(converted), xconv = mean(x_converted)),
        by = stint]
c1[, gap := conv - xconv]
ranks <- rbind(fread("outputs/rb_coe_2016_2023.csv")[, .(rusher_player_id, coe_rank, n = .N)][, stint := "Titans 2016-23"],
               fread("outputs/rb_coe_2024_2026.csv")[, .(rusher_player_id, coe_rank, n = .N)][, stint := "Ravens 2024-26"])
c1 <- merge(c1, ranks[rusher_player_id == henry_id, .(stint, coe_rank, n)], by = "stint")
cat("Exact figures behind chart 1:\n")
print(c1[, .(stint, carries, made, conv_pct = round(100 * conv, 2), xconv_pct = round(100 * xconv, 2),
             gap_pts = round(100 * gap, 2), coe_rank, n)])

ord <- function(x) paste0(x, c("th", "st", "nd", "rd", rep("th", 6))[(x %% 10) + 1])
c1[, label := sprintf("%+.1f pts  |  %s of %d backs", 100 * gap, ord(coe_rank), n)]
c1[, col := fifelse(stint == "Titans 2016-23", TEN, BAL)]

# Coloured bar to the actual rate drawn first, grey expected bar on top: the visible coloured
# piece is exactly what Henry added beyond expectation.
p1 <- ggplot(c1, aes(y = stint)) +
  geom_col(aes(x = 100 * conv, fill = col), width = 0.5) +
  geom_col(aes(x = 100 * xconv), fill = EXP, width = 0.5) +
  scale_fill_identity() +
  geom_text(aes(x = 2, label = sprintf("Expected %.1f%%", 100 * xconv)), hjust = 0,
            colour = INK, size = 3.8) +
  geom_text(aes(x = 100 * conv + 1, label = sprintf("Converted %.1f%%  (%d of %d)", 100 * conv, made, carries)),
            hjust = 0, colour = INK, size = 3.8, fontface = "bold", nudge_y = 0.12) +
  geom_text(aes(x = 100 * conv + 1, label = label), hjust = 0, colour = MUTED, size = 3.6, nudge_y = -0.14) +
  scale_x_continuous(limits = c(0, 100), breaks = seq(0, 100, 20), labels = function(x) paste0(x, "%"),
                     expand = c(0, 0)) +
  labs(title = "Henry went from elite to average in short yardage",
       subtitle = "Short-yardage conversion rate: grey = what an average team converts in the same spots,\ncoloured = what Henry added on top",
       x = "Conversion rate", y = NULL,
       caption = paste("Short yardage: designed runs on 3rd/4th and 2 or less, or at the opponent's 2 or closer. Regular season, 2026 through week 12.",
                       "Ranks: backs with 80+ such carries 2016-23 and 40+ in 2024-26. Gaps use unrounded rates.",
                       "Data: nflverse / NFL Savant play-by-play.", sep = "\n")) +
  theme_538w() + theme(axis.title.x = element_text(), panel.grid.major.y = element_blank(),
                       axis.text.y = element_text(size = 12, face = "bold", colour = INK))
ggsave("outputs/fig1_henry_expected_vs_actual.png", p1, width = 10, height = 4.6, dpi = 200)

# ---- Chart 2: stuff rates by situation --------------------------------------------------
c2 <- h[, .(carries = .N, stuff = mean(stuffed), xstuff = mean(x_stuffed)), by = .(stint, situation)]
c2[, situation := factor(situation, levels = rev(c("third_short", "goal_line", "fourth_short")),
                         labels = rev(c("3rd and short", "Goal line (2 or closer)", "4th and short")))]
# Dodge stacks the first level at the bottom, so Ravens first puts Titans on top in each group.
c2[, stint := factor(stint, levels = c("Ravens 2024-26", "Titans 2016-23"))]
c2[, label_x := 100 * pmax(stuff, xstuff) + 1.2]
cat("\nExact figures behind chart 2:\n"); print(c2[order(situation, stint)], digits = 3)

dodge <- position_dodge(width = 0.62)
p2 <- ggplot(c2, aes(y = situation, group = stint)) +
  geom_col(aes(x = 100 * stuff, fill = stint), position = dodge, width = 0.56) +
  geom_errorbar(aes(xmin = 100 * xstuff, xmax = 100 * xstuff), position = dodge, width = 0.5,
                colour = INK, linewidth = 0.9) +
  geom_text(aes(x = label_x, label = sprintf("%.0f%%  (%d carries)", 100 * stuff, carries)),
            position = dodge, hjust = 0, size = 3.5, colour = INK) +
  scale_fill_manual(values = c(`Titans 2016-23` = TEN, `Ravens 2024-26` = BAL), breaks = c("Titans 2016-23", "Ravens 2024-26")) +
  scale_x_continuous(limits = c(0, 60), breaks = seq(0, 60, 10), labels = function(x) paste0(x, "%"),
                     expand = c(0, 0)) +
  labs(title = "Henry gets stuffed more on 3rd and short and at the goal line",
       subtitle = "Share of Henry's short-yardage carries stopped for no gain or a loss. Black tick = expected stuff rate for the same spots",
       x = "Stuff rate", y = NULL, fill = NULL,
       caption = paste("4th-and-short samples are small (16 and 8 carries): read them with care.",
                       "Data: nflverse / NFL Savant play-by-play.", sep = "\n")) +
  theme_538w() + theme(axis.title.x = element_text(), panel.grid.major.y = element_blank(),
                       axis.text.y = element_text(size = 11, face = "bold", colour = INK),
                       legend.position = "top", legend.justification = "left")
ggsave("outputs/fig2_henry_stuffs_by_situation.png", p2, width = 10, height = 5, dpi = 200)

# ---- Chart 3: what would an average back have done? ------------------------------------
# Replay every one of Henry's short-yardage carries 10,000 times with an average back: each
# carry converts (or is stuffed) with its own expected probability for that spot.
set.seed(2026)
sim_one <- function(p, B = 10000) vapply(seq_len(B), function(i) sum(runif(length(p)) < p), numeric(1))
sims <- rbindlist(lapply(c("Titans 2016-23", "Ravens 2024-26"), function(s) {
  d <- h[stint == s]
  rbind(data.table(stint = s, metric = "First downs + TDs", total = sim_one(d$x_converted), actual = sum(d$converted)),
        data.table(stint = s, metric = "Stuffs", total = sim_one(d$x_stuffed), actual = sum(d$stuffed)))
}))
sims[, stint := factor(stint, levels = c("Titans 2016-23", "Ravens 2024-26"))]
sims[, metric := factor(metric, levels = c("First downs + TDs", "Stuffs"))]
ann <- sims[, .(actual = actual[1], median = median(total),
                # how often an average back does at least as well as Henry did
                share = fifelse(metric[1] == "Stuffs", mean(total <= actual[1]), mean(total >= actual[1]))),
            by = .(stint, metric)]
ann[, label := sprintf("Henry: %d\nAverage back: about %d\nAverage back does at least\nthis well %s of the time",
                       actual, round(median), fifelse(share < 0.01, "under 1%", paste0(round(100 * share), "%")))]
cat("\nAverage-back simulation:\n"); print(ann[, .(stint, metric, actual, median, share)])

p3 <- ggplot(sims, aes(total)) +
  geom_histogram(aes(fill = stint), binwidth = 1, colour = "white", linewidth = 0.2, alpha = 0.35) +
  geom_vline(data = ann, aes(xintercept = actual, colour = stint), linewidth = 1.2) +
  geom_label(data = ann, aes(x = -Inf, y = Inf, label = label), hjust = 0, vjust = 1, size = 3.2,
             linewidth = 0, fill = "white", colour = INK, lineheight = 1.05) +
  facet_wrap(vars(metric, stint), ncol = 2, scales = "free",
             labeller = labeller(.multi_line = FALSE, .default = label_value)) +
  scale_fill_manual(values = c(`Titans 2016-23` = TEN, `Ravens 2024-26` = BAL), guide = "none") +
  scale_colour_manual(values = c(`Titans 2016-23` = TEN, `Ravens 2024-26` = BAL), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0.35, 0.05))) +
  labs(title = "What would an average back have done with Henry's carries?",
       subtitle = "10,000 replays of Henry's exact short-yardage carries by an average back. Shaded = range of outcomes. Line = what Henry actually did",
       x = "Total across the stint", y = NULL,
       caption = "Each carry converts or is stuffed with its expected probability for that spot (down, distance, field position, box, personnel, formation, score, time).\nData: nflverse / NFL Savant play-by-play.") +
  theme_538w() + theme(axis.title.x = element_text(), axis.text.y = element_blank(),
                       panel.grid.major.y = element_blank(),
                       strip.text = element_text(face = "bold", size = 11, colour = INK))
ggsave("outputs/fig3_average_back_simulation.png", p3, width = 11, height = 6.5, dpi = 200)

# ---- Table: blocking and design percentiles (gt_theme_538) -------------------------------
mx <- fread("outputs/mixed_effects.csv")[term == "team_season" & target == "converted",
        .(posteam = sub("_.*", "", level), season = as.integer(sub(".*_", "", level)),
          design_pct = round(100 * pct), design_pts = 100 * pts,
          # Chance the true blocking + design effect is above average, from the effect and its
          # standard error (normal approximation on the log-odds scale).
          p_above = pnorm(b / se))]
ls <- fread("outputs/henry_line_strength.csv")[fit == "A_all_stuffed", .(posteam, season, lineman_pct = round(100 * pct))]
ln <- fread("outputs/henry_lines_by_season.csv")[, .(posteam, season, stuff_pct = round(100 * stuff_pct), aly_pct = round(100 * aly_pct))]
hs <- fread("outputs/henry_by_season.csv")[, .(season, carries, henry_coe = 100 * coe)]

tab <- merge(merge(merge(ln, mx, by = c("posteam", "season")), ls, by = c("posteam", "season"), all.x = TRUE),
             hs, by = "season")[order(season)]
ext <- if (file.exists("outputs/outside_line_metrics.csv")) {
  fread("outputs/outside_line_metrics.csv")[, .(posteam, season, ybc_pct = round(100 * team_ybc_pct), rbwr_rank)]
} else data.table(posteam = character(), season = integer(), ybc_pct = numeric(), rbwr_rank = integer())
tab <- merge(tab, ext, by = c("posteam", "season"), all.x = TRUE)[order(season)]
tab[, team := fifelse(posteam == "BAL", "Ravens", "Titans")]
tab <- tab[, .(team, season, carries, henry_coe, design_pct, design_pts, p_above, lineman_pct, stuff_pct,
               aly_pct, ybc_pct, rbwr_rank)]

pct_cols <- c("design_pct", "lineman_pct", "stuff_pct", "aly_pct", "ybc_pct")
gt_tab <- gt(tab, groupname_col = "team") |>
  gt_theme_538() |>
  tab_header(title = "Blocking and design in front of Henry, season by season",
             subtitle = "League percentiles (100 = best). Short-yardage effects use RB carries only") |>
  cols_label(season = "Season", carries = "SY carries", henry_coe = "Henry vs expected (pts)",
             design_pct = "Pct", design_pts = "Effect (pts)", p_above = "Chance line above average",
             lineman_pct = "On-field linemen pct", stuff_pct = "Stuff rate pct", aly_pct = "ALY pct",
             ybc_pct = "Yards before contact pct", rbwr_rank = "ESPN run block rank (of 32)") |>
  tab_spanner(label = "Outside sources", columns = c(ybc_pct, rbwr_rank)) |>
  sub_missing(columns = c(ybc_pct, rbwr_rank), missing_text = "n/a") |>
  # Rank 1 = best, so the palette runs dark -> light as rank rises.
  data_color(columns = rbwr_rank, method = "numeric", domain = c(1, 32),
             palette = c("#2171B5", "#6BAED6", "#C6DBEF", "#F7F7F7"), na_color = "white") |>
  tab_spanner(label = "Blocking + design, short yardage",
              columns = c(design_pct, design_pts, p_above)) |>
  fmt_percent(columns = p_above, decimals = 0) |>
  tab_spanner(label = "All RB runs", columns = c(lineman_pct, stuff_pct, aly_pct)) |>
  fmt_number(columns = c(henry_coe, design_pts), decimals = 1, force_sign = TRUE) |>
  sub_missing(columns = lineman_pct, missing_text = "n/a") |>
  data_color(columns = all_of(pct_cols), method = "numeric", domain = c(0, 100),
             palette = c("#F7F7F7", "#C6DBEF", "#6BAED6", "#2171B5"), na_color = "white") |>
  cols_align("center", columns = -season) |>
  tab_source_note(md(paste(
    "**Pct** = league percentile among all team-seasons that year. **Effect** = conversion points added by the team's blocking and play design after the runner and defense are accounted for.",
    "**Chance line above average**: how likely it is, given the carries we have, that this season's blocking + design really was better than average. 50% = can't tell. Every season here sits between 38% and 72%, so no single season's short-yardage blocking is clearly good or bad.",
    "**On-field linemen**: ridge model of the linemen on the field for each run; 2026 not available yet. **ALY** = adjusted line yards.",
    "**Yards before contact**: team RB yards before first contact per carry (Pro Football Reference via nflverse, from 2018). **ESPN run block rank**: team Run Block Win Rate from NGS tracking (from 2020; ESPN changed the formula in 2026).",
    "Data: nflverse / NFL Savant play-by-play, NGS participation.", sep = "<br>")))
gtsave(gt_tab, "outputs/table_blocking_percentiles.png", expand = 20, zoom = 2)
gtsave(gt_tab, "outputs/table_blocking_percentiles.html")
cat("\nSaved figures and table to outputs/\n")
