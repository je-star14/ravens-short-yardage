# Ravens short-yardage running: Henry or the line?

[![tests](https://github.com/je-star14/ravens-short-yardage/actions/workflows/tests.yml/badge.svg)](https://github.com/je-star14/ravens-short-yardage/actions/workflows/tests.yml)

**Question:** Have the Ravens underperformed in short-yardage running since Derrick Henry arrived, and if so, is it Henry or the blocking, judged against his Titans years?

**Who would use it:** an offensive coordinator or run-game coach deciding whether to keep feeding Henry on 3rd/4th and short and at the goal line, or to change the plan (QB runs, personnel, protections).

**Status:** analysis complete for data through 2026 week 12. The feature tests run on every push (GitHub Actions).

## The main question: since Henry arrived, are the Ravens stuffed too often on 3rd and 4th and short?

Henry era only: 2024, 2025 and 2026 (through week 12). Plays: every designed run on 3rd or 4th down with 2 yards or fewer to go, anywhere on the field. Scripts: `R/19_henry_era_sy.R`, `R/21_henry_era_chart.R`.

### Model 1: is it true?
- **What the "average team" is:** a model trained on all 3,010 3rd/4th-and-short designed runs by all 32 teams in 2024-26. For each snap it gives the chance of a stuff (no gain or a loss), using only what is known before the snap: down, distance, field position, defenders in the box, linemen / tight ends / backs on the field, shotgun, score, time, win probability and how likely a pass was. It never sees the team, the runner, whether the QB keeps it, or who is blocking. For conversions (first down or TD) the fuller model did no better than the league rate for the same down, yards to go and goal-line status, so that simpler rate is used. Each play is scored by a model that never saw that game (5-fold cross-validation grouped by game). Out-of-fold log loss: stuffs XGBoost 0.5510, base rate 0.5519, logistic 0.5554 (XGBoost kept); conversions base rate 0.5998, XGBoost 0.6029, logistic 0.6048 (base rate kept, because with about 3,000 plays the extra context overfits).
- **How the numbers are made:** add up the chances over a season to get what an average team would do on exactly the Ravens' snaps, and compare with what the Ravens did. Rank = where that gap sits among all 32 teams. Each Ravens season was also replayed 10,000 times with an average team to say how unusual it was.

![Henry era short yardage](outputs/fig10_henry_era_short_yardage.png)

| Season | Runs | Stuffed (avg team) | Stuff rank | Avg team stuffed this often | Converted (avg team) | Conversion rank | EPA per run (avg team) | EPA rank |
|---|---|---|---|---|---|---|---|---|
| 2024 | 45 | 8 (about 11) | 5th | 87% of replays | 36 (about 31) | 4th | +0.46 (+0.10) | 3rd |
| 2025 | 42 | 11 (about 11) | 20th | 53% | 30 (about 28) | 13th | +0.34 (+0.13) | 8th |
| 2026 | 26 | 10 (about 7) | 29th | 13% | 15 (about 18) | 28th | -0.10 (+0.10) | 24th |
| 2024-26 | 113 | 29 (about 28) | 21st | | 81 (about 78) | | +0.28 (+0.11) | |

**Answer:** not in 2024 (5th fewest stuffs), about average in 2025, and yes in 2026 (29th of 32: an average team is stuffed this often in only about 1 in 8 replays). Over the three seasons they are slightly worse than average on stuffs (21st) but still above average on conversions and EPA, because the bad 2026 sits next to a very good 2024.

**By ball carrier (2024-26):**

| Carrier | Runs | Stuffed (avg team) | Converted (avg team) | EPA per run (avg team) | Yards over expected per run |
|---|---|---|---|---|---|
| Henry | 58 | 19 (about 15) | 36 (about 39) | +0.06 (+0.12) | +1.0 |
| Other RBs | 31 | 6 (about 7.5) | 25 (about 22) | +0.62 (+0.13) | +1.9 |
| QB runs | 24 | 4 (about 6) | 20 (about 17) | +0.38 (+0.06) | +2.2 |

Henry's carries are the ones falling short: more stuffs and fewer conversions than an average team would get on the same snaps, while the other backs and QB keeps beat expectation. His yards over expected are still positive: when he gets through he gains a lot, but he is stopped at or behind the line more often than he should be.

### Model 2: who is responsible?
- **Data:** all 2024-26 league designed runs on every down (about 40,000), because 113 Ravens snaps are too few on their own. Extra short-yardage terms let each runner and each team's season behave differently on 3rd/4th and short. Conversion is modelled on 3rd/4th-and-short runs only.
- **The model** (a mixed-effects model, one per measure) splits every run into: the ball carrier, the QB on the field, the linemen on the field (a rating for each lineman learned on odd games and applied to even games, and vice versa), the rest of that team-season's blocking and play design, and the defense faced. Each part is shrunk towards average when its sample is small.
- **How the numbers are made:** each Ravens 3rd/4th-and-short run is re-scored with one part switched to league average at a time; the change, added up, is that part's contribution. What the model cannot explain is luck.

Ravens 3rd/4th-and-short runs, 2024-26 (113 runs). Contribution compared with league average:

| Measure | Actual | Avg team | Ball carrier | QB | Linemen on field | Team blocking + design | Defense | Luck |
|---|---|---|---|---|---|---|---|---|
| Stuffs (count) | 29 | 27.0 | +1.6 | -0.1 | -0.1 | -0.1 | 0.0 | -1.3 |
| Conversions (count) | 81 | 78.2 | -1.3 | +0.2 | +0.8 | 0.0 | -0.1 | +3.1 |
| EPA per run | +0.28 | +0.09 | +0.04 | +0.01 | 0.00 | +0.12 | 0.00 | +0.03 |
| Yards per run | 4.35 | 3.01 | +0.25 | +0.18 | +0.02 | +0.24 | +0.01 | +0.95 |

Henry's own 58 carries: the ball-carrier part adds **+2.1 stuffs**, costs **2.0 conversions** and **0.17 EPA per run**, but adds **+0.38 yards per run**.

Team blocking + design by season (EPA per run on these snaps): **+0.21 (2024), +0.19 (2025), -0.15 (2026)**; yards per run +0.32, +0.29, +0.03.

**What it says:**
- **2024-25: mostly Henry.** The team's blocking and play design were adding value on these snaps (about +0.2 EPA per run), while Henry's part was costing stuffs, conversions and EPA. Other Ravens ball carriers did fine behind the same blocking.
- **2026: both.** Henry's part is still negative, and the team blocking + design part has turned negative too (-0.15 EPA per run). That fits the outside measures (section 6): ESPN run block rank 25th and team yards before contact down to the 56th percentile. Lamar missing 8 of 12 games is part of the 2026 picture as well (section 8).
- **Caveats:** the individual lineman ratings from free data hardly predict anything (their coefficient is close to zero on every measure), so the line shows up inside "team blocking + design" rather than in its own column. 2026 has no on-field lineman data at all. And 113 snaps means luck is large: in 2026 alone luck accounts for about 2.7 of the 3.5 extra stuffs.

### Season by season, goal line included (`R/25_ravens_sy_by_season.R`, `R/31_fig11_fuller_model_test.R`)
The same question with the wider short-yardage definition (3rd/4th and 2 or less, or any down at the opponent's 2 or closer), every Ravens ball carrier, one season at a time. Expected rates come from models trained on all 13,553 league short-yardage designed runs 2016-2026: logistic regression for conversions and XGBoost for stuffs. On the same 2024-26 plays they beat the simpler league rate by situation (out-of-fold log loss 0.6119 v 0.6181 for conversions, 0.5704 v 0.5770 for stuffs), with folds grouped by game.

| Season | Snaps | Converted (avg team, same snaps) | Rank | Stuffed (avg team) | Rank |
|---|---|---|---|---|---|
| 2024 | 55 | 76.4% (65.9%) | 2nd | 18.2% (26.7%) | 3rd |
| 2025 | 51 | 68.6% (60.6%) | 4th | 29.4% (31.7%) | 14th |
| 2026 | 35 | 54.3% (66.2%) | 29th | 42.9% (28.2%) | 29th |

Ranks are of 32 (1st = best). The picture matches Model 1: very good in 2024, good in 2025, among the worst in 2026, on small samples.

![Ravens short yardage by season](outputs/fig11_ravens_sy_by_season.png)

### Model 2 checked with a full Bayesian model (`R/32_model2_bayes.R`, `R/33_bayes_visuals.R`)
The stuff decomposition was refitted as a Bayesian logistic mixed model in Stan (brms + cmdstanr), on all 135,890 league designed runs 2016-2026 (built by `R/16_sy_blame.R`), with the same parts: runner, QB, linemen on the field, team blocking and design, defense and luck. Unlike lme4, it estimates the spread of every part with its uncertainty and recomputes the split on 800 posterior draws, so each part gets a best estimate and a 90% credible interval. Convergence: max R-hat 1.016.

| Ravens 3rd/4th-and-short stuffs, extra v an average team | Runner | QB |
|---|---|---|
| 2019-23 (220 runs) | -4.9 (90%: -10.9 to +1.2) | -2.6 (-5.4 to -0.2) |
| 2024-26 (113 runs) | +1.8 (-2.7 to +6.5) | -1.4 (-3.0 to -0.1) |

- The best estimates match the lme4 fits almost exactly, so the story does not depend on the method.
- The QB part (fewer stuffs with Lamar) is the only one whose interval stays below zero in both eras.
- Henry's runner effect at a typical short-yardage snap: +4.3 stuff points in Baltimore (82% chance he is worse than an average back) and -2.8 in Tennessee (20%). Likely, not certain.
- **Tuning check:** refitted on expected stuffs from the tuned XGBoost model, the QB part is -2.6 (90%: -5.6 to -0.1) in 2019-23 and -1.4 (-2.98 to -0.03) in 2024-26, and the runner part is -5.2 (-11.1 to +0.7) and +1.7 (-2.9 to +6.8). The QB part is still the only one clear of zero in both eras, though only just in 2024-26. The quicker lme4 fit was less steady: its QB part moved from -2.7 to -4.2 and from -1.5 to -2.3.

![Sources of Ravens stuffs](outputs/fig12_bayes_stuff_sources.png)

## Earlier findings

1. **It is mostly a 2026 problem, not a whole-tenure one.** As a team the Ravens ranked 2nd in short-yardage conversion over expected in 2024 and 4th in 2025, then fell to 29th in 2026 (season-by-season chart below). Henry's own conversion over expected went from +8.6 points (2024) to +4.4 (2025) to -20.4 (2026, 19 carries, stuffed on 58%).
2. **Henry has gone from the best short-yardage back in football to about average.** With the Titans he converted 70.6% of short-yardage carries against 61.6% expected (+9.0 points, 2nd of 22 backs with 80+ carries, 2016-23). With the Ravens he converts 59.0% against 58.7% expected (+0.4, 14th of 23). The clearest change is stuffs: 23.5% at Tennessee (10 points better than expected), 34.9% at Baltimore (3 points worse).
3. **2024-25: not the line. 2026: the line has slipped too.** Outside sources agree with the models for 2024-25 and add a warning for 2026. Ravens team yards before contact ranked in the 97th percentile (2024) and 91st (2025), and ESPN's Run Block Win Rate ranked the line 3rd (2024) and 17th (2025). In 2026 those fall to the 56th percentile and 25th of 32. Meanwhile, the part of running that is most Henry's own fell first: broken tackles dropped from 12.9 per 100 carries (2024) to 3.9 (2025) and 4.5 (2026), and yards after contact from 2.8 to 2.1 per carry. So the decline started with Henry in 2025, behind a line that was still good, and in 2026 a weaker line has been added to it. Detail below in section 6.

   **Earlier model-only view (kept for reference): the free data does not show a worse line, at least through 2025.** The blocking-plus-scheme effect from the mixed model puts Baltimore 2024 in the 96th percentile and 2025 in the 86th, both better than most of Henry's Titans seasons. A lineman-level model, built from the linemen actually on the field for each run, agrees: the linemen in front of Henry rated in the 84th and 81st percentile in 2024-25, against a 68th-percentile average in Tennessee. 2026 cannot be rated lineman by lineman (no on-field data yet). The team-season effect slips to the 18th percentile there, with only a 38% chance that the 2026 short-yardage blocking and design was above average, so it can't be called clearly bad either. The other Ravens backs look better than Henry on raw stuff rate (12% vs 19% on all 2026 runs), but they mostly get lighter boxes (8+ defenders on 2% of their carries vs 11% of Henry's) and more passing-down looks. Judged against their own spots, the gap is small: Henry was stuffed 41 times against about 40 expected, and the other backs 7 against about 9.
4. **How confident, in "average back" terms:** replay every one of Henry's short-yardage carries 10,000 times with an average back. At Tennessee, an average back converts about 94 of his 153 carries. Henry converted 108, which an average back matches only 1% of the time, and he was stuffed 36 times where an average back is stuffed about 51 (matched under 1% of the time). At Baltimore, an average back converts about 49 of 83, which is exactly what Henry did. So the Titans-era edge is very unlikely to be luck, and in Baltimore he is indistinguishable from an average back. Short-yardage outcomes are mostly noise at team-season level (split-half r = 0.08), so no single season settles anything.

**Headline chart:** the blocking in front of Henry improved in Baltimore, and his own tackle-breaking fell away in 2025, before the line slipped in 2026.

![Blocking vs Henry's power](outputs/fig4_blocking_vs_henry_power.png)

![Expected vs actual](outputs/fig1_henry_expected_vs_actual.png)

![Stuffs by situation](outputs/fig2_henry_stuffs_by_situation.png)

![Average back simulation](outputs/fig3_average_back_simulation.png)

**What "expected" and "the same spots" mean:** a model trained on every short-yardage designed run in the league (2016-2026) estimates, for each carry, how often an average team converts or is stuffed given only what is known before the snap: down, yards to go, field position, defenders in the box, linemen / tight ends / backs on the field, shotgun or under centre, score, time left, how likely a pass was, season, and whether a QB carried. It does not know who the runner is, which team it is, or which linemen are blocking, so it measures how hard the spot was, not how good Henry or the line is. The gap between actual and expected is what the runner, the blocking and the play design did together. The mixed model and lineman model then split that gap.

![Blocking percentiles](outputs/table_blocking_percentiles.png)

Note on rounding: the gaps use unrounded rates. Henry's Ravens rate is 59.04% against 58.66% expected, a +0.38-point gap that rounds to +0.4, even though the rounded figures (59.0 and 58.7) differ by 0.3.

Plain-language version: when Henry was a Titan, he turned short-yardage carries into first downs and touchdowns about 9 times more per 100 carries than an average team would in the same spots. In Baltimore he has been roughly average, and this season well below it. The measurable blocking was good in 2024-25 and only average in 2026, which points more to Henry (now 32) than the line, but 19 carries this season is too few to be sure.

## Data

| Source | Grain | Used for | Notes |
|---|---|---|---|
| nflverse play-by-play (the same nflfastR data NFL Savant republishes as CSVs) | play | outcomes, down, distance, field position, EPA, win probability | 2016-2026 wk 12. Loaded with `nflreadr::load_pbp()` because it is about 6x smaller than the NFL Savant CSVs. Same columns and values |
| NGS participation (nflverse) | play | box count, personnel, on-field positions | 2016-2025 only. 2026 personnel is missing |
| FTN charting (nflverse) | play | box count for 2026, QB sneak flag | 2022 onwards |
| NGS rushing (nflverse) | player-season | rush yards over expected, expected yards per carry | context only, all carries |
| nflverse players | player | position, to separate RB and QB carries | |

**Not available for free:** PFF run block grades, yards before contact (play level), PFF clean-pocket grades. Proxies used instead: stuff rate, adjusted line yards, and the team-season effect from the mixed model.

**Short yardage, as defined here:** a designed run (no scrambles or kneels) on 3rd or 4th down with 2 yards or fewer to go, or any down with the ball at the opponent's 2 or closer. Regular season only. **Conversion** = touchdown, or first down on 3rd/4th. A lost fumble never counts. **Stuff** = no gain or a loss.

## Approach

### 1. Expected conversion and expected stuff (`R/02_xmodels.R`)
Raw conversion rates mislead because a 4th-and-1 at the 40 against a 6-man box is a different job from a 3rd-and-2 into 9 defenders. Each carry gets an expected conversion and stuff probability from pre-snap context only: down, distance, field position, box count, linemen and tight ends on the field, shotgun, score, time, win probability, pass probability, season, and whether a QB carried. Nothing identifies the runner, team or opponent, so the expectation is "an average team in this spot".

Folds are grouped by game, so plays from one game never sit in both train and test. Predictions are out of fold. 13,553 carries.

| Model | Conversion log loss | Stuff log loss | AUC (conv / stuff) | Train-test gap (conv) |
|---|---|---|---|---|
| Base rate by situation and distance | 0.6225 | 0.5836 | 0.61 / 0.59 | - |
| Logistic regression | **0.6135** | 0.5760 | 0.64 / 0.63 | 0.003 |
| XGBoost | 0.6141 | **0.5743** | 0.64 / 0.63 | 0.012 |
| LightGBM | 0.6138 | 0.5744 | 0.64 / 0.63 | 0.015 |
| Random forest | 0.6191 | 0.5795 | 0.63 / 0.62 | 0.131 |

Stable across three fold seeds (log-loss SD under 0.001 for every model except the forest). The best model per target is kept: logistic for conversion, XGBoost for stuffs.

- **Logistic:** fast, interpretable, and hard to overfit. It wins here because the signal is weak and mostly additive (distance, field position, box). Choose it when data is small or noisy.
- **XGBoost / LightGBM:** pick up interactions (box count matters more at the goal line) and handle missing values natively, which matters for 2026 personnel. They gain a little on stuffs and nothing on conversion. LightGBM trains faster but is more sensitive to leaf settings on small data.
- **Random forest:** overfits badly here (train log loss 0.49 vs 0.62 test) because deep trees memorise noisy binary outcomes. It needs larger leaves to compete. Least suited to this problem.

**Tuning check:** the table uses fixed settings. I later tuned the tree models with game-grouped cross-validation inside the training games, and the findings held. LightGBM became the best model by a hair (log loss 0.6129 on conversion, 0.5736 on stuffs). The Ravens' 3rd/4th-and-short stuff ranks for 2024 / 2025 / 2026 went from 5th / 20th / 29th to 8th / 21st / 29th, and with the goal line included from 3rd / 14th / 29th to 3rd / 12th / 29th. Henry's Ravens conversion over expected went from +0.4 to -0.4 points: about average either way.

Calibration check: the intercept in the mixed model (below) is -0.02 for conversion and +0.05 for stuffs on the log-odds scale, so the expectations are close to unbiased for RB carries. Full calibration tables are in `outputs/calibration_*.csv`. Top features: field position, QB carry, distance, box count.

Worked example: if Henry gets 30 short-yardage carries with an average expected conversion of 0.60, an average team converts 18. If he converts 21, conversion over expected = (21 - 18) / 30 = +10 points.

### 2. Henry, Titans vs Ravens (`R/03_henry.R`)
Combined stints, year by year, by situation, with 90% intervals from resampling whole games (2,000 resamples).

| | Carries | Conv | Expected | Over expected | Stuff | Expected stuff | EPA/carry |
|---|---|---|---|---|---|---|---|
| Titans 2016-23 | 153 | 70.6% | 61.6% | **+9.0** | 23.5% | 33.5% | 0.34 |
| Ravens 2024-26 | 83 | 59.0% | 58.7% | **+0.4** | 34.9% | 31.8% | 0.10 |

By situation, the drop is concentrated on **3rd and short**: +12.5 points at Tennessee (74 carries) against -4.0 at Baltimore (38). At the goal line, conversion over expected is similar (+5.1 vs +3.6), but stuffs rose from 28.6% to 37.8%. 4th-and-short samples are too small (16 and 8) to read.

![Henry by season](outputs/henry_coe_by_season.png)

### 3. Separating Henry from the line (`R/04_mixed.R`)
One mixed-effects logistic model on every RB short-yardage carry in the league, 2016-2026:

`outcome ~ offset(logit expected) + (1 | runner at team) + (1 | offense team-season) + (1 | defense team-season)`

The team-season term captures blocking plus scheme. The runner term is what the back adds beyond that. Henry at Tennessee and Henry at Baltimore are separate runner levels. The team-season effects are estimated partly from the other backs' carries, which is what lets the model tell Henry apart from his line. Random effects shrink small samples toward average.

- **Henry at Tennessee** is the top runner stint in the league on both conversion (+2.7 points, after shrinkage) and stuffs (-5.3 points, 90% interval -9.1 to -1.1, the only one clearly away from zero).
- **Henry at Baltimore** is average: 0.0 on conversion, +0.8 on stuffs.
- **Team-season (line plus scheme):** Baltimore 2024 is at the 96th percentile, 2025 at the 86th, 2026 at the 18th. Carry-weighted, the Ravens era (+0.7) and Titans era (+0.5) are almost identical.
- **What matters more?** Runner and team-season vary about equally for conversion (SD 0.11 vs 0.12 log-odds). For stuffs the runner matters about twice as much (0.18 vs 0.08). The defense term shrinks to zero, likely because box count in the expected model already captures most of it.

![Team-season effects](outputs/team_season_effects.png)

### 4. O-line metrics: which free ones are worth using? (`R/05_line.R`)
Rather than assume, every metric was tested on 352 team-seasons by splitting each season into odd and even weeks:

| Metric (RB runs) | Split-half r | Season reliability | Predicts other half's short-yardage COE |
|---|---|---|---|
| Stuff rate, all runs | 0.35 | 0.52 | -0.14 |
| Adjusted line yards, all runs | 0.37 | 0.54 | 0.13 |
| Yards per carry | 0.30 | 0.46 | 0.09 |
| EPA per carry | 0.36 | 0.53 | 0.13 |
| Short-yardage conversion | 0.09 | 0.16 | 0.08 |
| Short-yardage COE | 0.08 | 0.15 | 0.08 |
| Short-yardage stuff over expected | 0.09 | 0.17 | -0.10 |

- **Short-yardage results are mostly noise at team-season level.** Only about 15% of the season-to-season spread in short-yardage conversion over expected is repeatable signal. All-down line metrics are about three times as reliable, and they predict short-yardage results in unseen weeks better than short-yardage results predict themselves.
- **Is adjusted line yards worth it? Not on top of stuff rate.** The two correlate at -0.8. Adding ALY to stuff rate does not improve prediction of short-yardage COE (F test p = 0.25, R2 0.018 to 0.020). Use one. Stuff rate is simpler to explain. Both also include the runner, so neither is a pure line metric.

Henry's lines on all RB runs (league percentile, higher = better):

| Season | Team | Stuff rate | Stuff pct | ALY | ALY pct | Other backs' stuff rate |
|---|---|---|---|---|---|---|
| 2016-23 range | TEN | 15.3-22.7% | 28th-72nd | 2.46-3.25 | 22nd-94th | |
| 2024 | BAL | 15.9% | 69th | 3.15 | 84th | 25.0% (72 carries) |
| 2025 | BAL | 15.3% | 69th | 3.04 | 75th | 15.3% (85) |
| 2026 | BAL | 17.5% | 50th | 3.02 | 72nd | 12.5% (56) |

**The "other backs" column needs care.** The other Ravens backs (mainly Justice Hill and Keaton Mitchell) see lighter boxes and more passing-down looks than Henry, so raw stuff rates flatter them. `R/08_backs_compare.R` compares each carry with its expected stuff rate on all RB runs:

| Season | Back | Carries | Avg box | 8+ box | Pass likelihood | Stuffs | Expected stuffs |
|---|---|---|---|---|---|---|---|
| 2024 | Henry | 325 | 6.6 | 13% | 41% | 45 | about 58 |
| 2024 | Others | 72 | 6.4 | 13% | 40% | 18 | about 12 |
| 2025 | Henry | 307 | 7.0 | 24% | 45% | 47 | about 58 |
| 2025 | Others | 85 | 6.7 | 13% | 48% | 13 | about 14 |
| 2026 | Henry | 219 | 6.8 | 11% | 43% | 41 | about 40 |
| 2026 | Others | 56 | 6.4 | 2% | 56% | 7 | about 9 |

On all runs, Henry beat expectation clearly in 2024-25 and is about average in 2026. The other backs were worse than expected in 2024 and slightly better in 2026, on small samples. So "the other backs do fine behind the same line" is weak evidence, not strong evidence, against the line.

NGS context: Henry's rush yards over expected per carry fell from 1.77 (2024) and 1.05 (2025) to 0.27 (2026). His expected yards per carry in 2026 (3.69) is the lowest of his career, which suggests his carries are set up worse this season, whether by blocking, defensive fronts or play design.

### 5. Lineman-level model (`R/06_linemen.R`)
Team-season effects cannot say which linemen matter. NGS participation lists the players on the field for every snap (2016-2025), so each lineman gets an adjusted plus-minus style effect:

`outcome ~ offset(logit expected) + linemen on the field + rusher + defense team-season + season`

This is fitted as a ridge logistic regression (`glmnet`, alpha = 0). Ridge shrinks every lineman toward average, more strongly for those with few snaps, and the strength of that shrinkage is chosen by game-grouped cross-validation. Linemen are identified from season rosters (position OL), and plays with fewer than four identified linemen are dropped.

Three fits, each checked for whether it beats the expected-outcome model alone (out-of-sample deviance) and whether lineman effects repeat between odd and even weeks:

| Fit | Plays | Out-of-sample gain | Lineman split-half r |
|---|---|---|---|
| A. All RB runs, stuffs | 115,747 | +0.41% | 0.29 (328 linemen) |
| B. Short-yardage RB runs, conversion | 9,569 | 0.00% | not meaningful |
| C. Short-yardage RB runs, stuffs | 9,569 | +0.04% | not meaningful |

- **Fit A carries real but modest signal.** Knowing who is blocking improves stuff prediction out of sample, and a lineman's effect in odd weeks partly predicts his effect in even weeks (r = 0.29).
- **Short-yardage-only lineman effects are not identifiable.** Cross-validation shrinks fit B all the way to zero, and fit C almost to zero, so there are too few short-yardage snaps to rate linemen on them alone. Use fit A for the line and treat B and C as a check only.
- **The lines in front of Henry (fit A, league percentile of the on-field linemen, 1 = best):** Titans 69, 62, 81, 75, 97, 78, 31, 47 (2016-23, average 68). Ravens 84 (2024) and 81 (2025). So Henry has had better run blocking in Baltimore than in most of his Tennessee years.
- **Ravens linemen, stuffs per 100 runs vs average (negative = fewer stuffs):** Vorhees -0.43, Stanley -0.40, Rosengarten -0.39, Faalele -0.30, Linderbaum -0.28, Mekari -0.17, Josh Jones -0.07, Noteboom +0.40 (2025). Effects are small after shrinkage. Their order matters more than their size.
- **Henry's own runner effect** in fit A is -0.7 stuffs per 100 runs across his career after his linemen are accounted for: slightly better than an average back on all runs. That is consistent with the earlier finding that his edge was specific to short yardage at Tennessee.

![Line strength](outputs/line_strength_by_team_season.png)

### 6. Outside checks: yards before contact and ESPN Run Block Win Rate (`R/09_outside_line_metrics.R`)
Two public measures that the models above do not use, as an independent check on the line:

- **Yards before contact (YBC)** per carry, from Pro Football Reference via `nflreadr::load_pfr_advstats()` (2018 onwards). It is how far the runner gets before a defender first touches him: the most blocking-driven public number, though it still includes the runner's path and the play design. **Yards after contact** and **broken tackles** lean towards the runner.
- **ESPN Run Block Win Rate** (RBWR), from NGS tracking: the share of run plays on which blockers win their blocks. Team figures were copied from ESPN's annual leaderboards into `data/external/espn_run_block_win_rate.csv`, with a source link for each row. It starts in 2020, and ESPN changed the formula in 2026, so compare 2026 by rank rather than by percentage.

Both are all-carry, season-level figures. Neither can be cut to short yardage.

| Season | Team | Henry YBC | Other RBs YBC | Henry YAC | Henry broken tackles / 100 | Team YBC pct | ESPN RBWR (rank) |
|---|---|---|---|---|---|---|---|
| 2018 | TEN | 2.0 | 1.7 | 3.0 | 15.8 | 22 | n/a |
| 2019 | TEN | 1.9 | 1.5 | 3.1 | 9.6 | 34 | n/a |
| 2020 | TEN | 2.6 | 2.1 | 2.8 | 9.0 | 78 | 70% (20th) |
| 2021 | TEN | 2.1 | 2.3 | 2.2 | 4.6 | 41 | 69% (24th) |
| 2022 | TEN | 2.1 | 2.6 | 2.3 | 10.0 | 9 | 71% (16th) |
| 2023 | TEN | 2.1 | 2.7 | 2.0 | 8.2 | 47 | 70% (22nd) |
| 2024 | BAL | 3.1 | 1.5 | 2.8 | 12.9 | 97 | 74% (3rd) |
| 2025 | BAL | 2.9 | 3.0 | 2.3 | 3.9 | 91 | 71% (17th) |
| 2026 | BAL | 1.9 | 3.8 | 2.1 | 4.5 | 56 | 72% (25th) |

What this adds:

- **Henry's Titans lines were below average by ESPN's measure** (16th-24th every season), and their yards before contact was mostly below the median. He was elite in short yardage anyway, which fits the mixed model's view that the runner drives most of short-yardage success.
- **2024 was the best blocking he has had:** 3rd in RBWR, 97th percentile in yards before contact, a career-high 3.1 yards before contact per carry.
- **2025: the line was still good, Henry's contact numbers fell.** Team yards before contact was still 91st percentile, but Henry's broken tackles fell from 12.9 to 3.9 per 100 carries and yards after contact from 2.8 to 2.3. That points at the runner.
- **2026: both.** The line dropped to 25th in RBWR and 56th percentile in yards before contact, and Henry's own yards before contact fell to 1.9, his lowest since 2019. The other backs averaged 3.8, but on only 48 carries, mostly against lighter boxes and on passing downs (see section 4), so that gap overstates it.
- Weekly PFR data runs through 2026 week 11 (198 Henry carries); the season table through week 12 (218).

### 7. Team level: red zone and short yardage, all plays (`R/12_team_red_zone.R`)
Sections 1-6 look at designed runs. This asks the team question directly: do the Ravens convert less often than an average team would from the same spots, whatever play they call?

- **Red zone:** every drive reaching the opponent's 20 (18,022 trips, 2016-2026). Outcome: touchdown on the drive. Expected from the first red-zone snap (field position, down, distance, score, time, win probability, season).
- **Short yardage:** every 3rd / 4th and 2 or less snap, run or pass (18,286 snaps). Outcome: first down or touchdown. Run vs pass is not an input, because choosing the play is part of what the offense does.
- "Missed vs average" = how many fewer TDs or conversions than an average team would get from the same trips or snaps. "Average team as bad" = the share of 10,000 average-team replays that do as badly or worse.

| Season | Red zone TD rate (expected) | Rank | Missed vs average | Average team as bad | Short yardage conv (expected) | Rank | Missed vs average | Average team as bad |
|---|---|---|---|---|---|---|---|---|
| 2023 | 64% (56%) | 5 | -5.8 | 94% | 71% (65%) | 6 | -3.1 | 87% |
| 2024 | 75% (59%) | 1 | -10.7 | 100% | 80% (66%) | 1 | -7.4 | 99% |
| 2025 | 49% (58%) | 27 | +5.3 | 10% | 64% (63%) | 15 | -0.8 | 64% |
| 2026 | 57% (62%) | 21 | +1.8 | 32% | 56% (64%) | 30 | +2.8 | 18% |

(Negative "missed" = more than an average team.) So the Ravens' real underperformance is the **2025 red zone** (about 5 touchdowns short of an average team: an average team does that badly only 1 time in 10) and **2026 short yardage** (about 3 conversions short, 30th of 32). 2024 was the best in the league at both.

### 8. Does the quarterback drive the run game? (`R/13_qb_run_game.R`)
Lamar started 17 of 17 games in 2024, 12 of 17 in 2025 and **4 of 12 in 2026**. The QB on the field is assigned to every play (the passer on dropbacks, the carrier on QB runs, carried forward within each game).

![Ravens with and without Lamar](outputs/fig6_ravens_with_without_lamar.png)

**A. The Ravens with and without Lamar, 2024-26:**

| | With Lamar | With a backup |
|---|---|---|
| Red zone TD rate vs average team | +6.5 per 100 trips (120) | -9.6 per 100 trips (43) |
| Short-yardage conversion vs average team | +6.7 per 100 snaps (99) | -2.9 per 100 snaps (44) |
| Henry EPA per 100 carries | +7.0 (601 carries) | +1.0 (249 carries) |
| Henry yards per carry | 5.6 | 4.2 |
| Henry short-yardage conversion / stuff rate | 61% / 31% (59) | 54% / 46% (24) |

By season it is not perfectly clean: in 2025 Henry ran *better* with the backups (EPA +0.13 on 106 carries vs +0.00 with Lamar on 201). The big gap is 2026: -0.08 EPA per carry and 3.75 yards per carry with backups (143 carries), +0.06 and 4.5 with Lamar (75 carries). So a large part of Henry's 2026 drop happened in games without Lamar.

**B. League-wide mixed model** on all 123,598 RB designed runs, 2016-2026:

`RB EPA ~ (1 | QB on the field) + (1 | rusher) + (1 | offense team-season) + (1 | defense team-season)`

The QB effect is how much better RB runs go with that QB on the field, after the back, the team-season (line, scheme, coach) and the defense. Random effects are shrunk toward average.

- **The QB matters about as much as the running back.** The spread of QB effects (SD 0.025 EPA per carry) is close to the spread for rushers (0.032) and team-seasons (0.030). The effects are repeatable: odd-game vs even-game split-half r = 0.53.
- **Lamar is 1st** of 87 QBs with 300+ RB carries (+4.6 EPA per 100 RB carries) and **Hurts 2nd** (+4.2). **Josh Allen is only +0.7**, and Justin Fields (the most run-heavy QB here after Lamar) is -0.2.
- **But passing explains the effect much better than running.** Weighted by carries, the QB effect correlates 0.51 with passing EPA per dropback and 0.13 with QB runs per 100 plays. Holding passing fixed, each extra QB run per 100 plays adds about 0.07 EPA per 100 RB carries: small and not clearly different from zero (p = 0.18). Pocket passers Prescott, Goff, Brees, Rodgers and Mahomes are all in the top 7.

![QB run game effect](outputs/fig5_qb_run_game_effect.png)

**C. Same team, different QB** (the cleanest test: same line, same backs, same coaches). 157 team-seasons had two QBs with 40+ RB carries each, mostly through injuries.

- A bigger mobility gap between the two QBs does **not** raise RB EPA per carry (+0.07 per 100 carries per extra QB run per 100 plays, p = 0.80), and does **not** change the box count.
- It does **cut stuffs**: about 0.33 fewer stuffs over expected per 100 RB carries for each extra QB run per 100 plays (p = 0.01). Lamar vs Flacco (a gap of about 14) works out at roughly 4.5 fewer stuffs per 100 carries. Treat this as suggestive, since it is one of three outcomes tested.

**Correction (`R/17_qb_mechanism.R`): design B was mostly measuring the team, not the QB.** Most QBs start every game for one team, so "QB on the field" and "that team's season" move together, and the mixed model splits credit between them by shrinkage. Great offenses (Brees under Payton, Goff under Campbell, Brady in New England) passed team credit to their QB. That is why pocket passers ranked so high.

The fix gives every team-season its own fixed baseline, so a QB is compared only with the other QBs who played behind the same line, in the same scheme, that season (194 team-seasons with two or more QBs, 158 QBs, 67,736 RB runs). On that basis:

- **The QB effect on RB EPA per carry is estimated at zero.** The model finds no spread between QBs at all once the team-season is fixed, so the earlier ranking (Lamar 1st, Hurts 2nd, Brady and Brees near the top) does not survive.
- **Do defenses change against the QB?** Within team-season, holding down, distance, field position, personnel and score fixed: better passers face very slightly lighter boxes (0.02 fewer defenders per 0.1 EPA per dropback), and run-heavy QBs face very slightly *heavier* ones (Lamar vs a pocket passer: about 0.06 more defenders). The number of defensive backs does not change. The "defenses can't commit against a dangerous passer" effect exists, but it is tiny on RB runs.
- **Option threat:** if a mobile QB helps mainly through keep / give reads, RB runs from shotgun should improve most with him. The opposite shows up: QBs with more designed runs have slightly *worse* shotgun RB runs relative to under-centre runs (Lamar -1.0 EPA per 100 carries). A likely reason: on read plays the QB keeps the good looks and hands off the bad ones, so the value sits in the QB's own carries.
- **Where mobility does show:** fewer stuffs (design C above, and the QB part of Model 2). That is the one consistent footprint.

**What it adds up to:** the eye test that mobile QBs "generate" a run game is mostly the QB's own carries plus a modest cut in stuffs, not better RB efficiency. Lamar's run-game value is real, but it shows up in his carries, in short-yardage conversion and in fewer stuffs, not in Henry's EPA per carry in general. For Henry, losing Lamar for 8 of 12 games in 2026 removed some of that stuff protection, on top of his own decline in tackle-breaking (section 6) and the weaker 2026 line. Figure 5 above shows the uncorrected between-team version and is kept for reference only.

## Limitations

- **No real line grades.** The team-season effect mixes blocking, play design, motion and QB run threat. PFF block grades or yards before contact would separate blocking from scheme and runner.
- **Small samples.** Henry has 83 Ravens short-yardage carries and 19 in 2026. Short-yardage outcomes are about 85% noise at team-season level.
- **2026 has no personnel data** (box count comes from FTN instead), so 2026 expectations are slightly less informed.
- **QB runs are excluded from the Henry and mixed-model analysis.** Lamar Jackson's short-yardage carries appear only in the team totals (QB carries converted 73-100% each season).
- **Selection:** coaches choose when to give Henry the ball. If he gets the hardest looks in ways the box count and personnel do not capture, his expectation is too high.
- **Age is confounded with team.** Henry was 30-32 in Baltimore. The model cannot separate "Ravens" from "older".

## With more time

- Rerun the lineman model on 2026 once nflverse publishes 2026 participation data, since 2026 is the season that matters most.
- ESPN Run Block Win Rate at player level, to check the lineman ratings one by one (team level is now in section 6).
- Run-call predictability in short yardage (`xpass`, `pass_oe`): are defenses selling out on obvious Henry runs?
- Formation and personnel splits (under centre vs shotgun, 6 OL / 2+ TE, fullback, motion, play-action), and run gap / direction splits, Titans vs Ravens.
- Who makes the stop: tackle-for-loss credits by defensive position (DL penetration points to blocking).
- Henry vs light and heavy boxes, and the EPA and win probability lost on failed carries.
- Play-call choice: QB sneak / keep vs Henry carry, and which converts better for Baltimore.
- An age curve for backs, to see whether Henry's 2026 drop is normal for a 32-year-old.
- Add run gap and formation as design variables, with a separate model for "where the run went".
- Sensitivity to the short-yardage definition (1 yard, 3 yards, goal line at the 3 or 5).
- Bring in PFF data for one season to check the proxies against real block grades.

## How to run

R 4.6.1. `renv.lock` records the exact version of every package (CRAN, plus `cmdstanr` from the Stan R-universe). The Bayesian scripts also need CmdStan itself (`cmdstanr::install_cmdstan()`; on Windows it needs Rtools). Data is not stored in the repo: `R/fetch_data.R` downloads it from nflverse.

```
Rscript -e "renv::restore()"  # once: installs the exact package versions
Rscript R/fetch_data.R      # participation, FTN, rosters, players
Rscript R/01_build.R        # play-by-play -> data/processed/runs.rds
Rscript R/02_xmodels.R      # model comparison, expected conversion / stuff
Rscript R/03_henry.R        # Henry Titans vs Ravens
Rscript R/04_mixed.R        # runner vs team-season mixed model
Rscript R/05_line.R         # O-line metric validation
Rscript R/06_linemen.R      # lineman-level ridge model
Rscript R/07_visuals.R      # presentation charts (538 style) and gt_theme_538 table
Rscript R/08_backs_compare.R  # Henry vs other Ravens backs, against expected
Rscript R/09_outside_line_metrics.R  # yards before contact (PFR via nflverse) + ESPN run block win rate
# then rerun R/07_visuals.R so the table picks up the outside sources
Rscript R/10_takeaway_chart.R  # headline chart: blocking vs Henry's tackle-breaking
Rscript R/11_load_full_pbp.R   # all offensive plays with the QB on the field
Rscript R/12_team_red_zone.R   # team red zone and short yardage vs an average team
Rscript R/13_qb_run_game.R     # Henry with / without Lamar, league QB run-game model
Rscript R/14_qb_visuals.R      # QB and Lamar charts
Rscript R/15_sy_detect.R       # (superseded by 19) 3rd/4th-and-short stuffs, 2016-26
Rscript R/16_sy_blame.R        # (superseded by 19) stuff decomposition, 2016-26
Rscript R/17_qb_mechanism.R    # QB effect within team-season, box / DB response, option threat (slow: ~15 min)
Rscript R/19_henry_era_sy.R    # MAIN: Models 1 and 2, Henry era 2024-26, stuffs / conversions / EPA / yards over expected
Rscript R/20_lamar_sims.R      # average-team replays behind the with / without Lamar chart
Rscript R/21_henry_era_chart.R # MAIN chart: Ravens vs average team on 3rd/4th and short, 2024-26
Rscript R/25_ravens_sy_by_season.R  # Ravens short yardage season by season
Rscript R/31_fig11_fuller_model_test.R  # fuller expected models for the season-by-season chart
Rscript R/32_model2_bayes.R    # Model 2 as a full Bayesian model (brms + cmdstanr; needs R/16 first; ~2 hours on 8 cores)
Rscript R/33_bayes_visuals.R   # chart: sources of Ravens stuffs with 90% intervals
Rscript -e "testthat::test_dir('tests/testthat')"
```

Outputs (tables and charts) go to `outputs/`.

**Settings** live in `config.yml`: seasons (play-by-play, participation and FTN), the short-yardage definition, cross-validation folds and seed, the Stan settings and the data and output folders. `R/config.R` reads it and every script that reads data gets its settings from there, so the short-yardage definition is written once. Raw file names carry their seasons, so a changed season range never reuses an old download. Settings that define one comparison (for example the Titans era 2016-23) stay in their script. `tests/testthat/test-config.R` checks the file loads and its values make sense.

## Licence

Code: MIT (see `LICENSE`). Data: nflverse (nflfastR play-by-play, NGS participation, FTN charting, PFR advanced stats) and ESPN Run Block Win Rate figures, credited with source links in `data/external/`.
