# ============================================================
# Pitch Clock Project, Step 3: Placebo test + raw FIP and K-BB%
# Compares the clock change (2022 -> 2023) to a normal year with
# no rule change (2021 -> 2022). If 2023 changed MORE than the
# normal year, the rule changes look like the cause, not aging.
# ============================================================

library(baseballr)
library(dplyr)
library(readr)

years <- 2021:2023
dir.create("data", showWarnings = FALSE)


# ---- 1. Helpers ----
# Finds a column from a list of possible names (same as Step 2)
find_col <- function(df, options) {
  hit <- options[options %in% names(df)]
  if (length(hit) == 0) {
    stop("Couldn't find any of: ", paste(options, collapse = ", "),
         "\nColumns available: ", paste(names(df), collapse = ", "))
  }
  hit[1]
}

# Baseball writes 150 1/3 innings as "150.1". This turns .1 into
# .333 and .2 into .667 so the raw FIP math is correct.
fix_ip <- function(ip) {
  whole <- floor(ip)
  frac  <- round(ip - whole, 4)
  whole + case_when(abs(frac - 0.1) < 0.001 ~ 1/3,
                    abs(frac - 0.2) < 0.001 ~ 2/3,
                    TRUE ~ frac)
}

# Runs the same pull once per year and stacks the results
pull_years <- function(fun) {
  bind_rows(lapply(years, function(y) fun(y) |> mutate(season = y)))
}

# ---- 2. FanGraphs pitchers, 2021-2023 ----
fg_pitch_raw <- pull_years(function(y)
  fg_pitcher_leaders(startseason = y, endseason = y, qual = "0"))

needed <- c("HR", "BB", "HBP", "SO", "IP", "G", "GS")
missing <- setdiff(needed, names(fg_pitch_raw))
if (length(missing) > 0) stop("FanGraphs is missing: ", paste(missing, collapse = ", "))

fg_pitch <- fg_pitch_raw |>
  mutate(IP_true = fix_ip(IP),
         role = case_when(GS / G >= 0.8 ~ "SP",
                          GS == 0       ~ "RP",
                          TRUE          ~ "Mixed"),
         # FIP without the yearly league constant
         raw_FIP = (13 * HR + 3 * (BB + HBP) - 2 * SO) / IP_true,
         K_BB    = K_pct - BB_pct) |>
  select(mlbam_id = xMLBAMID, name = PlayerName, season, role,
         G, GS, IP = IP_true, K_pct, BB_pct, K_BB, FIP, raw_FIP)

# ---- 3. FanGraphs hitters, 2021-2023 ----
fg_bat <- pull_years(function(y)
  fg_batter_leaders(startseason = y, endseason = y, qual = "0")) |>
  select(mlbam_id = xMLBAMID, name = PlayerName, season,
         PA, K_pct, BB_pct, wOBA, AVG)

# ---- 4. Savant, 2021-2023 (same cleaning as Step 2) ----
sv_xstats <- pull_years(function(y)
  statcast_leaderboards(leaderboard = "expected_statistics", year = y,
                        player_type = "pitcher", min_pa = 1))
sv_speed <- pull_years(function(y)
  statcast_leaderboards(leaderboard = "pitch_arsenal", year = y,
                        player_type = "pitcher", arsenal_type = "avg_speed"))
sv_spin <- pull_years(function(y)
  statcast_leaderboards(leaderboard = "pitch_arsenal", year = y,
                        player_type = "pitcher", arsenal_type = "avg_spin"))

sv_x <- sv_xstats |>
  transmute(mlbam_id = .data[[find_col(sv_xstats, c("player_id", "pitcher"))]],
            season,
            xERA       = .data[[find_col(sv_xstats, c("xera", "est_era"))]],
            BA_against = .data[[find_col(sv_xstats, c("ba", "avg"))]])

sv_v <- sv_speed |>
  transmute(mlbam_id = .data[[find_col(sv_speed, c("pitcher", "player_id"))]],
            season,
            FB_velo = coalesce(ff_avg_speed, si_avg_speed))

bb_cols <- intersect(c("sl_avg_spin", "st_avg_spin", "sv_avg_spin"), names(sv_spin))
sv_s <- sv_spin |>
  mutate(BB_spin = rowMeans(across(all_of(bb_cols)), na.rm = TRUE)) |>
  transmute(mlbam_id = .data[[find_col(sv_spin, c("pitcher", "player_id"))]],
            season,
            BB_spin = ifelse(is.nan(BB_spin), NA, BB_spin))

pitchers <- fg_pitch |>
  filter(role %in% c("SP", "RP")) |>
  left_join(sv_x, by = c("mlbam_id", "season")) |>
  left_join(sv_v, by = c("mlbam_id", "season")) |>
  left_join(sv_s, by = c("mlbam_id", "season"))

write_csv(pitchers, "data/pitchers_2021_2023.csv")
write_csv(fg_bat,   "data/hitters_2021_2023.csv")

# ---- 5. Pair players across any two seasons ----
# "_1" = first year, "_2" = second year
make_pairs <- function(df, y1, y2, keep) {
  a <- df |> filter(season == y1)
  b <- df |> filter(season == y2)
  inner_join(a, b, by = "mlbam_id", suffix = c("_1", "_2")) |>
    filter(keep(pick(everything())))
}

# Each player's change in one stat (year 2 minus year 1)
get_changes <- function(pairs, s) {
  x1 <- pairs[[paste0(s, "_1")]]
  x2 <- pairs[[paste0(s, "_2")]]
  ok <- !is.na(x1) & !is.na(x2)
  x2[ok] - x1[ok]
}

# ---- 6. Group definitions (same cutoffs as Step 2) ----
pitch_stats <- c("K_pct", "BB_pct", "K_BB", "FIP", "raw_FIP",
                 "xERA", "BA_against", "FB_velo", "BB_spin")
bat_stats   <- c("K_pct", "BB_pct", "wOBA", "AVG")

groups <- list(
  Starters  = list(data = pitchers, stats = pitch_stats,
                   keep = function(d) d$role_1 == "SP" & d$role_2 == "SP" &
                     d$IP_1 >= 100 & d$IP_2 >= 100),
  Relievers = list(data = pitchers, stats = pitch_stats,
                   keep = function(d) d$role_1 == "RP" & d$role_2 == "RP" &
                     d$IP_1 >= 40 & d$IP_2 >= 40),
  Hitters   = list(data = fg_bat, stats = bat_stats,
                   keep = function(d) d$PA_1 >= 300 & d$PA_2 >= 300)
)

# ---- 7. Run placebo vs. clock comparisons ----
results <- bind_rows(lapply(names(groups), function(g) {
  grp     <- groups[[g]]
  placebo <- make_pairs(grp$data, 2021, 2022, grp$keep)
  clock   <- make_pairs(grp$data, 2022, 2023, grp$keep)
  cat(g, ": placebo pairs =", nrow(placebo), "| clock pairs =", nrow(clock), "\n")
  
  bind_rows(lapply(grp$stats, function(s) {
    chg_p <- get_changes(placebo, s)
    chg_c <- get_changes(clock, s)
    tibble(
      group      = g,
      stat       = s,
      n_placebo  = length(chg_p),
      chg_21_22  = mean(chg_p),
      p_21_22    = t.test(chg_p)$p.value,   # same as paired t-test
      n_clock    = length(chg_c),
      chg_22_23  = mean(chg_c),
      p_22_23    = t.test(chg_c)$p.value,
      excess     = mean(chg_c) - mean(chg_p),   # change beyond a normal year
      p_excess   = t.test(chg_c, chg_p)$p.value # Welch two-sample t-test
    )
  }))
})) |>
  mutate(across(c(chg_21_22, chg_22_23, excess), ~ round(.x, 3)),
         across(starts_with("p_"), ~ signif(.x, 3)))

# ---- 8. Show and save ----
print(results, n = Inf, width = Inf)
write_csv(results, "data/results_placebo_vs_clock.csv")
