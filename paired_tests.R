# ============================================================
# Pitch Clock Project, Step 2: Match players and run paired t-tests
# Reads the CSVs from Step 1, keeps players who qualify in BOTH
# 2022 and 2023, and tests whether each stat changed.
# ============================================================

library(dplyr)
library(readr)

# ---- 1. Load the Step 1 files ----
fg_pitch  <- read_csv("data/fg_pitchers_2022_2023.csv")
fg_bat    <- read_csv("data/fg_hitters_2022_2023.csv")
sv_xstats <- read_csv("data/savant_xstats_2022_2023.csv")
sv_speed  <- read_csv("data/savant_velo_2022_2023.csv")
sv_spin   <- read_csv("data/savant_spin_2022_2023.csv")

# ---- 2. Helper: find a Savant column by name pattern ----
# Savant names can vary, so this searches for the right column
# and stops with a clear message if it can't find one.
find_col <- function(df, options) {
  hit <- options[options %in% names(df)]
  if (length(hit) == 0) {
    stop("Couldn't find any of: ", paste(options, collapse = ", "),
         "\nColumns available: ", paste(names(df), collapse = ", "))
  }
  hit[1]
}

# ---- 3. Clean the Savant tables down to what we need ----
# xERA and BA against
xs_id <- find_col(sv_xstats, c("player_id", "pitcher"))
sv_x <- sv_xstats |>
  transmute(mlbam_id = .data[[xs_id]],
            season,
            xERA       = .data[[find_col(sv_xstats, c("xera", "est_era"))]],
            BA_against = .data[[find_col(sv_xstats, c("ba", "avg"))]])

# Fastball velocity: four-seam if he throws one, otherwise sinker
sp_id <- find_col(sv_speed, c("pitcher", "player_id"))
sv_v <- sv_speed |>
  transmute(mlbam_id = .data[[sp_id]],
            season,
            FB_velo = coalesce(.data[["ff_avg_speed"]], .data[["si_avg_speed"]]))

# Breaking ball spin: slider family (slider, sweeper, slurve)
# Averaged together because Savant split "sweeper" out around 2023
sn_id <- find_col(sv_spin, c("pitcher", "player_id"))
bb_cols <- intersect(c("sl_avg_spin", "st_avg_spin", "sv_avg_spin"), names(sv_spin))
sv_s <- sv_spin |>
  mutate(BB_spin = rowMeans(across(all_of(bb_cols)), na.rm = TRUE)) |>
  transmute(mlbam_id = .data[[sn_id]], season,
            BB_spin = ifelse(is.nan(BB_spin), NA, BB_spin))

# ---- 4. Combine all pitcher stats into one table ----
pitchers <- fg_pitch |>
  filter(role %in% c("SP", "RP")) |>
  left_join(sv_x, by = c("mlbam_id", "season")) |>
  left_join(sv_v, by = c("mlbam_id", "season")) |>
  left_join(sv_s, by = c("mlbam_id", "season"))

# ---- 5. Build the 2022-vs-2023 pairs ----
# Splits each group into a 2022 table and a 2023 table, then joins
# them so each row is one player with both seasons side by side.
make_pairs <- function(df, keep) {
  y22 <- df |> filter(season == 2022)
  y23 <- df |> filter(season == 2023)
  inner_join(y22, y23, by = "mlbam_id", suffix = c("_22", "_23")) |>
    filter(keep(pick(everything())))
}

starters <- make_pairs(
  pitchers,
  function(d) d$role_22 == "SP" & d$role_23 == "SP" &
    d$IP_22 >= 100 & d$IP_23 >= 100)

relievers <- make_pairs(
  pitchers,
  function(d) d$role_22 == "RP" & d$role_23 == "RP" &
    d$IP_22 >= 40 & d$IP_23 >= 40)

hitters <- make_pairs(
  fg_bat,
  function(d) d$PA_22 >= 300 & d$PA_23 >= 300)

cat("Matched players: SP =", nrow(starters),
    "| RP =", nrow(relievers), "| Hitters =", nrow(hitters), "\n")

# ---- 6. Run a paired t-test for each stat ----
run_tests <- function(pairs, stats, group) {
  bind_rows(lapply(stats, function(s) {
    x22 <- pairs[[paste0(s, "_22")]]
    x23 <- pairs[[paste0(s, "_23")]]
    ok  <- !is.na(x22) & !is.na(x23)   # only players with both years
    tt  <- t.test(x23[ok], x22[ok], paired = TRUE)
    tibble(group = group, stat = s, n = sum(ok),
           mean_2022 = mean(x22[ok]), mean_2023 = mean(x23[ok]),
           diff = mean_2023 - mean_2022,
           t_stat = unname(tt$statistic), p_value = tt$p.value)
  }))
}

pitch_stats <- c("K_pct", "BB_pct", "FIP", "xERA", "BA_against", "FB_velo", "BB_spin")
bat_stats   <- c("K_pct", "BB_pct", "wOBA", "AVG")

results <- bind_rows(
  run_tests(starters,  pitch_stats, "Starters"),
  run_tests(relievers, pitch_stats, "Relievers"),
  run_tests(hitters,   bat_stats,   "Hitters")
) |>
  mutate(across(c(mean_2022, mean_2023, diff, t_stat), ~ round(.x, 3)),
         p_value = signif(p_value, 3),
         sig_05  = p_value < 0.05)

# ---- 7. Show and save ----
print(results, n = Inf)
write_csv(results,   "data/results_paired_tests.csv")
write_csv(starters,  "data/pairs_starters.csv")
write_csv(relievers, "data/pairs_relievers.csv")
write_csv(hitters,   "data/pairs_hitters.csv")

