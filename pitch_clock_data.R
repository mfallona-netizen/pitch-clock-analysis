# ============================================================
# Pitch Clock Project, Step 1: Pull 2022 and 2023 data
# Pulls FanGraphs (K%, BB%, FIP, wOBA, AVG) and Baseball Savant
# (xERA, BA against, velocity, spin) and saves everything as CSVs.
# ============================================================

# ---- 0. Packages (run the install line once, then comment it out) ----
# install.packages(c("baseballr", "dplyr", "readr"))
library(baseballr)
library(dplyr)
library(readr)

years <- c(2022, 2023)   # the two seasons we compare
dir.create("data", showWarnings = FALSE)   # folder to save CSVs in

# ---- 1. FanGraphs pitchers: K%, BB%, FIP, plus G and GS for roles ----
fg_pitch <- lapply(years, function(y) {
  fg_pitcher_leaders(startseason = y, endseason = y, qual = "0") |>
    mutate(season = y)
}) |>
  bind_rows()

fg_pitch <- fg_pitch |>
  mutate(role = case_when(
    GS / G >= 0.8 ~ "SP",   # started 80%+ of games = starter
    GS == 0       ~ "RP",   # never started = reliever
    TRUE          ~ "Mixed" # swingmen, dropped later
  )) |>
  select(mlbam_id = xMLBAMID, name = PlayerName, season, role,
         G, GS, IP, K_pct, BB_pct, FIP)

write_csv(fg_pitch, "data/fg_pitchers_2022_2023.csv")

# ---- 2. FanGraphs hitters: K%, BB%, wOBA, AVG ----
fg_bat <- lapply(years, function(y) {
  fg_batter_leaders(startseason = y, endseason = y, qual = "0") |>
    mutate(season = y)
}) |>
  bind_rows() |>
  select(mlbam_id = xMLBAMID, name = PlayerName, season,
         PA, K_pct, BB_pct, wOBA, AVG)

write_csv(fg_bat, "data/fg_hitters_2022_2023.csv")

# ---- 3. Savant expected stats for pitchers: xERA and BA against ----
sv_xstats <- lapply(years, function(y) {
  statcast_leaderboards(leaderboard = "expected_statistics", year = y,
                        player_type = "pitcher", min_pa = 1) |>
    mutate(season = y)
}) |>
  bind_rows()

write_csv(sv_xstats, "data/savant_xstats_2022_2023.csv")

# ---- 4. Savant pitch arsenal: average velocity and average spin ----
sv_speed <- lapply(years, function(y) {
  statcast_leaderboards(leaderboard = "pitch_arsenal", year = y,
                        player_type = "pitcher", arsenal_type = "avg_speed") |>
    mutate(season = y)
}) |>
  bind_rows()

sv_spin <- lapply(years, function(y) {
  statcast_leaderboards(leaderboard = "pitch_arsenal", year = y,
                        player_type = "pitcher", arsenal_type = "avg_spin") |>
    mutate(season = y)
}) |>
  bind_rows()

write_csv(sv_speed, "data/savant_velo_2022_2023.csv")
write_csv(sv_spin,  "data/savant_spin_2022_2023.csv")

# ---- 5. Quick checks: did everything come through? ----
cat("\nRows pulled:\n")
cat("FanGraphs pitchers:", nrow(fg_pitch), "\n")
cat("FanGraphs hitters: ", nrow(fg_bat), "\n")
cat("Savant xStats:     ", nrow(sv_xstats), "\n")
cat("Savant velocity:   ", nrow(sv_speed), "\n")
cat("Savant spin:       ", nrow(sv_spin), "\n")

table(fg_pitch$season, fg_pitch$role)   # pitcher counts by year and role

# Savant column names vary, so print them to find the exact
# names for xERA, BA, four-seam velo, and breaking ball spin
names(sv_xstats)
names(sv_speed)
names(sv_spin)
