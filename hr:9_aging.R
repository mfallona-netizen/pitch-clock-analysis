# ============================================================
# Pitch Clock Project, Step 4: HR/9 + age-adjusted clock effect
# 1) Adds HR/9 (and HR/FB if FanGraphs has it) to the pitcher stats
# 2) Regression for every stat:  change = b0 + b1*clock + b2*age
#    b1 = clock effect after holding age constant
# Uses the files Step 3 saved, plus a quick FanGraphs re-pull for Age and HR.
# ============================================================

library(baseballr)
library(dplyr)
library(readr)

years <- 2021:2023

# ---- 1. Helpers (same as Step 3) ----
find_col <- function(df, options, required = TRUE) {
  hit <- options[options %in% names(df)]
  if (length(hit) == 0) {
    if (!required) return(NA_character_)
    stop("Couldn't find any of: ", paste(options, collapse = ", "),
         "\nColumns available: ", paste(names(df), collapse = ", "))
  }
  hit[1]
}

fix_ip <- function(ip) {
  whole <- floor(ip)
  frac  <- round(ip - whole, 4)
  whole + case_when(abs(frac - 0.1) < 0.001 ~ 1/3,
                    abs(frac - 0.2) < 0.001 ~ 2/3,
                    TRUE ~ frac)
}

pull_years <- function(fun) {
  bind_rows(lapply(years, function(y) fun(y) |> mutate(season = y)))
}

# ---- 2. Load Step 3 data ----
pitchers <- read_csv("data/pitchers_2021_2023.csv", show_col_types = FALSE)
hitters  <- read_csv("data/hitters_2021_2023.csv",  show_col_types = FALSE)

# ---- 3. Re-pull FanGraphs for Age, HR, and HR/FB ----
fg_p <- pull_years(function(y)
  fg_pitcher_leaders(startseason = y, endseason = y, qual = "0"))
fg_b <- pull_years(function(y)
  fg_batter_leaders(startseason = y, endseason = y, qual = "0"))

age_p  <- find_col(fg_p, c("Age", "age"))
hrfb_p <- find_col(fg_p, c("HR_FB", "HR/FB", "HR_FB_pct"), required = FALSE)

p_extra <- fg_p |>
  transmute(mlbam_id = xMLBAMID, season,
            age   = .data[[age_p]],
            HR_9  = 9 * HR / fix_ip(IP),
            HR_FB = if (!is.na(hrfb_p)) .data[[hrfb_p]] else NA_real_)

b_extra <- fg_b |>
  transmute(mlbam_id = xMLBAMID, season,
            age = .data[[find_col(fg_b, c("Age", "age"))]])

pitchers <- pitchers |> left_join(p_extra, by = c("mlbam_id", "season"))
hitters  <- hitters  |> left_join(b_extra, by = c("mlbam_id", "season"))

if (is.na(hrfb_p)) cat("Note: HR/FB not found in FanGraphs data, using HR/9 only\n")

# ---- 4. Pairing (same as Step 3) ----
make_pairs <- function(df, y1, y2, keep) {
  a <- df |> filter(season == y1)
  b <- df |> filter(season == y2)
  inner_join(a, b, by = "mlbam_id", suffix = c("_1", "_2")) |>
    filter(keep(pick(everything())))
}

# One row per player: his change, his age in year 1, and clock (0 or 1)
change_table <- function(pairs, s, clock_flag) {
  tibble(change = pairs[[paste0(s, "_2")]] - pairs[[paste0(s, "_1")]],
         age    = pairs[["age_1"]],
         clock  = clock_flag) |>
    filter(!is.na(change), !is.na(age))
}

# ---- 5. Groups and stats ----
pitch_stats <- c("K_pct", "BB_pct", "K_BB", "FIP", "raw_FIP", "xERA",
                 "BA_against", "FB_velo", "BB_spin", "HR_9", "HR_FB")
if (all(is.na(pitchers$HR_FB))) pitch_stats <- setdiff(pitch_stats, "HR_FB")

bat_stats <- c("K_pct", "BB_pct", "wOBA", "AVG")

groups <- list(
  Starters  = list(data = pitchers, stats = pitch_stats,
                   keep = function(d) d$role_1 == "SP" & d$role_2 == "SP" &
                     d$IP_1 >= 100 & d$IP_2 >= 100),
  Relievers = list(data = pitchers, stats = pitch_stats,
                   keep = function(d) d$role_1 == "RP" & d$role_2 == "RP" &
                     d$IP_1 >= 40 & d$IP_2 >= 40),
  Hitters   = list(data = hitters, stats = bat_stats,
                   keep = function(d) d$PA_1 >= 300 & d$PA_2 >= 300)
)

# ---- 6. Run the regressions ----
results <- bind_rows(lapply(names(groups), function(g) {
  grp     <- groups[[g]]
  placebo <- make_pairs(grp$data, 2021, 2022, grp$keep)
  clock   <- make_pairs(grp$data, 2022, 2023, grp$keep)
  
  cat(g, ": avg age placebo =", round(mean(placebo$age_1, na.rm = TRUE), 1),
      "| avg age clock =", round(mean(clock$age_1, na.rm = TRUE), 1), "\n")
  
  bind_rows(lapply(grp$stats, function(s) {
    d   <- bind_rows(change_table(placebo, s, 0), change_table(clock, s, 1))
    fit <- summary(lm(change ~ clock + age, data = d))$coefficients
    tibble(
      group        = g,
      stat         = s,
      n            = nrow(d),
      raw_excess   = mean(d$change[d$clock == 1]) - mean(d$change[d$clock == 0]),
      clock_effect = fit["clock", "Estimate"],   # age-adjusted
      p_clock      = fit["clock", "Pr(>|t|)"],
      age_effect   = fit["age", "Estimate"],     # change per extra year of age
      p_age        = fit["age", "Pr(>|t|)"]
    )
  }))
})) |>
  mutate(across(c(raw_excess, clock_effect, age_effect), ~ round(.x, 3)),
         across(starts_with("p_"), ~ signif(.x, 3)))

# ---- 7. Show and save ----
print(results, n = Inf, width = Inf)
write_csv(results, "data/results_age_adjusted.csv")
