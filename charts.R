# ============================================================
# Pitch Clock Project, Step 5: Charts for the paper
# Figure 1: normal-year change vs. clock-year change (FIP, xERA)
# Figure 2: age-adjusted clock effects on BB% and HR/FB
# Reads the CSVs from Steps 3 and 4, saves two PNG images.
# ============================================================

# install.packages(c("ggplot2", "tidyr"))   # run once if needed
library(dplyr)
library(readr)
library(tidyr)
library(ggplot2)

# ---- 1. Shared look for both charts ----
paper_theme <- theme_minimal(base_size = 11, base_family = "serif") +
  theme(
    panel.grid.major.x = element_blank(),       # no vertical gridlines
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(color = "grey90", linewidth = 0.3),
    strip.text         = element_text(face = "bold", size = 11),
    legend.position    = "bottom",
    legend.title       = element_blank(),
    plot.title         = element_text(face = "bold", size = 12),
    plot.caption       = element_text(hjust = 0, color = "grey35", size = 8.5)
  )

blue   <- "#257de0"
orange <- "#f47230"

# ---- 2. Figure 1: normal year vs. clock year ----
placebo <- read_csv("data/results_placebo_vs_clock.csv", show_col_types = FALSE)

fig1_data <- placebo |>
  filter(group %in% c("Starters", "Relievers"), stat %in% c("FIP", "xERA")) |>
  select(group, stat, chg_21_22, chg_22_23) |>
  pivot_longer(c(chg_21_22, chg_22_23), names_to = "period", values_to = "change") |>
  mutate(
    period = recode(period,
                    chg_21_22 = "2021 to 2022 (normal year)",
                    chg_22_23 = "2022 to 2023 (clock year)"),
    group  = factor(group, levels = c("Starters", "Relievers"))
  )

dodge <- position_dodge(width = 0.75)

fig1 <- ggplot(fig1_data, aes(x = group, y = change, fill = period)) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.4) +
  geom_col(position = dodge, width = 0.7) +
  geom_text(aes(label = sprintf("%+.2f", change), group = period,
                vjust = ifelse(change >= 0, -0.5, 1.5)),
            position = dodge, size = 3.4, family = "serif") +
  facet_wrap(~ stat) +
  scale_fill_manual(values = c(blue, orange)) +
  scale_y_continuous(expand = expansion(mult = c(0.15, 0.15))) +
  labs(title = "Figure 1. Change in FIP and xERA, Normal Year vs. Clock Year",
       x = NULL,
       y = "Average change (runs per 9 innings)",
       caption = paste0("Note: Same-player year-over-year changes. Starters 100+ IP and relievers ",
                        "40+ IP in both seasons.\nSource: FanGraphs and Baseball Savant, author's calculations.")) +
  paper_theme

ggsave("fig1_normal_vs_clock.png", fig1, width = 6.5, height = 4.2, dpi = 300, bg = "white")

# ---- 3. Figure 2: age-adjusted clock effects on BB% and HR/FB ----
age_adj <- read_csv("data/results_age_adjusted.csv", show_col_types = FALSE)

fig2_data <- age_adj |>
  filter(stat %in% c("BB_pct", "HR_FB")) |>
  mutate(
    effect_pts = clock_effect * 100,   # 0.012 becomes 1.2 percentage points
    stars      = case_when(p_clock < 0.01 ~ "**", p_clock < 0.05 ~ "*", TRUE ~ ""),
    label      = paste0(sprintf("%+.1f", effect_pts), stars),
    stat       = recode(stat,
                        BB_pct = "Walk rate (BB%)",
                        HR_FB  = "Home runs per fly ball (HR/FB)"),
    group      = factor(group, levels = c("Starters", "Relievers", "Hitters"))
  )

fig2 <- ggplot(fig2_data, aes(x = group, y = effect_pts)) +
  geom_hline(yintercept = 0, color = "grey40", linewidth = 0.4) +
  geom_col(fill = blue, width = 0.6) +
  geom_text(aes(label = label, vjust = ifelse(effect_pts >= 0, -0.5, 1.5)),
            size = 3.4, family = "serif") +
  facet_wrap(~ stat, scales = "free_x") +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.18))) +
  labs(title = "Figure 2. Clock Effect on Walks and Home Runs, Adjusted for Age",
       x = NULL,
       y = "Clock effect (percentage points)",
       caption = paste0("Note: Clock-year change minus normal-year change, holding age constant (regression). ",
                        "** p < 0.01, * p < 0.05.\nHR/FB shown for pitchers only. ",
                        "Source: FanGraphs and Baseball Savant, author's calculations.")) +
  paper_theme

ggsave("fig2_walks_homers.png", fig2, width = 6.5, height = 4.2, dpi = 300, bg = "white")

cat("Saved fig1_normal_vs_clock.png and fig2_walks_homers.png\n")

