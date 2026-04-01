# ==========================================================
# AWD Pipe Water-Level Analysis
# Cleaned workflow: load -> reshape -> diagnose -> merge rain
# -> grouping -> imputation -> comparison-ready dataset
# ==========================================================

# -----------------------------
# 1. Load Required Libraries
# -----------------------------
# Run install.packages("janitor"), install.packages("patchwork"),
# install.packages("zoo") only once if needed, not every script run.

library(tidyverse)
library(readr)
library(readxl)
library(janitor)
library(ggplot2)
library(patchwork)
library(zoo)

# -----------------------------
# 2. Set Working Directory
# -----------------------------
setwd("C:/Users/Triska.Wardana/Downloads/capstone EDS-20260123T055001Z-1-001/capstone EDS")
getwd()

# -----------------------------
# 3. Load and Clean Water Data
# -----------------------------
df_raw <- read_csv("cobacoba1.csv")

df <- df_raw %>%
  clean_names()

glimpse(df)
names(df)

# -----------------------------
# 4. Reshape Wide -> Long
# -----------------------------
# Assumes columns like das_1, das_2, ..., das_75
water_long <- df %>%
  mutate(across(matches("^das_\\d+$"), as.character)) %>%
  pivot_longer(
    cols = matches("^das_\\d+$"),
    names_to = "das",
    values_to = "water_cm"
  ) %>%
  mutate(
    das = as.integer(str_remove(das, "das_")),
    water_cm = suppressWarnings(as.numeric(water_cm))
  ) %>%
  arrange(pipe_no, das)

glimpse(water_long)
head(water_long)

# -----------------------------
# 5. Missing Data Check
# -----------------------------
missing_summary <- water_long %>%
  summarise(
    total_obs = n(),
    missing_obs = sum(is.na(water_cm)),
    missing_pct = mean(is.na(water_cm))
  )

print(missing_summary)

pipe_na_summary <- water_long %>%
  group_by(pipe_no) %>%
  summarise(
    missing_count = sum(is.na(water_cm)),
    total_obs = n(),
    missing_pct = mean(is.na(water_cm)),
    .groups = "drop"
  ) %>%
  arrange(desc(missing_pct))

print(pipe_na_summary)

pipes_complete <- pipe_na_summary %>%
  filter(missing_count == 0)

print(pipes_complete)

missing_by_das <- water_long %>%
  group_by(das) %>%
  summarise(
    missing_pct = mean(is.na(water_cm)),
    .groups = "drop"
  )

print(missing_by_das)

missing_prev <- water_long %>%
  group_by(pipe_no) %>%
  arrange(das, .by_group = TRUE) %>%
  mutate(
    prev_value = lag(water_cm),
    missing_flag = as.numeric(is.na(water_cm))
  ) %>%
  summarise(
    cor_missing_prev = cor(missing_flag, prev_value, use = "complete.obs"),
    .groups = "drop"
  )

# -----------------------------
# 6. Missingness Visuals
# -----------------------------
p1 <- ggplot(pipe_na_summary,
             aes(x = reorder(pipe_no, missing_pct), y = missing_pct)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Missing by Pipe",
    x = "Pipe",
    y = "Proportion Missing"
  ) +
  theme_minimal()

p2 <- ggplot(missing_by_das,
             aes(x = das, y = missing_pct)) +
  geom_line() +
  labs(
    title = "Missing by DAS",
    x = "DAS",
    y = "Proportion Missing"
  ) +
  theme_minimal()

p3 <- ggplot(missing_prev,
             aes(x = reorder(pipe_no, cor_missing_prev), y = cor_missing_prev)) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Missingness vs Previous Value",
    x = "Pipe",
    y = "Correlation"
  ) +
  theme_minimal()

p1
p2
p3

# -----------------------------
# 7. AWD Threshold Indicator
# -----------------------------
water_long <- water_long %>%
  mutate(
    awd_trigger = water_cm <= -15
  )

awd_summary <- water_long %>%
  group_by(pipe_no) %>%
  summarise(
    trigger_days = sum(awd_trigger, na.rm = TRUE),
    .groups = "drop"
  )

print(awd_summary)

# -----------------------------
# 8. Quick Water-Level Visualization
# -----------------------------
ggplot(water_long, aes(x = das, y = water_cm, group = pipe_no)) +
  geom_line(alpha = 0.2) +
  geom_hline(yintercept = -15, linetype = "dashed") +
  labs(
    title = "Water Levels Across Pipes (AWD Threshold Shown)",
    x = "Days After Sowing (DAS)",
    y = "Water Level (cm)"
  ) +
  theme_minimal()

# -----------------------------
# 9. Load Rainfall Data
# -----------------------------
rain_DAS <- read_csv("daily_rainfall_summary_DAS.csv") %>%
  clean_names() %>%
  rename(das = das)

glimpse(rain_DAS)

# -----------------------------
# 10. Merge Water + Rainfall
# -----------------------------
water_rain <- water_long %>%
  left_join(rain_DAS, by = "das")

glimpse(water_rain)

# -----------------------------
# 11. Small Rainfall Diagnostic: One Pipe
# -----------------------------
pipe1 <- water_rain %>%
  filter(pipe_no == 1) %>%
  arrange(das)

p_pipe1 <- ggplot(pipe1,
                  aes(x = daily_total_mm, y = water_cm)) +
  geom_point() +
  geom_smooth(method = "lm") +
  theme_minimal() +
  labs(
    title = "Pipe 1: Rainfall vs Water Level",
    x = "Daily Total Rainfall (mm)",
    y = "Water Level (cm)"
  )

# Save if needed:
# ggsave("pipe1_rain_vs_water.png", plot = p_pipe1, width = 8, height = 5, dpi = 300)

p_pipe1

# -----------------------------
# 12. Lag Check: Pipe 1
# -----------------------------
pipe1_lag <- pipe1 %>%
  mutate(
    rain_lag1 = lag(daily_total_mm, 1),
    rain_lag2 = lag(daily_total_mm, 2),
    rain_lag3 = lag(daily_total_mm, 3)
  )

cor(pipe1_lag$water_cm, pipe1_lag$daily_total_mm, use = "complete.obs")
cor(pipe1_lag$water_cm, pipe1_lag$rain_lag1, use = "complete.obs")
cor(pipe1_lag$water_cm, pipe1_lag$rain_lag2, use = "complete.obs")
cor(pipe1_lag$water_cm, pipe1_lag$rain_lag3, use = "complete.obs")

# -----------------------------
# 13. Soil-Test Pipes: Rainfall Correlation
# -----------------------------
test_pipes_soil <- c(5, 16, 42, 71, 110)

pipe_cor_soil <- water_rain %>%
  filter(pipe_no %in% test_pipes_soil) %>%
  group_by(pipe_no) %>%
  summarise(
    cor_rain = cor(water_cm, daily_total_mm, use = "complete.obs"),
    .groups = "drop"
  )

print(pipe_cor_soil)

# Optional soil table if you want later regression:
soil_data <- tibble(
  pipe_no = c(5, 16, 42, 71, 110),
  sand = c(0.19, 0.13, 0.33, 0.49, 0.21),
  silt = c(0.49, 0.43, 0.35, 0.34, 0.48),
  clay = c(0.31, 0.43, 0.32, 0.18, 0.31)
)

pipe_soil_cor <- pipe_cor_soil %>%
  left_join(soil_data, by = "pipe_no")

print(pipe_soil_cor)

# With only 5 points, this is exploratory only:
soil_model <- lm(cor_rain ~ clay + sand + silt, data = pipe_soil_cor)
summary(soil_model)

# -----------------------------
# 14. Assign Pipe Groups
# -----------------------------
water_rain <- water_rain %>%
  mutate(
    group = case_when(
      pipe_no <= 35  ~ 1,
      pipe_no <= 65  ~ 2,
      pipe_no <= 85  ~ 3,
      pipe_no <= 97  ~ 4,
      pipe_no <= 120 ~ 5,
      pipe_no <= 130 ~ 6
    )
  )

table(water_rain$group)

# -----------------------------
# 15. Missingness by Group
# -----------------------------
group_missing_summary <- water_rain %>%
  group_by(group) %>%
  summarise(
    missing = sum(is.na(water_cm)),
    total = n(),
    pct_missing = missing / total,
    .groups = "drop"
  )

print(group_missing_summary)

group_missing <- water_rain %>%
  group_by(group, das) %>%
  summarise(
    missing_pct = mean(is.na(water_cm)),
    .groups = "drop"
  )

p_group_missing <- ggplot(group_missing,
                          aes(x = das, y = factor(group), fill = missing_pct)) +
  geom_tile() +
  theme_minimal() +
  labs(
    title = "Missingness by Group and DAS",
    x = "DAS",
    y = "Group",
    fill = "Missing %"
  )

p_group_missing

# -----------------------------
# 16. Hybrid Imputation
# Step 1: Temporal interpolation within pipe
# -----------------------------
water_rain <- water_rain %>%
  group_by(pipe_no) %>%
  arrange(das) %>%
  mutate(
    water_temporal = zoo::na.approx(water_cm, na.rm = FALSE)
  ) %>%
  ungroup()

# -----------------------------
# 17. Hybrid Imputation
# Step 2: Spatial interpolation within group and DAS
# -----------------------------
water_rain <- water_rain %>%
  group_by(group, das) %>%
  mutate(
    water_spatial = ifelse(
      is.na(water_temporal),
      mean(water_temporal, na.rm = TRUE),
      water_temporal
    )
  ) %>%
  ungroup()

sum(is.na(water_rain$water_spatial))

# -----------------------------
# 18. Hybrid Imputation
# Step 3: Final fallback = field mean by DAS
# -----------------------------
water_rain <- water_rain %>%
  group_by(das) %>%
  mutate(
    water_final = ifelse(
      is.na(water_spatial),
      mean(water_spatial, na.rm = TRUE),
      water_spatial
    )
  ) %>%
  ungroup()

sum(is.na(water_rain$water_final))

# -----------------------------
# 19. Optional: Comparison Summary
# -----------------------------
compare_missing <- water_rain %>%
  summarise(
    original_na = sum(is.na(water_cm)),
    final_na = sum(is.na(water_final)),
    total_obs = n(),
    original_na_pct = original_na / total_obs,
    final_na_pct = final_na / total_obs
  )

print(compare_missing)

compare_stats <- tibble(
  dataset = c("Before imputation", "After imputation"),
  mean = c(
    mean(water_rain$water_cm, na.rm = TRUE),
    mean(water_rain$water_final, na.rm = TRUE)
  ),
  sd = c(
    sd(water_rain$water_cm, na.rm = TRUE),
    sd(water_rain$water_final, na.rm = TRUE)
  ),
  min = c(
    min(water_rain$water_cm, na.rm = TRUE),
    min(water_rain$water_final, na.rm = TRUE)
  ),
  max = c(
    max(water_rain$water_cm, na.rm = TRUE),
    max(water_rain$water_final, na.rm = TRUE)
  )
)

print(compare_stats)


# ==========================================================
# 20. Visual Comparison: Before vs After Imputation
# Assumes:
# - original column = water_cm
# - final imputed column = water_final
# - variables available: pipe_no, das, group
# ==========================================================

# -----------------------------
# A. Select pipes to inspect
# -----------------------------
pipes_to_check <- c(5, 19, 42, 71, 110)

# -----------------------------
# B. Overlay plot:
# black points = observed data
# red line = final imputed series
# -----------------------------
plot_overlay <- water_rain %>%
  filter(pipe_no %in% pipes_to_check)

p_overlay <- ggplot(plot_overlay, aes(x = das)) +
  geom_point(aes(y = water_cm), color = "black", size = 1.2, alpha = 0.7) +
  geom_line(aes(y = water_final), color = "red", linewidth = 0.8) +
  facet_wrap(~pipe_no, scales = "free_y") +
  theme_minimal() +
  labs(
    title = "Original Observations (black) vs Final Imputed Series (red)",
    x = "DAS",
    y = "Water Level (cm)"
  )

p_overlay
ggsave("overlay_before_after_imputation.png", plot = p_overlay, width = 12, height = 8, dpi = 300)

# -----------------------------
# C. Before vs after as two lines
# -----------------------------
plot_lines <- water_rain %>%
  filter(pipe_no %in% pipes_to_check) %>%
  select(pipe_no, das, water_cm, water_final) %>%
  pivot_longer(
    cols = c(water_cm, water_final),
    names_to = "dataset",
    values_to = "water_value"
  ) %>%
  mutate(
    dataset = recode(
      dataset,
      water_cm = "Before imputation",
      water_final = "After imputation"
    )
  )

p_lines <- ggplot(plot_lines, aes(x = das, y = water_value, color = dataset)) +
  geom_line(linewidth = 0.8) +
  facet_wrap(~pipe_no, scales = "free_y") +
  theme_minimal() +
  labs(
    title = "Before vs After Imputation by Pipe",
    x = "DAS",
    y = "Water Level (cm)",
    color = "Dataset"
  )

p_lines
ggsave("lines_before_after_imputation.png", plot = p_lines, width = 12, height = 8, dpi = 300)

# -----------------------------
# D. Heatmap before imputation
# -----------------------------
p_heat_before <- ggplot(water_rain, aes(x = das, y = factor(pipe_no), fill = water_cm)) +
  geom_tile() +
  theme_minimal() +
  labs(
    title = "Before Imputation: Water Level Heatmap",
    x = "DAS",
    y = "Pipe No",
    fill = "Water (cm)"
  )

p_heat_before
ggsave("heatmap_before_imputation.png", plot = p_heat_before, width = 12, height = 10, dpi = 300)

# -----------------------------
# E. Heatmap after imputation
# -----------------------------
p_heat_after <- ggplot(water_rain, aes(x = das, y = factor(pipe_no), fill = water_final)) +
  geom_tile() +
  theme_minimal() +
  labs(
    title = "After Imputation: Water Level Heatmap",
    x = "DAS",
    y = "Pipe No",
    fill = "Water (cm)"
  )

p_heat_after
ggsave("heatmap_after_imputation.png", plot = p_heat_after, width = 12, height = 10, dpi = 300)

# -----------------------------
# F. Missingness before vs after
# -----------------------------
missing_compare <- water_rain %>%
  mutate(
    missing_before = is.na(water_cm),
    missing_after = is.na(water_final)
  ) %>%
  select(pipe_no, das, missing_before, missing_after) %>%
  pivot_longer(
    cols = c(missing_before, missing_after),
    names_to = "dataset",
    values_to = "missing_flag"
  ) %>%
  mutate(
    dataset = recode(
      dataset,
      missing_before = "Before imputation",
      missing_after = "After imputation"
    )
  )

p_missing <- ggplot(missing_compare, aes(x = das, y = factor(pipe_no), fill = missing_flag)) +
  geom_tile() +
  facet_wrap(~dataset) +
  theme_minimal() +
  labs(
    title = "Missingness Before vs After Imputation",
    x = "DAS",
    y = "Pipe No",
    fill = "Missing"
  )

p_missing
ggsave("missingness_before_after_imputation.png", plot = p_missing, width = 14, height = 10, dpi = 300)

# -----------------------------
# G. Distribution before vs after
# -----------------------------
dist_compare <- water_rain %>%
  select(water_cm, water_final) %>%
  pivot_longer(
    cols = everything(),
    names_to = "dataset",
    values_to = "water_value"
  ) %>%
  mutate(
    dataset = recode(
      dataset,
      water_cm = "Before imputation",
      water_final = "After imputation"
    )
  )

p_dist <- ggplot(dist_compare, aes(x = water_value, fill = dataset)) +
  geom_histogram(alpha = 0.5, position = "identity", bins = 30) +
  theme_minimal() +
  labs(
    title = "Distribution Before vs After Imputation",
    x = "Water Level (cm)",
    y = "Count",
    fill = "Dataset"
  )

p_dist
ggsave("distribution_before_after_imputation.png", plot = p_dist, width = 10, height = 6, dpi = 300)

write_csv(water_rain, "water_dataset_imputed.csv")


water_irrigation <- water_rain %>%
  arrange(pipe_no, das) %>%
  group_by(pipe_no) %>%
  mutate(
    water_diff = water_final - lag(water_final)
  ) %>%
  ungroup()

water_irrigation <- water_irrigation %>%
  mutate(
    irrigation_event = water_diff >= 7
  )

irrigation_days <- water_irrigation %>%
  filter(irrigation_event) %>%
  select(pipe_no, das, water_final, water_diff)

print(irrigation_days)

irrigation_summary <- water_irrigation %>%
  group_by(pipe_no) %>%
  summarise(
    irrigation_events = sum(irrigation_event, na.rm = TRUE)
  )

print(irrigation_summary)


pipe_check <- water_irrigation %>%
  filter(pipe_no == 19)

ggplot(pipe_check, aes(x = das, y = water_final)) +
  geom_line() +
  geom_point(
    data = pipe_check %>% filter(irrigation_event),
    aes(x = das, y = water_final),
    color = "red",
    size = 2
  ) +
  theme_minimal() +
  labs(
    title = "Detected Irrigation Events",
    x = "DAS",
    y = "Water Level (cm)"
  )

water_irrigation <- water_irrigation %>%
  mutate(
    irrigation_event =
      water_diff >= 5 &
      lag(water_diff, default = 0) < 5
  )

water_irrigation <- water_irrigation %>%
  mutate(
    drying = water_diff < 0
  )

    
  # ==========================================================
# Detect AWD-like cycles using drying + strong irrigation jump
# ==========================================================

water_irrigation <- water_rain %>%
  arrange(pipe_no, das) %>%
  group_by(pipe_no) %>%
  mutate(
    water_diff = water_final - lag(water_final),

    # drying day = water level decreased from previous day
    drying_day = water_diff < 0,

    # irrigation = strong upward jump
    irrigation_event = water_diff >= 5,

    # keep only the first day of a jump sequence
    irrigation_event = irrigation_event &
      lag(irrigation_event, default = FALSE) == FALSE,

    # AWD-like achievement:
    # irrigation happened and at least 2 previous days were drying
    awd_achieved = irrigation_event &
      lag(drying_day, 3, default = FALSE) &
      lag(drying_day, 5, default = FALSE) &
      lag(drying_day, 10, default = FALSE)
  ) %>%
  ungroup()

awd_summary_pipe <- water_irrigation %>%
  group_by(pipe_no, group) %>%
  summarise(
    awd_count = sum(awd_achieved, na.rm = TRUE),
    irrigation_events = sum(irrigation_event, na.rm = TRUE),
    .groups = "drop"
  )


print(awd_summary_pipe)


awd_summary_group <- water_irrigation %>%
  group_by(group) %>%
  summarise(
    awd_count = sum(awd_achieved, na.rm = TRUE),
    irrigation_events = sum(irrigation_event, na.rm = TRUE),
    n_pipes = n_distinct(pipe_no),
    awd_mean_per_pipe = awd_count / n_pipes,
    .groups = "drop"
  )

print(awd_summary_group)


awd_summary_total <- water_irrigation %>%
  summarise(
    awd_count_total = sum(awd_achieved, na.rm = TRUE),
    irrigation_events_total = sum(irrigation_event, na.rm = TRUE),
    total_pipes = n_distinct(pipe_no),
    awd_mean_per_pipe = awd_count_total / total_pipes
  )

print(awd_summary_total)


p_awd_group <- ggplot(awd_summary_group, aes(x = factor(group), y = awd_count)) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Number of AWD-like Cycles by Group",
    x = "Group",
    y = "AWD Count"
  )

p_awd_group

awd_per_pipe <- water_irrigation %>%
  group_by(pipe_no, group) %>%
  summarise(
    awd_times = sum(awd_achieved, na.rm = TRUE),
    .groups = "drop"
  )
print(awd_per_pipe)

awd_distribution_total <- awd_per_pipe %>%
  group_by(awd_times) %>%
  summarise(
    n_pipes = n(),
    .groups = "drop"
  ) %>%
  arrange(awd_times)


print(awd_distribution_total)


# ==========================================================
# 21. Irrigation events, dryness class, AWD count, flood status
# Uses:
# - water_final
# - group
# ==========================================================

water_irrigation <- water_rain %>%
  arrange(pipe_no, das) %>%
  group_by(pipe_no) %>%
  mutate(
    # day-to-day change
    water_diff = water_final - lag(water_final),

    # strong upward jump = irrigation candidate
    irrigation_event_raw = water_diff >= 5,

    # count only the first day of a jump sequence
    irrigation_event = irrigation_event_raw &
      !lag(irrigation_event_raw, default = FALSE),

    # previous 3 days
    water_lag1 = lag(water_final, 1),
    water_lag2 = lag(water_final, 2),
    water_lag3 = lag(water_final, 3),

    # dryness before irrigation
    pre3_min = pmin(water_lag1, water_lag2, water_lag3, na.rm = TRUE),

    dryness_class = case_when(
      irrigation_event & pre3_min <= -15 ~ "extreme dry",
      irrigation_event & pre3_min > -15 & pre3_min <= -5 ~ "somewhat dry",
      irrigation_event & pre3_min > -5 ~ "wet",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup()

# -----------------------------
# A. All detected irrigation events
# -----------------------------
irrigation_events_classified <- water_irrigation %>%
  filter(irrigation_event) %>%
  select(pipe_no, group, das, water_final, water_diff, pre3_min, dryness_class)

print(irrigation_events_classified)

# -----------------------------
# B. Count irrigation events per pipe by dryness class
# -----------------------------
pipe_dryness_counts <- irrigation_events_classified %>%
  group_by(pipe_no, group, dryness_class) %>%
  summarise(
    n_events = n(),
    .groups = "drop"
  ) %>%
  pivot_wider(
    names_from = dryness_class,
    values_from = n_events,
    values_fill = 0
  )

print(pipe_dryness_counts)

# -----------------------------
# C. Label pipe flooding status
# Rule:
# if wet > (somewhat dry + extreme dry)
# then continuous flooded
# -----------------------------
pipe_flood_status <- pipe_dryness_counts %>%
  mutate(
    dry_total = `somewhat dry` + `extreme dry`,
    total_events = wet + dry_total,
    flood_status = case_when(
      total_events == 0 ~ "no irrigation events detected",
      wet > dry_total ~ "continuous flooded",
      TRUE ~ "AWD-like / intermittent drying"
    )
  )

print(pipe_flood_status)

# -----------------------------
# D. How many pipes achieved AWD how many times
# AWD here = somewhat dry + extreme dry events
# -----------------------------
awd_per_pipe <- pipe_flood_status %>%
  mutate(
    awd_times = dry_total
  ) %>%
  select(pipe_no, group, wet, `somewhat dry`, `extreme dry`, awd_times, flood_status)

print(awd_per_pipe)

# Total distribution:
# how many pipes had AWD 0 times, 1 time, 2 times, etc.
awd_distribution_total <- awd_per_pipe %>%
  group_by(awd_times) %>%
  summarise(
    n_pipes = n(),
    .groups = "drop"
  ) %>%
  arrange(awd_times)

print(awd_distribution_total)

# By group:
awd_distribution_group <- awd_per_pipe %>%
  group_by(group, awd_times) %>%
  summarise(
    n_pipes = n(),
    .groups = "drop"
  ) %>%
  arrange(group, awd_times)

print(awd_distribution_group)

# -----------------------------
# E. Summary of pipe status overall and by group
# -----------------------------
flood_status_summary <- awd_per_pipe %>%
  count(flood_status)

print(flood_status_summary)

flood_status_by_group <- awd_per_pipe %>%
  group_by(group, flood_status) %>%
  summarise(
    n_pipes = n(),
    .groups = "drop"
  )

print(flood_status_by_group)

# -----------------------------
# F. Group-level AWD totals
# -----------------------------
awd_summary_group <- awd_per_pipe %>%
  group_by(group) %>%
  summarise(
    n_pipes = n(),
    total_awd_times = sum(awd_times, na.rm = TRUE),
    mean_awd_times_per_pipe = mean(awd_times, na.rm = TRUE),
    pipes_continuous_flooded = sum(flood_status == "continuous flooded"),
    .groups = "drop"
  )

print(awd_summary_group)

# -----------------------------
# G. Overall AWD totals
# -----------------------------
awd_summary_total <- awd_per_pipe %>%
  summarise(
    total_pipes = n(),
    total_awd_times = sum(awd_times, na.rm = TRUE),
    mean_awd_times_per_pipe = mean(awd_times, na.rm = TRUE),
    pipes_continuous_flooded = sum(flood_status == "continuous flooded"),
    pipes_awd_like = sum(flood_status == "AWD-like / intermittent drying")
  )

print(awd_summary_total)

# -----------------------------
# H. Optional plots
# -----------------------------
ggplot(awd_distribution_total, aes(x = factor(awd_times), y = n_pipes)) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "How Many Pipes Achieved AWD How Many Times",
    x = "AWD Times per Pipe",
    y = "Number of Pipes"
  )

ggplot(flood_status_by_group, aes(x = factor(group), y = n_pipes, fill = flood_status)) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Pipe Status by Group",
    x = "Group",
    y = "Number of Pipes",
    fill = "Status"
  )


awd_per_pipe %>%
  count(flood_status)

awd_events <- water_irrigation %>%
  filter(irrigation_event & dryness_class != "wet") %>%
  group_by(pipe_no, group) %>%
  summarise(
    awd_times = n(),
    .groups = "drop"
  )

water_irrigation <- water_irrigation %>%
  mutate(
    wet_day = water_final > 0 
  )

  wet_streak <- water_irrigation %>%
  group_by(pipe_no) %>%
  mutate(
    wet_block = cumsum(!wet_day)
  ) %>%
  group_by(pipe_no, wet_block) %>%
  summarise(
    wet_streak = sum(wet_day),
    .groups = "drop"
  ) %>%
  group_by(pipe_no) %>%
  summarise(
    max_wet_streak = max(wet_streak),
    .groups = "drop"
  )


wet_streak <- water_irrigation %>%
  group_by(pipe_no) %>%
  mutate(
    wet_block = cumsum(!wet_day)
  ) %>%
  group_by(pipe_no, wet_block) %>%
  summarise(
    wet_streak = sum(wet_day),
    .groups = "drop"
  ) %>%
  group_by(pipe_no) %>%
  summarise(
    max_wet_streak = max(wet_streak),
    .groups = "drop"
  )

  pipe_classification <- water_rain %>%
  distinct(pipe_no, group) %>%
  left_join(awd_events, by = c("pipe_no", "group")) %>%
  left_join(wet_streak, by = "pipe_no") %>%
  mutate(
    awd_times = replace_na(awd_times, 0),
    max_wet_streak = replace_na(max_wet_streak, 0)
  )

  pipe_classification <- pipe_classification %>%
  mutate(
    irrigation_class = case_when(
      max_wet_streak >= 10 ~ "continuous flooded",
      awd_times >= 3 ~ "extreme AWD",
      awd_times >= 1 & awd_times <= 2 ~ "moderate AWD",
      TRUE ~ "no AWD detected"
    )
  )

print(pipe_classification)


pipe_classification <- pipe_classification %>%
  mutate(
    irrigation_class = case_when(
      max_wet_streak >= 20~ "continuous flooded",
      awd_times >= 3 ~ "extreme AWD",
      awd_times >= 1 & awd_times <= 2 ~ "moderate AWD",
      TRUE ~ "no AWD detected"
    )
  )

print(pipe_classification)


pipe_class_summary <- pipe_classification %>%
  count(irrigation_class)

print(pipe_class_summary)


pipe_class_summary <- pipe_classification %>%
  count(irrigation_class) %>%
  mutate(
    percent = n / sum(n) * 100
  )

ggplot(pipe_class_summary,
       aes(x = irrigation_class, y = n, fill = irrigation_class)) +
  geom_col() +
  geom_text(aes(label = paste0(round(percent,1), "%")),
            vjust = -0.5) +
  theme_minimal() +
  labs(
    title = "Distribution of Irrigation Classes",
    x = "Irrigation Class",
    y = "Number of Pipes"
  ) +
  theme(legend.position = "none")

  print(pipe_class_summary)

flood_status_by_group <- flood_status_by_group %>%
  group_by(group) %>%
  mutate(
    percent = n_pipes / sum(n_pipes) * 100
  )
  ggplot(flood_status_by_group,
       aes(x = factor(group), y = percent, fill = flood_status)) +
  geom_col() +
  geom_text(aes(label = paste0(round(percent,1), "%")),
            position = position_stack(vjust = 0.5),
            color = "white",
            size = 4) +
  theme_minimal() +
  labs(
    title = "Pipe Status by Group",
    x = "Group",
    y = "Percentage of Pipes",
    fill = "Status"
  )
  windows()
