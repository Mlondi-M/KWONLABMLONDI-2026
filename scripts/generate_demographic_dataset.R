# --- Generate Cleaned Demographic Dataset ---
# This script reads the raw Group B menstruation data,
# enriches participant metadata with sample information,
# and saves a clean, analysis-ready demographic CSV.

library(tidyverse)
library(here)

# ---- 1. Read the data ----
metadata <- read_csv(
  here("data/group_b_menstruation/01_participant_metadata_period.csv"),
  col_types = cols(sex = col_character())
)

sample_ids <- read_csv(
  here("data/group_b_menstruation/00_sample_ids_period.csv"),
  col_types = cols(
    pid = col_character(),
    time_point = col_character(),
    arm = col_character(),
    sample_id = col_character()
  )
)

# ---- 2. Derive sample-level summary per participant ----
sample_summary <- sample_ids |>
  group_by(pid) |>
  summarise(
    n_samples = n(),
    time_points = str_c(sort(unique(time_point)), collapse = ", "),
    has_onset = "onset" %in% time_point,
    has_end_bleeding = "end_bleeding" %in% time_point,
    has_week_prior = "week_prior" %in% time_point,
    has_week_post = "week_post" %in% time_point,
    .groups = "drop"
  )

# ---- 3. Join with participant metadata ----
demographic <- metadata |>
  left_join(sample_summary, by = "pid") |>
  # Rename arm to birth_control for clarity
  rename(birth_control = arm) |>
  # Reorder columns so ID comes first, then demographics, then derived info
  select(
    pid,
    age,
    birth_control,
    pcos_status,
    period_product,
    sex,
    n_samples,
    time_points,
    has_onset,
    has_end_bleeding,
    has_week_prior,
    has_week_post
  ) |>
  # Sort by participant ID
  arrange(pid)

# ---- 4. Save cleaned dataset ----
write_csv(demographic, here("data/group_b_menstruation/demographic_cleaned.csv"))

# ---- 5. Print a quick summary ----
cat("\n=== Cleaned Demographic Dataset ===\n")
cat("Rows (participants):", nrow(demographic), "\n")
cat("Columns:", ncol(demographic), "\n")
cat("Columns:", str_c(names(demographic), collapse = ", "), "\n\n")

cat("--- Age range ---\n")
demographic |>
  summarise(
    min_age = min(age),
    max_age = max(age),
    mean_age = mean(age),
    sd_age = sd(age)
  ) |>
  print()

cat("\n--- Birth control breakdown ---\n")
demographic |>
  count(birth_control) |>
  mutate(pct = 100 * n / sum(n)) |>
  print()

cat("\n--- PCOS status breakdown ---\n")
demographic |>
  count(pcos_status) |>
  mutate(pct = 100 * n / sum(n)) |>
  print()

cat("\n--- Period product breakdown ---\n")
demographic |>
  count(period_product) |>
  mutate(pct = 100 * n / sum(n)) |>
  print()

cat("\nDone! Saved to: data/group_b_menstruation/demographic_cleaned.csv\n")