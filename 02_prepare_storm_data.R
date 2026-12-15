# ============================================================
# GEOG 576 - FINAL PROJECT
# NOYO RIVER WATERSHED
# PHASE 2: STORM DATA PREPARATION
# Emelyn Balbuena
# December 2026
# ============================================================

library(tidyverse)
library(lubridate)

# ============================================================
# 1. FILE PATHS
# ============================================================

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

discharge_file <- paste0(
  paste0(file.path(project_dir, "data", "inputs"), "/"),
  "Noyo_Full_Continuous_Discharge_Cleaned.csv.gz"
)

precip_file <- paste0(
  paste0(file.path(project_dir, "data", "inputs"), "/"),
  "Noyo_Precipitation_Data_CSV.csv"
)

event_file <- paste0(
  paste0(file.path(project_dir, "data", "inputs"), "/"),
  "Noyo_Full_Iterative_Event_Calculations.csv"
)

data_dir <- file.path(project_dir, "data")

dir.create(
  data_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

stopifnot(
  file.exists(discharge_file),
  file.exists(precip_file),
  file.exists(event_file)
)

# ============================================================
# 2. LOAD EXISTING DATA
# ============================================================

discharge <- read_csv(
  discharge_file,
  show_col_types = FALSE
)

precip <- read_csv(
  precip_file,
  show_col_types = FALSE
)

all_event_results <- read_csv(
  event_file,
  show_col_types = FALSE
)

# ============================================================
# 3. RETRIEVE SELECTED STORM
# ============================================================

selected_storm <- all_event_results %>%
  filter(event_id == 1226)

stopifnot(
  nrow(selected_storm) == 1,
  selected_storm$full_window_covered == TRUE,
  selected_storm$gaps_over_30_min == 0
)

storm_start <- selected_storm$start_event
storm_end <- selected_storm$end_event

analysis_start <- selected_storm$analysis_start
analysis_end <- selected_storm$analysis_end

# ============================================================
# 4. PREPARE DISCHARGE DATA
# ============================================================

storm_discharge <- discharge %>%
  select(time, discharge_cfs) %>%
  filter(
    time >= analysis_start,
    time <= analysis_end,
    !is.na(discharge_cfs),
    is.finite(discharge_cfs),
    discharge_cfs >= 0
  ) %>%
  arrange(time) %>%
  mutate(
    elapsed_hours = as.numeric(
      difftime(
        time,
        analysis_start,
        units = "hours"
      )
    ),
    gap_minutes = as.numeric(
      difftime(
        time,
        lag(time),
        units = "mins"
      )
    )
  )

# ============================================================
# 5. PREPARE PRECIPITATION DATA
# ============================================================

storm_precip <- precip %>%
  rename(
    precip_mm = `precipitation (mm)`
  ) %>%
  mutate(
    precip_in = precip_mm / 25.4
  ) %>%
  filter(
    time > analysis_start,
    time <= analysis_end
  ) %>%
  arrange(time) %>%
  mutate(
    interval_start = time - hours(1),
    elapsed_hours = as.numeric(
      difftime(
        interval_start,
        analysis_start,
        units = "hours"
      )
    ),
    within_storm = (
      time >= storm_start &
        time <= storm_end
    )
  )

# ============================================================
# 6. QUALITY CONTROL
# ============================================================

stopifnot(
  nrow(storm_discharge) > 0,
  nrow(storm_precip) > 0,
  !anyDuplicated(storm_discharge$time),
  !anyDuplicated(storm_precip$time),
  !anyNA(storm_precip$precip_in),
  all(is.finite(storm_precip$precip_in)),
  all(storm_precip$precip_in >= 0)
)

storm_precip_total <- storm_precip %>%
  filter(within_storm) %>%
  summarise(
    total = sum(precip_in)
  ) %>%
  pull(total)

# ============================================================
# 7. VERIFY AGAINST PREVIOUS ASSIGNMENT
# ============================================================

storm_verification <- tibble(
  event_id = selected_storm$event_id,
  precipitation_rank = selected_storm$rank,
  
  storm_start = storm_start,
  storm_end = storm_end,
  
  analysis_start = analysis_start,
  analysis_end = analysis_end,
  
  analysis_duration_hours = as.numeric(
    difftime(
      analysis_end,
      analysis_start,
      units = "hours"
    )
  ),
  
  discharge_observations = nrow(storm_discharge),
  
  precipitation_observations = nrow(storm_precip),
  
  largest_discharge_gap_minutes = max(
    storm_discharge$gap_minutes,
    na.rm = TRUE
  ),
  
  gaps_over_30_minutes = sum(
    storm_discharge$gap_minutes > 30,
    na.rm = TRUE
  ),
  
  calculated_precip_in = storm_precip_total,
  
  previous_precip_in = selected_storm$total_precip_in,
  
  calculated_peak_q_cfs = max(
    storm_discharge$discharge_cfs
  ),
  
  previous_peak_q_cfs = selected_storm$peak_q_cfs,
  
  previous_lag_hours = selected_storm$lag_hours,
  
  previous_runoff_percent =
    selected_storm$runoff_ratio * 100,
  
  precipitation_matches = near(
    storm_precip_total,
    selected_storm$total_precip_in,
    tol = 0.000001
  ),
  
  peak_discharge_matches = near(
    max(storm_discharge$discharge_cfs),
    selected_storm$peak_q_cfs
  )
)

print(
  storm_verification,
  width = Inf
)

stopifnot(
  storm_verification$precipitation_matches,
  storm_verification$peak_discharge_matches,
  storm_verification$gaps_over_30_minutes == 0
)

# ============================================================
# 8. SAVE PREPARED DATA
# ============================================================

write_csv(
  storm_discharge,
  file.path(
    data_dir,
    "Noyo_2010_Storm_Discharge.csv"
  )
)

write_csv(
  storm_precip,
  file.path(
    data_dir,
    "Noyo_2010_Storm_Precipitation.csv"
  )
)

write_csv(
  storm_verification,
  file.path(
    data_dir,
    "Noyo_2010_Storm_Data_Verification.csv"
  )
)

# ============================================================
# 9. COMPLETION MESSAGE
# ============================================================

cat("\n")
cat("========================================\n")
cat("STORM DATA PREPARATION COMPLETE\n")
cat("Selected event ID: 1226\n")
cat("Discharge observations:",
    nrow(storm_discharge), "\n")
cat("Precipitation observations:",
    nrow(storm_precip), "\n")
cat("Output folder:", data_dir, "\n")
cat("Previous assignment files remain unchanged.\n")
cat("========================================\n")

# ============================================================
# END OF SCRIPT
# ============================================================
