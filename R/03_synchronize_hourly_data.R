# ============================================================
# GEOG 576 - FINAL PROJECT
# NOYO RIVER WATERSHED
# PHASE 2B: HOURLY DATA SYNCHRONIZATION
# Emelyn Balbuena
# December 2026
# ============================================================

library(tidyverse)
library(lubridate)

# ============================================================
# 1. PROJECT FILE PATHS
# ============================================================

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

data_dir <- file.path(project_dir, "data")
output_dir <- file.path(project_dir, "outputs")

discharge_file <- file.path(
  data_dir,
  "Noyo_2010_Storm_Discharge.csv"
)

precip_file <- file.path(
  data_dir,
  "Noyo_2010_Storm_Precipitation.csv"
)

storm_file <- file.path(
  data_dir,
  "Selected_Storm.rds"
)

stopifnot(
  file.exists(discharge_file),
  file.exists(precip_file),
  file.exists(storm_file)
)

# ============================================================
# 2. LOAD PREPARED STORM DATA
# ============================================================

storm_discharge <- read_csv(
  discharge_file,
  show_col_types = FALSE
)

storm_precip <- read_csv(
  precip_file,
  show_col_types = FALSE
)

selected_storm <- readRDS(storm_file)

stopifnot(
  selected_storm$event_id == 1226,
  nrow(storm_discharge) == 1189,
  nrow(storm_precip) == 297
)

# ============================================================
# 3. DEFINE ANALYSIS WINDOW
# ============================================================

analysis_start <- selected_storm$analysis_start
analysis_end <- selected_storm$analysis_end

storm_start <- selected_storm$start_event
storm_end <- selected_storm$end_event

stopifnot(
  analysis_start == floor_date(
    analysis_start, "hour"
  ),
  analysis_end == floor_date(
    analysis_end, "hour"
  )
)

# ============================================================
# 4. AGGREGATE DISCHARGE TO HOURLY MEANS
# ============================================================

# Each hourly interval includes its starting timestamp
# and excludes its ending timestamp.
#
# The final endpoint is retained in the original dataset
# but excluded from hourly aggregation to avoid creating
# an additional incomplete hourly interval.

hourly_discharge <- storm_discharge %>%
  filter(
    time >= analysis_start,
    time < analysis_end
  ) %>%
  mutate(
    hour_start = floor_date(time, "hour")
  ) %>%
  group_by(hour_start) %>%
  summarise(
    
    discharge_cfs = mean(discharge_cfs),
    
    discharge_observations = n(),
    
    .groups = "drop"
    
  ) %>%
  mutate(
    
    discharge_m3s =
      discharge_cfs * 0.028316846592
    
  ) %>%
  rename(
    time = hour_start
  ) %>%
  arrange(time)

# ============================================================
# 5. PREPARE HOURLY PRECIPITATION
# ============================================================

# Open-Meteo hourly precipitation represents rainfall
# accumulated during the preceding hourly interval.
#
# Use the interval starting timestamp to align rainfall
# with discharge from the same hour.

hourly_precip <- storm_precip %>%
  transmute(
    
    time = interval_start,
    
    precip_mm = precip_mm,
    
    precip_in = precip_in,
    
    within_storm = within_storm
    
  ) %>%
  arrange(time)

# ============================================================
# 6. CREATE COMPLETE HOURLY TIMELINE
# ============================================================

hourly_timeline <- tibble(
  
  time = seq(
    
    from = analysis_start,
    
    to = analysis_end - hours(1),
    
    by = "hour"
    
  )
  
)

# ============================================================
# 7. SYNCHRONIZE PRECIPITATION AND DISCHARGE
# ============================================================

hourly_event <- hourly_timeline %>%
  
  left_join(
    hourly_precip,
    by = "time"
  ) %>%
  
  left_join(
    hourly_discharge,
    by = "time"
  ) %>%
  
  mutate(
    
    interval_end = time + hours(1),
    
    elapsed_hours = as.numeric(
      difftime(
        time,
        analysis_start,
        units = "hours"
      )
    ),
    
    event_id = selected_storm$event_id
    
  ) %>%
  
  select(
    
    event_id,
    
    time,
    
    interval_end,
    
    elapsed_hours,
    
    precip_mm,
    
    precip_in,
    
    discharge_cfs,
    
    discharge_m3s,
    
    discharge_observations,
    
    within_storm
    
  )

# ============================================================
# 8. QUALITY CONTROL
# ============================================================

stopifnot(
  
  nrow(hourly_event) == 297,
  
  !anyDuplicated(hourly_event$time),
  
  !anyNA(hourly_event$precip_mm),
  
  !anyNA(hourly_event$discharge_m3s),
  
  !anyNA(hourly_event$within_storm),
  
  all(is.finite(hourly_event$precip_mm)),
  
  all(is.finite(hourly_event$discharge_m3s)),
  
  all(hourly_event$precip_mm >= 0),
  
  all(hourly_event$discharge_m3s >= 0),
  
  all(
    hourly_event$discharge_observations == 4
  ),
  
  all(
    as.numeric(
      diff(hourly_event$time),
      units = "hours"
    ) == 1
  )
  
)

# ============================================================
# 9. VERIFY PRECIPITATION TOTALS
# ============================================================

event_precip_mm <- hourly_event %>%
  filter(within_storm) %>%
  summarise(
    total = sum(precip_mm)
  ) %>%
  pull(total)

event_precip_in <- event_precip_mm / 25.4

previous_precip_in <-
  selected_storm$total_precip_in

precipitation_matches <- near(
  
  event_precip_in,
  
  previous_precip_in,
  
  tol = 0.000001
  
)

stopifnot(precipitation_matches)

# ============================================================
# 10. CALCULATE HOURLY DATA SUMMARY
# ============================================================

hourly_verification <- tibble(
  
  event_id = selected_storm$event_id,
  
  precipitation_rank = selected_storm$rank,
  
  analysis_start = analysis_start,
  
  analysis_end = analysis_end,
  
  hourly_records = nrow(hourly_event),
  
  original_discharge_observations =
    nrow(storm_discharge),
  
  discharge_observations_aggregated =
    sum(hourly_event$discharge_observations),
  
  original_precipitation_observations =
    nrow(storm_precip),
  
  missing_precipitation_hours =
    sum(is.na(hourly_event$precip_mm)),
  
  missing_discharge_hours =
    sum(is.na(hourly_event$discharge_m3s)),
  
  incomplete_discharge_hours =
    sum(
      hourly_event$discharge_observations != 4
    ),
  
  storm_precipitation_mm =
    event_precip_mm,
  
  storm_precipitation_in =
    event_precip_in,
  
  maximum_hourly_precip_mm =
    max(
      hourly_event$precip_mm[
        hourly_event$within_storm
      ]
    ),
  
  total_analysis_precip_mm =
    sum(hourly_event$precip_mm),
  
  original_peak_discharge_cfs =
    max(storm_discharge$discharge_cfs),
  
  hourly_peak_discharge_cfs =
    max(hourly_event$discharge_cfs),
  
  hourly_peak_discharge_m3s =
    max(hourly_event$discharge_m3s),
  
  hourly_peak_time =
    hourly_event$time[
      which.max(hourly_event$discharge_m3s)
    ],
  
  previous_runoff_ratio =
    selected_storm$runoff_ratio,
  
  previous_lag_hours =
    selected_storm$lag_hours,
  
  precipitation_matches =
    precipitation_matches
  
)

# ============================================================
# 11. SAVE HOURLY EVENT DATA
# ============================================================

write_csv(
  
  hourly_event,
  
  file.path(
    data_dir,
    "Noyo_2010_Hourly_Event_Data.csv"
  )
  
)

write_csv(
  
  hourly_verification,
  
  file.path(
    output_dir,
    "Noyo_2010_Hourly_Data_Verification.csv"
  )
  
)

saveRDS(
  
  hourly_event,
  
  file.path(
    data_dir,
    "Noyo_2010_Hourly_Event_Data.rds"
  )
  
)

# ============================================================
# 12. DISPLAY VERIFICATION RESULTS
# ============================================================

print(
  hourly_verification,
  width = Inf
)

cat("\nFIRST SIX HOURLY RECORDS:\n\n")

print(
  head(hourly_event),
  width = Inf
)

# ============================================================
# 13. COMPLETION MESSAGE
# ============================================================

cat("\n========================================\n")

cat("HOURLY DATA SYNCHRONIZATION COMPLETE\n")

cat(
  "Selected event ID:",
  selected_storm$event_id,
  "\n"
)

cat(
  "Total hourly records:",
  nrow(hourly_event),
  "\n"
)

cat(
  "Missing precipitation hours:",
  sum(is.na(hourly_event$precip_mm)),
  "\n"
)

cat(
  "Missing discharge hours:",
  sum(is.na(hourly_event$discharge_m3s)),
  "\n"
)

cat(
  "Storm precipitation (mm):",
  round(event_precip_mm, 3),
  "\n"
)

cat(
  "Storm precipitation (in):",
  round(event_precip_in, 3),
  "\n"
)

cat(
  "Peak hourly discharge (m3/s):",
  round(max(hourly_event$discharge_m3s), 3),
  "\n"
)

cat(
  "Precipitation matches previous analysis:",
  precipitation_matches,
  "\n"
)

cat(
  "Output folder:",
  project_dir,
  "\n"
)

cat(
  "Original hydrological calculations unchanged.\n"
)

cat("========================================\n")

# ============================================================
# END OF SCRIPT
# ============================================================