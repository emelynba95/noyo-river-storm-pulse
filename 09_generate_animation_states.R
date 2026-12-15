# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 09: Generate Hourly Animation States
# Emelyn Balbuena
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# 1. Project directories
# ------------------------------------------------------------

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

data_dir <- file.path(project_dir, "data")
output_dir <- file.path(project_dir, "outputs")

# ------------------------------------------------------------
# 2. Load verified temporal routing and storm data
# ------------------------------------------------------------

reaches <- readRDS(
  file.path(
    data_dir,
    "Noyo_Temporal_Routing.rds"
  )
)

event <- readRDS(
  file.path(
    data_dir,
    "Noyo_2010_Effective_Precipitation.rds"
  )
) %>%
  arrange(elapsed_hours)

outlet_reach_id <- 1481

# ------------------------------------------------------------
# 3. Verify input data
# ------------------------------------------------------------

stopifnot(
  nrow(reaches) == 2737,
  n_distinct(reaches$reach_id) == 2737,
  nrow(event) == 297,
  !anyNA(reaches$cumulative_time_hr),
  !anyNA(event$effective_precip_mm),
  all(event$effective_precip_mm >= 0),
  all(event$effective_precip_mm <=
        event$precip_mm + 0.000001),
  all(diff(event$elapsed_hours) == 1),
  min(event$elapsed_hours) == 0
)

# ------------------------------------------------------------
# 4. Establish animation timeline
# ------------------------------------------------------------

event_start <- min(event$time)

maximum_delay_hr <- max(
  reaches$cumulative_time_hr
)

last_source_hour <- max(
  event$elapsed_hours
)

last_display_hour <- ceiling(
  last_source_hour + 1 + maximum_delay_hr
)

display_hours <- seq(
  from = 0,
  to = last_display_hour,
  by = 1
)

animation_timeline <- tibble(
  frame_id = seq_along(display_hours),
  
  display_hour = display_hours,
  
  display_time =
    event_start + display_hours * 3600
)

# ------------------------------------------------------------
# 5. Prepare effective precipitation signal
# ------------------------------------------------------------

# Zero padding applies only to the modeled
# storm signal, not to observed data.

source_hours <- c(
  -1,
  event$elapsed_hours,
  last_source_hour + 1
)

source_values <- c(
  0,
  event$effective_precip_mm,
  0
)

pulse_function <- approxfun(
  x = source_hours,
  y = source_values,
  method = "linear",
  yleft = 0,
  yright = 0,
  ties = "ordered"
)

# ------------------------------------------------------------
# 6. Prepare reach attributes
# ------------------------------------------------------------

reach_attributes <- reaches %>%
  dplyr::select(
    reach_id,
    strahler_order,
    length_m,
    travel_time_hr,
    cumulative_time_hr,
    is_headwater,
    is_outlet
  )

# ------------------------------------------------------------
# 7. Generate hourly animation states
# ------------------------------------------------------------

# Explicitly use tidyr::crossing to prevent
# conflicts with other loaded R packages.

animation_states <- tidyr::crossing(
  frame_id = animation_timeline$frame_id,
  reach_id = reach_attributes$reach_id
) %>%
  dplyr::left_join(
    animation_timeline,
    by = "frame_id"
  ) %>%
  dplyr::left_join(
    reach_attributes,
    by = "reach_id"
  ) %>%
  dplyr::mutate(
    
    source_hour =
      display_hour - cumulative_time_hr,
    
    source_time =
      event_start + source_hour * 3600,
    
    pulse_value_mm = if_else(
      source_hour < 0,
      0,
      pulse_function(source_hour)
    ),
    
    pulse_arrived =
      source_hour >= 0,
    
    pulse_active =
      pulse_value_mm > 0,
    
    pulse_status = case_when(
      source_hour < 0 ~ "Awaiting arrival",
      pulse_active ~ "Active pulse",
      source_hour >= last_source_hour + 1 ~
        "Pulse passed",
      TRUE ~ "No effective rainfall"
    )
  )

# ------------------------------------------------------------
# 8. Synchronize observed precipitation and discharge
# ------------------------------------------------------------

observed_data <- event %>%
  dplyr::select(
    elapsed_hours,
    precip_mm,
    effective_precip_mm,
    discharge_m3s,
    within_storm
  ) %>%
  dplyr::rename(
    display_hour = elapsed_hours
  )

animation_timeline <- animation_timeline %>%
  dplyr::left_join(
    observed_data,
    by = "display_hour"
  ) %>%
  dplyr::mutate(
    observed_data_available =
      !is.na(discharge_m3s) &
      !is.na(precip_mm)
  )

# Missing observed values outside the original
# event analysis window are intentionally retained.

# ------------------------------------------------------------
# 9. Calculate frame-level summaries
# ------------------------------------------------------------

frame_summary <- animation_states %>%
  dplyr::group_by(
    frame_id,
    display_hour,
    display_time
  ) %>%
  dplyr::summarise(
    
    total_reaches = n(),
    
    reached_reaches =
      sum(pulse_arrived),
    
    active_reaches =
      sum(pulse_active),
    
    maximum_pulse_mm =
      max(pulse_value_mm),
    
    mean_pulse_mm =
      mean(pulse_value_mm),
    
    .groups = "drop"
  ) %>%
  dplyr::mutate(
    
    percent_reached =
      reached_reaches / total_reaches * 100,
    
    percent_active =
      active_reaches / total_reaches * 100
  )

# ------------------------------------------------------------
# 10. Extract modeled outlet pulse
# ------------------------------------------------------------

outlet_pulse <- animation_states %>%
  dplyr::filter(
    reach_id == outlet_reach_id
  ) %>%
  dplyr::select(
    frame_id,
    display_hour,
    display_time,
    source_hour,
    source_time,
    cumulative_time_hr,
    pulse_value_mm,
    pulse_arrived,
    pulse_active
  )

# The outlet pulse is lagged effective
# precipitation in millimeters.
# It is NOT modeled discharge in m3/s.

# ------------------------------------------------------------
# 11. Verify animation states
# ------------------------------------------------------------

expected_rows <-
  nrow(reaches) *
  nrow(animation_timeline)

premature_pulse_errors <- sum(
  animation_states$source_hour < 0 &
    animation_states$pulse_value_mm > 0
)

maximum_effective_precip <- max(
  event$effective_precip_mm
)

pulse_range_errors <- sum(
  animation_states$pulse_value_mm < 0 |
    animation_states$pulse_value_mm >
    maximum_effective_precip + 0.000001
)

outlet_first_arrival <- min(
  outlet_pulse$display_hour[
    outlet_pulse$pulse_arrived
  ]
)

outlet_first_active <- min(
  outlet_pulse$display_hour[
    outlet_pulse$pulse_active
  ]
)

outlet_peak <- outlet_pulse %>%
  dplyr::slice_max(
    pulse_value_mm,
    n = 1,
    with_ties = FALSE
  )

final_frame <- frame_summary %>%
  dplyr::slice_tail(n = 1)

verification_passed <-
  nrow(animation_states) == expected_rows &&
  !anyNA(animation_states$pulse_value_mm) &&
  !anyNA(animation_states$cumulative_time_hr) &&
  all(frame_summary$total_reaches == 2737) &&
  premature_pulse_errors == 0 &&
  pulse_range_errors == 0 &&
  outlet_first_arrival ==
  ceiling(maximum_delay_hr) &&
  final_frame$active_reaches == 0 &&
  final_frame$reached_reaches == 2737 &&
  sum(animation_timeline$observed_data_available) ==
  297

# ------------------------------------------------------------
# 12. Create verification summary
# ------------------------------------------------------------

animation_verification <- tibble(
  
  total_reaches =
    nrow(reaches),
  
  original_hourly_records =
    nrow(event),
  
  total_animation_frames =
    nrow(animation_timeline),
  
  total_animation_states =
    nrow(animation_states),
  
  expected_animation_states =
    expected_rows,
  
  maximum_cumulative_delay_hr =
    maximum_delay_hr,
  
  final_display_hour =
    last_display_hour,
  
  outlet_first_arrival_hour =
    outlet_first_arrival,
  
  outlet_first_active_hour =
    outlet_first_active,
  
  outlet_peak_display_hour =
    outlet_peak$display_hour,
  
  outlet_peak_display_time =
    outlet_peak$display_time,
  
  outlet_peak_pulse_mm =
    outlet_peak$pulse_value_mm,
  
  maximum_source_effective_precip_mm =
    maximum_effective_precip,
  
  maximum_network_pulse_mm =
    max(animation_states$pulse_value_mm),
  
  maximum_simultaneous_active_reaches =
    max(frame_summary$active_reaches),
  
  missing_pulse_values =
    sum(is.na(animation_states$pulse_value_mm)),
  
  premature_pulse_errors =
    premature_pulse_errors,
  
  pulse_range_errors =
    pulse_range_errors,
  
  final_frame_active_reaches =
    final_frame$active_reaches,
  
  observed_data_frames =
    sum(animation_timeline$observed_data_available),
  
  extended_frames =
    sum(!animation_timeline$observed_data_available),
  
  verification_passed =
    verification_passed
)

# ------------------------------------------------------------
# 13. Print verification results
# ------------------------------------------------------------

cat("\n========================================\n")
cat("ANIMATION STATE VERIFICATION\n")
cat("========================================\n\n")

print(
  animation_verification,
  width = Inf
)

cat("\nOUTLET PEAK PULSE\n\n")

print(
  outlet_peak,
  width = Inf
)

cat("\nFIRST FIVE ANIMATION FRAMES\n\n")

print(
  head(frame_summary, 5),
  width = Inf
)

cat("\nLAST FIVE ANIMATION FRAMES\n\n")

print(
  tail(frame_summary, 5),
  width = Inf
)

if (!verification_passed) {
  
  stop("Animation state verification failed.")
}

# ------------------------------------------------------------
# 14. Save animation data
# ------------------------------------------------------------

saveRDS(
  animation_states,
  file.path(
    data_dir,
    "Noyo_Animation_States.rds"
  )
)

saveRDS(
  animation_timeline,
  file.path(
    data_dir,
    "Noyo_Animation_Timeline.rds"
  )
)

write_csv(
  animation_timeline,
  file.path(
    data_dir,
    "Noyo_Animation_Timeline.csv"
  )
)

write_csv(
  frame_summary,
  file.path(
    output_dir,
    "Noyo_Animation_Frame_Summary.csv"
  )
)

write_csv(
  outlet_pulse,
  file.path(
    output_dir,
    "Noyo_Animation_Outlet_Pulse.csv"
  )
)

write_csv(
  animation_verification,
  file.path(
    output_dir,
    "Noyo_Animation_State_Verification.csv"
  )
)

cat("\n========================================\n")
cat("OVERALL ANIMATION STATE VERIFICATION: PASSED\n")
cat("ANIMATION STATE SCRIPT COMPLETE\n")
cat("========================================\n")