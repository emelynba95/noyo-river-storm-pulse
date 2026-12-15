# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 12: Strahler Stream Order Pulse Analysis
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
# 2. Import existing verified datasets
# ------------------------------------------------------------

animation_states <- readRDS(
  file.path(
    data_dir,
    "Noyo_Animation_States.rds"
  )
)

animation_timeline <- readRDS(
  file.path(
    data_dir,
    "Noyo_Animation_Timeline.rds"
  )
)

stream_reaches <- read_csv(
  file.path(
    data_dir,
    "Noyo_Final_Reaches_Corrected.csv"
  ),
  show_col_types = FALSE
)

# ------------------------------------------------------------
# 3. Verify input datasets
# ------------------------------------------------------------

required_state_fields <- c(
  "reach_id",
  "display_hour",
  "pulse_value_mm",
  "pulse_active",
  "pulse_arrived"
)

stopifnot(
  all(
    required_state_fields %in%
      names(animation_states)
  ),
  nrow(stream_reaches) == 2737,
  n_distinct(stream_reaches$reach_id) == 2737,
  nrow(animation_timeline) == 424,
  nrow(animation_states) == 1160488,
  !anyNA(animation_states$pulse_value_mm),
  !anyNA(animation_states$pulse_active),
  !anyNA(animation_states$pulse_arrived),
  all(animation_states$pulse_value_mm >= 0),
  setequal(
    unique(animation_states$reach_id),
    stream_reaches$reach_id
  ),
  setequal(
    unique(animation_states$display_hour),
    animation_timeline$display_hour
  )
)

stopifnot(
  anyDuplicated(
    animation_states[
      c("reach_id", "display_hour")
    ]
  ) == 0
)

cat("\nINPUT DATA VERIFICATION: PASSED\n")

# ------------------------------------------------------------
# 4. Establish stream order information
# ------------------------------------------------------------

reach_lookup <- stream_reaches %>%
  select(
    reach_id,
    strahler_order
  )

stopifnot(
  !anyNA(reach_lookup$strahler_order),
  setequal(
    unique(reach_lookup$strahler_order),
    1:6
  )
)

pulse_states <- animation_states %>%
  select(
    all_of(required_state_fields)
  ) %>%
  left_join(
    reach_lookup,
    by = "reach_id"
  ) %>%
  arrange(
    reach_id,
    display_hour
  ) %>%
  group_by(reach_id) %>%
  mutate(
    previously_active = lag(
      cumany(pulse_active),
      default = FALSE
    )
  ) %>%
  ungroup()

stopifnot(
  nrow(pulse_states) == 1160488,
  !anyNA(pulse_states$strahler_order),
  !any(
    pulse_states$pulse_active &
      !pulse_states$pulse_arrived
  )
)

# ------------------------------------------------------------
# 5. Count reaches by Strahler order
# ------------------------------------------------------------

stream_order_counts <- reach_lookup %>%
  count(
    strahler_order,
    name = "total_reaches"
  ) %>%
  mutate(
    network_percent =
      100 * total_reaches / sum(total_reaches)
  )

cat("\nSTREAM REACHES BY STRAHLER ORDER\n")

print(
  stream_order_counts,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 6. Classify hourly pulse activity
# ------------------------------------------------------------

pulse_states <- pulse_states %>%
  mutate(
    
    pulse_status = case_when(
      
      pulse_active ~
        "Active",
      
      !pulse_arrived ~
        "Not yet reached",
      
      previously_active ~
        "Previously active, now inactive",
      
      TRUE ~
        "Reached, not yet active"
    )
  )

# ------------------------------------------------------------
# 7. Calculate hourly statistics by stream order
# ------------------------------------------------------------

strahler_hourly <- pulse_states %>%
  group_by(
    display_hour,
    strahler_order
  ) %>%
  summarise(
    
    total_reaches = n(),
    
    active_reaches =
      sum(pulse_active),
    
    inactive_reaches =
      sum(!pulse_active),
    
    reached_reaches =
      sum(pulse_arrived),
    
    not_yet_reached =
      sum(!pulse_arrived),
    
    previously_active_now_inactive =
      sum(
        pulse_status ==
          "Previously active, now inactive"
      ),
    
    reached_not_yet_active =
      sum(
        pulse_status ==
          "Reached, not yet active"
      ),
    
    mean_pulse_mm =
      mean(pulse_value_mm),
    
    mean_active_pulse_mm =
      if (any(pulse_active)) {
        mean(
          pulse_value_mm[pulse_active]
        )
      } else {
        NA_real_
      },
    
    maximum_pulse_mm =
      max(pulse_value_mm),
    
    .groups = "drop"
    
  ) %>%
  mutate(
    
    active_percent =
      100 * active_reaches / total_reaches,
    
    inactive_percent =
      100 * inactive_reaches / total_reaches,
    
    reached_percent =
      100 * reached_reaches / total_reaches,
    
    returned_inactive_percent =
      100 * previously_active_now_inactive /
      total_reaches
    
  ) %>%
  left_join(
    
    animation_timeline %>%
      select(
        display_hour,
        display_time
      ),
    
    by = "display_hour"
    
  ) %>%
  arrange(
    display_hour,
    strahler_order
  )

# ------------------------------------------------------------
# 8. Extract first-order stream statistics
# ------------------------------------------------------------

order1_hourly <- strahler_hourly %>%
  filter(strahler_order == 1)

# ------------------------------------------------------------
# 9. Summarize activity across each stream order
# ------------------------------------------------------------

strahler_summary <- strahler_hourly %>%
  group_by(strahler_order) %>%
  summarise(
    
    total_reaches =
      first(total_reaches),
    
    maximum_active_reaches =
      max(active_reaches),
    
    maximum_active_percent =
      max(active_percent),
    
    first_active_hour =
      if (any(active_reaches > 0)) {
        min(display_hour[active_reaches > 0])
      } else {
        NA_real_
      },
    
    peak_activity_hour =
      display_hour[
        which.max(active_reaches)
      ],
    
    peak_activity_time =
      display_time[
        which.max(active_reaches)
      ],
    
    peak_mean_pulse_mm =
      max(mean_pulse_mm),
    
    peak_mean_pulse_hour =
      display_hour[
        which.max(mean_pulse_mm)
      ],
    
    maximum_pulse_mm =
      max(maximum_pulse_mm),
    
    last_active_hour =
      if (any(active_reaches > 0)) {
        max(display_hour[active_reaches > 0])
      } else {
        NA_real_
      },
    
    final_active_reaches =
      last(active_reaches),
    
    final_returned_inactive_reaches =
      last(previously_active_now_inactive),
    
    .groups = "drop"
    
  ) %>%
  mutate(
    
    final_inactive_hour =
      if_else(
        
        !is.na(last_active_hour) &
          last_active_hour <
          max(animation_timeline$display_hour),
        
        last_active_hour + 1,
        
        NA_real_
      )
  )

# ------------------------------------------------------------
# 10. Calculate first-order activity after peak
# ------------------------------------------------------------

order1_peak_hour <- strahler_summary %>%
  filter(strahler_order == 1) %>%
  pull(peak_activity_hour)

order1_peak_percent <- strahler_summary %>%
  filter(strahler_order == 1) %>%
  pull(maximum_active_percent)

order1_hourly <- order1_hourly %>%
  mutate(
    
    hours_since_peak_activity =
      display_hour - order1_peak_hour,
    
    decline_from_peak_percentage_points =
      if_else(
        
        display_hour >= order1_peak_hour,
        
        order1_peak_percent - active_percent,
        
        NA_real_
      )
  )

# ------------------------------------------------------------
# 11. Quality-control verification
# ------------------------------------------------------------

hourly_network_check <- strahler_hourly %>%
  group_by(display_hour) %>%
  summarise(
    total_reaches = sum(total_reaches),
    active_reaches = sum(active_reaches),
    .groups = "drop"
  )

original_activity_check <- animation_states %>%
  group_by(display_hour) %>%
  summarise(
    original_active = sum(pulse_active),
    .groups = "drop"
  )

activity_comparison <- hourly_network_check %>%
  left_join(
    original_activity_check,
    by = "display_hour"
  )

verification <- tibble(
  
  total_stream_reaches =
    sum(stream_order_counts$total_reaches),
  
  total_stream_orders =
    n_distinct(
      strahler_hourly$strahler_order
    ),
  
  total_animation_hours =
    n_distinct(
      strahler_hourly$display_hour
    ),
  
  expected_hourly_order_records =
    424 * 6,
  
  actual_hourly_order_records =
    nrow(strahler_hourly),
  
  order1_hourly_records =
    nrow(order1_hourly),
  
  incorrect_hourly_reach_counts =
    sum(
      hourly_network_check$total_reaches !=
        2737
    ),
  
  activity_count_errors =
    sum(
      activity_comparison$active_reaches !=
        activity_comparison$original_active
    ),
  
  percentage_errors =
    sum(
      abs(
        strahler_hourly$active_percent +
          strahler_hourly$inactive_percent -
          100
      ) > 1e-8
    ),
  
  classification_errors =
    sum(
      strahler_hourly$active_reaches +
        strahler_hourly$not_yet_reached +
        strahler_hourly$previously_active_now_inactive +
        strahler_hourly$reached_not_yet_active !=
        strahler_hourly$total_reaches
    ),
  
  final_active_reaches =
    sum(
      strahler_summary$final_active_reaches
    )
)

stopifnot(
  
  verification$total_stream_reaches == 2737,
  
  verification$total_stream_orders == 6,
  
  verification$total_animation_hours == 424,
  
  verification$actual_hourly_order_records ==
    verification$expected_hourly_order_records,
  
  verification$order1_hourly_records == 424,
  
  verification$incorrect_hourly_reach_counts == 0,
  
  verification$activity_count_errors == 0,
  
  verification$percentage_errors == 0,
  
  verification$classification_errors == 0,
  
  verification$final_active_reaches == 0
)

# ------------------------------------------------------------
# 12. Export quantitative results
# ------------------------------------------------------------

write_csv(
  
  stream_order_counts,
  
  file.path(
    output_dir,
    "Noyo_Strahler_Order_Counts.csv"
  )
)

write_csv(
  
  strahler_hourly,
  
  file.path(
    output_dir,
    "Noyo_Strahler_Hourly_Activity.csv"
  )
)

write_csv(
  
  strahler_summary,
  
  file.path(
    output_dir,
    "Noyo_Strahler_Pulse_Summary.csv"
  )
)

write_csv(
  
  order1_hourly,
  
  file.path(
    output_dir,
    "Noyo_Order1_Hourly_Activity.csv"
  )
)

saveRDS(
  
  order1_hourly,
  
  file.path(
    data_dir,
    "Noyo_Order1_Hourly_Activity.rds"
  )
)

write_csv(
  
  verification,
  
  file.path(
    output_dir,
    "Noyo_Strahler_Activity_Verification.csv"
  )
)

# ------------------------------------------------------------
# 13. Display scientific results
# ------------------------------------------------------------

cat("\n========================================\n")
cat("STRAHLER ORDER PULSE SUMMARY\n")
cat("========================================\n")

print(
  strahler_summary,
  n = Inf,
  width = Inf
)

cat("\n========================================\n")
cat("FIRST-ORDER STREAM RESULTS\n")
cat("========================================\n")

print(
  
  strahler_summary %>%
    filter(strahler_order == 1),
  
  width = Inf
)

cat("\nFIRST-ORDER ACTIVITY AT SELECTED HOURS\n")

print(
  
  order1_hourly %>%
    filter(
      display_hour %in%
        c(0, 24, 48, 72, 120, 165,
          200, 225, 296, 350, 423)
    ) %>%
    select(
      display_hour,
      total_reaches,
      active_reaches,
      active_percent,
      inactive_percent,
      returned_inactive_percent,
      mean_pulse_mm
    ),
  
  n = Inf,
  width = Inf
)

cat("\n========================================\n")
cat("QUALITY CONTROL VERIFICATION\n")
cat("========================================\n")

print(
  verification,
  width = Inf
)

cat("\n========================================\n")
cat("STRAHLER PULSE ANALYSIS COMPLETE\n")
cat("ALL STREAM ORDER VERIFICATIONS PASSED\n")
cat("ORIGINAL ANIMATION STATES UNCHANGED\n")
cat("========================================\n")