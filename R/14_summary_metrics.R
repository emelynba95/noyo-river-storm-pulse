# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 14: Scientific Results and Summary Metrics
# Emelyn Balbuena
# San Diego State University
# ============================================================

library(tidyverse)

options(pillar.sigfig = 10)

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

historical_results_path <- paste0(
  paste0(file.path(project_dir, "data", "inputs"), "/"),
  "Noyo_Full_Iterative_Event_Calculations.csv"
)

watershed_area_m2 <- 273052007

cfs_to_m3s <- 0.028316846592

# ------------------------------------------------------------
# 2. Load verified project datasets
# ------------------------------------------------------------

storm_summary <- read_csv(
  file.path(data_dir, "Selected_Storm_Summary.csv"),
  show_col_types = FALSE
)

storm_discharge <- read_csv(
  file.path(data_dir, "Noyo_2010_Storm_Discharge.csv"),
  show_col_types = FALSE
)

effective_precip <- readRDS(
  file.path(data_dir, "Noyo_2010_Effective_Precipitation.rds")
)

final_reaches <- read_csv(
  file.path(data_dir, "Noyo_Final_Reaches_Corrected.csv"),
  show_col_types = FALSE
)

temporal_routing <- readRDS(
  file.path(data_dir, "Noyo_Temporal_Routing.rds")
)

order1_activity <- readRDS(
  file.path(data_dir, "Noyo_Order1_Hourly_Activity.rds")
)

animation_timeline <- readRDS(
  file.path(data_dir, "Noyo_Animation_Timeline.rds")
)

historical_results <- read_csv(
  historical_results_path,
  show_col_types = FALSE
)

original_event <- historical_results %>%
  filter(event_id == 1226)

# ------------------------------------------------------------
# 3. Verify input datasets
# ------------------------------------------------------------

stopifnot(
  nrow(storm_summary) == 1,
  storm_summary$event_id == 1226,
  storm_summary$rank == 5,
  nrow(original_event) == 1,
  nrow(historical_results) == 2134,
  nrow(storm_discharge) == 1189,
  nrow(effective_precip) == 297,
  nrow(final_reaches) == 2737,
  nrow(temporal_routing) == 2737,
  nrow(order1_activity) == 424,
  nrow(animation_timeline) == 424,
  !anyDuplicated(final_reaches$reach_id),
  !anyDuplicated(storm_discharge$time),
  !anyNA(storm_discharge$discharge_cfs),
  !anyNA(effective_precip$precip_mm),
  !anyNA(effective_precip$discharge_m3s),
  all(storm_discharge$discharge_cfs >= 0),
  all(effective_precip$precip_mm >= 0),
  all(final_reaches$length_m > 0),
  all(final_reaches$slope_dec >= 0),
  isTRUE(storm_summary$full_window_covered),
  !isTRUE(storm_summary$recession_truncated)
)

cat("\nALL INPUT DATASETS VERIFIED\n")

# ------------------------------------------------------------
# 4. Storm timing and precipitation metrics
# ------------------------------------------------------------

event_id <- storm_summary$event_id

event_rank <- storm_summary$rank

storm_duration_hr <- storm_summary$duration_hours

analysis_start <- min(storm_discharge$time)

analysis_end <- max(storm_discharge$time)

analysis_duration_hr <- as.numeric(
  difftime(
    analysis_end,
    analysis_start,
    units = "hours"
  )
)

rainfall_start <- min(
  effective_precip$time[
    effective_precip$precip_mm > 0
  ]
)

rainfall_end <- max(
  effective_precip$interval_end[
    effective_precip$precip_mm > 0
  ]
)

rainfall_centroid <- as.POSIXct(
  storm_summary$rainfall_centroid,
  tz = "UTC"
)

total_precip_mm <- sum(
  effective_precip$precip_mm
)

total_precip_in <- total_precip_mm / 25.4

total_effective_precip_mm <- sum(
  effective_precip$effective_precip_mm
)

total_remaining_precip_mm <- sum(
  effective_precip$remaining_precip_mm
)

runoff_coefficient <- original_event$runoff_ratio

runoff_percent <- runoff_coefficient * 100

peak_precip_record <- effective_precip %>%
  slice_max(
    precip_mm,
    n = 1,
    with_ties = FALSE
  )

peak_effective_record <- effective_precip %>%
  slice_max(
    effective_precip_mm,
    n = 1,
    with_ties = FALSE
  )

maximum_hourly_precip_mm <-
  peak_precip_record$precip_mm

maximum_effective_precip_mm <-
  peak_effective_record$effective_precip_mm

# ------------------------------------------------------------
# 5. Original observed discharge metrics
# ------------------------------------------------------------

storm_discharge <- storm_discharge %>%
  arrange(time) %>%
  mutate(
    discharge_m3s =
      discharge_cfs * cfs_to_m3s
  )

peak_discharge_record <- storm_discharge %>%
  slice_max(
    discharge_cfs,
    n = 1,
    with_ties = FALSE
  )

peak_discharge_cfs <-
  peak_discharge_record$discharge_cfs

peak_discharge_m3s <-
  peak_discharge_record$discharge_m3s

peak_discharge_time <-
  peak_discharge_record$time

peak_hourly_record <- effective_precip %>%
  slice_max(
    discharge_m3s,
    n = 1,
    with_ties = FALSE
  )

peak_hourly_discharge_m3s <-
  peak_hourly_record$discharge_m3s

# ------------------------------------------------------------
# 6. Calculate rainfall-to-discharge lag
# ------------------------------------------------------------

centroid_to_peak_lag_hr <- as.numeric(
  difftime(
    peak_discharge_time,
    rainfall_centroid,
    units = "hours"
  )
)

# Precipitation timestamps represent interval ends
# in the original event analysis.

peak_to_peak_lag_hr <- as.numeric(
  difftime(
    peak_discharge_time,
    peak_precip_record$interval_end,
    units = "hours"
  )
)

# ------------------------------------------------------------
# 7. Calculate total observed discharge volume
# ------------------------------------------------------------

# Trapezoidal integration:
#
# Volume = sum(
#   (Q_previous + Q_current) / 2 * elapsed_seconds
# )
#
# Q is measured in cubic meters per second.
# Integrated volume is measured in cubic meters.

discharge_integration <- storm_discharge %>%
  mutate(
    previous_time = lag(time),
    
    previous_discharge_m3s =
      lag(discharge_m3s),
    
    interval_seconds = as.numeric(
      difftime(
        time,
        previous_time,
        units = "secs"
      )
    ),
    
    interval_volume_m3 =
      (
        previous_discharge_m3s +
          discharge_m3s
      ) / 2 * interval_seconds
  )

# Verify uninterrupted 15-minute discharge intervals.

stopifnot(
  all(
    discharge_integration$interval_seconds[-1] ==
      900
  ),
  
  abs(
    sum(
      discharge_integration$interval_seconds,
      na.rm = TRUE
    ) -
      analysis_duration_hr * 3600
  ) < 1e-6
)

total_discharge_volume_m3 <- sum(
  discharge_integration$interval_volume_m3,
  na.rm = TRUE
)

total_discharge_depth_mm <-
  total_discharge_volume_m3 /
  watershed_area_m2 * 1000

# ------------------------------------------------------------
# 8. Retrieve original direct runoff volume
# ------------------------------------------------------------

# Preserve the original straight-line baseflow
# separation calculations from the historical
# event analysis.

direct_runoff_volume_m3 <-
  original_event$runoff_volume_m3

original_precipitation_volume_m3 <-
  original_event$precipitation_volume_m3

direct_runoff_depth_mm <-
  direct_runoff_volume_m3 /
  watershed_area_m2 * 1000

precipitation_volume_m3 <-
  total_precip_mm / 1000 *
  watershed_area_m2

effective_runoff_volume_m3 <- sum(
  effective_precip$effective_runoff_volume_m3
)

# Residual between total observed discharge
# and estimated direct runoff.

estimated_baseflow_volume_m3 <-
  total_discharge_volume_m3 -
  direct_runoff_volume_m3

direct_runoff_fraction_of_discharge <-
  direct_runoff_volume_m3 /
  total_discharge_volume_m3

# ------------------------------------------------------------
# 9. Verify water-volume calculations
# ------------------------------------------------------------

recalculated_runoff_coefficient <-
  direct_runoff_volume_m3 /
  precipitation_volume_m3

stopifnot(
  is.finite(total_discharge_volume_m3),
  total_discharge_volume_m3 > 0,
  direct_runoff_volume_m3 >= 0,
  direct_runoff_volume_m3 <=
    total_discharge_volume_m3,
  estimated_baseflow_volume_m3 >= 0,
  
  abs(
    precipitation_volume_m3 -
      original_precipitation_volume_m3
  ) < 1,
  
  abs(
    recalculated_runoff_coefficient -
      runoff_coefficient
  ) < 1e-6,
  
  abs(
    effective_runoff_volume_m3 -
      direct_runoff_volume_m3
  ) < 1,
  
  abs(
    total_effective_precip_mm -
      direct_runoff_depth_mm
  ) < 1e-6,
  
  abs(
    total_precip_mm -
      total_effective_precip_mm -
      total_remaining_precip_mm
  ) < 1e-6,
  
  abs(
    centroid_to_peak_lag_hr -
      original_event$lag_hours
  ) < 0.001,
  
  peak_discharge_cfs == 2950
)

cat("\nHYDROLOGICAL VOLUME VERIFICATION: PASSED\n")

# ------------------------------------------------------------
# 10. Stream network characteristics
# ------------------------------------------------------------

network_summary <- final_reaches %>%
  summarise(
    total_reaches = n(),
    
    minimum_order = min(strahler_order),
    
    maximum_order = max(strahler_order),
    
    total_network_length_m = sum(length_m),
    
    total_network_length_km =
      sum(length_m) / 1000,
    
    minimum_reach_length_m = min(length_m),
    
    maximum_reach_length_m = max(length_m),
    
    mean_reach_length_m = mean(length_m),
    
    minimum_slope_dec = min(slope_dec),
    
    maximum_slope_dec = max(slope_dec),
    
    minimum_slope_pct = min(slope_pct),
    
    maximum_slope_pct = max(slope_pct),
    
    mean_slope_pct = mean(slope_pct),
    
    flat_reaches = sum(slope_dec == 0),
    
    negative_slopes = sum(slope_dec < 0)
  )

strahler_summary <- final_reaches %>%
  group_by(strahler_order) %>%
  summarise(
    total_reaches = n(),
    
    total_length_m = sum(length_m),
    
    total_length_km =
      sum(length_m) / 1000,
    
    mean_reach_length_m = mean(length_m),
    
    mean_slope_pct = mean(slope_pct),
    
    .groups = "drop"
  ) %>%
  mutate(
    percent_of_reaches =
      total_reaches /
      sum(total_reaches) * 100,
    
    percent_of_network_length =
      total_length_m /
      sum(total_length_m) * 100
  )

drainage_density_km_km2 <-
  network_summary$total_network_length_km /
  (watershed_area_m2 / 1e6)

unique_nodes <- length(
  unique(
    c(
      final_reaches$from_node,
      final_reaches$to_node
    )
  )
)

# ------------------------------------------------------------
# 11. Temporal routing metrics
# ------------------------------------------------------------

longest_network_path_m <- max(
  temporal_routing$distance_upstream_m
)

longest_network_path_km <-
  longest_network_path_m / 1000

maximum_cumulative_time_hr <- max(
  temporal_routing$cumulative_time_hr
)

minimum_cumulative_time_hr <- min(
  temporal_routing$cumulative_time_hr
)

minimum_travel_time_hr <- min(
  temporal_routing$travel_time_hr
)

maximum_travel_time_hr <- max(
  temporal_routing$travel_time_hr
)

alpha_hr_per_m <- maximum_cumulative_time_hr /
  longest_network_path_m

alpha_hr_per_km <- alpha_hr_per_m * 1000

headwater_reaches <- sum(
  temporal_routing$is_headwater
)

outlet_reaches <- sum(
  temporal_routing$is_outlet
)

outlet_record <- temporal_routing %>%
  filter(is_outlet)

stopifnot(
  unique_nodes == 2738,
  headwater_reaches == 1369,
  outlet_reaches == 1,
  outlet_record$reach_id == 1481,
  
  abs(
    sum(strahler_summary$total_length_m) -
      network_summary$total_network_length_m
  ) < 1e-6,
  
  sum(strahler_summary$total_reaches) == 2737,
  
  all(
    abs(
      temporal_routing$travel_time_hr -
        alpha_hr_per_m *
        temporal_routing$length_m
    ) < 1e-6
  ),
  
  abs(
    maximum_cumulative_time_hr -
      original_event$lag_hours
  ) < 1e-6
)

cat("\nNETWORK AND ROUTING VERIFICATION: PASSED\n")

# ------------------------------------------------------------
# 12. First-order stream pulse decline
# ------------------------------------------------------------

order1_decline <- order1_activity %>%
  filter(
    display_hour >= 219,
    display_hour <= 230
  ) %>%
  arrange(display_hour)

order1_hour219 <- order1_decline %>%
  filter(display_hour == 219)

order1_hour225 <- order1_decline %>%
  filter(display_hour == 225)

order1_hour226 <- order1_decline %>%
  filter(display_hour == 226)

order1_hour227 <- order1_decline %>%
  filter(display_hour == 227)

order1_hour230 <- order1_decline %>%
  filter(display_hour == 230)

order1_total_reaches <-
  order1_hour219$total_reaches

order1_percent_network <-
  order1_total_reaches /
  network_summary$total_reaches * 100

order1_mean_pulse_219 <-
  order1_hour219$mean_pulse_mm

order1_mean_pulse_225 <-
  order1_hour225$mean_pulse_mm

order1_pulse_decline_percent <-
  (
    1 -
      order1_mean_pulse_225 /
      order1_mean_pulse_219
  ) * 100

order1_final_active_hour <- max(
  order1_activity$display_hour[
    order1_activity$active_reaches > 0
  ]
)

order1_final_inactive_hour <-
  order1_final_active_hour + 1

order1_transition_duration_hr <-
  order1_final_inactive_hour - 225

order1_final_inactive_time <-
  order1_hour230$display_time

stopifnot(
  nrow(order1_decline) == 12,
  order1_total_reaches == 1369,
  order1_hour219$active_reaches == 1369,
  order1_hour225$active_reaches == 1369,
  order1_hour226$active_reaches == 320,
  order1_hour227$active_reaches == 41,
  order1_hour230$active_reaches == 0,
  order1_final_inactive_hour == 230,
  
  all(
    order1_activity$active_reaches[
      order1_activity$display_hour >= 230
    ] == 0
  )
)

cat("\nFIRST-ORDER PULSE VERIFICATION: PASSED\n")

# ------------------------------------------------------------
# 13. Animation summary
# ------------------------------------------------------------

animation_frames <- nrow(animation_timeline)

animation_fps <- 10

animation_duration_seconds <-
  animation_frames / animation_fps

observed_frames <- sum(
  animation_timeline$observed_data_available
)

extended_frames <-
  animation_frames - observed_frames

animation_end <- max(
  animation_timeline$display_time
)

stopifnot(
  animation_frames == 424,
  observed_frames == 297,
  extended_frames == 127,
  animation_duration_seconds == 42.4
)

# ------------------------------------------------------------
# 14. Format timestamps for reporting
# ------------------------------------------------------------

format_utc <- function(x) {
  
  format(
    as.POSIXct(x, tz = "UTC"),
    "%Y-%m-%d %H:%M:%S",
    tz = "UTC"
  )
}

# ------------------------------------------------------------
# 15. Create master scientific metrics table
# ------------------------------------------------------------

metric_row <- function(
    category,
    metric,
    value,
    unit,
    description
) {
  
  tibble(
    category = category,
    
    metric = metric,
    
    value = as.character(value),
    
    unit = unit,
    
    description = description
  )
}

metrics <- bind_rows(
  
  # Study area
  
  metric_row(
    "Study area",
    "watershed_name",
    "Noyo River",
    "",
    "Watershed upstream of USGS gage"
  ),
  
  metric_row(
    "Study area",
    "usgs_gage",
    "11468500",
    "",
    "USGS discharge monitoring station"
  ),
  
  metric_row(
    "Study area",
    "watershed_area_m2",
    watershed_area_m2,
    "m2",
    "GIS-delineated watershed area"
  ),
  
  metric_row(
    "Study area",
    "watershed_area_km2",
    watershed_area_m2 / 1e6,
    "km2",
    "GIS-delineated watershed area"
  ),
  
  metric_row(
    "Study area",
    "coordinate_reference_system",
    "NAD83 / UTM Zone 10N",
    "EPSG:26910",
    "Projected coordinate system"
  ),
  
  metric_row(
    "Study area",
    "dem_resolution",
    1,
    "m",
    "DEM cell resolution"
  ),
  
  # Storm characteristics
  
  metric_row(
    "Storm",
    "event_id",
    event_id,
    "",
    "Selected historical event identifier"
  ),
  
  metric_row(
    "Storm",
    "precipitation_rank",
    event_rank,
    "",
    "Rank by total precipitation"
  ),
  
  metric_row(
    "Storm",
    "historical_event_count",
    nrow(historical_results),
    "events",
    "Historical event analysis"
  ),
  
  metric_row(
    "Storm",
    "rainfall_start",
    format_utc(rainfall_start),
    "UTC",
    "Beginning of first wet hourly interval"
  ),
  
  metric_row(
    "Storm",
    "rainfall_end",
    format_utc(rainfall_end),
    "UTC",
    "End of final wet hourly interval"
  ),
  
  metric_row(
    "Storm",
    "storm_duration",
    storm_duration_hr,
    "hours",
    "Duration including intervening dry hours"
  ),
  
  metric_row(
    "Storm",
    "analysis_start",
    format_utc(analysis_start),
    "UTC",
    "Beginning of discharge integration"
  ),
  
  metric_row(
    "Storm",
    "analysis_end",
    format_utc(analysis_end),
    "UTC",
    "End of recession analysis"
  ),
  
  metric_row(
    "Storm",
    "analysis_duration",
    analysis_duration_hr,
    "hours",
    "Complete storm and recession window"
  ),
  
  metric_row(
    "Storm",
    "dry_event_separation",
    12,
    "hours",
    "Historical storm separation rule"
  ),
  
  metric_row(
    "Storm",
    "discharge_observations",
    nrow(storm_discharge),
    "records",
    "Original 15-minute discharge observations"
  ),
  
  metric_row(
    "Storm",
    "hourly_records",
    nrow(effective_precip),
    "records",
    "Synchronized hourly observations"
  ),
  
  metric_row(
    "Storm",
    "missing_hourly_precipitation",
    sum(is.na(effective_precip$precip_mm)),
    "records",
    "Missing hourly precipitation"
  ),
  
  metric_row(
    "Storm",
    "missing_hourly_discharge",
    sum(is.na(effective_precip$discharge_m3s)),
    "records",
    "Missing hourly discharge"
  ),
  
  metric_row(
    "Storm",
    "discharge_gaps_over_30_min",
    sum(
      discharge_integration$interval_seconds > 1800,
      na.rm = TRUE
    ),
    "gaps",
    "Discharge coverage verification"
  ),
  
  metric_row(
    "Storm",
    "recession_truncated",
    storm_summary$recession_truncated,
    "",
    "Recession completeness"
  ),
  
  # Precipitation
  
  metric_row(
    "Precipitation",
    "total_precipitation_mm",
    total_precip_mm,
    "mm",
    "Total point precipitation used as basin proxy"
  ),
  
  metric_row(
    "Precipitation",
    "total_precipitation_in",
    total_precip_in,
    "in",
    "Converted total precipitation"
  ),
  
  metric_row(
    "Precipitation",
    "maximum_hourly_precipitation",
    maximum_hourly_precip_mm,
    "mm",
    "Maximum one-hour precipitation depth"
  ),
  
  metric_row(
    "Precipitation",
    "peak_precipitation_interval_start",
    format_utc(peak_precip_record$time),
    "UTC",
    "Beginning of maximum rainfall interval"
  ),
  
  metric_row(
    "Precipitation",
    "peak_precipitation_interval_end",
    format_utc(peak_precip_record$interval_end),
    "UTC",
    "Original rainfall timestamp convention"
  ),
  
  metric_row(
    "Precipitation",
    "rainfall_centroid",
    format_utc(rainfall_centroid),
    "UTC",
    "Precipitation-weighted centroid"
  ),
  
  metric_row(
    "Precipitation",
    "total_precipitation_volume",
    precipitation_volume_m3,
    "m3",
    "Point precipitation depth multiplied by basin area"
  ),
  
  # Effective precipitation
  
  metric_row(
    "Effective precipitation",
    "runoff_coefficient",
    runoff_coefficient,
    "dimensionless",
    "Original direct runoff to rainfall volume ratio"
  ),
  
  metric_row(
    "Effective precipitation",
    "runoff_percent",
    runoff_percent,
    "%",
    "Runoff coefficient expressed as percentage"
  ),
  
  metric_row(
    "Effective precipitation",
    "total_effective_precipitation",
    total_effective_precip_mm,
    "mm",
    "Precipitation multiplied by runoff coefficient"
  ),
  
  metric_row(
    "Effective precipitation",
    "total_remaining_precipitation",
    total_remaining_precip_mm,
    "mm",
    "Precipitation minus effective precipitation"
  ),
  
  metric_row(
    "Effective precipitation",
    "maximum_effective_precipitation",
    maximum_effective_precip_mm,
    "mm",
    "Maximum hourly effective precipitation"
  ),
  
  metric_row(
    "Effective precipitation",
    "maximum_effective_interval_start",
    format_utc(peak_effective_record$time),
    "UTC",
    "Beginning of maximum effective rainfall interval"
  ),
  
  metric_row(
    "Effective precipitation",
    "maximum_effective_interval_end",
    format_utc(peak_effective_record$interval_end),
    "UTC",
    "End of maximum effective rainfall interval"
  ),
  
  metric_row(
    "Effective precipitation",
    "effective_runoff_volume",
    effective_runoff_volume_m3,
    "m3",
    "Calculated effective precipitation volume"
  ),
  
  # Discharge
  
  metric_row(
    "Discharge",
    "peak_observed_discharge_cfs",
    peak_discharge_cfs,
    "cfs",
    "Original 15-minute observed peak"
  ),
  
  metric_row(
    "Discharge",
    "peak_observed_discharge_m3s",
    peak_discharge_m3s,
    "m3/s",
    "Converted original observed peak"
  ),
  
  metric_row(
    "Discharge",
    "peak_observed_discharge_time",
    format_utc(peak_discharge_time),
    "UTC",
    "Original 15-minute peak timestamp"
  ),
  
  metric_row(
    "Discharge",
    "peak_hourly_mean_discharge",
    peak_hourly_discharge_m3s,
    "m3/s",
    "Maximum synchronized hourly mean discharge"
  ),
  
  metric_row(
    "Discharge",
    "peak_hourly_discharge_interval_start",
    format_utc(peak_hourly_record$time),
    "UTC",
    "Beginning of peak hourly discharge interval"
  ),
  
  metric_row(
    "Discharge",
    "centroid_to_peak_lag",
    centroid_to_peak_lag_hr,
    "hours",
    "Rainfall centroid to original discharge peak"
  ),
  
  metric_row(
    "Discharge",
    "peak_to_peak_lag",
    peak_to_peak_lag_hr,
    "hours",
    "Rainfall interval-end peak to discharge peak"
  ),
  
  metric_row(
    "Discharge",
    "total_observed_discharge_volume",
    total_discharge_volume_m3,
    "m3",
    "Trapezoidal integration of observed discharge"
  ),
  
  metric_row(
    "Discharge",
    "total_observed_discharge_depth",
    total_discharge_depth_mm,
    "mm",
    "Total discharge volume divided by basin area"
  ),
  
  metric_row(
    "Discharge",
    "direct_runoff_volume",
    direct_runoff_volume_m3,
    "m3",
    "Original straight-line baseflow separation"
  ),
  
  metric_row(
    "Discharge",
    "direct_runoff_depth",
    direct_runoff_depth_mm,
    "mm",
    "Direct runoff volume divided by basin area"
  ),
  
  metric_row(
    "Discharge",
    "estimated_baseflow_volume",
    estimated_baseflow_volume_m3,
    "m3",
    "Total observed discharge minus direct runoff"
  ),
  
  metric_row(
    "Discharge",
    "direct_runoff_fraction_of_discharge",
    direct_runoff_fraction_of_discharge,
    "dimensionless",
    "Direct runoff divided by total discharge volume"
  ),
  
  # Stream network
  
  metric_row(
    "Network",
    "total_reaches",
    network_summary$total_reaches,
    "reaches",
    "Corrected directed stream network"
  ),
  
  metric_row(
    "Network",
    "total_nodes",
    unique_nodes,
    "nodes",
    "Unique network nodes"
  ),
  
  metric_row(
    "Network",
    "minimum_strahler_order",
    network_summary$minimum_order,
    "",
    "Minimum Strahler order"
  ),
  
  metric_row(
    "Network",
    "maximum_strahler_order",
    network_summary$maximum_order,
    "",
    "Maximum Strahler order"
  ),
  
  metric_row(
    "Network",
    "total_network_length",
    network_summary$total_network_length_km,
    "km",
    "Sum of corrected reach lengths"
  ),
  
  metric_row(
    "Network",
    "minimum_reach_length",
    network_summary$minimum_reach_length_m,
    "m",
    "Shortest network reach"
  ),
  
  metric_row(
    "Network",
    "maximum_reach_length",
    network_summary$maximum_reach_length_m,
    "m",
    "Longest individual reach"
  ),
  
  metric_row(
    "Network",
    "mean_reach_length",
    network_summary$mean_reach_length_m,
    "m",
    "Arithmetic mean reach length"
  ),
  
  metric_row(
    "Network",
    "minimum_slope",
    network_summary$minimum_slope_pct,
    "%",
    "Minimum endpoint-derived slope"
  ),
  
  metric_row(
    "Network",
    "maximum_slope",
    network_summary$maximum_slope_pct,
    "%",
    "Maximum endpoint-derived slope"
  ),
  
  metric_row(
    "Network",
    "mean_slope",
    network_summary$mean_slope_pct,
    "%",
    "Unweighted arithmetic mean reach slope"
  ),
  
  metric_row(
    "Network",
    "flat_reaches",
    network_summary$flat_reaches,
    "reaches",
    "Zero-slope reaches retained"
  ),
  
  metric_row(
    "Network",
    "negative_slopes",
    network_summary$negative_slopes,
    "reaches",
    "Negative-slope quality check"
  ),
  
  metric_row(
    "Network",
    "drainage_density",
    drainage_density_km_km2,
    "km/km2",
    "Extracted network length divided by basin area"
  ),
  
  metric_row(
    "Network",
    "headwater_reaches",
    headwater_reaches,
    "reaches",
    "Reaches without incoming upstream reaches"
  ),
  
  metric_row(
    "Network",
    "outlet_reaches",
    outlet_reaches,
    "reaches",
    "Number of terminal outlet reaches"
  ),
  
  metric_row(
    "Network",
    "outlet_reach_id",
    outlet_record$reach_id,
    "",
    "Corrected reach ending at snapped gage"
  ),
  
  # Synthetic routing
  
  metric_row(
    "Routing",
    "longest_network_path",
    longest_network_path_km,
    "km",
    "Longest connected headwater-to-outlet path"
  ),
  
  metric_row(
    "Routing",
    "alpha_hr_per_m",
    alpha_hr_per_m,
    "hours/m",
    "Synthetic length-based routing coefficient"
  ),
  
  metric_row(
    "Routing",
    "alpha_hr_per_km",
    alpha_hr_per_km,
    "hours/km",
    "Synthetic routing coefficient in hours per km"
  ),
  
  metric_row(
    "Routing",
    "minimum_reach_travel_time",
    minimum_travel_time_hr,
    "hours",
    "Minimum synthetic individual reach delay"
  ),
  
  metric_row(
    "Routing",
    "maximum_reach_travel_time",
    maximum_travel_time_hr,
    "hours",
    "Maximum synthetic individual reach delay"
  ),
  
  metric_row(
    "Routing",
    "minimum_cumulative_time",
    minimum_cumulative_time_hr,
    "hours",
    "Minimum cumulative synthetic delay"
  ),
  
  metric_row(
    "Routing",
    "maximum_cumulative_time",
    maximum_cumulative_time_hr,
    "hours",
    "Maximum cumulative synthetic delay"
  ),
  
  # First-order stream response
  
  metric_row(
    "First-order response",
    "first_order_reaches",
    order1_total_reaches,
    "reaches",
    "Total Strahler order 1 reaches"
  ),
  
  metric_row(
    "First-order response",
    "first_order_percent_network",
    order1_percent_network,
    "%",
    "First-order fraction of network reach count"
  ),
  
  metric_row(
    "First-order response",
    "mean_pulse_hour219",
    order1_mean_pulse_219,
    "mm",
    "Mean first-order routed pulse at hour 219"
  ),
  
  metric_row(
    "First-order response",
    "mean_pulse_hour225",
    order1_mean_pulse_225,
    "mm",
    "Mean first-order routed pulse at hour 225"
  ),
  
  metric_row(
    "First-order response",
    "mean_pulse_decline_percent",
    order1_pulse_decline_percent,
    "%",
    "Mean pulse decline from hour 219 to 225"
  ),
  
  metric_row(
    "First-order response",
    "inactive_percent_hour226",
    order1_hour226$returned_inactive_percent,
    "%",
    "Previously active reaches now inactive"
  ),
  
  metric_row(
    "First-order response",
    "inactive_percent_hour227",
    order1_hour227$returned_inactive_percent,
    "%",
    "Previously active reaches now inactive"
  ),
  
  metric_row(
    "First-order response",
    "final_active_hour",
    order1_final_active_hour,
    "hours",
    "Last hour with any active first-order reach"
  ),
  
  metric_row(
    "First-order response",
    "final_inactive_hour",
    order1_final_inactive_hour,
    "hours",
    "First hour of sustained complete inactivity"
  ),
  
  metric_row(
    "First-order response",
    "final_inactive_time",
    format_utc(order1_final_inactive_time),
    "UTC",
    "Time of complete final first-order inactivity"
  ),
  
  metric_row(
    "First-order response",
    "final_transition_duration",
    order1_transition_duration_hr,
    "hours",
    "Transition from all active to all inactive"
  ),
  
  # Animation
  
  metric_row(
    "Animation",
    "total_frames",
    animation_frames,
    "frames",
    "Final synchronized animation"
  ),
  
  metric_row(
    "Animation",
    "frames_per_second",
    animation_fps,
    "fps",
    "Animation playback rate"
  ),
  
  metric_row(
    "Animation",
    "duration",
    animation_duration_seconds,
    "seconds",
    "Animation playback duration"
  ),
  
  metric_row(
    "Animation",
    "observed_frames",
    observed_frames,
    "frames",
    "Frames containing event observations"
  ),
  
  metric_row(
    "Animation",
    "extended_frames",
    extended_frames,
    "frames",
    "Extended synthetic routing without observations"
  ),
  
  metric_row(
    "Animation",
    "final_display_time",
    format_utc(animation_end),
    "UTC",
    "Final animation timestamp"
  )
)

# ------------------------------------------------------------
# 16. Verify master metrics table
# ------------------------------------------------------------

stopifnot(
  !anyDuplicated(metrics$metric),
  !anyNA(metrics$value),
  all(nzchar(metrics$value)),
  !any(metrics$value %in% c("NaN", "Inf", "-Inf"))
)

# ------------------------------------------------------------
# 17. Export scientific results
# ------------------------------------------------------------

metrics_path <- file.path(
  output_dir,
  "metrics.csv"
)

strahler_path <- file.path(
  output_dir,
  "Noyo_Strahler_Order_Summary.csv"
)

decline_path <- file.path(
  output_dir,
  "Noyo_First_Order_Final_Decline.csv"
)

write_csv(
  metrics,
  metrics_path
)

write_csv(
  strahler_summary,
  strahler_path
)

write_csv(
  order1_decline,
  decline_path
)

# ------------------------------------------------------------
# 18. Verify exported files
# ------------------------------------------------------------

exported_files <- c(
  metrics_path,
  strahler_path,
  decline_path
)

stopifnot(
  all(file.exists(exported_files)),
  all(file.info(exported_files)$size > 0)
)

metrics_check <- read_csv(
  metrics_path,
  col_types = cols(
    .default = col_character()
  )
)

stopifnot(
  nrow(metrics_check) == nrow(metrics),
  identical(
    metrics_check$metric,
    metrics$metric
  ),
  identical(
    metrics_check$value,
    metrics$value
  )
)

# ------------------------------------------------------------
# 19. Print scientific results
# ------------------------------------------------------------

cat("\n========================================\n")
cat("FINAL HYDROLOGICAL RESULTS\n")
cat("========================================\n")

cat(
  "\nWatershed area (km2):",
  watershed_area_m2 / 1e6,
  "\n"
)

cat(
  "Total precipitation (mm):",
  total_precip_mm,
  "\n"
)

cat(
  "Effective precipitation (mm):",
  total_effective_precip_mm,
  "\n"
)

cat(
  "Total precipitation volume (m3):",
  format(
    precipitation_volume_m3,
    scientific = FALSE,
    big.mark = ","
  ),
  "\n"
)

cat(
  "Total observed discharge volume (m3):",
  format(
    total_discharge_volume_m3,
    scientific = FALSE,
    big.mark = ","
  ),
  "\n"
)

cat(
  "Direct runoff volume (m3):",
  format(
    direct_runoff_volume_m3,
    scientific = FALSE,
    big.mark = ","
  ),
  "\n"
)

cat(
  "Estimated baseflow volume (m3):",
  format(
    estimated_baseflow_volume_m3,
    scientific = FALSE,
    big.mark = ","
  ),
  "\n"
)

cat(
  "Direct runoff depth (mm):",
  direct_runoff_depth_mm,
  "\n"
)

cat(
  "Runoff coefficient:",
  runoff_coefficient,
  "\n"
)

cat(
  "Runoff percentage:",
  runoff_percent,
  "\n"
)

cat(
  "Peak observed discharge (m3/s):",
  peak_discharge_m3s,
  "\n"
)

cat(
  "Peak hourly mean discharge (m3/s):",
  peak_hourly_discharge_m3s,
  "\n"
)

cat(
  "Centroid-to-peak lag (hours):",
  centroid_to_peak_lag_hr,
  "\n"
)

cat(
  "Peak-to-peak lag (hours):",
  peak_to_peak_lag_hr,
  "\n"
)

cat("\n========================================\n")
cat("FINAL NETWORK RESULTS\n")
cat("========================================\n")

print(
  network_summary,
  width = Inf
)

print(
  strahler_summary,
  n = Inf,
  width = Inf
)

cat(
  "\nDrainage density (km/km2):",
  drainage_density_km_km2,
  "\n"
)

cat(
  "Longest network path (km):",
  longest_network_path_km,
  "\n"
)

cat(
  "Routing alpha (hours/km):",
  alpha_hr_per_km,
  "\n"
)

cat(
  "Maximum cumulative delay (hours):",
  maximum_cumulative_time_hr,
  "\n"
)

cat("\n========================================\n")
cat("FINAL FIRST-ORDER RESPONSE RESULTS\n")
cat("========================================\n")

cat(
  "\nFirst-order reaches:",
  order1_total_reaches,
  "\n"
)

cat(
  "First-order percent of network:",
  order1_percent_network,
  "\n"
)

cat(
  "Mean pulse at hour 219 (mm):",
  order1_mean_pulse_219,
  "\n"
)

cat(
  "Mean pulse at hour 225 (mm):",
  order1_mean_pulse_225,
  "\n"
)

cat(
  "Mean pulse decline (%):",
  order1_pulse_decline_percent,
  "\n"
)

cat(
  "Final inactivity hour:",
  order1_final_inactive_hour,
  "\n"
)

cat(
  "Final inactivity time:",
  format_utc(order1_final_inactive_time),
  "UTC\n"
)

cat(
  "Final transition duration (hours):",
  order1_transition_duration_hr,
  "\n"
)

cat("\n========================================\n")
cat("MASTER SCIENTIFIC METRICS TABLE\n")
cat("========================================\n")

print(
  metrics,
  n = Inf,
  width = Inf
)

# ------------------------------------------------------------
# 20. Final confirmation
# ------------------------------------------------------------

cat("\n========================================\n")
cat("SCIENTIFIC SUMMARY METRICS COMPLETE\n")
cat("========================================\n")

cat(
  "\nTotal scientific metrics:",
  nrow(metrics),
  "\n"
)

cat("\nExported files:\n")

print(exported_files)

cat("\nALL SCIENTIFIC VERIFICATIONS PASSED\n")
cat("MASTER METRICS CSV VERIFIED\n")
cat("ORIGINAL HYDROLOGICAL DATA UNCHANGED\n")
cat("ORIGINAL ANIMATION OUTPUTS UNCHANGED\n")
cat("READY FOR FINAL REPORT FIGURES\n")

cat("========================================\n")