# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 08: Temporal Routing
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
# 2. Load verified routing data
# ------------------------------------------------------------

reaches <- readRDS(
  file.path(
    data_dir,
    "Noyo_Length_Based_Routing.rds"
  )
)

effective_precip <- readRDS(
  file.path(
    data_dir,
    "Noyo_2010_Effective_Precipitation.rds"
  )
)

outlet_reach_id <- 1481

reference_lag_hr <- 125.135213232372

# ------------------------------------------------------------
# 3. Verify input data
# ------------------------------------------------------------

stopifnot(
  nrow(reaches) == 2737,
  n_distinct(reaches$reach_id) == 2737,
  nrow(effective_precip) == 297,
  all(is.finite(reaches$length_m)),
  all(reaches$length_m > 0),
  !anyNA(reaches$from_node),
  !anyNA(reaches$to_node)
)

# ------------------------------------------------------------
# 4. Calculate effective travel-time coefficient
# ------------------------------------------------------------

max_path_m <- max(
  reaches$distance_upstream_m
)

alpha_hr_per_m <-
  reference_lag_hr / max_path_m

# Alpha is a visualization scaling parameter.
# It is not a measured physical channel velocity.

# ------------------------------------------------------------
# 5. Calculate individual reach travel times
# ------------------------------------------------------------

reaches <- reaches %>%
  mutate(
    travel_time_hr =
      alpha_hr_per_m * length_m,
    
    is_headwater =
      !from_node %in% to_node,
    
    is_outlet =
      reach_id == outlet_reach_id
  ) %>%
  arrange(routing_sequence)

stopifnot(
  sum(reaches$is_headwater) == 1369,
  sum(reaches$is_outlet) == 1,
  all(reaches$travel_time_hr > 0)
)

# ------------------------------------------------------------
# 6. Identify upstream reaches
# ------------------------------------------------------------

upstream_indices <- lapply(
  reaches$from_node,
  function(node) {
    which(reaches$to_node == node)
  }
)

# ------------------------------------------------------------
# 7. Calculate cumulative travel times
# ------------------------------------------------------------

n_reaches <- nrow(reaches)

cumulative_time_hr <- rep(
  NA_real_,
  n_reaches
)

upstream_arrival_hr <- rep(
  NA_real_,
  n_reaches
)

for (i in seq_len(n_reaches)) {
  
  upstream <- upstream_indices[[i]]
  
  # Headwater reach
  
  if (length(upstream) == 0) {
    
    upstream_arrival_hr[i] <- 0
    
    cumulative_time_hr[i] <-
      reaches$travel_time_hr[i]
    
  } else {
    
    # Confirm upstream reaches have been processed
    
    if (anyNA(cumulative_time_hr[upstream])) {
      
      stop(
        paste(
          "Unprocessed upstream reach:",
          reaches$reach_id[i]
        )
      )
    }
    
    # Professor's maximum upstream arrival rule
    
    upstream_arrival_hr[i] <- max(
      cumulative_time_hr[upstream]
    )
    
    cumulative_time_hr[i] <-
      upstream_arrival_hr[i] +
      reaches$travel_time_hr[i]
  }
}

# ------------------------------------------------------------
# 8. Store temporal routing attributes
# ------------------------------------------------------------

reaches <- reaches %>%
  mutate(
    upstream_arrival_hr =
      upstream_arrival_hr,
    
    cumulative_time_hr =
      cumulative_time_hr,
    
    cumulative_time_days =
      cumulative_time_hr / 24,
    
    cumulative_time_rounded_hr =
      round(cumulative_time_hr),
    
    upstream_reach_count =
      lengths(upstream_indices)
  )

# Fractional cumulative times will be retained
# for hourly signal interpolation.
# Rounded values are retained for comparison.

# ------------------------------------------------------------
# 9. Verify cumulative routing calculations
# ------------------------------------------------------------

junction_errors <- 0

for (i in seq_len(n_reaches)) {
  
  upstream <- upstream_indices[[i]]
  
  expected_time <- if (length(upstream) == 0) {
    
    reaches$travel_time_hr[i]
    
  } else {
    
    max(
      reaches$cumulative_time_hr[upstream]
    ) +
      reaches$travel_time_hr[i]
  }
  
  if (
    abs(
      reaches$cumulative_time_hr[i] -
      expected_time
    ) > 0.000001
  ) {
    
    junction_errors <- junction_errors + 1
  }
}

# ------------------------------------------------------------
# 10. Verify outlet arrival time
# ------------------------------------------------------------

outlet <- reaches %>%
  filter(is_outlet)

maximum_cumulative_time_hr <- max(
  reaches$cumulative_time_hr
)

outlet_lag_difference_hr <- abs(
  outlet$cumulative_time_hr -
    reference_lag_hr
)

verification_passed <-
  nrow(reaches) == 2737 &&
  !anyNA(reaches$cumulative_time_hr) &&
  all(is.finite(reaches$cumulative_time_hr)) &&
  all(reaches$cumulative_time_hr > 0) &&
  sum(reaches$is_headwater) == 1369 &&
  junction_errors == 0 &&
  abs(
    outlet$cumulative_time_hr -
      maximum_cumulative_time_hr
  ) < 0.000001 &&
  outlet_lag_difference_hr < 0.000001

# ------------------------------------------------------------
# 11. Create verification summary
# ------------------------------------------------------------

temporal_summary <- tibble(
  
  total_reaches = nrow(reaches),
  
  headwater_reaches =
    sum(reaches$is_headwater),
  
  outlet_reach_id =
    outlet_reach_id,
  
  maximum_network_path_m =
    max_path_m,
  
  reference_lag_hr =
    reference_lag_hr,
  
  alpha_hr_per_m =
    alpha_hr_per_m,
  
  alpha_hr_per_km =
    alpha_hr_per_m * 1000,
  
  minimum_reach_travel_time_hr =
    min(reaches$travel_time_hr),
  
  maximum_reach_travel_time_hr =
    max(reaches$travel_time_hr),
  
  mean_reach_travel_time_hr =
    mean(reaches$travel_time_hr),
  
  minimum_cumulative_time_hr =
    min(reaches$cumulative_time_hr),
  
  mean_cumulative_time_hr =
    mean(reaches$cumulative_time_hr),
  
  maximum_cumulative_time_hr =
    maximum_cumulative_time_hr,
  
  maximum_cumulative_time_days =
    maximum_cumulative_time_hr / 24,
  
  outlet_cumulative_time_hr =
    outlet$cumulative_time_hr,
  
  outlet_lag_difference_hr =
    outlet_lag_difference_hr,
  
  unresolved_reaches =
    sum(is.na(reaches$cumulative_time_hr)),
  
  junction_errors =
    junction_errors,
  
  verification_passed =
    verification_passed
)

# ------------------------------------------------------------
# 12. Print verification results
# ------------------------------------------------------------

cat("\n========================================\n")
cat("TEMPORAL ROUTING VERIFICATION\n")
cat("========================================\n\n")

print(
  temporal_summary,
  width = Inf
)

cat("\nCORRECTED OUTLET REACH\n\n")

outlet %>%
  select(
    reach_id,
    strahler_order,
    length_m,
    travel_time_hr,
    upstream_arrival_hr,
    cumulative_time_hr,
    cumulative_time_days
  ) %>%
  print(width = Inf)

cat("\nFIVE EARLIEST ARRIVAL REACHES\n\n")

reaches %>%
  arrange(cumulative_time_hr) %>%
  select(
    reach_id,
    strahler_order,
    is_headwater,
    length_m,
    travel_time_hr,
    cumulative_time_hr
  ) %>%
  slice_head(n = 5) %>%
  print(width = Inf)

cat("\nFIVE LATEST ARRIVAL REACHES\n\n")

reaches %>%
  arrange(desc(cumulative_time_hr)) %>%
  select(
    reach_id,
    strahler_order,
    length_m,
    travel_time_hr,
    cumulative_time_hr
  ) %>%
  slice_head(n = 5) %>%
  print(width = Inf)

if (!verification_passed) {
  
  stop("Temporal routing verification failed.")
}

# ------------------------------------------------------------
# 13. Save temporal routing data
# ------------------------------------------------------------

write_csv(
  reaches,
  file.path(
    data_dir,
    "Noyo_Temporal_Routing.csv"
  )
)

saveRDS(
  reaches,
  file.path(
    data_dir,
    "Noyo_Temporal_Routing.rds"
  )
)

write_csv(
  temporal_summary,
  file.path(
    output_dir,
    "Noyo_Temporal_Routing_Verification.csv"
  )
)

cat("\n========================================\n")
cat("OVERALL TEMPORAL ROUTING: PASSED\n")
cat("TEMPORAL ROUTING SCRIPT COMPLETE\n")
cat("========================================\n")