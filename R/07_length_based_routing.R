# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 07: Length-Based Stream Network Routing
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
# 2. Load corrected stream network and storm data
# ------------------------------------------------------------

reaches <- read_csv(
  file.path(data_dir, "Noyo_Final_Reaches_Corrected.csv"),
  show_col_types = FALSE
)

effective_precip <- readRDS(
  file.path(data_dir, "Noyo_2010_Effective_Precipitation.rds")
)

outlet_reach_id <- 1481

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
  !anyNA(reaches$to_node),
  !anyDuplicated(reaches$from_node)
)

# ------------------------------------------------------------
# 4. Identify downstream reach connections
# ------------------------------------------------------------

reaches$downstream_index <- match(
  reaches$to_node,
  reaches$from_node
)

reaches$downstream_reach_id <- reaches$reach_id[
  reaches$downstream_index
]

outlet_index <- match(
  outlet_reach_id,
  reaches$reach_id
)

stopifnot(
  !is.na(outlet_index),
  is.na(reaches$downstream_index[outlet_index]),
  sum(is.na(reaches$downstream_index)) == 1
)

# ------------------------------------------------------------
# 5. Calculate cumulative distance to outlet
# ------------------------------------------------------------

n_reaches <- nrow(reaches)

distance_to_outlet <- rep(NA_real_, n_reaches)

distance_to_outlet[outlet_index] <-
  reaches$length_m[outlet_index]

iteration <- 0

while (anyNA(distance_to_outlet)) {
  
  iteration <- iteration + 1
  
  unresolved <- which(is.na(distance_to_outlet))
  
  downstream <- reaches$downstream_index[unresolved]
  
  ready <- unresolved[
    !is.na(downstream) &
      !is.na(distance_to_outlet[downstream])
  ]
  
  if (length(ready) == 0) {
    stop(
      "Routing failed: disconnected reaches or a network cycle."
    )
  }
  
  distance_to_outlet[ready] <-
    reaches$length_m[ready] +
    distance_to_outlet[
      reaches$downstream_index[ready]
    ]
}

# ------------------------------------------------------------
# 6. Store upstream, downstream and midpoint distances
# ------------------------------------------------------------

reaches <- reaches %>%
  mutate(
    distance_upstream_m = distance_to_outlet,
    
    distance_downstream_m =
      distance_upstream_m - length_m,
    
    distance_midpoint_m =
      distance_downstream_m + length_m / 2,
    
    distance_upstream_km =
      distance_upstream_m / 1000,
    
    distance_midpoint_km =
      distance_midpoint_m / 1000
  )

# ------------------------------------------------------------
# 7. Calculate normalized routing coefficients
# ------------------------------------------------------------

max_network_distance <- max(
  reaches$distance_upstream_m
)

reaches <- reaches %>%
  mutate(
    routing_coefficient_upstream =
      distance_upstream_m / max_network_distance,
    
    routing_coefficient_downstream =
      distance_downstream_m / max_network_distance,
    
    routing_coefficient_midpoint =
      distance_midpoint_m / max_network_distance
  )

# ------------------------------------------------------------
# 8. Establish downstream routing sequence
# ------------------------------------------------------------

reaches <- reaches %>%
  arrange(desc(distance_upstream_m)) %>%
  mutate(
    routing_sequence = row_number()
  )

# ------------------------------------------------------------
# 9. Verify network routing
# ------------------------------------------------------------

outlet <- reaches %>%
  filter(reach_id == outlet_reach_id)

downstream_match <- match(
  reaches$downstream_reach_id,
  reaches$reach_id
)

connected <- which(!is.na(downstream_match))

connection_errors <- sum(
  abs(
    reaches$distance_downstream_m[connected] -
      reaches$distance_upstream_m[
        downstream_match[connected]
      ]
  ) > 0.000001
)

sequence_errors <- sum(
  reaches$routing_sequence[connected] >=
    reaches$routing_sequence[
      downstream_match[connected]
    ]
)

verification_passed <-
  nrow(reaches) == 2737 &&
  !anyNA(reaches$distance_upstream_m) &&
  all(reaches$distance_downstream_m >= -0.000001) &&
  all(reaches$routing_coefficient_midpoint >= 0) &&
  all(reaches$routing_coefficient_midpoint <= 1) &&
  abs(outlet$distance_downstream_m) < 0.000001 &&
  connection_errors == 0 &&
  sequence_errors == 0

# ------------------------------------------------------------
# 10. Create verification summary
# ------------------------------------------------------------

routing_summary <- tibble(
  total_reaches = nrow(reaches),
  
  routed_reaches =
    sum(!is.na(reaches$distance_upstream_m)),
  
  unresolved_reaches =
    sum(is.na(reaches$distance_upstream_m)),
  
  outlet_reach_id = outlet_reach_id,
  
  outlet_reach_length_m = outlet$length_m,
  
  outlet_distance_m =
    outlet$distance_downstream_m,
  
  total_stream_length_km =
    sum(reaches$length_m) / 1000,
  
  maximum_network_distance_km =
    max_network_distance / 1000,
  
  mean_midpoint_distance_km =
    mean(reaches$distance_midpoint_km),
  
  minimum_routing_coefficient =
    min(reaches$routing_coefficient_midpoint),
  
  maximum_routing_coefficient =
    max(reaches$routing_coefficient_midpoint),
  
  routing_iterations = iteration,
  
  connection_errors = connection_errors,
  
  sequence_errors = sequence_errors,
  
  hourly_storm_records = nrow(effective_precip),
  
  verification_passed = verification_passed
)

# ------------------------------------------------------------
# 11. Print results
# ------------------------------------------------------------

cat("\n========================================\n")
cat("LENGTH-BASED ROUTING VERIFICATION\n")
cat("========================================\n\n")

print(routing_summary, width = Inf)

cat("\nCORRECTED OUTLET REACH\n\n")

outlet %>%
  select(
    reach_id,
    strahler_order,
    length_m,
    distance_upstream_m,
    distance_downstream_m,
    routing_coefficient_downstream
  ) %>%
  print(width = Inf)

cat("\nFIVE MOST DISTANT REACHES\n\n")

reaches %>%
  select(
    reach_id,
    strahler_order,
    length_m,
    distance_upstream_km,
    routing_coefficient_midpoint
  ) %>%
  slice_head(n = 5) %>%
  print(width = Inf)

if (!verification_passed) {
  stop("Routing verification failed.")
}

# ------------------------------------------------------------
# 12. Save verified routing data
# ------------------------------------------------------------

# Remove temporary row indices after sorting

reaches <- reaches %>%
  select(-downstream_index)

write_csv(
  reaches,
  file.path(
    data_dir,
    "Noyo_Length_Based_Routing.csv"
  )
)

saveRDS(
  reaches,
  file.path(
    data_dir,
    "Noyo_Length_Based_Routing.rds"
  )
)

write_csv(
  routing_summary,
  file.path(
    output_dir,
    "Noyo_Length_Based_Routing_Verification.csv"
  )
)

cat("\n========================================\n")
cat("OVERALL ROUTING VERIFICATION: PASSED\n")
cat("LENGTH-BASED ROUTING SCRIPT COMPLETE\n")
cat("========================================\n")