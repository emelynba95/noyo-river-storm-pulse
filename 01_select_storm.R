# ============================================================
# GEOG 576 - FINAL PROJECT
# NOYO RIVER WATERSHED
# 01 - STORM SELECTION
# Emelyn Balbuena
# December 2026
# ============================================================

library(tidyverse)
library(lubridate)

# ------------------------------------------------------------
# 1. Define project folders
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
# 2. Import previous iterative event calculations
# ------------------------------------------------------------

all_event_results <- read_csv(
  file.path(project_dir, "data", "inputs", "Noyo_Full_Iterative_Event_Calculations.csv"),
  show_col_types = FALSE
)

# Verify number of events

stopifnot(nrow(all_event_results) == 2134)

# ------------------------------------------------------------
# 3. Identify the five largest precipitation events
# ------------------------------------------------------------

top5_candidates <- all_event_results %>%
  arrange(desc(total_precip_in)) %>%
  slice_head(n = 5)

# ------------------------------------------------------------
# 4. Evaluate storm suitability
# ------------------------------------------------------------

storm_selection <- top5_candidates %>%
  filter(
    full_window_covered == TRUE,
    gaps_over_30_min == 0,
    recession_truncated == FALSE,
    !is.na(runoff_ratio),
    !is.na(lag_hours)
  ) %>%
  arrange(desc(total_precip_in))

stopifnot(nrow(storm_selection) > 0)

# ------------------------------------------------------------
# 5. Select final project storm
# ------------------------------------------------------------

selected_storm <- storm_selection %>%
  slice_head(n = 1)

stopifnot(selected_storm$event_id == 1226)

# ------------------------------------------------------------
# 6. Create selected storm summary
# ------------------------------------------------------------

selected_storm_summary <- selected_storm %>%
  select(
    rank,
    event_id,
    start_event,
    end_event,
    analysis_start,
    analysis_end,
    duration_hours,
    total_precip_in,
    peak_precip_in,
    peak_precip_time,
    rainfall_centroid,
    peak_q_cfs,
    peak_q_time,
    lag_hours,
    runoff_ratio,
    runoff_percent,
    full_window_covered,
    gaps_over_30_min,
    recession_truncated
  )

# ------------------------------------------------------------
# 7. Save final project files
# ------------------------------------------------------------

write_csv(
  top5_candidates,
  file.path(output_dir, "Storm_Selection_Candidates.csv")
)

write_csv(
  selected_storm_summary,
  file.path(data_dir, "Selected_Storm_Summary.csv")
)

saveRDS(
  selected_storm,
  file.path(data_dir, "Selected_Storm.rds")
)

# ------------------------------------------------------------
# 8. Display verification results
# ------------------------------------------------------------

print(selected_storm_summary, width = Inf)

cat("\n========================================\n")
cat("STORM SELECTION COMPLETE\n")
cat("Selected event ID:", selected_storm$event_id, "\n")
cat("Precipitation rank:", selected_storm$rank, "\n")
cat("Output files saved to:", project_dir, "\n")
cat("Previous assignment files remain unchanged.\n")
cat("========================================\n")

# ============================================================
# END OF SCRIPT
# ============================================================