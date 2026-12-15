
# ============================================================
# GEOG 576 - Final Project
# Noyo River Watershed
# Phase 4 - Effective Precipitation
# Emelyn Balbuena
# ============================================================

library(tidyverse)

# ------------------------------------------------------------
# 1. Define project paths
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
# 2. Import selected storm and hourly event data
# ------------------------------------------------------------

storm <- read_csv(
  file.path(data_dir, "Selected_Storm_Summary.csv"),
  show_col_types = FALSE
)

hourly_event <- read_csv(
  file.path(data_dir, "Noyo_2010_Hourly_Event_Data.csv"),
  show_col_types = FALSE
)

# ------------------------------------------------------------
# 3. Define hydrological parameters
# ------------------------------------------------------------

selected_event_id <- 1226

watershed_area_m2 <- 273052007

runoff_coefficient <- storm$runoff_ratio

# ------------------------------------------------------------
# 4. Verify input data
# ------------------------------------------------------------

stopifnot(
  nrow(storm) == 1,
  storm$event_id == selected_event_id,
  length(runoff_coefficient) == 1,
  is.finite(runoff_coefficient),
  runoff_coefficient >= 0,
  runoff_coefficient <= 1,
  nrow(hourly_event) == 297,
  all(hourly_event$event_id == selected_event_id),
  !anyNA(hourly_event$time),
  !anyDuplicated(hourly_event$time),
  !anyNA(hourly_event$precip_mm),
  !anyNA(hourly_event$discharge_m3s),
  !anyNA(hourly_event$within_storm),
  all(is.finite(hourly_event$precip_mm)),
  all(hourly_event$precip_mm >= 0)
)

hourly_event <- hourly_event %>%
  arrange(time)

stopifnot(
  all(as.numeric(
    diff(hourly_event$time),
    units = "hours"
  ) == 1)
)

# ------------------------------------------------------------
# 5. Calculate effective precipitation
# ------------------------------------------------------------

effective_event <- hourly_event %>%
  mutate(
    runoff_coefficient = runoff_coefficient,
    
    effective_precip_mm =
      precip_mm * runoff_coefficient,
    
    effective_precip_in =
      effective_precip_mm / 25.4,
    
    remaining_precip_mm =
      precip_mm - effective_precip_mm,
    
    precipitation_volume_m3 =
      (precip_mm / 1000) * watershed_area_m2,
    
    effective_runoff_volume_m3 =
      (effective_precip_mm / 1000) *
      watershed_area_m2,
    
    cumulative_precip_mm =
      cumsum(precip_mm),
    
    cumulative_effective_precip_mm =
      cumsum(effective_precip_mm),
    
    cumulative_effective_runoff_m3 =
      cumsum(effective_runoff_volume_m3)
  )

# ------------------------------------------------------------
# 6. Calculate event totals
# ------------------------------------------------------------

total_precip_mm <- sum(
  effective_event$precip_mm
)

total_effective_precip_mm <- sum(
  effective_event$effective_precip_mm
)

total_remaining_precip_mm <- sum(
  effective_event$remaining_precip_mm
)

total_precip_volume_m3 <- sum(
  effective_event$precipitation_volume_m3
)

total_effective_runoff_m3 <- sum(
  effective_event$effective_runoff_volume_m3
)

calculated_runoff_ratio <-
  total_effective_runoff_m3 /
  total_precip_volume_m3

# ------------------------------------------------------------
# 7. Verify effective precipitation calculations
# ------------------------------------------------------------

mass_balance_error_mm <- abs(
  total_precip_mm -
    total_effective_precip_mm -
    total_remaining_precip_mm
)

ratio_difference <- abs(
  calculated_runoff_ratio -
    runoff_coefficient
)

missing_effective_precip <- sum(
  is.na(effective_event$effective_precip_mm)
)

negative_effective_precip <- sum(
  effective_event$effective_precip_mm < 0
)

effective_exceeds_precip <- sum(
  effective_event$effective_precip_mm >
    effective_event$precip_mm + 1e-10
)

zero_rainfall_nonzero_effective <- sum(
  effective_event$precip_mm == 0 &
    effective_event$effective_precip_mm != 0
)

recession_precip_mm <- sum(
  effective_event$precip_mm[
    !effective_event$within_storm
  ]
)

verification_passed <- (
  nrow(effective_event) == 297 &&
    missing_effective_precip == 0 &&
    negative_effective_precip == 0 &&
    effective_exceeds_precip == 0 &&
    zero_rainfall_nonzero_effective == 0 &&
    mass_balance_error_mm < 1e-8 &&
    ratio_difference < 1e-10 &&
    abs(total_precip_mm - 250.9) < 0.01 &&
    recession_precip_mm < 1e-8
)

# ------------------------------------------------------------
# 8. Create verification summary
# ------------------------------------------------------------

effective_precip_summary <- tibble(
  event_id = selected_event_id,
  hourly_records = nrow(effective_event),
  watershed_area_m2 = watershed_area_m2,
  runoff_coefficient = runoff_coefficient,
  runoff_percent = runoff_coefficient * 100,
  total_precip_mm = total_precip_mm,
  total_effective_precip_mm =
    total_effective_precip_mm,
  total_remaining_precip_mm =
    total_remaining_precip_mm,
  total_precip_volume_m3 =
    total_precip_volume_m3,
  total_effective_runoff_m3 =
    total_effective_runoff_m3,
  calculated_runoff_ratio =
    calculated_runoff_ratio,
  peak_hourly_precip_mm =
    max(effective_event$precip_mm),
  peak_hourly_effective_precip_mm =
    max(effective_event$effective_precip_mm),
  missing_effective_precip =
    missing_effective_precip,
  negative_effective_precip =
    negative_effective_precip,
  effective_exceeds_precip =
    effective_exceeds_precip,
  zero_rainfall_nonzero_effective =
    zero_rainfall_nonzero_effective,
  recession_precip_mm =
    recession_precip_mm,
  mass_balance_error_mm =
    mass_balance_error_mm,
  ratio_difference = ratio_difference,
  verification_passed = verification_passed
)

# ------------------------------------------------------------
# 9. Display results
# ------------------------------------------------------------

cat("\n========================================\n")
cat("NOYO EFFECTIVE PRECIPITATION ANALYSIS\n")
cat("========================================\n")

cat("Selected storm ID:",
    selected_event_id, "\n")

cat("Hourly records:",
    nrow(effective_event), "\n")

cat("Watershed area (m2):",
    watershed_area_m2, "\n")

cat("Runoff coefficient:",
    format(runoff_coefficient, digits = 15),
    "\n")

cat("Runoff percentage:",
    round(runoff_coefficient * 100, 6),
    "%\n")

cat("Total precipitation (mm):",
    round(total_precip_mm, 4), "\n")

cat("Total effective precipitation (mm):",
    round(total_effective_precip_mm, 4), "\n")

cat("Remaining precipitation (mm):",
    round(total_remaining_precip_mm, 4), "\n")

cat("Total precipitation volume (m3):",
    round(total_precip_volume_m3, 2), "\n")

cat("Total effective runoff volume (m3):",
    round(total_effective_runoff_m3, 2), "\n")

cat("Calculated runoff ratio:",
    format(calculated_runoff_ratio, digits = 15),
    "\n")

cat("Peak hourly precipitation (mm):",
    max(effective_event$precip_mm), "\n")

cat("Peak hourly effective precipitation (mm):",
    round(max(effective_event$effective_precip_mm), 4),
    "\n")

cat("\nQUALITY CONTROL\n")

cat("Missing effective precipitation:",
    missing_effective_precip, "\n")

cat("Negative effective precipitation:",
    negative_effective_precip, "\n")

cat("Effective precipitation exceeds rainfall:",
    effective_exceeds_precip, "\n")

cat("Nonzero effective precipitation during dry hours:",
    zero_rainfall_nonzero_effective, "\n")

cat("Precipitation outside storm period (mm):",
    recession_precip_mm, "\n")

cat("Mass balance error (mm):",
    mass_balance_error_mm, "\n")

cat("Runoff coefficient difference:",
    ratio_difference, "\n")

cat("\nOverall verification:",
    ifelse(
      verification_passed,
      "PASSED",
      "REVIEW REQUIRED"
    ),
    "\n")

cat("========================================\n")

# ------------------------------------------------------------
# 10. Export verified results
# ------------------------------------------------------------

if (!verification_passed) {
  stop("Verification failed. Review results before exporting.")
}

write_csv(
  effective_event,
  file.path(
    data_dir,
    "Noyo_2010_Effective_Precipitation.csv"
  )
)

saveRDS(
  effective_event,
  file.path(
    data_dir,
    "Noyo_2010_Effective_Precipitation.rds"
  )
)

write_csv(
  effective_precip_summary,
  file.path(
    output_dir,
    "Noyo_2010_Effective_Precipitation_Verification.csv"
  )
)

cat("\nFiles successfully exported.\n")

cat("\n========================================\n")
cat("PHASE 4 - EFFECTIVE PRECIPITATION COMPLETE\n")
cat("========================================\n")
