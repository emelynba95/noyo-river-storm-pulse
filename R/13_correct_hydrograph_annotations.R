stop("Development-only script: excluded from reproduction. Do not run.")

# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 13: Correct Hydrograph Annotation Placement
# Emelyn Balbuena
# ============================================================

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

script_path <- file.path(
  project_dir,
  "R",
  "10_create_animation.R"
)

stopifnot(file.exists(script_path))

# ------------------------------------------------------------
# 1. Read existing animation script
# ------------------------------------------------------------

original_script <- readLines(
  script_path,
  warn = FALSE,
  encoding = "UTF-8"
)

# ------------------------------------------------------------
# 2. Locate Panel 02
# ------------------------------------------------------------

panel_start <- grep(
  "^\\s*p_q <- ggplot\\(",
  original_script
)

panel_end <- grep(
  "PANEL 3: HOURLY PRECIPITATION",
  original_script,
  fixed = TRUE
)

stopifnot(
  length(panel_start) == 1,
  length(panel_end) == 1,
  panel_end > panel_start
)

# ------------------------------------------------------------
# 3. Complete corrected Panel 02
# ------------------------------------------------------------

corrected_panel <- r"{

  p_q <- ggplot(
    observed,
    aes(
      x = display_hour,
      y = discharge_m3s
    )
  ) +

    # Extended routing period

    annotate(
      "rect",
      xmin = observed_end_hour,
      xmax = time_axis_limits[2],
      ymin = -Inf,
      ymax = Inf,
      fill = C_SHADE,
      alpha = 0.07
    ) +

    # Observed discharge hydrograph

    geom_area(
      fill = C_Q,
      alpha = 0.14
    ) +

    geom_line(
      color = C_Q,
      linewidth = 0.75
    ) +

    # Rainfall centroid reference line

    geom_vline(
      xintercept = centroid_hour,
      color = C_LAG,
      linetype = "dotted",
      linewidth = 0.5
    ) +

    # Original discharge peak reference line

    geom_vline(
      xintercept = original_peak_hour,
      color = C_PEAK,
      linetype = "dotted",
      linewidth = 0.5
    ) +

    # Hourly discharge peak marker

    geom_point(
      data = peak_q,
      color = C_PEAK,
      size = 2.8
    ) +

    # Moving cursor drawn BEFORE text annotations

    geom_vline(
      xintercept = current_hour,
      color = C_CURSOR,
      linewidth = 0.75
    )

  # Current observed discharge marker

  if (isTRUE(current$observed_data_available)) {

    p_q <- p_q +

      geom_point(
        data = current,
        aes(
          x = display_hour,
          y = discharge_m3s
        ),
        inherit.aes = FALSE,
        color = C_CURSOR,
        size = 2.5
      )
  }

  # ----------------------------------------------------------
  # Lag arrow and protected text annotations
  # ----------------------------------------------------------

  p_q <- p_q +

    # Lag arrow retains exact hydrological reference positions

    annotate(
      "segment",
      x = centroid_hour,
      xend = original_peak_hour,
      y = maximum_q * 1.10,
      yend = maximum_q * 1.10,
      color = C_LAG,
      linewidth = 0.55,
      arrow = grid::arrow(
        ends = "both",
        length = grid::unit(0.07, "inches")
      )
    ) +

    # Rainfall centroid label
    # Shifted slightly left to prevent crowding

    annotate(
      "label",
      x = centroid_hour - 15,
      y = maximum_q * 1.43,
      label = "Rainfall centroid",
      color = C_LAG,
      fill = C_PANEL,
      size = 3.6,
      fontface = "bold",
      label.padding = grid::unit(0.12, "lines"),
      linewidth = 0
    ) +

    # Hourly peak label
    # Shifted slightly right to separate the two labels

    annotate(
      "label",
      x = peak_q$display_hour + 30,
      y = maximum_q * 1.43,
      label = paste0(
        "Hourly peak: ",
        sprintf("%.1f", maximum_q),
        " m\u00B3/s"
      ),
      color = C_PEAK,
      fill = C_PANEL,
      size = 3.6,
      fontface = "bold",
      label.padding = grid::unit(0.12, "lines"),
      linewidth = 0
    ) +

    # Lag label positioned above arrow
    # Navy background prevents cursor interference

    annotate(
      "label",
      x = mean(
        c(
          centroid_hour,
          original_peak_hour
        )
      ),
      y = maximum_q * 1.25,
      label = paste0(
        "Lag: ",
        sprintf("%.2f", reference_lag_hr),
        " h"
      ),
      color = C_LAG,
      fill = C_PANEL,
      size = 3.6,
      fontface = "bold",
      label.padding = grid::unit(0.12, "lines"),
      linewidth = 0
    ) +

    # Preserve synchronized horizontal timeline

    scale_x_continuous(
      limits = time_axis_limits,
      breaks = time_breaks,
      labels = time_labels,
      expand = expansion(mult = 0)
    ) +

    # Additional vertical space for annotations

    scale_y_continuous(
      limits = c(
        0,
        maximum_q * 1.60
      ),
      breaks = seq(0, 90, by = 30),
      expand = expansion(mult = 0)
    ) +

    labs(
      title = "02 / OBSERVED DISCHARGE",

      subtitle = paste0(
        "Hourly mean Q | ",
        "Lag based on original 15-min peak"
      ),

      x = NULL,

      y = expression(Discharge~(m^3/s))
    ) +

    dark_theme

  # ==========================================================
}"

# ------------------------------------------------------------
# 4. Assemble complete updated Script 10
# ------------------------------------------------------------

corrected_lines <- strsplit(
  corrected_panel,
  "\n",
  fixed = TRUE
)[[1]]

updated_script <- c(
  original_script[
    seq_len(panel_start - 1)
  ],
  
  corrected_lines,
  
  original_script[
    panel_end:length(original_script)
  ]
)

# ------------------------------------------------------------
# 5. Ensure preview mode remains enabled
# ------------------------------------------------------------

render_setting <- grep(
  "^\\s*render_mode\\s*<-",
  updated_script
)

stopifnot(length(render_setting) == 1)

updated_script[render_setting] <-
  'render_mode <- "preview"'

# ------------------------------------------------------------
# 6. Update preview filenames
# ------------------------------------------------------------

updated_script <- gsub(
  "Noyo_Readability_Preview_",
  "Noyo_Final_Annotation_Preview_",
  updated_script,
  fixed = TRUE
)

# ------------------------------------------------------------
# 7. Verify R syntax before replacing Script 10
# ------------------------------------------------------------

parse(
  text = updated_script
)

cat("\nUPDATED SCRIPT SYNTAX: PASSED\n")

# ------------------------------------------------------------
# 8. Replace existing Script 10
# ------------------------------------------------------------

writeLines(
  updated_script,
  script_path,
  useBytes = TRUE
)

stopifnot(
  file.exists(script_path),
  file.info(script_path)$size > 0
)

# ------------------------------------------------------------
# 9. Final verification
# ------------------------------------------------------------

cat("\n========================================\n")
cat("HYDROGRAPH ANNOTATION CORRECTION COMPLETE\n")
cat("========================================\n")

cat("\nUpdated script:\n")
cat(script_path, "\n")

cat("\nChanges completed:\n")
cat("- Rainfall centroid label repositioned\n")
cat("- Hourly peak label repositioned\n")
cat("- Lag label repositioned\n")
cat("- Navy backgrounds added behind annotations\n")
cat("- Text drawn above moving cursor\n")
cat("- Additional vertical annotation space\n")
cat("- Correct cubic-meter discharge notation\n")

cat("\nPreserved:\n")
cat("- Original color palette\n")
cat("- Network map layout\n")
cat("- First-order stream statistics\n")
cat("- Hydrological calculations\n")
cat("- Original animation states\n")
cat("- Extended February timeline\n")
cat("- Existing MP4 and GIF\n")

cat("\nSCRIPT 10 UPDATED SUCCESSFULLY\n")
cat("PREVIEW MODE ENABLED\n")
cat("READY FOR VISUAL VERIFICATION\n")

cat("========================================\n")