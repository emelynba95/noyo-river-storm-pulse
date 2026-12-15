# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 10: Final Storm Pulse Animation
# Professor Feedback: Improved Text Readability
# Emelyn Balbuena
# ============================================================

library(tidyverse)
library(sf)
library(ggplot2)
library(patchwork)
library(ragg)
library(gifski)
library(av)
library(scales)

# ------------------------------------------------------------
# 1. Rendering settings
# ------------------------------------------------------------

render_mode <- "full"

preview_hour <- 165
preview_hours <- c(165, 225, 226, 230)

frame_width <- 1920
frame_height <- 1080
fps <- 10

# ------------------------------------------------------------
# 2. Project directories
# ------------------------------------------------------------

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

data_dir <- file.path(project_dir, "data")
output_dir <- file.path(project_dir, "outputs")
figure_dir <- file.path(project_dir, "figures")

frame_dir <- file.path(output_dir, "animation_frames")

dir.create(
  figure_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  frame_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 3. Load verified animation data
# ------------------------------------------------------------

states <- readRDS(
  file.path(data_dir, "Noyo_Animation_States.rds")
)

timeline <- readRDS(
  file.path(data_dir, "Noyo_Animation_Timeline.rds")
) %>%
  dplyr::arrange(display_hour)

event <- readRDS(
  file.path(data_dir, "Noyo_2010_Effective_Precipitation.rds")
)

verification <- readr::read_csv(
  file.path(output_dir, "Noyo_Animation_State_Verification.csv"),
  show_col_types = FALSE
)

order1 <- readRDS(
  file.path(data_dir, "Noyo_Order1_Hourly_Activity.rds")
)

stopifnot(
  nrow(order1) == 424,
  !anyDuplicated(order1$display_hour),
  setequal(order1$display_hour, timeline$display_hour),
  all(order1$total_reaches == 1369),
  all(is.finite(order1$mean_pulse_mm)),
  all(order1$mean_pulse_mm >= 0),
  all(order1$active_percent >= 0),
  all(order1$active_percent <= 100),
  all(order1$returned_inactive_percent >= 0),
  all(order1$returned_inactive_percent <= 100)
)

cat("\nFIRST-ORDER ACTIVITY DATA VERIFIED\n")

# ------------------------------------------------------------
# 4. Load spatial network
# ------------------------------------------------------------

gpkg_path <- file.path(
  data_dir,
  "Noyo_Final_Project.gpkg"
)

network <- sf::st_read(
  gpkg_path,
  layer = "Noyo_Final_Reaches_Corrected",
  quiet = TRUE
) %>%
  dplyr::select(reach_id, strahler_order)

gage <- sf::st_read(
  gpkg_path,
  layer = "Noyo_Gage_Outlet_Point",
  quiet = TRUE
)

# ------------------------------------------------------------
# 5. Verify visualization inputs
# ------------------------------------------------------------

stopifnot(
  nrow(network) == 2737,
  nrow(timeline) == 424,
  nrow(states) == 1160488,
  isTRUE(verification$verification_passed[1]),
  setequal(network$reach_id, unique(states$reach_id)),
  !anyNA(states$pulse_value_mm),
  sf::st_crs(network) == sf::st_crs(gage),
  sf::st_crs(network)$epsg == 26910,
  sum(network$strahler_order == 1) == 1369
)

cat("\nVISUALIZATION INPUTS VERIFIED\n")

# ------------------------------------------------------------
# 6. Hydrological reference values
# ------------------------------------------------------------

event_start <- min(timeline$display_time)

max_display_hour <- max(timeline$display_hour)

observed <- timeline %>%
  dplyr::filter(observed_data_available)

observed_end_hour <- max(observed$display_hour) + 1

reference_lag_hr <- 125.135213232372

runoff_coefficient <- 0.375948040664609

outlet_reach_id <- 1481

rainfall_centroid <- as.POSIXct(
  "2010-01-21 04:36:53",
  tz = "UTC"
)

centroid_hour <- as.numeric(
  difftime(
    rainfall_centroid,
    event_start,
    units = "hours"
  )
)

original_peak_time <- as.POSIXct(
  "2010-01-26 09:45:00",
  tz = "UTC"
)

original_peak_hour <- as.numeric(
  difftime(
    original_peak_time,
    event_start,
    units = "hours"
  )
)

peak_q <- observed %>%
  dplyr::slice_max(
    discharge_m3s,
    n = 1,
    with_ties = FALSE
  )

maximum_q <- max(observed$discharge_m3s)

maximum_precip <- max(observed$precip_mm)

maximum_pulse <- max(event$effective_precip_mm)

total_precip_mm <- sum(event$precip_mm)

# First-order final cessation

order1_final_active_hour <- max(
  order1$display_hour[
    order1$active_reaches > 0
  ]
)

order1_final_inactive_hour <-
  order1_final_active_hour + 1

stopifnot(
  order1_final_active_hour == 229,
  order1_final_inactive_hour == 230,
  all(
    order1$active_reaches[
      order1$display_hour >=
        order1_final_inactive_hour
    ] == 0
  )
)

# ------------------------------------------------------------
# 7. Final dark color palette
# ------------------------------------------------------------

# Original background and scientific colors preserved.

C_BG <- "#091321"
C_PANEL <- "#101F30"

C_TEXT <- "#EAF4FF"

# Pure white for smaller informational lettering.

C_MUTED <- "#FFFFFF"

# Original extended-period shading preserved.

C_SHADE <- "#9EB5C9"

C_GRID <- "#2B4156"
C_INACTIVE <- "#253D50"

C_PULSE_LOW <- "#16899D"
C_PULSE_MID <- "#24D6CC"
C_PULSE_HIGH <- "#A0FFF0"

C_Q <- "#4AC8E5"
C_RAIN <- "#519FD3"

C_CURSOR <- "#F4C978"
C_PEAK <- "#FFAD69"
C_LAG <- "#C5B6F0"

# ------------------------------------------------------------
# 8. Improved typography
# ------------------------------------------------------------

dark_theme <- theme_minimal(
  base_family = "sans",
  base_size = 11
) +
  theme(
    plot.background = element_rect(
      fill = C_PANEL,
      color = NA
    ),
    
    panel.background = element_rect(
      fill = C_PANEL,
      color = NA
    ),
    
    panel.grid.major = element_line(
      color = C_GRID,
      linewidth = 0.25
    ),
    
    panel.grid.minor = element_blank(),
    
    plot.title = element_text(
      color = C_TEXT,
      face = "bold",
      size = 13
    ),
    
    plot.subtitle = element_text(
      color = C_MUTED,
      size = 10,
      lineheight = 1.15
    ),
    
    axis.title = element_text(
      color = C_MUTED,
      size = 11
    ),
    
    axis.text = element_text(
      color = C_MUTED,
      size = 11
    ),
    
    legend.background = element_rect(
      fill = C_PANEL,
      color = NA
    ),
    
    legend.box.background = element_rect(
      fill = C_PANEL,
      color = NA
    ),
    
    legend.key = element_rect(
      fill = C_PANEL,
      color = NA
    ),
    
    legend.title = element_text(
      color = C_MUTED,
      size = 11
    ),
    
    legend.text = element_text(
      color = C_MUTED,
      size = 11
    ),
    
    plot.margin = margin(7, 10, 7, 10)
  )

# ------------------------------------------------------------
# 9. Corrected synchronized time axis
# ------------------------------------------------------------

time_breaks <- seq(
  0,
  max_display_hour,
  by = 72
)

time_labels <- format(
  event_start + time_breaks * 3600,
  "%b %d",
  tz = "UTC"
)

# Half-hour padding preserves the first precipitation bar.

time_axis_limits <- c(
  -0.5,
  max_display_hour + 0.5
)

total_bar_width <- 0.90
effective_bar_width <- 0.60

# ------------------------------------------------------------
# 10. Precipitation plotting verification
# ------------------------------------------------------------

stopifnot(
  !anyNA(observed$precip_mm),
  !anyNA(observed$effective_precip_mm),
  all(is.finite(observed$precip_mm)),
  all(is.finite(observed$effective_precip_mm)),
  all(observed$precip_mm >= 0),
  all(observed$effective_precip_mm >= 0),
  all(
    observed$effective_precip_mm <=
      observed$precip_mm + 1e-10
  )
)

total_boundary_errors <- sum(
  observed$display_hour -
    total_bar_width / 2 <
    time_axis_limits[1] |
    
    observed$display_hour +
    total_bar_width / 2 >
    time_axis_limits[2]
)

effective_boundary_errors <- sum(
  observed$display_hour -
    effective_bar_width / 2 <
    time_axis_limits[1] |
    
    observed$display_hour +
    effective_bar_width / 2 >
    time_axis_limits[2]
)

stopifnot(
  total_boundary_errors == 0,
  effective_boundary_errors == 0
)

cat("\nPRECIPITATION PLOTTING VERIFICATION\n")

cat(
  "Total precipitation records:",
  nrow(observed),
  "\n"
)

cat(
  "Total precipitation boundary errors:",
  total_boundary_errors,
  "\n"
)

cat(
  "Effective precipitation boundary errors:",
  effective_boundary_errors,
  "\n"
)

cat("PRECIPITATION PLOTTING BOUNDARIES: PASSED\n")

# ------------------------------------------------------------
# 11. Strahler stream-order symbology
# ------------------------------------------------------------

order_widths <- c(
  "1" = 0.25,
  "2" = 0.40,
  "3" = 0.58,
  "4" = 0.80,
  "5" = 1.10,
  "6" = 1.50
)

network <- network %>%
  dplyr::mutate(
    stream_order = factor(
      strahler_order,
      levels = 1:6
    )
  )

# ------------------------------------------------------------
# 12. Enlarged map extent
# ------------------------------------------------------------

network_bbox <- sf::st_bbox(network)

xmin <- as.numeric(network_bbox["xmin"])
xmax <- as.numeric(network_bbox["xmax"])

ymin <- as.numeric(network_bbox["ymin"])
ymax <- as.numeric(network_bbox["ymax"])

map_width <- xmax - xmin
map_height <- ymax - ymin

map_xlim <- c(
  xmin - map_width * 0.025,
  xmax + map_width * 0.025
)

map_ylim <- c(
  ymin - map_height * 0.09,
  ymax + map_height * 0.07
)

# ------------------------------------------------------------
# 13. Cartographic reference elements
# ------------------------------------------------------------

# NAD83 / UTM Zone 10N
# EPSG: 26910
# Horizontal units: meters

scale_length_m <- 5000

scale_x <- xmin + map_width * 0.025

scale_y <- ymin - map_height * 0.045

scale_tick <- map_height * 0.012

north_x <- xmax - map_width * 0.025

north_y <- ymax - map_height * 0.025

north_length <- map_height * 0.09

# North arrow represents projected grid north.

# ------------------------------------------------------------
# 14. Organize animation states by hour
# ------------------------------------------------------------

states_by_hour <- split(
  states,
  states$display_hour
)

# Preserve small positive pulse values in displayed statistics.

format_pulse <- function(value) {
  
  if (value == 0) {
    
    return("0.000")
    
  } else if (value < 0.001) {
    
    return(
      formatC(
        value,
        format = "e",
        digits = 2
      )
    )
    
  } else if (value < 0.01) {
    
    return(sprintf("%.5f", value))
    
  } else {
    
    return(sprintf("%.3f", value))
    
  }
}

# ------------------------------------------------------------
# 15. Create individual animation frame
# ------------------------------------------------------------

create_frame <- function(current_hour) {
  
  current <- timeline %>%
    dplyr::filter(display_hour == current_hour)
  
  current_states <-
    states_by_hour[[as.character(current_hour)]]
  
  current_order1 <- order1 %>%
    dplyr::filter(display_hour == current_hour)
  
  stopifnot(
    nrow(current) == 1,
    nrow(current_states) == 2737,
    nrow(current_order1) == 1
  )
  
  current_states <- current_states %>%
    dplyr::select(
      reach_id,
      pulse_value_mm,
      pulse_active,
      pulse_arrived
    )
  
  frame_network <- network %>%
    dplyr::left_join(
      current_states,
      by = "reach_id"
    )
  
  active_network <- frame_network %>%
    dplyr::filter(pulse_active)
  
  active_count <- sum(current_states$pulse_active)
  
  active_percent <-
    active_count / nrow(network) * 100
  
  outlet_value <- current_states %>%
    dplyr::filter(reach_id == outlet_reach_id) %>%
    dplyr::pull(pulse_value_mm)
  
  # ----------------------------------------------------------
  # First-order stream activity statistics
  # ----------------------------------------------------------
  
  order1_active_count <-
    current_order1$active_reaches
  
  order1_total_count <-
    current_order1$total_reaches
  
  order1_active_percent <-
    current_order1$active_percent
  
  order1_returned_percent <-
    current_order1$returned_inactive_percent
  
  order1_mean_pulse <-
    current_order1$mean_pulse_mm
  
  # Cross-check statistics against mapped reaches.
  
  frame_order1 <- frame_network %>%
    dplyr::filter(strahler_order == 1)
  
  stopifnot(
    nrow(frame_order1) == order1_total_count,
    
    sum(frame_order1$pulse_active) ==
      order1_active_count,
    
    abs(
      mean(frame_order1$pulse_value_mm) -
        order1_mean_pulse
    ) < 1e-10
  )
  
  order1_activity_label <- paste0(
    "Order 1: ",
    format(
      order1_active_count,
      big.mark = ",",
      trim = TRUE
    ),
    "/",
    format(
      order1_total_count,
      big.mark = ",",
      trim = TRUE
    ),
    " active (",
    sprintf("%.1f", order1_active_percent),
    "%) | Mean pulse: ",
    format_pulse(order1_mean_pulse),
    " mm"
  )
  
  order1_inactive_label <- paste0(
    "Order 1 previously active, now inactive: ",
    sprintf("%.1f", order1_returned_percent),
    "%"
  )
  
  current_timestamp <- format(
    current$display_time,
    "%B %d, %Y | %H:%M UTC",
    tz = "UTC"
  )
  
  progress_percent <-
    current_hour / max_display_hour * 100
  
  # ==========================================================
  # PANEL 1: LARGE NETWORK PULSE MAP
  # ==========================================================
  
  p_map <- ggplot() +
    
    geom_sf(
      data = network,
      aes(linewidth = stream_order),
      color = C_INACTIVE,
      lineend = "round"
    ) +
    
    geom_sf(
      data = active_network,
      aes(linewidth = stream_order),
      color = C_PULSE_MID,
      alpha = 0.18,
      lineend = "round",
      show.legend = FALSE
    ) +
    
    geom_sf(
      data = active_network,
      aes(
        color = pulse_value_mm,
        linewidth = stream_order
      ),
      lineend = "round"
    ) +
    
    geom_sf(
      data = gage,
      color = "#FFE3B3",
      fill = C_PEAK,
      shape = 21,
      size = 3.5,
      stroke = 0.7
    ) +
    
    # Metric scale bar
    
    annotate(
      "segment",
      x = scale_x,
      xend = scale_x + scale_length_m,
      y = scale_y,
      yend = scale_y,
      color = C_MUTED,
      linewidth = 0.65
    ) +
    
    annotate(
      "segment",
      x = scale_x,
      xend = scale_x,
      y = scale_y - scale_tick,
      yend = scale_y + scale_tick,
      color = C_MUTED,
      linewidth = 0.55
    ) +
    
    annotate(
      "segment",
      x = scale_x + scale_length_m,
      xend = scale_x + scale_length_m,
      y = scale_y - scale_tick,
      yend = scale_y + scale_tick,
      color = C_MUTED,
      linewidth = 0.55
    ) +
    
    annotate(
      "text",
      x = scale_x + scale_length_m / 2,
      y = scale_y + scale_tick * 2,
      label = "5 km",
      color = C_MUTED,
      size = 3.6
    ) +
    
    # Grid north arrow
    
    annotate(
      "segment",
      x = north_x,
      xend = north_x,
      y = north_y - north_length,
      yend = north_y,
      color = C_TEXT,
      linewidth = 0.65,
      arrow = grid::arrow(
        type = "closed",
        length = grid::unit(0.12, "inches")
      )
    ) +
    
    annotate(
      "text",
      x = north_x,
      y = north_y + map_height * 0.035,
      label = "GN",
      color = C_TEXT,
      size = 3.6,
      fontface = "bold"
    ) +
    
    scale_linewidth_manual(
      name = "Strahler order",
      values = order_widths,
      drop = FALSE
    ) +
    
    scale_color_gradientn(
      name = "Routed pulse (mm)",
      colors = c(
        C_PULSE_LOW,
        C_PULSE_MID,
        C_PULSE_HIGH
      ),
      limits = c(0, maximum_pulse),
      breaks = c(0, 1, 2, maximum_pulse),
      labels = scales::label_number(
        accuracy = 0.01
      ),
      oob = scales::squish
    ) +
    
    coord_sf(
      xlim = map_xlim,
      ylim = map_ylim,
      expand = FALSE,
      datum = NA
    ) +
    
    labs(
      title = "01 / NETWORK PULSE",
      
      subtitle = paste0(
        "Lagged effective precipitation | ",
        format(
          active_count,
          big.mark = ",",
          trim = TRUE
        ),
        " active reaches (",
        round(active_percent, 1),
        "%)",
        "\n",
        order1_activity_label,
        "\n",
        order1_inactive_label
      ),
      
      caption = paste0(
        "Amber point: USGS gage 11468500",
        "  |  GN: Grid north",
        "\n",
        "Pulse intensity represents lagged ",
        "effective precipitation, not reach discharge."
      )
    ) +
    
    dark_theme +
    
    theme(
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      
      plot.background = element_rect(
        fill = C_PANEL,
        color = NA
      ),
      
      panel.background = element_rect(
        fill = C_PANEL,
        color = NA
      ),
      
      plot.title = element_text(
        size = 15,
        face = "bold",
        color = C_TEXT
      ),
      
      # Larger, pure-white network statistics.
      
      plot.subtitle = element_text(
        color = C_MUTED,
        size = 11,
        face = "bold",
        lineheight = 1.2
      ),
      
      legend.position = "bottom",
      
      legend.box = "horizontal",
      
      legend.margin = margin(0, 2, 0, 2),
      
      legend.box.margin = margin(0, 0, 0, 0),
      
      legend.spacing.x = grid::unit(0.10, "cm"),
      
      legend.key.height = grid::unit(0.30, "cm"),
      
      legend.key.width = grid::unit(0.40, "cm"),
      
      plot.caption = element_text(
        color = C_MUTED,
        size = 10,
        hjust = 0
      )
    ) +
    
    guides(
      linewidth = guide_legend(
        order = 1,
        nrow = 1,
        title.position = "top",
        override.aes = list(
          color = C_MUTED
        )
      ),
      
      color = guide_colorbar(
        order = 2,
        title.position = "top",
        barwidth = grid::unit(3.6, "cm"),
        barheight = grid::unit(0.30, "cm")
      )
    )
  
  # ==========================================================
  # PANEL 2: OBSERVED DISCHARGE
  # ==========================================================
  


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
  # PANEL 3: HOURLY PRECIPITATION
  # ==========================================================
  
  p_rain <- ggplot(
    observed,
    aes(
      x = display_hour,
      y = precip_mm
    )
  ) +
    
    annotate(
      "rect",
      xmin = observed_end_hour,
      xmax = time_axis_limits[2],
      ymin = -Inf,
      ymax = Inf,
      fill = C_SHADE,
      alpha = 0.07
    ) +
    
    # Total precipitation
    
    geom_col(
      fill = C_RAIN,
      width = total_bar_width,
      alpha = 0.85
    ) +
    
    # Effective precipitation
    
    geom_col(
      aes(y = effective_precip_mm),
      fill = C_PULSE_MID,
      width = effective_bar_width
    ) +
    
    geom_vline(
      xintercept = centroid_hour,
      color = C_LAG,
      linetype = "dotted",
      linewidth = 0.5
    ) +
    
    geom_vline(
      xintercept = current_hour,
      color = C_CURSOR,
      linewidth = 0.75
    ) +
    
    scale_x_continuous(
      limits = time_axis_limits,
      breaks = time_breaks,
      labels = time_labels,
      expand = expansion(mult = 0)
    ) +
    
    scale_y_reverse(
      limits = c(
        maximum_precip * 1.15,
        0
      ),
      expand = expansion(mult = 0)
    ) +
    
    labs(
      title = "03 / HOURLY PRECIPITATION",
      
      subtitle = "Blue: total | Teal: effective",
      
      x = "Date (UTC)",
      
      y = "Precipitation (mm)"
    ) +
    
    dark_theme
  
  # ==========================================================
  # PANEL 4: DYNAMIC STORM STATISTICS
  # ==========================================================
  
  q_display <- if (
    isTRUE(current$observed_data_available)
  ) {
    
    sprintf("%.2f", current$discharge_m3s)
    
  } else {
    
    "N/A"
  }
  
  rain_display <- if (
    isTRUE(current$observed_data_available)
  ) {
    
    sprintf("%.2f", current$precip_mm)
    
  } else {
    
    "N/A"
  }
  
  status_data <- tibble(
    x = c(
      0.5,
      1.5,
      2.5,
      3.5
    ),
    
    value = c(
      paste0(
        round(active_percent, 1),
        "%"
      ),
      
      q_display,
      
      rain_display,
      
      sprintf("%.2f", outlet_value)
    ),
    
    label = c(
      "Active network",
      "Q (m3/s)",
      "Rain (mm)",
      "Outlet pulse (mm)"
    ),
    
    color = c(
      C_PULSE_HIGH,
      C_Q,
      C_RAIN,
      C_PULSE_HIGH
    )
  )
  
  p_stats <- ggplot() +
    
    geom_text(
      data = status_data,
      aes(
        x = x,
        y = 0.68,
        label = value,
        color = color
      ),
      size = 5,
      fontface = "bold"
    ) +
    
    # Larger pure-white status labels.
    
    geom_text(
      data = status_data,
      aes(
        x = x,
        y = 0.25,
        label = label
      ),
      color = C_MUTED,
      size = 3.6
    ) +
    
    scale_color_identity() +
    
    scale_x_continuous(
      limits = c(0, 4),
      expand = expansion(mult = 0)
    ) +
    
    scale_y_continuous(
      limits = c(0, 1),
      expand = expansion(mult = 0)
    ) +
    
    labs(
      title = "LIVE STORM ROUTING STATUS"
    ) +
    
    theme_void() +
    
    theme(
      plot.background = element_rect(
        fill = C_PANEL,
        color = NA
      ),
      
      panel.background = element_rect(
        fill = C_PANEL,
        color = NA
      ),
      
      plot.title = element_text(
        color = C_PULSE_MID,
        size = 10,
        face = "bold"
      ),
      
      plot.margin = margin(7, 7, 7, 7)
    )
  
  # ==========================================================
  # PANEL 5: ANIMATION PROGRESS BAR
  # ==========================================================
  
  p_progress <- ggplot() +
    
    annotate(
      "rect",
      xmin = 0,
      xmax = max_display_hour,
      ymin = 0.10,
      ymax = 0.27,
      fill = C_INACTIVE
    ) +
    
    annotate(
      "rect",
      xmin = 0,
      xmax = current_hour,
      ymin = 0.10,
      ymax = 0.27,
      fill = C_PULSE_MID
    ) +
    
    annotate(
      "point",
      x = current_hour,
      y = 0.185,
      color = C_CURSOR,
      size = 2.2
    ) +
    
    annotate(
      "text",
      x = 0,
      y = 0.72,
      label = paste0(
        "ELAPSED HOUR ",
        current_hour,
        " / ",
        max_display_hour
      ),
      hjust = 0,
      color = C_CURSOR,
      size = 3.6
    ) +
    
    annotate(
      "text",
      x = max_display_hour,
      y = 0.72,
      label = paste0(
        round(progress_percent, 1),
        "% COMPLETE"
      ),
      hjust = 1,
      color = C_MUTED,
      size = 3.6
    ) +
    
    scale_x_continuous(
      limits = c(0, max_display_hour),
      expand = expansion(mult = 0.005)
    ) +
    
    scale_y_continuous(
      limits = c(0, 1),
      expand = expansion(mult = 0)
    ) +
    
    theme_void() +
    
    theme(
      plot.background = element_rect(
        fill = C_BG,
        color = NA
      ),
      
      panel.background = element_rect(
        fill = C_BG,
        color = NA
      ),
      
      plot.margin = margin(2, 10, 2, 10)
    )
  
  # ==========================================================
  # Observation availability status
  # ==========================================================
  
  observation_status <- if (
    isTRUE(current$observed_data_available)
  ) {
    
    "Event observation window"
    
  } else {
    
    paste0(
      "Extended routing window | ",
      "Event observations unavailable"
    )
  }
  
  # ==========================================================
  # Assemble seamless dark layout
  # ==========================================================
  
  map_grob <- grid::grobTree(
    
    grid::rectGrob(
      gp = grid::gpar(
        fill = C_PANEL,
        col = NA
      )
    ),
    
    ggplot2::ggplotGrob(p_map)
  )
  
  map_panel <- patchwork::wrap_elements(
    full = map_grob,
    clip = FALSE
  ) +
    
    theme(
      plot.background = element_rect(
        fill = C_PANEL,
        color = NA
      ),
      
      panel.background = element_rect(
        fill = C_PANEL,
        color = NA
      ),
      
      plot.margin = margin(0, 0, 0, 0)
    )
  
  right_panel <- (
    
    p_q /
      p_rain /
      p_stats
    
  ) +
    
    patchwork::plot_layout(
      heights = c(
        1,
        1,
        0.38
      )
    ) +
    
    patchwork::plot_annotation(
      theme = theme(
        plot.background = element_rect(
          fill = C_PANEL,
          color = NA
        )
      )
    )
  
  # Original map-to-graph proportions preserved.
  
  main_layout <- (
    
    map_panel |
      right_panel
    
  ) +
    
    patchwork::plot_layout(
      widths = c(
        1.50,
        1.00
      )
    )
  
  combined_plot <- (
    
    main_layout /
      p_progress
    
  ) +
    
    patchwork::plot_layout(
      heights = c(
        1,
        0.055
      )
    ) +
    
    patchwork::plot_annotation(
      
      title = "NOYO RIVER WATERSHED",
      
      subtitle = paste0(
        "STORM PULSE THROUGH A ",
        "SYNTHETIC STREAM NETWORK",
        "\n",
        current_timestamp,
        "  |  ",
        observation_status
      ),
      
      caption = paste0(
        "EMELYN BALBUENA  |  GEOG 576  |  ",
        "SAN DIEGO STATE UNIVERSITY",
        "\n",
        "USGS discharge | Open-Meteo ",
        "precipitation | 1 m DEM",
        "\n",
        "Runoff coefficient: ",
        round(runoff_coefficient * 100, 2),
        "%  |  Total precipitation: ",
        round(total_precip_mm, 1),
        " mm  |  Maximum routing delay: ",
        round(reference_lag_hr, 2),
        " h",
        "\n",
        "Shaded graph region: extended ",
        "routing period without event observations."
      ),
      
      theme = theme(
        plot.background = element_rect(
          fill = C_BG,
          color = NA
        ),
        
        plot.title = element_text(
          color = C_TEXT,
          face = "bold",
          size = 24
        ),
        
        plot.subtitle = element_text(
          color = C_PULSE_MID,
          size = 11,
          lineheight = 1.2
        ),
        
        # Larger, pure-white footer lettering.
        
        plot.caption = element_text(
          color = C_MUTED,
          size = 10,
          hjust = 0,
          lineheight = 1.15
        ),
        
        plot.margin = margin(
          12, 14, 10, 14
        )
      )
    )
  
  return(combined_plot)
}

# ------------------------------------------------------------
# 16. Render high-resolution PNG frame
# ------------------------------------------------------------

render_frame <- function(
    current_hour,
    output_file
) {
  
  frame_plot <- create_frame(current_hour)
  
  ragg::agg_png(
    filename = output_file,
    width = frame_width,
    height = frame_height,
    units = "px",
    res = 144,
    background = C_BG
  )
  
  tryCatch(
    
    {
      
      grid::grid.newpage()
      
      grid::grid.rect(
        gp = grid::gpar(
          fill = C_BG,
          col = NA
        )
      )
      
      print(
        frame_plot,
        newpage = FALSE
      )
      
    },
    
    finally = grDevices::dev.off()
  )
  
  invisible(output_file)
}

# ------------------------------------------------------------
# 17. Final readability preview mode
# ------------------------------------------------------------

if (render_mode == "preview") {
  
  cat("\n========================================\n")
  cat("FINAL READABILITY PREVIEW MODE\n")
  cat("========================================\n")
  
  cat(
    "\nSecondary font color:",
    C_MUTED,
    "\n"
  )
  
  cat(
    "Preview hours:",
    paste(preview_hours, collapse = ", "),
    "\n"
  )
  
  preview_warnings <- character()
  
  preview_files <- character()
  
  for (h in preview_hours) {
    
    preview_file <- file.path(
      figure_dir,
      sprintf(
        "Noyo_Final_Annotation_Preview_%03d.png",
        h
      )
    )
    
    cat(
      "\nRendering preview hour:",
      h,
      "\n"
    )
    
    withCallingHandlers(
      
      render_frame(
        current_hour = h,
        output_file = preview_file
      ),
      
      warning = function(w) {
        
        preview_warnings <<- c(
          preview_warnings,
          paste0(
            "Hour ",
            h,
            ": ",
            conditionMessage(w)
          )
        )
        
        invokeRestart("muffleWarning")
      }
    )
    
    stopifnot(
      file.exists(preview_file),
      file.info(preview_file)$size > 0
    )
    
    preview_files <- c(
      preview_files,
      preview_file
    )
    
    cat(
      "Preview saved:",
      preview_file,
      "\n"
    )
  }
  
  cat("\n========================================\n")
  cat("FINAL READABILITY PREVIEW STATISTICS\n")
  cat("========================================\n")
  
  print(
    order1 %>%
      dplyr::filter(
        display_hour %in% preview_hours
      ) %>%
      dplyr::select(
        display_hour,
        total_reaches,
        active_reaches,
        active_percent,
        returned_inactive_percent,
        mean_pulse_mm
      ),
    n = Inf,
    width = Inf
  )
  
  cat(
    "\nPreview rendering warnings:",
    length(preview_warnings),
    "\n"
  )
  
  if (length(preview_warnings) > 0) {
    
    print(unique(preview_warnings))
    
    stop(
      "Review preview warnings before full rendering."
    )
    
  } else {
    
    cat("\n========================================\n")
    cat("ALL FOUR READABILITY PREVIEWS: PASSED\n")
    cat("ORIGINAL MP4 AND GIF UNCHANGED\n")
    cat("ORIGINAL ANIMATION STATES UNCHANGED\n")
    cat("========================================\n")
  }
  
  cat("\nPreview files:\n")
  
  print(preview_files)
  
  if (.Platform$OS.type == "windows") {
    
    shell.exec(
      normalizePath(
        preview_files[1],
        winslash = "\\",
        mustWork = TRUE
      )
    )
  }
}

# ------------------------------------------------------------
# 18. Full animation mode
# ------------------------------------------------------------

if (render_mode == "full") {
  
  frame_files <- file.path(
    frame_dir,
    sprintf(
      "frame_%04d.png",
      timeline$frame_id
    )
  )
  
  cat("\nRENDERING FULL FINAL ANIMATION\n")
  
  rendering_warnings <- character()
  
  for (i in seq_len(nrow(timeline))) {
    
    withCallingHandlers(
      
      render_frame(
        current_hour = timeline$display_hour[i],
        output_file = frame_files[i]
      ),
      
      warning = function(w) {
        
        rendering_warnings <<- c(
          rendering_warnings,
          paste0(
            "Frame ",
            i,
            ": ",
            conditionMessage(w)
          )
        )
        
        invokeRestart("muffleWarning")
      }
    )
    
    if (
      i %% 10 == 0 ||
      i == nrow(timeline)
    ) {
      
      cat(
        "Rendered",
        i,
        "of",
        nrow(timeline),
        "frames\n"
      )
    }
  }
  
  stopifnot(
    all(file.exists(frame_files)),
    all(file.info(frame_files)$size > 0)
  )
  
  # ----------------------------------------------------------
  # Rendering warning verification
  # ----------------------------------------------------------
  
  cat(
    "\nTotal frame rendering warnings:",
    length(rendering_warnings),
    "\n"
  )
  
  if (length(rendering_warnings) > 0) {
    
    warning_file <- file.path(
      output_dir,
      "Noyo_Animation_Rendering_Warnings.txt"
    )
    
    writeLines(
      rendering_warnings,
      warning_file
    )
    
    print(head(rendering_warnings, 10))
    
    stop(
      paste0(
        "Rendering warnings detected. ",
        "Review the warning log before encoding."
      )
    )
    
  } else {
    
    cat("FRAME RENDERING VERIFICATION: PASSED\n")
  }
  
  # ----------------------------------------------------------
  # MP4 export
  # ----------------------------------------------------------
  
  mp4_file <- file.path(
    output_dir,
    "Noyo_Storm_Animation.mp4"
  )
  
  av::av_encode_video(
    input = frame_files,
    output = mp4_file,
    framerate = fps,
    codec = "libx264"
  )
  
  # ----------------------------------------------------------
  # GIF export
  # ----------------------------------------------------------
  
  gif_file <- file.path(
    output_dir,
    "Noyo_Storm_Animation.gif"
  )
  
  gifski::gifski(
    png_files = frame_files,
    gif_file = gif_file,
    width = 1280,
    height = 720,
    delay = 1 / fps,
    loop = TRUE,
    progress = TRUE
  )
  
  # ----------------------------------------------------------
  # Static fallback figure
  # ----------------------------------------------------------
  
  static_file <- file.path(
    figure_dir,
    "Noyo_Storm_Animation_Static.png"
  )
  
  render_frame(
    current_hour = preview_hour,
    output_file = static_file
  )
  
  # ----------------------------------------------------------
  # Verify final animation outputs
  # ----------------------------------------------------------
  
  stopifnot(
    file.exists(mp4_file),
    file.exists(gif_file),
    file.exists(static_file),
    file.info(mp4_file)$size > 0,
    file.info(gif_file)$size > 0,
    file.info(static_file)$size > 0
  )
  
  cat("\n========================================\n")
  cat("FINAL STORM ANIMATION COMPLETE\n")
  cat("========================================\n")
  
  cat(
    "\nTotal frames:",
    nrow(timeline),
    "\n"
  )
  
  cat(
    "\nAnimation duration (seconds):",
    nrow(timeline) / fps,
    "\n"
  )
  
  cat(
    "\nMP4:\n",
    mp4_file,
    "\n"
  )
  
  cat(
    "\nGIF:\n",
    gif_file,
    "\n"
  )
  
  cat(
    "\nStatic figure:\n",
    static_file,
    "\n"
  )
  
  cat("\nALL ANIMATION OUTPUTS VERIFIED\n")
}
