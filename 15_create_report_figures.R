# ============================================================
# GEOG 576 - FINAL PROJECT
# Noyo River Watershed
# Script 15: Final Scientific Report Figures
# Revised following visual quality review
# Emelyn Balbuena
# San Diego State University
# ============================================================

library(tidyverse)
library(sf)
library(patchwork)
library(ragg)
library(scales)
library(grid)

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
figure_dir <- file.path(project_dir, "figures")

dir.create(
  figure_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# ------------------------------------------------------------
# 2. Load verified project data
# ------------------------------------------------------------

metrics <- read_csv(
  file.path(output_dir, "metrics.csv"),
  col_types = cols(.default = col_character())
)

hourly_data <- readRDS(
  file.path(
    data_dir,
    "Noyo_2010_Effective_Precipitation.rds"
  )
)

original_discharge <- read_csv(
  file.path(
    data_dir,
    "Noyo_2010_Storm_Discharge.csv"
  ),
  show_col_types = FALSE
)

order1_decline <- read_csv(
  file.path(
    output_dir,
    "Noyo_First_Order_Final_Decline.csv"
  ),
  show_col_types = FALSE
)

strahler_summary <- read_csv(
  file.path(
    output_dir,
    "Noyo_Strahler_Order_Summary.csv"
  ),
  show_col_types = FALSE
)

gpkg_path <- file.path(
  data_dir,
  "Noyo_Final_Project.gpkg"
)

reaches <- st_read(
  gpkg_path,
  layer = "Noyo_Final_Reaches_Corrected",
  quiet = TRUE
)

gage <- st_read(
  gpkg_path,
  layer = "Noyo_Gage_Outlet_Point",
  quiet = TRUE
)

# ------------------------------------------------------------
# 3. Metric retrieval functions
# ------------------------------------------------------------

get_metric <- function(metric_name) {
  
  result <- metrics$value[
    metrics$metric == metric_name
  ]
  
  stopifnot(length(result) == 1)
  
  result
}

get_number <- function(metric_name) {
  
  as.numeric(get_metric(metric_name))
}

get_time <- function(metric_name) {
  
  as.POSIXct(
    get_metric(metric_name),
    tz = "UTC"
  )
}

# ------------------------------------------------------------
# 4. Retrieve scientific results
# ------------------------------------------------------------

area_km2 <- get_number(
  "watershed_area_km2"
)

network_length <- get_number(
  "total_network_length"
)

total_reaches <- get_number(
  "total_reaches"
)

runoff_percent <- get_number(
  "runoff_percent"
)

total_precip <- get_number(
  "total_precipitation_mm"
)

total_effective <- get_number(
  "total_effective_precipitation"
)

maximum_precip <- get_number(
  "maximum_hourly_precipitation"
)

maximum_effective <- get_number(
  "maximum_effective_precipitation"
)

peak_precip_time <- get_time(
  "peak_precipitation_interval_start"
)

rainfall_centroid <- get_time(
  "rainfall_centroid"
)

peak_q_time <- get_time(
  "peak_observed_discharge_time"
)

peak_q <- get_number(
  "peak_observed_discharge_m3s"
)

lag_hr <- get_number(
  "centroid_to_peak_lag"
)

rainfall_end <- get_time(
  "rainfall_end"
)

analysis_start <- get_time(
  "analysis_start"
)

analysis_end <- get_time(
  "analysis_end"
)

total_q_volume <- get_number(
  "total_observed_discharge_volume"
)

direct_runoff <- get_number(
  "direct_runoff_volume"
)

baseflow_volume <- get_number(
  "estimated_baseflow_volume"
)

order1_count <- get_number(
  "first_order_reaches"
)

order1_decline_pct <- get_number(
  "mean_pulse_decline_percent"
)

# ------------------------------------------------------------
# 5. Verify all input data
# ------------------------------------------------------------

stopifnot(
  nrow(metrics) == 91,
  nrow(hourly_data) == 297,
  nrow(original_discharge) == 1189,
  nrow(reaches) == 2737,
  nrow(gage) == 1,
  nrow(order1_decline) == 12,
  nrow(strahler_summary) == 6,
  st_crs(reaches)$epsg == 26910,
  st_crs(gage)$epsg == 26910,
  all(st_is_valid(reaches)),
  !anyNA(hourly_data$precip_mm),
  !anyNA(hourly_data$effective_precip_mm),
  !anyNA(original_discharge$discharge_cfs),
  all(hourly_data$effective_precip_mm >= 0),
  all(
    hourly_data$effective_precip_mm <=
      hourly_data$precip_mm
  )
)

cat("\nALL FIGURE INPUTS VERIFIED\n")

# ------------------------------------------------------------
# 6. Visual identity
# ------------------------------------------------------------

C_BG <- "#091321"
C_PANEL <- "#101F30"
C_TEXT <- "#F4F8FC"
C_MUTED <- "#DCE8F2"
C_GRID <- "#2B4156"

C_TEAL <- "#24D6CC"
C_Q <- "#4AC8E5"
C_RAIN <- "#519FD3"
C_PEAK <- "#FFAD69"
C_LAG <- "#C5B6F0"
C_CURSOR <- "#F4C978"
C_INACTIVE <- "#253D50"

# Consistent Strahler colors and line widths

order_colors <- c(
  "1" = "#398FA3",
  "2" = "#36A7B5",
  "3" = "#30BAC4",
  "4" = "#24D6CC",
  "5" = "#6CE8DC",
  "6" = "#A0FFF0"
)

order_widths <- c(
  "1" = 0.25,
  "2" = 0.40,
  "3" = 0.60,
  "4" = 0.85,
  "5" = 1.15,
  "6" = 1.60
)

# ------------------------------------------------------------
# 7. Shared scientific figure theme
# ------------------------------------------------------------

report_theme <- theme_minimal(
  base_size = 14,
  base_family = "sans"
) +
  
  theme(
    plot.background = element_rect(
      fill = C_BG,
      color = NA
    ),
    
    panel.background = element_rect(
      fill = C_PANEL,
      color = NA
    ),
    
    text = element_text(
      color = C_TEXT
    ),
    
    plot.title = element_text(
      size = 23,
      face = "bold",
      color = C_TEXT,
      margin = margin(b = 8)
    ),
    
    plot.subtitle = element_text(
      size = 13,
      color = C_MUTED,
      lineheight = 1.15,
      margin = margin(b = 15)
    ),
    
    plot.caption = element_text(
      size = 10,
      color = C_MUTED,
      hjust = 0,
      lineheight = 1.15,
      margin = margin(t = 15)
    ),
    
    axis.title = element_text(
      color = C_TEXT,
      size = 13
    ),
    
    axis.text = element_text(
      color = C_TEXT,
      size = 11
    ),
    
    panel.grid.major = element_line(
      color = C_GRID,
      linewidth = 0.35
    ),
    
    panel.grid.minor = element_blank(),
    
    legend.background = element_rect(
      fill = C_BG,
      color = NA
    ),
    
    legend.key = element_rect(
      fill = C_BG,
      color = NA
    ),
    
    legend.text = element_text(
      color = C_TEXT,
      size = 11
    ),
    
    legend.title = element_text(
      color = C_TEXT,
      size = 12
    ),
    
    legend.position = "bottom",
    
    plot.margin = margin(
      22, 25, 22, 25
    )
  )

# ------------------------------------------------------------
# 8. High-resolution export function
# ------------------------------------------------------------

save_figure <- function(
    plot,
    filename,
    width = 12,
    height = 7
) {
  
  path <- file.path(
    figure_dir,
    filename
  )
  
  ggsave(
    filename = path,
    plot = plot,
    device = ragg::agg_png,
    width = width,
    height = height,
    units = "in",
    dpi = 300,
    bg = C_BG
  )
  
  stopifnot(
    file.exists(path),
    file.info(path)$size > 0
  )
  
  cat("\nFIGURE SAVED:", path, "\n")
  
  path
}

# ============================================================
# FIGURE 1
# CORRECTED STREAM NETWORK
# Revised horizontal Strahler legend
# ============================================================

reaches <- reaches %>%
  mutate(
    order_factor = factor(
      strahler_order,
      levels = 1:6
    )
  ) %>%
  arrange(strahler_order)

bbox <- st_bbox(reaches)

xmin <- as.numeric(bbox["xmin"])
xmax <- as.numeric(bbox["xmax"])
ymin <- as.numeric(bbox["ymin"])
ymax <- as.numeric(bbox["ymax"])

x_range <- xmax - xmin
y_range <- ymax - ymin

# Scale bar: 5 km in projected meters

scale_x <- xmin + x_range * 0.05
scale_y <- ymin - y_range * 0.08

# Grid north arrow

north_x <- xmax - x_range * 0.04
north_y <- ymax - y_range * 0.12

figure1 <- ggplot() +
  
  geom_sf(
    data = reaches,
    aes(
      linewidth = order_factor,
      color = order_factor
    )
  ) +
  
  geom_sf(
    data = gage,
    shape = 21,
    fill = C_PEAK,
    color = C_TEXT,
    size = 4,
    stroke = 0.8
  ) +
  
  scale_linewidth_manual(
    name = "Strahler order",
    values = order_widths,
    breaks = as.character(1:6)
  ) +
  
  scale_color_manual(
    values = order_colors,
    breaks = as.character(1:6),
    guide = "none"
  ) +
  
  # Revised legend:
  # Match the actual map colors and line widths.
  # Display orders 1-6 in a single horizontal row.
  
  guides(
    linewidth = guide_legend(
      nrow = 1,
      direction = "horizontal",
      override.aes = list(
        color = unname(order_colors),
        linewidth = unname(order_widths)
      )
    )
  ) +
  
  annotate(
    "segment",
    x = scale_x,
    xend = scale_x + 5000,
    y = scale_y,
    yend = scale_y,
    color = C_TEXT,
    linewidth = 0.8
  ) +
  
  annotate(
    "segment",
    x = c(scale_x, scale_x + 5000),
    xend = c(scale_x, scale_x + 5000),
    y = scale_y - y_range * 0.012,
    yend = scale_y + y_range * 0.012,
    color = C_TEXT,
    linewidth = 0.8
  ) +
  
  annotate(
    "text",
    x = scale_x + 2500,
    y = scale_y + y_range * 0.04,
    label = "5 km",
    color = C_TEXT,
    size = 4
  ) +
  
  annotate(
    "segment",
    x = north_x,
    xend = north_x,
    y = north_y,
    yend = north_y + y_range * 0.09,
    color = C_TEXT,
    linewidth = 0.8,
    arrow = grid::arrow(
      length = unit(0.18, "inches"),
      type = "closed"
    )
  ) +
  
  annotate(
    "text",
    x = north_x,
    y = north_y + y_range * 0.13,
    label = "GN",
    color = C_TEXT,
    fontface = "bold",
    size = 4.5
  ) +
  
  coord_sf(
    xlim = c(
      xmin - x_range * 0.06,
      xmax + x_range * 0.06
    ),
    ylim = c(
      ymin - y_range * 0.14,
      ymax + y_range * 0.10
    ),
    expand = FALSE,
    datum = NA
  ) +
  
  labs(
    title = "Noyo River | Stream Network",
    
    subtitle = sprintf(
      paste0(
        "%s directed reaches | %.2f km ",
        "of extracted channels | %.2f km\u00B2 basin"
      ),
      comma(total_reaches),
      network_length,
      area_km2
    ),
    
    caption = paste0(
      "Amber point: USGS gage 11468500 | ",
      "GN: Grid north\n",
      "1 m DEM | NAD83 / UTM Zone 10N | ",
      "Geomorphically calibrated stream network\n",
      "Emelyn Balbuena | GEOG 576 | ",
      "San Diego State University"
    )
  ) +
  
  report_theme +
  
  theme(
    axis.text = element_blank(),
    axis.title = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    
    legend.direction = "horizontal",
    
    legend.key.width = unit(
      0.38,
      "inches"
    ),
    
    legend.spacing.x = unit(
      0.08,
      "inches"
    )
  )

# ============================================================
# FIGURE 2
# OBSERVED DISCHARGE HYDROGRAPH
# Approved design retained without changes
# ============================================================

original_discharge <- original_discharge %>%
  arrange(time) %>%
  mutate(
    discharge_m3s =
      discharge_cfs * 0.028316846592
  )

stopifnot(
  abs(
    max(original_discharge$discharge_m3s) -
      peak_q
  ) < 1e-6
)

lag_midpoint <- rainfall_centroid +
  as.numeric(
    difftime(
      peak_q_time,
      rainfall_centroid,
      units = "secs"
    )
  ) / 2

figure2 <- ggplot(
  original_discharge,
  aes(
    x = time,
    y = discharge_m3s
  )
) +
  
  annotate(
    "rect",
    xmin = rainfall_end,
    xmax = analysis_end,
    ymin = -Inf,
    ymax = Inf,
    fill = C_MUTED,
    alpha = 0.06
  ) +
  
  geom_area(
    fill = C_Q,
    alpha = 0.18
  ) +
  
  geom_line(
    color = C_Q,
    linewidth = 0.8
  ) +
  
  geom_vline(
    xintercept = rainfall_centroid,
    color = C_LAG,
    linetype = "dotted",
    linewidth = 0.7
  ) +
  
  geom_vline(
    xintercept = peak_q_time,
    color = C_PEAK,
    linetype = "dotted",
    linewidth = 0.7
  ) +
  
  annotate(
    "point",
    x = peak_q_time,
    y = peak_q,
    color = C_PEAK,
    size = 4
  ) +
  
  annotate(
    "segment",
    x = rainfall_centroid,
    xend = peak_q_time,
    y = peak_q * 1.10,
    yend = peak_q * 1.10,
    color = C_LAG,
    linewidth = 0.7,
    arrow = grid::arrow(
      ends = "both",
      length = unit(0.12, "inches")
    )
  ) +
  
  annotate(
    "label",
    x = rainfall_centroid,
    y = peak_q * 1.43,
    label = "Rainfall centroid\nJan 21 | 04:36 UTC",
    color = C_LAG,
    fill = C_PANEL,
    fontface = "bold",
    size = 3.8,
    linewidth = 0
  ) +
  
  annotate(
    "label",
    x = peak_q_time,
    y = peak_q * 1.43,
    label = sprintf(
      "Observed peak: %.2f m\u00B3/s\nJan 26 | 09:45 UTC",
      peak_q
    ),
    color = C_PEAK,
    fill = C_PANEL,
    fontface = "bold",
    size = 3.8,
    linewidth = 0
  ) +
  
  annotate(
    "label",
    x = lag_midpoint,
    y = peak_q * 1.23,
    label = sprintf(
      "Lag: %.2f hours",
      lag_hr
    ),
    color = C_LAG,
    fill = C_PANEL,
    fontface = "bold",
    size = 4,
    linewidth = 0
  ) +
  
  scale_x_datetime(
    date_breaks = "2 days",
    date_labels = "%b %d",
    timezone = "UTC",
    expand = expansion(mult = 0.025)
  ) +
  
  scale_y_continuous(
    limits = c(0, peak_q * 1.65),
    breaks = seq(0, 120, by = 20),
    expand = expansion(mult = 0)
  ) +
  
  labs(
    title = "Noyo River | Observed Discharge",
    
    subtitle = sprintf(
      paste0(
        "January 17-29, 2010 | ",
        "15-minute USGS observations | ",
        "%.2f-hour centroid-to-peak lag"
      ),
      lag_hr
    ),
    
    x = "Date (UTC)",
    
    y = expression(
      Discharge~(m^3/s)
    ),
    
    caption = sprintf(
      paste0(
        "Integrated discharge: %.2f million m\u00B3 | ",
        "Estimated direct runoff: %.2f million m\u00B3\n",
        "Estimated baseflow: %.2f million m\u00B3 | ",
        "Shaded region: post-rainfall recession window\n",
        "Source: USGS gage 11468500 | ",
        "Emelyn Balbuena | GEOG 576"
      ),
      total_q_volume / 1e6,
      direct_runoff / 1e6,
      baseflow_volume / 1e6
    )
  ) +
  
  report_theme

# ============================================================
# FIGURE 3
# TOTAL AND EFFECTIVE PRECIPITATION
# Revised rainfall centroid annotation
# ============================================================

centroid_label <- paste0(
  "Rainfall centroid\n",
  format(
    rainfall_centroid,
    "%b %d | %H:%M UTC",
    tz = "UTC"
  )
)

figure3 <- ggplot(
  hourly_data,
  aes(x = time)
) +
  
  geom_col(
    aes(
      y = precip_mm,
      fill = "Total precipitation"
    ),
    width = 3600 * 0.90
  ) +
  
  geom_col(
    aes(
      y = effective_precip_mm,
      fill = "Effective precipitation"
    ),
    width = 3600 * 0.60
  ) +
  
  geom_vline(
    xintercept = rainfall_centroid,
    color = C_LAG,
    linetype = "dotted",
    linewidth = 0.7
  ) +
  
  annotate(
    "point",
    x = peak_precip_time,
    y = maximum_precip,
    color = C_PEAK,
    size = 3
  ) +
  
  annotate(
    "label",
    x = peak_precip_time + 3600 * 30,
    y = maximum_precip * 1.15,
    label = sprintf(
      paste0(
        "Maximum hourly rainfall: %.2f mm\n",
        "Maximum effective rainfall: %.2f mm"
      ),
      maximum_precip,
      maximum_effective
    ),
    color = C_PEAK,
    fill = C_PANEL,
    size = 3.8,
    fontface = "bold",
    linewidth = 0
  ) +
  
  # New rainfall centroid leader line
  
  annotate(
    "segment",
    x = rainfall_centroid,
    xend = rainfall_centroid + 3600 * 10,
    y = maximum_precip * 0.92,
    yend = maximum_precip * 0.92,
    color = C_LAG,
    linewidth = 0.6
  ) +
  
  # New rainfall centroid label
  
  annotate(
    "label",
    x = rainfall_centroid + 3600 * 12,
    y = maximum_precip * 0.92,
    label = centroid_label,
    hjust = 0,
    color = C_LAG,
    fill = C_PANEL,
    fontface = "bold",
    size = 3.8,
    linewidth = 0
  ) +
  
  scale_fill_manual(
    name = NULL,
    values = c(
      "Total precipitation" = C_RAIN,
      "Effective precipitation" = C_TEAL
    ),
    breaks = c(
      "Total precipitation",
      "Effective precipitation"
    )
  ) +
  
  scale_x_datetime(
    date_breaks = "2 days",
    date_labels = "%b %d",
    timezone = "UTC",
    expand = expansion(mult = 0.025)
  ) +
  
  scale_y_reverse(
    limits = c(
      maximum_precip * 1.40,
      0
    ),
    breaks = seq(0, 10, by = 2),
    expand = expansion(mult = 0)
  ) +
  
  labs(
    title = "Noyo River | Hourly Precipitation",
    
    subtitle = sprintf(
      paste0(
        "Total: %.1f mm | Effective: %.2f mm | ",
        "Runoff coefficient: %.2f%%"
      ),
      total_precip,
      total_effective,
      runoff_percent
    ),
    
    x = "Date (UTC)",
    
    y = "Precipitation (mm)",
    
    caption = paste0(
      "Maximum rainfall interval: January 18, ",
      "16:00-17:00 UTC\n",
      "Effective precipitation = total precipitation ",
      "\u00D7 storm runoff coefficient.\n",
      "Source: Open-Meteo hourly precipitation ",
      "at the gage location; basin-average proxy.\n",
      "Emelyn Balbuena | GEOG 576"
    )
  ) +
  
  report_theme

# ============================================================
# FIGURE 4
# FIRST-ORDER STREAM PULSE DECLINE
# Revised simulation hour terminology
# ============================================================

order1_decline <- order1_decline %>%
  arrange(display_hour)

stopifnot(
  order1_decline$active_reaches[
    order1_decline$display_hour == 230
  ] == 0
)

# Upper panel: mean routed pulse intensity

pulse_panel <- ggplot(
  order1_decline,
  aes(
    x = display_hour,
    y = mean_pulse_mm
  )
) +
  
  geom_area(
    fill = C_TEAL,
    alpha = 0.15
  ) +
  
  geom_line(
    color = C_TEAL,
    linewidth = 1.1
  ) +
  
  geom_point(
    color = C_TEAL,
    size = 2.8
  ) +
  
  geom_vline(
    xintercept = 225,
    color = C_CURSOR,
    linetype = "dashed",
    linewidth = 0.6
  ) +
  
  annotate(
    "label",
    x = 222.5,
    y = 0.72,
    label = sprintf(
      "%.2f%% decline\nHours 219-225",
      order1_decline_pct
    ),
    color = C_TEAL,
    fill = C_PANEL,
    fontface = "bold",
    size = 4,
    linewidth = 0
  ) +
  
  scale_x_continuous(
    breaks = 219:230,
    limits = c(218.7, 230.3)
  ) +
  
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, by = 0.2)
  ) +
  
  labs(
    title = "A / Mean routed pulse intensity",
    x = NULL,
    y = "Mean pulse (mm)"
  ) +
  
  report_theme +
  
  theme(
    plot.title = element_text(
      size = 16,
      face = "bold"
    ),
    axis.text.x = element_blank()
  )

# Lower panel: active and returned-inactive reaches

activity_data <- order1_decline %>%
  select(
    display_hour,
    active_percent,
    returned_inactive_percent
  ) %>%
  pivot_longer(
    cols = c(
      active_percent,
      returned_inactive_percent
    ),
    names_to = "status",
    values_to = "percent"
  ) %>%
  mutate(
    status = recode(
      status,
      active_percent = "Active reaches",
      returned_inactive_percent =
        "Returned to inactivity"
    )
  )

activity_panel <- ggplot(
  activity_data,
  aes(
    x = display_hour,
    y = percent,
    color = status
  )
) +
  
  geom_line(
    linewidth = 1.1
  ) +
  
  geom_point(
    size = 2.6
  ) +
  
  geom_vline(
    xintercept = 225,
    color = C_CURSOR,
    linetype = "dashed",
    linewidth = 0.6
  ) +
  
  annotate(
    "label",
    x = 222,
    y = 70,
    label = "All 1,369 reaches active\nthrough hour 225",
    color = C_TEAL,
    fill = C_PANEL,
    size = 3.7,
    fontface = "bold",
    linewidth = 0
  ) +
  
  annotate(
    "label",
    x = 228,
    y = 53,
    label = "100% inactive\nby hour 230",
    color = C_PEAK,
    fill = C_PANEL,
    size = 3.7,
    fontface = "bold",
    linewidth = 0
  ) +
  
  scale_color_manual(
    name = NULL,
    values = c(
      "Active reaches" = C_TEAL,
      "Returned to inactivity" = C_PEAK
    )
  ) +
  
  scale_x_continuous(
    breaks = 219:230,
    limits = c(218.7, 230.3)
  ) +
  
  scale_y_continuous(
    limits = c(0, 105),
    breaks = seq(0, 100, by = 25),
    labels = label_number(suffix = "%")
  ) +
  
  labs(
    title = "B / Transition to final inactivity",
    
    # Revised scientific terminology
    
    x = "Elapsed simulation hour",
    
    y = "First-order reaches"
  ) +
  
  report_theme +
  
  theme(
    plot.title = element_text(
      size = 16,
      face = "bold"
    )
  )

figure4 <- (
  pulse_panel /
    activity_panel
) +
  
  plot_layout(
    heights = c(1, 1.15)
  ) +
  
  plot_annotation(
    title = "Noyo River | First-Order Pulse Decline",
    
    subtitle = paste0(
      "January 26, 2010 | ",
      "1,369 first-order reaches | ",
      "50.02% of the network"
    ),
    
    caption = paste0(
      "Mean pulse includes all first-order reaches, ",
      "including inactive reaches.\n",
      "Inactivity represents absence of the synthetic ",
      "routed signal, not physical channel drying.\n",
      "Emelyn Balbuena | GEOG 576 | ",
      "San Diego State University"
    ),
    
    theme = report_theme
  )

# ------------------------------------------------------------
# 9. Export final revised scientific figures
# ------------------------------------------------------------

# Existing files will be replaced.
# No duplicate figure filenames will be created.

exported_figures <- c(
  
  save_figure(
    figure1,
    "Figure_01_Stream_Network.png",
    width = 12,
    height = 9
  ),
  
  save_figure(
    figure2,
    "Figure_02_Observed_Discharge.png",
    width = 12,
    height = 7
  ),
  
  save_figure(
    figure3,
    "Figure_03_Hourly_Precipitation.png",
    width = 12,
    height = 7
  ),
  
  save_figure(
    figure4,
    "Figure_04_First_Order_Pulse_Decline.png",
    width = 12,
    height = 10
  )
)

# ------------------------------------------------------------
# 10. Verify final figure exports
# ------------------------------------------------------------

stopifnot(
  length(exported_figures) == 4,
  all(file.exists(exported_figures)),
  all(file.info(exported_figures)$size > 0)
)

figure_verification <- tibble(
  figure = basename(exported_figures),
  
  file_size_mb =
    file.info(exported_figures)$size / 1e6,
  
  resolution_dpi = 300,
  
  file_exists =
    file.exists(exported_figures)
)

write_csv(
  figure_verification,
  file.path(
    output_dir,
    "Noyo_Report_Figure_Verification.csv"
  )
)

# ------------------------------------------------------------
# 11. Final confirmation
# ------------------------------------------------------------

cat("\n========================================\n")
cat("FINAL REVISED SCIENTIFIC REPORT FIGURES\n")
cat("========================================\n")

print(
  figure_verification,
  n = Inf,
  width = Inf
)

cat("\nREVISIONS APPLIED:\n")

cat(
  "Figure 01: Horizontal color-matched Strahler legend\n"
)

cat(
  "Figure 02: Previously approved design retained\n"
)

cat(
  "Figure 03: Rainfall centroid annotation added\n"
)

cat(
  "Figure 04: Simulation hour terminology updated\n"
)

cat("\nALL FOUR FINAL FIGURES EXPORTED\n")
cat("EXISTING FIGURE FILES REPLACED\n")
cat("FIGURE FILE VERIFICATION PASSED\n")
cat("300 DPI EXPORTS COMPLETE\n")
cat("ORIGINAL HYDROLOGICAL DATA UNCHANGED\n")
cat("ORIGINAL ANIMATION OUTPUTS UNCHANGED\n")
cat("READY FOR FINAL VISUAL CONFIRMATION\n")

cat("========================================\n")