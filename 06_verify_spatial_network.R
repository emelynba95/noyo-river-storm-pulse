# ============================================================
# GEOG 576 - Final Project
# Noyo River Watershed
# Spatial Network Verification
# Emelyn Balbuena
# ============================================================

# 1. Load required packages

library(tidyverse)

if (!requireNamespace("sf", quietly = TRUE)) {
  install.packages("sf")
}

library(sf)

# 2. Define GeoPackage path

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

gpkg_path <- file.path(
  project_dir,
  "data",
  "Noyo_Final_Project.gpkg"
)

stopifnot(file.exists(gpkg_path))

# 3. Identify available spatial layers

cat("\nAVAILABLE SPATIAL LAYERS\n")
print(st_layers(gpkg_path))

# 4. Import corrected stream network

spatial_reaches <- st_read(
  gpkg_path,
  layer = "Noyo_Final_Reaches_Corrected",
  quiet = TRUE
)

# 5. Import corrected gage outlet

gage_outlet <- st_read(
  gpkg_path,
  layer = "Noyo_Gage_Outlet_Point",
  quiet = TRUE
)

# 6. Verify spatial data

cat("\n========================================\n")
cat("SPATIAL NETWORK VERIFICATION\n")
cat("========================================\n")

cat("Total spatial stream reaches:",
    nrow(spatial_reaches), "\n")

cat("Unique reach IDs:",
    n_distinct(spatial_reaches$reach_id), "\n")

cat("Duplicate reach IDs:",
    sum(duplicated(spatial_reaches$reach_id)), "\n")

cat("Total gage outlet points:",
    nrow(gage_outlet), "\n")

cat("Empty stream geometries:",
    sum(st_is_empty(spatial_reaches)), "\n")

cat("Invalid stream geometries:",
    sum(!st_is_valid(spatial_reaches)), "\n")

cat("Stream network EPSG:",
    st_crs(spatial_reaches)$epsg, "\n")

cat("Gage outlet EPSG:",
    st_crs(gage_outlet)$epsg, "\n")

cat("Matching coordinate systems:",
    st_crs(spatial_reaches) == st_crs(gage_outlet),
    "\n")

# 7. Verify corrected outlet reach

outlet_reach <- spatial_reaches %>%
  filter(reach_id == 1481)

cat("\nCORRECTED OUTLET REACH\n")

outlet_attributes <- outlet_reach %>%
  st_drop_geometry() %>%
  as_tibble() %>%
  select(
    reach_id,
    from_node,
    to_node,
    strahler_order,
    length_m,
    elev_up_m,
    elev_dn_m,
    slope_dec,
    slope_pct
  )

print(outlet_attributes, width = Inf)

# 8. Check spatial distance to downstream endpoint

stopifnot(
  nrow(outlet_reach) == 1,
  nrow(gage_outlet) == 1,
  st_crs(spatial_reaches) == st_crs(gage_outlet)
)

outlet_coordinates <- st_coordinates(outlet_reach)

downstream_endpoint <- st_sfc(
  st_point(
    as.numeric(
      tail(
        outlet_coordinates[, c("X", "Y"),
                           drop = FALSE],
        1
      )
    )
  ),
  crs = st_crs(spatial_reaches)
)

outlet_distance <- st_distance(
  downstream_endpoint,
  st_geometry(gage_outlet)
)

cat("\nDownstream endpoint distance to gage:\n")
print(outlet_distance)

cat("========================================\n")

# 9. Preliminary spatial visualization

plot(
  st_geometry(spatial_reaches),
  col = "steelblue",
  lwd = 0.6,
  main = "Noyo River - Corrected Stream Network"
)

plot(
  st_geometry(gage_outlet),
  add = TRUE,
  col = "red",
  pch = 19,
  cex = 1.5
)

legend(
  "topright",
  legend = c("Stream network", "Gage outlet"),
  col = c("steelblue", "red"),
  lty = c(1, NA),
  pch = c(NA, 19),
  bty = "n"
)

cat("\nSPATIAL VERIFICATION SCRIPT COMPLETE\n")