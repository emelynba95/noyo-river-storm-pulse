
# ============================================================
# GEOG 576 - Final Project
# Noyo River Watershed
# Stream Network Topology Verification
# Emelyn Balbuena
# ============================================================

library(tidyverse)
library(igraph)

# ------------------------------------------------------------
# 1. Define project paths
# ------------------------------------------------------------

project_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (tolower(basename(project_dir)) == "final_project" ||
    !file.exists(file.path(project_dir, "index.qmd")) ||
    !dir.exists(file.path(project_dir, "data", "inputs"))) {
  stop("Run from the portable project root, not the original FINAL_PROJECT or R folder.")
}

reaches_path <- file.path(
  project_dir,
  "data",
  "Noyo_Final_Reaches.csv"
)

# ------------------------------------------------------------
# 2. Import stream reach data
# ------------------------------------------------------------

reaches <- read_csv(
  reaches_path,
  show_col_types = FALSE
)

stopifnot(
  nrow(reaches) == 2737,
  !anyDuplicated(reaches$reach_id),
  !anyNA(reaches$reach_id),
  !anyNA(reaches$from_node),
  !anyNA(reaches$to_node)
)

# ------------------------------------------------------------
# 3. Construct directed stream network
# ------------------------------------------------------------

network_edges <- reaches %>%
  transmute(
    from = as.character(from_node),
    to = as.character(to_node),
    reach_id = reach_id
  )

stream_network <- graph_from_data_frame(
  network_edges,
  directed = TRUE
)

# ------------------------------------------------------------
# 4. Identify headwaters and outlet nodes
# ------------------------------------------------------------

headwater_nodes <- names(
  which(degree(stream_network, mode = "in") == 0)
)

outlet_nodes <- names(
  which(degree(stream_network, mode = "out") == 0)
)

outlet_node <- "1533"

stopifnot(outlet_node %in% V(stream_network)$name)

# ------------------------------------------------------------
# 5. Verify network connectivity
# ------------------------------------------------------------

network_components <- components(
  stream_network,
  mode = "weak"
)

number_components <- network_components$no

acyclic_network <- is_dag(stream_network)

self_connected_reaches <- sum(
  reaches$from_node == reaches$to_node
)

split_flow_nodes <- sum(
  degree(stream_network, mode = "out") > 1
)

# ------------------------------------------------------------
# 6. Verify drainage toward the outlet
# ------------------------------------------------------------

outlet_connected_nodes <- subcomponent(
  stream_network,
  v = outlet_node,
  mode = "in"
)

connected_node_ids <- as_ids(
  outlet_connected_nodes
)

unconnected_nodes <- setdiff(
  V(stream_network)$name,
  connected_node_ids
)

connected_reaches <- reaches %>%
  filter(
    as.character(from_node) %in% connected_node_ids,
    as.character(to_node) %in% connected_node_ids
  )

# ------------------------------------------------------------
# 7. Identify terminal reach
# ------------------------------------------------------------

outlet_reach <- reaches %>%
  filter(as.character(to_node) == outlet_node)

# ------------------------------------------------------------
# 8. Display verification results
# ------------------------------------------------------------

cat("\n========================================\n")
cat("NOYO STREAM NETWORK TOPOLOGY\n")
cat("========================================\n")

cat("Total stream reaches:",
    ecount(stream_network), "\n")

cat("Total unique nodes:",
    vcount(stream_network), "\n")

cat("Headwater nodes:",
    length(headwater_nodes), "\n")

cat("Outlet nodes:",
    length(outlet_nodes), "\n")

cat("Connected network components:",
    number_components, "\n")

cat("Network free of cycles:",
    acyclic_network, "\n")

cat("Self-connected reaches:",
    self_connected_reaches, "\n")

cat("Split-flow nodes:",
    split_flow_nodes, "\n")

cat("Nodes connected to outlet:",
    length(connected_node_ids), "\n")

cat("Nodes not connected to outlet:",
    length(unconnected_nodes), "\n")

cat("Reaches connected to outlet:",
    nrow(connected_reaches), "\n")

cat("Reaches not connected to outlet:",
    nrow(reaches) - nrow(connected_reaches), "\n")

cat("Outlet node:",
    outlet_node, "\n")

cat("Outlet reach ID:",
    outlet_reach$reach_id, "\n")

# ------------------------------------------------------------
# 9. Determine overall verification status
# ------------------------------------------------------------

network_passed <- (
  ecount(stream_network) == 2737 &&
    number_components == 1 &&
    acyclic_network &&
    self_connected_reaches == 0 &&
    split_flow_nodes == 0 &&
    length(outlet_nodes) == 1 &&
    outlet_node %in% outlet_nodes &&
    length(unconnected_nodes) == 0 &&
    nrow(connected_reaches) == 2737 &&
    nrow(outlet_reach) == 1 &&
    all(outlet_reach$reach_id == 1481)
)

cat("\nOverall topology verification:",
    ifelse(network_passed, "PASSED", "REVIEW REQUIRED"),
    "\n")

cat("========================================\n")
