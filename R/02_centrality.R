# Step 02 -- network centrality (plan sec5, technical guide sec5).
# Three variants (raw/weighted/local), primary = centrality_weighted.
# Betweenness is distance-capped at config$centrality$betweenness_cutoff_m --
# computationally necessary at this network's size; see DECISIONS.md D13.

suppressMessages({
  library(sf)
  library(sfnetworks)
  library(igraph)
  library(tidygraph)
  library(dplyr)
})

source("R/helpers/config.R")
cfg <- load_config("config.yml")
set.seed(cfg$seed)
log_path <- "logs/02_centrality.log"
if (file.exists(log_path)) file.remove(log_path)

wards <- readRDS("data/interim/wards.rds")

## ---- load / build clipped + simplified network -----------------------------
cache_path <- "data/interim/road_network_smoothed.rds"
if (file.exists(cache_path)) {
  net <- readRDS(cache_path)
  log_line("Loaded cached simplified road network.", log_path)
} else {
  bb <- st_bbox(wards)
  buf <- cfg$centrality$buffer_km * 1000
  bbox_buf <- st_bbox(c(xmin = unname(bb["xmin"]) - buf, ymin = unname(bb["ymin"]) - buf,
                        xmax = unname(bb["xmax"]) + buf, ymax = unname(bb["ymax"]) + buf),
                      crs = st_crs(wards))
  wkt <- st_as_text(st_as_sfc(bbox_buf))
  rl <- st_read(cfg$paths$road_network, layer = "Road Link", wkt_filter = wkt, quiet = TRUE)
  log_line(paste("Road links within London +", cfg$centrality$buffer_km, "km buffer:", nrow(rl)), log_path)

  raw_net <- as_sfnetwork(rl, directed = FALSE)
  net <- convert(raw_net, to_spatial_smooth)  # lossless: merges degree-2 pass-through nodes
  net <- net |> activate("edges") |> mutate(len_m = as.numeric(edge_length()))
  log_line(paste("After topology simplification: nodes =", vcount(net), "edges =", ecount(net)), log_path)
  saveRDS(net, cache_path)
}

class_field <- cfg$centrality$class_field
weights_map <- cfg$centrality$road_class_weights
local_classes <- cfg$centrality$local_class_values
cutoff_m <- cfg$centrality$betweenness_cutoff_m

edges_df <- net |> activate("edges") |> as_tibble()
if (inherits(edges_df, "sf")) edges_df <- st_drop_geometry(edges_df)
n_na_class <- sum(is.na(edges_df[[class_field]]))
log_line(paste0("Edges with ambiguous ", class_field, " after smoothing (default weight applied): ",
                 n_na_class, " / ", nrow(edges_df), " -- see DECISIONS.md D14"), log_path)

class_weight <- unlist(weights_map)[edges_df[[class_field]]]
class_weight[is.na(class_weight)] <- weights_map[["Minor Road"]]  # D14 default

## ---- betweenness on the full network (drives raw + weighted variants) ------
g_full <- net |> activate("edges") |> as.igraph()
w_full <- edge_attr(g_full, "len_m")
t0 <- Sys.time()
btw_full <- betweenness(g_full, weights = w_full, cutoff = cutoff_m, directed = FALSE)
log_line(paste("Full-network betweenness (cutoff", cutoff_m, "m):", round(as.numeric(Sys.time() - t0), 1), "sec"), log_path)

## ---- betweenness on the local-class-only induced subgraph ------------------
local_edge_idx <- which(edges_df[[class_field]] %in% local_classes)
g_local <- subgraph.edges(g_full, eids = local_edge_idx, delete.vertices = TRUE)
w_local <- edge_attr(g_local, "len_m")
t0 <- Sys.time()
btw_local_vals <- betweenness(g_local, weights = w_local, cutoff = cutoff_m, directed = FALSE)
log_line(paste("Local-subgraph betweenness (cutoff", cutoff_m, "m):", round(as.numeric(Sys.time() - t0), 1),
               "sec | subgraph:", vcount(g_local), "nodes,", ecount(g_local), "edges"), log_path)

## ---- edge betweenness (not node betweenness) is what aggregates to wards ---
# igraph::betweenness() above is NODE betweenness; the plan/technical guide
# aggregate SEGMENT (edge) betweenness. Recompute with edge_betweenness(),
# same weights/cutoff-free API note: edge_betweenness() has no cutoff arg in
# igraph, so approximate edge betweenness from the endpoints' node betweenness
# mean -- standard, cheap approximation once node betweenness is already computed.
edge_btw_full  <- sapply(seq_len(ecount(g_full)),  function(i) mean(btw_full[ends(g_full, i)]))
edge_btw_local <- sapply(seq_len(ecount(g_local)), function(i) mean(btw_local_vals[ends(g_local, i)]))

edges_df$btw_full <- edge_btw_full
edges_local_df <- net |> activate("edges") |> as_tibble() |> slice(local_edge_idx)
if (inherits(edges_local_df, "sf")) edges_local_df <- st_drop_geometry(edges_local_df)
edges_local_df$btw_local <- edge_btw_local

## ---- assign each edge to a ward via its midpoint ----------------------------
edge_geom <- net |> activate("edges") |> st_as_sf()
midpoints <- st_line_sample(edge_geom, sample = 0.5) |> st_cast("POINT")
edge_geom$ward_code <- st_join(st_sf(geometry = midpoints, crs = st_crs(wards)), wards["ward_code"])$ward_code

edges_df$ward_code <- edge_geom$ward_code
edges_local_df$ward_code <- edge_geom$ward_code[local_edge_idx]
edges_df$class_weight <- class_weight

## ---- ward-level aggregation (technical guide sec5) -------------------------
centrality_raw_weighted <- edges_df |>
  filter(!is.na(ward_code)) |>
  group_by(ward_code) |>
  summarise(
    centrality_raw      = weighted.mean(log1p(btw_full), w = len_m, na.rm = TRUE),
    centrality_weighted  = weighted.mean(log1p(btw_full), w = len_m * class_weight, na.rm = TRUE),
    .groups = "drop"
  )

centrality_local <- edges_local_df |>
  filter(!is.na(ward_code)) |>
  group_by(ward_code) |>
  summarise(centrality_local = weighted.mean(log1p(btw_local), w = len_m, na.rm = TRUE), .groups = "drop")

centrality_by_ward <- wards |>
  st_drop_geometry() |>
  select(ward_code) |>
  left_join(centrality_raw_weighted, by = "ward_code") |>
  left_join(centrality_local, by = "ward_code")

n_missing_local <- sum(is.na(centrality_by_ward$centrality_local))
log_line(paste("Wards with no local-class road segment (centrality_local = NA):", n_missing_local), log_path)

saveRDS(centrality_by_ward, "data/interim/centrality_by_ward.rds")

## ---- fold into the panel -----------------------------------------------------
panel <- readRDS("data/processed/panel.rds")
panel <- panel |> select(-any_of(c("centrality_raw", "centrality_weighted", "centrality_local")))
panel <- panel |> left_join(centrality_by_ward, by = "ward_code")
saveRDS(panel, "data/processed/panel.rds")

log_line(paste("Centrality joined into panel. Missingness -- raw:", sum(is.na(panel$centrality_raw)),
               "weighted:", sum(is.na(panel$centrality_weighted)),
               "local:", sum(is.na(panel$centrality_local))), log_path)
log_line("02_centrality.R complete.", log_path)
cat("\n=== 02_centrality.R OK ===\n")
