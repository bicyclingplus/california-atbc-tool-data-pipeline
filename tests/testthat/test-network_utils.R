# Tests for src/functions/network_utils.R

test_that("process_osm_tags classifies facility, paved, and speed correctly", {
  out <- process_osm_tags(fixture_osm())
  # cycleway -> separated_path; primary with cycleway=lane -> bike_lane
  cls <- setNames(out$infra_type, out$osm_id)
  expect_equal(cls[["1"]], "separated_path")   # highway=cycleway
  expect_equal(cls[["4"]], "separated_path")   # footway
  expect_equal(cls[["2"]], "quiet_street")     # residential
  # surface -> is_paved
  paved <- setNames(out$is_paved, out$osm_id)
  expect_equal(paved[["1"]], 1)                # asphalt
  expect_equal(paved[["4"]], 0)                # gravel
  # speed: explicit maxspeed parsed; fallbacks otherwise
  spd <- setNames(out$speed_limit, out$osm_id)
  expect_equal(spd[["2"]], 25)                 # "25 mph" -> 25
  expect_equal(spd[["3"]], 45)                 # "45" parsed
  expect_true(all(c("osm_id", "infra_type", "is_paved", "speed_limit") %in% names(out)))
})

test_that("build_topology_from_links assigns shared endpoints the same node id", {
  links <- fixture_links()                     # e1:A-B, e2:B-C, e3:C-D
  topo <- build_topology_from_links(links)
  L <- topo$links
  # e1's 'to' (point B) must equal e2's 'from' (point B)
  expect_equal(L$to[L$edge_uid == "e1"], L$from[L$edge_uid == "e2"])
  # e2's 'to' (C) must equal e3's 'from' (C)
  expect_equal(L$to[L$edge_uid == "e2"], L$from[L$edge_uid == "e3"])
  # nodes are unique points
  expect_true(inherits(topo$nodes, "sf"))
  expect_equal(anyDuplicated(topo$nodes$node_id), 0)
})

test_that("map_volumes_across_network moves link bike vols to nodes (sum/2) and node ped vols to links (avg / PED_ALONG_K)", {
  links <- fixture_links()
  topo <- build_topology_from_links(links)
  L <- topo$links; N <- topo$nodes
  L$pred_bike_vol <- c(10, 20, 30)
  N$pred_ped_vol <- seq_len(nrow(N)) * 100

  res <- map_volumes_across_network(L, N)
  # each node's bike vol = sum of incident link vols / 2 (bikes through the node)
  expect_true("pred_bike_vol" %in% names(res$nodes))
  expect_true(all(res$nodes$pred_bike_vol >= 0))
  bv <- setNames(res$nodes$pred_bike_vol, res$nodes$node_id)
  expect_equal(bv[["100_0"]], 15)    # B: (e1 10 + e2 20) / 2
  expect_equal(bv[["200_0"]], 25)    # C: (e2 20 + e3 30) / 2
  expect_equal(bv[["0_0"]], 5)       # A (dead end): e1 10 / 2
  # each link's ped vol = average of its two endpoint nodes' ped vols
  expect_true("pred_ped_vol" %in% names(res$links))
  expect_equal(nrow(res$links), nrow(L))
  # each link's ped vol = average of its two end nodes' ped vols / PED_ALONG_K (crossings -> along-link)
  pv <- setNames(N$pred_ped_vol, N$node_id)
  expect_equal(res$links$pred_ped_vol, unname((pv[res$links$from] + pv[res$links$to]) / 2 / PED_ALONG_K))
})

test_that("finalize_web_network derives exposure classes and keeps the supplied functional", {
  links <- fixture_links()
  topo <- build_topology_from_links(links)
  L <- topo$links; N <- topo$nodes
  # functional (road hierarchy) and infra_type (bike facility) are SEPARATE axes,
  # both supplied upstream. finalize_web_network must keep functional as-is, not
  # re-derive it from infra_type.
  L$functional <- c("Major Road", "Minor Road", "Local Road")
  L$infra_type <- c("shared_arterial", "bike_lane", "separated_path")
  L$pred_bike_vol <- c(5, 50, 500)
  L$pred_ped_vol <- c(2, 20, 200)
  N$functional <- "Local Road"
  N$infra_type <- "quiet_street"
  N$degree <- c(1, 2, 2, 1)[seq_len(nrow(N))]   # chain A-B-C-D: ends 1, middle 2
  N$pred_bike_vol <- c(1, 10, 100, 5)[seq_len(nrow(N))]
  N$pred_ped_vol <- c(3, 30, 300, 9)[seq_len(nrow(N))]

  res <- finalize_web_network(L, N, exposure_class_breaks(L, N))
  expect_true(all(c("bicycle_exposure_class", "pedestrian_exposure_class",
                    "functional", "length_ft") %in% names(res$links)))
  expect_true(all(res$links$bicycle_exposure_class %in% c("Low", "Medium", "High")))
  # functional is carried through unchanged (NOT derived from infra_type).
  expect_equal(res$links$functional[res$links$edge_uid == "e1"], "Major Road")
  expect_equal(res$links$functional[res$links$edge_uid == "e3"], "Local Road")
  # infra_type stays the bike-facility value, distinct from functional.
  expect_equal(res$links$infra_type[res$links$edge_uid == "e1"], "shared_arterial")
})

test_that("finalize_web_network sets intersection legs: 3 -> '3', 4+ -> '4+', degree 1-2 -> NA", {
  L <- fixture_links() %>% build_topology_from_links() %>% `[[`("links")
  L$functional <- "Local Road"; L$infra_type <- "quiet_street"
  L$pred_bike_vol <- c(5, 50, 500); L$pred_ped_vol <- c(2, 20, 200)
  pts <- st_sfc(lapply(1:5, function(i) st_point(c(i, 0))), crs = 3310)
  N <- st_sf(node_id = paste0("n", 1:5), degree = 1:5, functional = "Local Road",
             infra_type = "quiet_street", pred_bike_vol = c(1, 10, 100, 5, 50),
             pred_ped_vol = c(3, 30, 300, 9, 90), geometry = pts)

  res <- finalize_web_network(L, N, exposure_class_breaks(L, N))
  expect_equal(res$nodes$legs, c(NA, NA, "3", "4+", "4+"))
})

# A small network for the exposure-class tests: 9 links with bike volumes 0..8
# (plus a 0 that must be ignored) and nodes where only degree >= 3 count.
exposure_fixture <- function() {
  list(
    links = data.frame(pred_bike_vol = c(0, 1:9), pred_ped_vol = c(0, 1:9) * 10),
    nodes = data.frame(degree = c(1, 3, 3, 4, 2, 3),
                       pred_bike_vol = c(999, 10, 20, 30, 999, 40),   # 999s are on degree 1-2 nodes
                       pred_ped_vol  = c(999, 1, 2, 3, 999, 4))
  )
}

test_that("exposure_class_breaks gives one row of cut points per location x mode (33rd/66th percentiles)", {
  f <- exposure_fixture()
  cut_points <- exposure_class_breaks(f$links, f$nodes)
  expect_equal(nrow(cut_points), 4)
  cut_row <- function(loc, mode) unname(unlist(cut_points[cut_points$location == loc & cut_points$mode == mode,
                                                   c("low_medium", "medium_high")]))
  expect_equal(cut_row("Roadway", "Bike"), unname(quantile(1:9, c(0.33, 0.66))))          # zeros ignored
  expect_equal(cut_row("Intersection", "Bike"), unname(quantile(c(10, 20, 30, 40), c(0.33, 0.66))))  # degree >= 3 only
})

test_that("classify_exposure applies the cut points for a location and mode", {
  f <- exposure_fixture()
  cut_points <- exposure_class_breaks(f$links, f$nodes)
  expect_equal(classify_exposure(c(0, 1, 5, 9, NA), cut_points, "Roadway", "Bike"),
               c("Low", "Low", "Medium", "High", "Low"))
  # Too few non-zero volumes -> no cut points -> everything Low
  sparse <- exposure_class_breaks(data.frame(pred_bike_vol = c(0, 0, 5), pred_ped_vol = 0),
                                  data.frame(degree = 3, pred_bike_vol = 1, pred_ped_vol = 1))
  expect_true(is.na(sparse$low_medium[sparse$location == "Roadway" & sparse$mode == "Bike"]))
  expect_equal(classify_exposure(c(1, 2), sparse, "Roadway", "Bike"), c("Low", "Low"))
})

test_that("finalize_web_network assigns exposure classes from the same cut-point table", {
  L <- fixture_links() %>% build_topology_from_links() %>% `[[`("links")
  L$functional <- "Local Road"; L$infra_type <- "quiet_street"
  L$pred_bike_vol <- c(5, 50, 500); L$pred_ped_vol <- c(2, 20, 200)
  N <- st_sf(node_id = paste0("n", 1:6), degree = c(1, 3, 3, 4, 2, 3), functional = "Local Road",
             infra_type = "quiet_street", pred_bike_vol = c(999, 10, 20, 30, 999, 40),
             pred_ped_vol = c(999, 1, 2, 3, 999, 4),
             geometry = st_sfc(lapply(1:6, function(i) st_point(c(i, 0))), crs = 3310))
  res <- finalize_web_network(L, N, exposure_class_breaks(L, N))
  cut_points <- exposure_class_breaks(L, N)
  expect_equal(res$nodes$bicycle_exposure_class, classify_exposure(N$pred_bike_vol, cut_points, "Intersection", "Bike"))
  expect_equal(res$links$pedestrian_exposure_class, classify_exposure(L$pred_ped_vol, cut_points, "Roadway", "Walk"))
})

test_that("match_strava_to_osm joins osm attributes onto strava by osm_ref", {
  strava <- data.frame(osm_ref = c("1", "2", "999"), strava_vol_total = c(10, 20, 30))
  osm <- data.frame(osm_id = c("1", "2"), infra_type = c("bike_lane", "quiet_street"),
                    is_paved = c(1, 1), speed_limit = c(25, 25))
  out <- match_strava_to_osm(strava, osm)
  expect_equal(nrow(out), 3)
  expect_equal(out$infra_type[out$osm_ref == "1"], "bike_lane")
  expect_true(is.na(out$infra_type[out$osm_ref == "999"]))   # unmatched -> NA
})
