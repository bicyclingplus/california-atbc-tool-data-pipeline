# ============================================================================
# safety_alpha_error_estimation.R  --  out-of-sample accuracy of the Appendix A
# baseline crash, injury and death rates, measured at project scale.
# ----------------------------------------------------------------------------
# Not part of the targets pipeline. Run after src/config.R (working dir = Box
# project root, function library sourced) once the pipeline has built
# final_web_network_urban and processed_crash_proj. report_outputs.R reads the
# result and builds the Section 6.3 validation table.
#
# Method
#   * Crashes (2019-2023) are assigned to links / intersections (degree >= 3)
#     with the same rules as generate_localized_appendix_a().
#   * Spatial holdout: for each Caltrans district the Appendix A Poisson models
#     (fit_alpha_model + ALPHA_MODEL_TERMS, modeling.R) are refit WITHOUT that
#     district, and each of its sites gets expected counts
#     exp(alpha) * L * V^0.4 * 5 years.
#   * Pseudo-projects = all links + intersections inside a 0.5 mi grid cell.
#     For each project we keep predicted and observed crashes / injuries /
#     deaths and person-miles traveled = sum over links of L * V * 365 * 5
#     (V = predicted daily volume).
#
# Output: data_processed/report/safety_alpha_error_projects.rds
#   data.frame: mode, cell, pmt, pred_<outcome>, obs_<outcome>
#   (outcome = crashes / injuries / deaths)
#
# Runtime about 10 minutes; needs an internet connection for the tigris
# county boundaries.
# ============================================================================
library(sf)
library(data.table)

OUT_PATH <- "data_processed/report/safety_alpha_error_projects.rds"
P_EXP    <- 0.4                 # volume exponent, as in generate_localized_appendix_a()
YEARS    <- 2019:2023
CELL_MI  <- 0.5                 # pseudo-project size
OUTCOMES <- c("crashes", "injuries", "deaths")

# ---------------------------------------------------------------------------
# 1. Crashes -> sites (same rules as generate_localized_appendix_a)
# ---------------------------------------------------------------------------
net   <- tar_read(final_web_network_urban)
crash <- tar_read(processed_crash_proj)
crash <- crash[crash$ACCIDENT_YEAR %in% YEARS, ]
stopifnot(st_crs(net$links) == st_crs(crash))

nodes_int <- net$nodes[net$nodes$degree >= 3, ]
is_int <- crash$INTERSECTION %in% "Y"
crash$site <- NA_character_
crash$site[is_int]  <- paste("int",  nodes_int$node_id[st_nearest_feature(crash[is_int, ], nodes_int)])
crash$site[!is_int] <- paste("link", net$links$edge_uid[st_nearest_feature(crash[!is_int, ], net$links)])
cr <- data.table(site = crash$site, bike = crash$BICYCLE_ACCIDENT %in% "Y", ped = crash$PEDESTRIAN_ACCIDENT %in% "Y",
                 injured = nafill(as.numeric(crash$NUMBER_INJURED), fill = 0),
                 killed  = nafill(as.numeric(crash$NUMBER_KILLED),  fill = 0))
counts <- rbind(cr[bike == TRUE, .(mode = "Bike", site, injured, killed)],
                cr[ped  == TRUE, .(mode = "Walk", site, injured, killed)])[
  , .(crashes = .N, injuries = sum(injured), deaths = sum(killed)), by = .(mode, site)]
rm(crash, cr, nodes_int); invisible(gc())

# ---------------------------------------------------------------------------
# 2. Site table (no geometry); link location = midpoint of its end nodes
# ---------------------------------------------------------------------------
xy    <- st_coordinates(net$nodes)
nodes <- data.table(st_drop_geometry(net$nodes))[, `:=`(node_id = as.character(node_id), x = xy[, 1], y = xy[, 2])]
links <- data.table(st_drop_geometry(net$links))[, `:=`(source = as.character(source), target = as.character(target))]
rm(net, xy); invisible(gc())
links[nodes, on = .(source = node_id), `:=`(x = i.x / 2, y = i.y / 2)]
links[nodes, on = .(target = node_id), `:=`(x = x + i.x / 2, y = y + i.y / 2)]
site_cols <- function(d) d[, .(functional, urban, V_Bike = pred_bike_vol, cls_Bike = bicycle_exposure_class,
                               V_Walk = pred_ped_vol, cls_Walk = pedestrian_exposure_class)]
sites <- rbind(
  cbind(links[, .(loc = "link", site = paste("link", edge_uid), x, y, L = length_ft / 5280, legs = NA_character_)],
        site_cols(links)),
  cbind(nodes[degree >= 3, .(loc = "int", site = paste("int", node_id), x, y, L = 1, legs)],
        site_cols(nodes[degree >= 3])))
rm(links, nodes); invisible(gc())
sites[is.na(V_Bike), V_Bike := 0][is.na(V_Walk), V_Walk := 0]
sites <- sites[!is.na(x) & L > 0]

# Caltrans district from county, looked up once per 1 km cell
DISTRICT_BY_COUNTY <- c(
  "Del Norte"=1,"Humboldt"=1,"Lake"=1,"Mendocino"=1,
  "Lassen"=2,"Modoc"=2,"Plumas"=2,"Shasta"=2,"Siskiyou"=2,"Tehama"=2,"Trinity"=2,
  "Butte"=3,"Colusa"=3,"El Dorado"=3,"Glenn"=3,"Nevada"=3,"Placer"=3,"Sacramento"=3,"Sierra"=3,"Sutter"=3,"Yolo"=3,"Yuba"=3,
  "Alameda"=4,"Contra Costa"=4,"Marin"=4,"Napa"=4,"San Francisco"=4,"San Mateo"=4,"Santa Clara"=4,"Solano"=4,"Sonoma"=4,
  "Monterey"=5,"San Benito"=5,"San Luis Obispo"=5,"Santa Barbara"=5,"Santa Cruz"=5,
  "Fresno"=6,"Kern"=6,"Kings"=6,"Madera"=6,"Tulare"=6,
  "Los Angeles"=7,"Ventura"=7,"Riverside"=8,"San Bernardino"=8,"Inyo"=9,"Mono"=9,
  "Alpine"=10,"Amador"=10,"Calaveras"=10,"Mariposa"=10,"Merced"=10,"San Joaquin"=10,"Stanislaus"=10,"Tuolumne"=10,
  "Imperial"=11,"San Diego"=11,"Orange"=12)
counties <- st_transform(tigris::counties(state = "CA", cb = TRUE, year = 2020, progress_bar = FALSE),
                         st_crs(3310))["NAME"]
stopifnot(all(counties$NAME %in% names(DISTRICT_BY_COUNTY)))
sites[, `:=`(kx = floor(x / 1000), ky = floor(y / 1000))]
k <- unique(sites[, .(kx, ky)])
k_pts <- st_as_sf(k[, .(x = (kx + 0.5) * 1000, y = (ky + 0.5) * 1000)], coords = c("x", "y"), crs = 3310)
k[, district := unname(DISTRICT_BY_COUNTY[st_join(k_pts, counties, join = st_nearest_feature)$NAME])]
sites[k, on = .(kx, ky), district := i.district]
cell_m <- CELL_MI * 1609.344
sites[, cell := paste(floor(x / cell_m), floor(y / cell_m))][, c("kx", "ky", "x", "y") := NULL]

# ---------------------------------------------------------------------------
# 3. Leave-one-district-out predictions, summed to projects
# ---------------------------------------------------------------------------
# Expected counts over YEARS for `test` sites from the Appendix A models fit on `train`.
predict_counts <- function(train, test, loc_type) {
  keys  <- c("exposure_class", "functional", "urban", if (loc_type == "Intersection") "legs")
  bins  <- as.data.frame(train[, c(list(exposure = sum(e)), lapply(.SD, sum)), by = keys, .SDcols = OUTCOMES][exposure > 0])
  grid  <- unique(test[, ..keys])
  idx   <- grid[test, on = keys, which = TRUE]          # grid row of each test site
  out   <- test[, .(site)]
  for (o in OUTCOMES) {
    alpha <- fit_alpha_model(bins, o, ALPHA_MODEL_TERMS[[loc_type]][[o]], year_span = length(YEARS),
                             newdata = as.data.frame(grid))$alpha
    set(out, j = paste0("pred_", o), value = exp(alpha[idx]) * test$e * length(YEARS))
  }
  out
}

projects <- rbindlist(lapply(c("Bike", "Walk"), function(m) {
  s <- sites[, .(loc, site, cell, district, L, functional, urban, legs,
                 V = get(paste0("V_", m)), exposure_class = get(paste0("cls_", m)))]
  s <- s[!is.na(functional) & !is.na(urban) & !is.na(exposure_class) & !is.na(district) &
           (loc == "link" | !is.na(legs))]
  s[, e := L * V^P_EXP]
  s <- counts[mode == m, !"mode"][s, on = "site"]
  setnafill(s, fill = 0, cols = OUTCOMES)

  pred <- rbindlist(lapply(split(s, by = c("loc", "district")), function(test) {
    loc_type <- if (test$loc[1] == "link") "Roadway" else "Intersection"
    predict_counts(s[loc == test$loc[1] & district != test$district[1]], test, loc_type)
  }))
  s <- pred[s, on = "site"]
  message(sprintf("%s: predicted / observed crashes statewide = %.3f", m, sum(s$pred_crashes) / sum(s$crashes)))

  p <- s[, c(list(mode = m, pmt = sum(L * V * (loc == "link")) * 365 * length(YEARS)), lapply(.SD, sum)),
         by = cell, .SDcols = c(paste0("pred_", OUTCOMES), OUTCOMES)]
  setnames(p, OUTCOMES, paste0("obs_", OUTCOMES))
}))

res <- as.data.frame(projects)
attr(res, "info") <- list(years = YEARS, cell_mi = CELL_MI, p = P_EXP,
                          holdout = "leave one Caltrans district out", created = Sys.time())
dir.create(dirname(OUT_PATH), showWarnings = FALSE, recursive = TRUE)
saveRDS(res, OUT_PATH)
message("Wrote ", OUT_PATH)
