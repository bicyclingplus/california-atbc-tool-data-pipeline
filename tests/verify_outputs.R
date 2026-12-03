# =============================================================================
# Verify data_processed/ pipeline outputs before handoff to the web developer.
# -----------------------------------------------------------------------------
# Standalone output-QA, separate from tests/testthat/ (which uses
# synthetic inputs and never touches Box). This one reads the real multi-GB
# outputs.
#
# Read-only. It never loads the geojsons whole: it asks GDAL for the feature
# count and a small sample of rows (OGR SQL COUNT / LIMIT), reads only the
# header of the raster, and loads the small model/JSON files directly.
#
# Assumes src/config.R has already run this session, so the working directory
# is the Box project root (data_processed/ is a relative path) and the packages
# (sf, terra, jsonlite, lightgbm, dplyr) are loaded. Then source this script.
#
# The three large geojson queries take several minutes each, because GeoJSON
# has no spatial index and GDAL must scan the whole file.
# =============================================================================

dp <- "data_processed"

# Each check records its result here and print a tally at the end.
results <- new.env()
results$pass <- 0
results$warn <- 0
results$fail <- 0

# Print a check result and increase each counter.
report_pass <- function(msg) {
  cat("  [PASS]", msg, "\n")
  results$pass <- results$pass + 1
}
report_warn <- function(msg) {
  cat("  [WARN]", msg, "\n")
  results$warn <- results$warn + 1
}
report_fail <- function(msg) {
  cat("  [FAIL]", msg, "\n")
  results$fail <- results$fail + 1
}
section <- function(title) {
  cat("\n===", title, "===\n")
}

# Count features without reading any geometry.
ogr_count <- function(path, layer) {
  query <- sprintf('SELECT COUNT(*) AS n FROM "%s"', layer)
  as.integer(st_read(path, query = query, quiet = TRUE)$n)
}

# Read the first n features (attributes + geometry) as a sample.
ogr_head <- function(path, layer, n = 50000) {
  query <- sprintf('SELECT * FROM "%s" LIMIT %d', layer, n)
  st_read(path, query = query, quiet = TRUE)
}

# One-line numeric summary of a column.
num_summary <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  sprintf(
    "min=%.3g med=%.3g max=%.3g NA=%d neg=%d",
    min(x, na.rm = TRUE), median(x, na.rm = TRUE), max(x, na.rm = TRUE),
    sum(is.na(x)), sum(x < 0, na.rm = TRUE)
  )
}

# Assert that no attribute column in a sample has any NULL/NA value. Every field
# in the finished network is filled in by the pipeline (volumes get
# replace_na(0), exposure classes default to "Low", functional defaults to
# "Local Road"), so any NA in the output points to a real defect -- e.g. an
# infra_type that was never assigned to the nodes.
# Columns that are blank by design are passed in `allow_na` and checked separately 
# (nodes: `legs` is empty for degree 1-2 nodes, which are not intersections). 
# Geometry is excluded
check_no_na_attributes <- function(sample, label, allow_na = character(0)) {
  attributes_only <- sf::st_drop_geometry(sample)
  attributes_only <- attributes_only[, setdiff(names(attributes_only), allow_na), drop = FALSE]
  na_counts <- vapply(attributes_only, function(col) sum(is.na(col)), integer(1))
  columns_with_na <- na_counts[na_counts > 0]
  if (length(columns_with_na) == 0) {
    report_pass(paste(label, "has no NA in any attribute (sample)"))
  } else {
    detail <- paste(names(columns_with_na), columns_with_na, sep = "=", collapse = ", ")
    report_fail(paste(label, "has NA attributes (sample):", detail))
  }
}


# ===========================================================================
section("links.geojson")

tryCatch({
  path <- file.path(dp, "links.geojson")
  layer <- st_layers(path)$name[1]

  # Feature count should be in the millions for the statewide link network.
  n <- ogr_count(path, layer)
  cat("  feature count:", n, "\n")
  if (n > 1e5) {
    report_pass("link count plausible")
  } else {
    report_warn(sprintf("link count low: %d", n))
  }

  sample <- ogr_head(path, layer)

  # All fields that finalize_web_network() selects for links must be present,
  # plus `urban` (added by flag_urban() for the Appendix A lookup).
  expected <- c(
    "edge_uid", "pred_bike_vol", "length_ft", "bicycle_exposure_class",
    "functional", "infra_type", "pred_ped_vol", "pedestrian_exposure_class",
    "source", "target", "urban"
  )
  missing <- setdiff(expected, names(sample))
  if (length(missing) == 0) {
    report_pass("all expected link fields present")
  } else {
    report_fail(paste("missing link fields:", paste(missing, collapse = ", ")))
  }

  # No attribute should be NA: the pipeline fills every link field.
  check_no_na_attributes(sample, "links")

  # Web data must be lon/lat (EPSG:4326) for the web map.
  if (isTRUE(st_crs(sample)$epsg == 4326)) {
    report_pass("CRS = EPSG:4326")
  } else {
    report_fail(paste("CRS not 4326:", st_crs(sample)$epsg))
  }

  cat("  pred_bike_vol (sample):", num_summary(sample$pred_bike_vol), "\n")
  cat("  pred_ped_vol  (sample):", num_summary(sample$pred_ped_vol), "\n")

  # Predicted volumes must be non-negative and not uniformly zero.
  bike_vol <- as.numeric(sample$pred_bike_vol)
  if (all(bike_vol >= 0, na.rm = TRUE) && any(bike_vol > 0, na.rm = TRUE)) {
    report_pass("pred_bike_vol non-negative and not all-zero")
  } else {
    report_fail("pred_bike_vol bad (negatives or all-zero)")
  }

  exposure <- table(sample$bicycle_exposure_class, useNA = "ifany")
  cat("  bike exposure dist (sample):",
      paste(names(exposure), exposure, sep = "=", collapse = "  "), "\n")

  # Exposure class should only ever be Low / Medium / High.
  unexpected <- setdiff(names(exposure), c("Low", "Medium", "High"))
  if (length(unexpected) == 0) {
    report_pass("bike exposure classes valid")
  } else {
    report_fail(paste("unexpected exposure class:", paste(unexpected, collapse = ",")))
  }

  # All three classes should appear; only Low would mean the quantile cut collapsed.
  if (all(c("High", "Medium") %in% names(exposure))) {
    report_pass("exposure classes not collapsed to all-Low")
  } else {
    report_warn("exposure classes look collapsed (mostly Low) in sample")
  }

  functional <- table(sample$functional)
  cat("  functional (sample):",
      paste(names(functional), functional, sep = "=", collapse = "  "), "\n")

  # functional must be the road hierarchy (Major/Minor/Local Road), not bike
  # infra. Major Road being absent was the symptom of the old map_func bug.
  bad_functional <- setdiff(names(functional), c("Major Road", "Minor Road", "Local Road"))
  if (length(bad_functional) > 0) {
    report_fail(paste("unexpected functional values:", paste(bad_functional, collapse = ", ")))
  } else if (!("Major Road" %in% names(functional))) {
    report_warn("no Major Road in links sample (expected on a statewide network)")
  } else {
    report_pass("functional has the road-hierarchy classes incl. Major Road")
  }

  infra <- table(sample$infra_type)
  cat("  infra_type (sample):",
      paste(names(infra), infra, sep = "=", collapse = "  "), "\n")

  # urban must be Urban / Rural only.
  urban <- table(sample$urban, useNA = "ifany")
  cat("  urban (sample):", paste(names(urban), urban, sep = "=", collapse = "  "), "\n")
  if (all(names(urban) %in% c("Urban", "Rural"))) {
    report_pass("link urban values valid (Urban / Rural)")
  } else {
    report_fail(paste("unexpected link urban values:", paste(setdiff(names(urban), c("Urban", "Rural")), collapse = ", ")))
  }
}, error = function(e) report_fail(paste("links.geojson errored:", conditionMessage(e))))


# ===========================================================================
section("nodes.geojson")

tryCatch({
  path <- file.path(dp, "nodes.geojson")
  layer <- st_layers(path)$name[1]

  # Node count: expected to be smaller than the link count, but still large.
  n <- ogr_count(path, layer)
  cat("  feature count:", n, "\n")
  report_pass(sprintf("node count = %d", n))

  sample <- ogr_head(path, layer)

  # All fields the nodes export carries: finalize_web_network() fields (minus
  # `degree`, which is internal) plus `urban` (added by flag_urban()).
  expected <- c(
    "node_id", "legs", "pred_ped_vol", "functional", "infra_type",
    "pedestrian_exposure_class", "pred_bike_vol", "bicycle_exposure_class", "urban"
  )
  missing <- setdiff(expected, names(sample))
  if (length(missing) == 0) {
    report_pass("all expected node fields present")
  } else {
    report_fail(paste("missing node fields:", paste(missing, collapse = ", ")))
  }

  # Web data must be lon/lat (EPSG:4326).
  if (isTRUE(st_crs(sample)$epsg == 4326)) {
    report_pass("CRS = EPSG:4326")
  } else {
    report_fail(paste("CRS not 4326:", st_crs(sample)$epsg))
  }

  cat("  pred_ped_vol (sample):", num_summary(sample$pred_ped_vol), "\n")

  # No attribute should be NA. Nodes inherit infra_type (most-protective) and
  # functional (highest class) from their touching links in prep_network_topology.
  # Exception: `legs` is NA for degree 1-2 nodes (dead ends / shape points are
  # not intersections), so it is checked separately below.
  check_no_na_attributes(sample, "nodes", allow_na = "legs")

  # legs: "3", "4+", or empty (NA) for degree 1-2 nodes (not intersections).
  legs_vals <- unique(as.character(sample$legs))
  if (all(legs_vals %in% c("3", "4+", NA)) && any(c("3", "4+") %in% legs_vals)) {
    report_pass("legs values valid (3 / 4+ / empty)")
  } else {
    report_fail(paste("unexpected legs values:", paste(setdiff(legs_vals, c("3", "4+", NA)), collapse = ", ")))
  }

  # urban must be Urban / Rural only.
  if (all(sample$urban %in% c("Urban", "Rural"))) {
    report_pass("node urban values valid (Urban / Rural)")
  } else {
    report_fail("unexpected node urban values")
  }

  # functional must be the road hierarchy and should include Major Road.
  functional <- table(sample$functional)
  cat("  node functional (sample):",
      paste(names(functional), functional, sep = "=", collapse = "  "), "\n")
  bad_functional <- setdiff(names(functional), c("Major Road", "Minor Road", "Local Road"))
  if (length(bad_functional) > 0) {
    report_fail(paste("unexpected node functional values:", paste(bad_functional, collapse = ", ")))
  } else if (!("Major Road" %in% names(functional))) {
    report_warn("no Major Road in nodes sample (expected on a statewide network)")
  } else {
    report_pass("node functional has the road-hierarchy classes incl. Major Road")
  }
}, error = function(e) report_fail(paste("nodes.geojson errored:", conditionMessage(e))))


# ===========================================================================
section("context_blocks.geojson")

tryCatch({
  path <- file.path(dp, "context_blocks.geojson")
  layer <- st_layers(path)$name[1]

  # One feature per census block; expect roughly 400k.
  n <- ogr_count(path, layer)
  cat("  feature count:", n, "\n")
  if (n > 1e5) {
    report_pass("block count plausible")
  } else {
    report_warn(sprintf("block count low: %d", n))
  }

  sample <- ogr_head(path, layer, 20000)

  # Web data must be lon/lat (EPSG:4326) for the web map -- matches links/nodes
  # and is required by the GeoJSON spec (RFC 7946).
  if (isTRUE(st_crs(sample)$epsg == 4326)) {
    report_pass("CRS = EPSG:4326")
  } else {
    report_fail(paste("CRS not 4326:", st_crs(sample)$epsg))
  }

  # The block carries only what the web tool reads: the two new-path volumes
  # and the 18 new-path safety alphas.
  extra <- setdiff(names(sf::st_drop_geometry(sample)),
                   c("pred_bike_vol_newpath", "pred_ped_vol_newpath",
                     grep("^alpha_", names(sample), value = TRUE)))
  if (length(extra) == 0) {
    report_pass("context_blocks carries only new-path volumes and alphas")
  } else {
    report_warn(paste("context_blocks has extra columns:", paste(extra, collapse = ", ")))
  }

  # Precomputed Track B new-off-street-path volumes: the web tool reads these
  # from the spatial join so they must be present, non-negative, finite, and not uniformly zero.
  newpath_cols <- c("pred_bike_vol_newpath", "pred_ped_vol_newpath")
  missing_pred <- setdiff(newpath_cols, names(sample))
  if (length(missing_pred) > 0) {
    report_fail(paste("context_blocks MISSING precomputed prediction columns:",
                      paste(missing_pred, collapse = ", ")))
  } else {
    report_pass("precomputed new-path volume columns present")
    for (col in newpath_cols) {
      v <- as.numeric(sample[[col]])
      cat("  ", col, "(sample):", num_summary(v), "\n")
      if (all(is.finite(v)) && all(v >= 0) && any(v > 0)) {
        report_pass(paste(col, "finite, non-negative, not all-zero"))
      } else {
        report_fail(paste(col, "bad (non-finite, negative, or all-zero)"))
      }
    }
  }

  # Safety alphas a new path in the block would get (add_block_alphas):
  # alpha_<bike|ped>_<link|int3|int4>_<crash|injury|death>, all finite.
  alpha_cols <- as.vector(outer(
    outer(c("alpha_bike", "alpha_ped"), c("link", "int3", "int4"), paste, sep = "_"),
    c("crash", "injury", "death"), paste, sep = "_"))
  missing_alpha <- setdiff(alpha_cols, names(sample))
  if (length(missing_alpha) > 0) {
    report_fail(paste("context_blocks MISSING new-path alpha columns:", paste(missing_alpha, collapse = ", ")))
  } else if (all(is.finite(as.matrix(sf::st_drop_geometry(sample)[alpha_cols])))) {
    report_pass("18 new-path alpha columns present and finite")
    cat("   alpha_bike_link_crash (sample):", num_summary(sample$alpha_bike_link_crash), "\n")
  } else {
    report_fail("new-path alpha columns have non-finite values")
  }

}, error = function(e) report_fail(paste("context_blocks.geojson errored:", conditionMessage(e))))


# ===========================================================================
section("strava_grid.tif")

tryCatch({
  raster <- rast(file.path(dp, "strava_grid.tif"))
  value_range <- minmax(raster)
  cat("  dims:", nrow(raster), "x", ncol(raster),
      "| res:", paste(round(res(raster), 1), collapse = "x"),
      "| range: [", round(value_range[1], 3), ",", round(value_range[2], 3), "]\n")

  # The demand grid should have positive values somewhere.
  if (is.finite(value_range[2]) && value_range[2] > 0) {
    report_pass("raster has positive values")
  } else {
    report_fail("raster empty / all-zero / all-NA")
  }

  # Built at 100 m resolution.
  if (all(res(raster) > 50 & res(raster) < 200)) {
    report_pass("resolution ~100 m")
  } else {
    report_warn(paste("resolution unexpected:", paste(round(res(raster), 1), collapse = "x")))
  }
}, error = function(e) report_fail(paste("strava_grid.tif errored:", conditionMessage(e))))


# ===========================================================================
section("Appendix A CSVs")

appendix_ncol <- c(appendix_a_links.csv = 8, appendix_a_nodes.csv = 9)

for (file in c("appendix_a_links.csv", "appendix_a_nodes.csv")) {
  tryCatch({
    appendix <- read.csv(file.path(dp, file), check.names = FALSE)
    cat("  ", file, ":", nrow(appendix), "rows x", ncol(appendix), "cols\n")

    # Links: 8 columns (Mode, Exposure Class, Functional Class, Urban/Rural,
    # Prevalence, 3 alphas); nodes: 9 (adds Legs).
    if (ncol(appendix) == appendix_ncol[[file]]) {
      report_pass(sprintf("%s has %d columns", file, appendix_ncol[[file]]))
    } else {
      report_fail(sprintf("%s has %d cols (expected %d)", file, ncol(appendix), appendix_ncol[[file]]))
    }

    # Urban/Rural key present with both levels; nodes also need Legs 3 / 4+.
    if (all(c("Urban", "Rural") %in% appendix[["Urban/Rural"]])) {
      report_pass(paste(file, "Urban/Rural key has both levels"))
    } else {
      report_fail(paste(file, "Urban/Rural key missing or one-sided"))
    }
    if (file == "appendix_a_nodes.csv") {
      if (all(c("3", "4+") %in% appendix[["Legs"]]) && !anyNA(appendix[["Legs"]])) {
        report_pass("nodes Legs key has 3 and 4+, no NA")
      } else {
        report_fail("nodes Legs key missing levels or has NA")
      }
    }

    # Mode is only ever Bike or Walk.
    if (all(appendix$Mode %in% c("Bike", "Walk"))) {
      report_pass(paste(file, "Mode valid"))
    } else {
      report_fail(paste(file, "bad Mode values"))
    }

    # Functional class values must be valid AND all three classes should be
    # present. A missing "Major Road" was the symptom of the old map_func bug
    # (which fed bike infra_type into the road-hierarchy mapping), so a
    # value-set check alone is not enough -- assert all three appear.
    classes <- unique(appendix[["Functional Class"]])
    if (!all(classes %in% c("Major Road", "Minor Road", "Local Road"))) {
      report_fail(paste(file, "unexpected Functional Class:",
                        paste(setdiff(classes, c("Major Road", "Minor Road", "Local Road")), collapse = ", ")))
    } else if (!all(c("Major Road", "Minor Road", "Local Road") %in% classes)) {
      report_fail(paste(file, "missing functional class(es):",
                        paste(setdiff(c("Major Road", "Minor Road", "Local Road"), classes), collapse = ", ")))
    } else {
      report_pass(paste(file, "all three functional classes present"))
    }

    # Alphas come from a Poisson model, so every bin's alpha must be finite
    # (no empty-bin placeholders).
    # Match the alpha columns by their ending
    alpha_cols <- grep(" (Crash|Injury|Death)$", names(appendix), value = TRUE)
    cat("  alpha (crash):", num_summary(appendix[[alpha_cols[1]]]), "\n")
    if (length(alpha_cols) == 3 && all(is.finite(as.matrix(appendix[alpha_cols])))) {
      report_pass(paste(file, "all alphas finite"))
    } else {
      report_fail(paste(file, "missing or non-finite alpha values"))
    }
  }, error = function(e) report_fail(paste(file, "errored:", conditionMessage(e))))
}

# Model multipliers (documentation of the lookup): one row per table x outcome x term
tryCatch({
  factors <- read.csv(file.path(dp, "appendix_a_factors.csv"), check.names = FALSE)
  cat("   appendix_a_factors.csv :", nrow(factors), "rows\n")
  if (all(c("Location", "Mode", "Outcome", "Term", "Factor") %in% names(factors)) &&
      all(is.finite(factors$Factor)) && all(factors$Factor > 0) &&
      setequal(unique(factors$Outcome), c("crashes", "injuries", "deaths"))) {
    report_pass("appendix_a_factors.csv valid (crashes/injuries/deaths, positive factors)")
  } else {
    report_fail("appendix_a_factors.csv missing columns, outcomes, or invalid factors")
  }
}, error = function(e) report_fail(paste("appendix_a_factors.csv errored:", conditionMessage(e))))



# ===========================================================================
cat("\n========================================\n")
cat(sprintf("SUMMARY: %d PASS, %d WARN, %d FAIL\n",
            results$pass, results$warn, results$fail))
cat("========================================\n")
