# Export blocks for spatial join on web tool
#
# Also computes the Track B (link-level Strava-free) new-off-street-path volumes per
# block so the web tool reads. This includes the simplifying assumption that the four
# facility predictors (infra_type, functional, is_paved, speed_limit) are constant --
# so a block's off-street path prediction is a function of location alone.
#
# If `urban_sf`, `appendix_files` and `cut_points` are given, also adds
# the Appendix A safety alphas a new path in the block would get (see
# add_block_alphas()).
prepare_and_export_web_blocks <- function(data, strava_grid, bike_model, ped_model, output_path,
                                          urban_sf = NULL, appendix_files = NULL,
                                          cut_points = NULL) {
  require(sf)
  require(dplyr)

  # collapse list of sf objects into one
  if (inherits(data, "list")) {
    data <- bind_rows(data)
  }

  # Ambient Strava at each block (centroid lookup against the strava_grid .tif).
  # The Track B model needs amb_strava_<ring>m and they are not otherwise in the
  # block attributes; adding them here lets the web tool's spatial join supply
  # every location-derived predictor in one lookup. Already log1p-scaled.
  data <- bind_cols(data, extract_ambient(strava_grid, data))

  # --- Precompute Track B new-path volumes ----------------------------------
  # Fix the four facility predictors to the new-off-street-path constants
  facility_fixed <- mutate(
    data,
    infra_type  = "separated_path",
    functional  = "Local Road",
    is_paved    = 1,
    speed_limit = 15
  )
  data$pred_bike_vol_newpath <- predict_lgb(bike_model, facility_fixed)
  data$pred_ped_vol_newpath  <- predict_lgb(ped_model,  facility_fixed)

  # --- Safety alphas for a new path in each block ---------------------------
  if (!is.null(urban_sf) && !is.null(appendix_files) && !is.null(cut_points)) {
    data <- add_block_alphas(data, urban_sf, appendix_files, cut_points)
  }

  # Spatial Cleaning & Projection
  web_blocks <- data %>%
    st_make_valid() %>%
    st_transform(4326) %>% # lon/lat (EPSG:4326) -- matches links/nodes and RFC 7946
    # Select the location-derived model predictors (context + ambient) plus the
    # precomputed new-path volumes. The web tool spatially joins a drawn feature
    # to a block and reads pred_bike_vol_newpath (a drawn path/link) and/or
    # pred_ped_vol_newpath (its intersections; crossing scale -- the drawn path's
    # walking volume is pred_ped_vol_newpath / PED_ALONG_K) -- no live model needed.
    select(
      any_of(c(
        "emp_density", "int_density", "walk_index", "housing_total",
        "pop_low", "pop_high", "emp_low", "emp_high",
        "schools_low", "schools_high", "colleges_low", "colleges_high",
        "doctors_low", "doctors_high", "pharmacies_low", "pharmacies_high",
        "retail_low", "retail_high", "supermarket_low", "supermarket_high",
        "parks_low", "parks_high", "trails_low", "trails_high",
        "community_low", "community_high", "transit_low", "transit_high",
        "precip_annual", "temp_min", "temp_max",
        "amb_strava_250m", "amb_strava_500m", "amb_strava_1000m", "amb_strava_2000m",
        "pred_bike_vol_newpath", "pred_ped_vol_newpath"
      )),
      starts_with("alpha_")   # new-path safety alphas (add_block_alphas)
    )

  # Export 
  if(!dir.exists(dirname(output_path))) dir.create(dirname(output_path), recursive = TRUE)
  
  st_write(
    web_blocks, 
    output_path, 
    delete_dsn = TRUE, 
    quiet = TRUE
  )
  
  return(output_path)
}

# Generate Systemic Risk Tables (Appendix A)
generate_localized_appendix_a <- function(links, nodes, processed_crash_proj,
                                          output_path_links   = "data_processed/appendix_a_links.csv",
                                          output_path_nodes   = "data_processed/appendix_a_nodes.csv",
                                          output_path_factors = "data_processed/appendix_a_factors.csv") {
  require(dplyr)
  require(sf)
  require(readr)
  require(tidyr)

  p <- 0.4 # Power parameter from Elvik and Goel (2019)

  # --- Year span for normalization ---
  # Crash data are 2019-2023 (see README "Data vintages"), so 5 years.
  year_span <- 5
  n_years <- length(unique(processed_crash_proj$ACCIDENT_YEAR))
  if (n_years != year_span) {
    warning(sprintf("Crash data has %d distinct years; Appendix A assumes %d", n_years, year_span))
  }

  if (!"urban" %in% names(links) || !"urban" %in% names(nodes)) {
    stop("Appendix A: links and nodes need an `urban` column (see flag_urban())")
  }
  if (!"legs" %in% names(nodes)) {
    stop("Appendix A: nodes need a `legs` column (see finalize_web_network())")
  }

  # --- PREVENT DUPLICATES: Strict 1-to-1 Snapping ---
  nodes_int   <- nodes %>% filter(degree >= 3)
  crashes_int <- processed_crash_proj %>% filter(INTERSECTION == "Y")
  crashes_seg <- processed_crash_proj %>% filter(INTERSECTION != "Y" | is.na(INTERSECTION))

  node_idx <- st_nearest_feature(crashes_int, nodes_int)
  crashes_int$node_id <- nodes_int$node_id[node_idx]

  link_idx <- st_nearest_feature(crashes_seg, links)
  crashes_seg$edge_uid <- links$edge_uid[link_idx]

  # --- AGGREGATION + MODEL ---
  calculate_alphas <- function(network_df, crash_df, mode_label, loc_type, is_node) {

    is_bike  <- mode_label == "Bike"
    exp_col  <- if (is_bike) "bicycle_exposure_class" else "pedestrian_exposure_class"
    vol_col  <- if (is_bike) "pred_bike_vol" else "pred_ped_vol"
    join_col <- if (is_node) "node_id" else "edge_uid"
    keys     <- c("exposure_class", "functional", "urban", if (is_node) "legs")

    mode_crashes <- crash_df %>%
      filter(if (is_bike) BICYCLE_ACCIDENT == "Y" else PEDESTRIAN_ACCIDENT == "Y")

    crash_summary <- mode_crashes %>%
      st_drop_geometry() %>%
      group_by(!!sym(join_col)) %>%
      summarise(
        total_crashes  = n(),
        total_injuries = sum(NUMBER_INJURED, na.rm = TRUE),
        total_deaths   = sum(NUMBER_KILLED, na.rm = TRUE),
        .groups = "drop"
      )

    bins <- network_df %>%
      st_drop_geometry() %>%
      left_join(crash_summary, by = join_col) %>%
      mutate(
        across(starts_with("total_"), ~replace_na(.x, 0)),
        exposure_class = .data[[exp_col]],
        L = if (is_node) 1 else length_ft / 5280,
        V = replace_na(.data[[vol_col]], 0)
      ) %>%
      group_by(across(all_of(keys))) %>%
      summarise(
        prevalence = if (is_node) n() else sum(L, na.rm = TRUE),
        # Exposure as the tool applies it: each site's own L * V^p, summed
        exposure   = sum(L * V^p, na.rm = TRUE),
        crashes    = sum(total_crashes),
        injuries   = sum(total_injuries),
        deaths     = sum(total_deaths),
        .groups = "drop"
      ) %>%
      filter(exposure > 0)

    # Full grid: every combination of the key levels, so the tool never misses
    # a lookup. Combinations with no sites get prevalence 0 and an alpha
    # predicted by the model.
    grid <- expand.grid(lapply(bins[keys], function(x) sort(unique(x))), stringsAsFactors = FALSE) %>%
      left_join(bins, by = keys) %>%
      mutate(across(c(prevalence, exposure, crashes, injuries, deaths), ~replace_na(.x, 0)))

    terms <- ALPHA_MODEL_TERMS[[loc_type]]
    fits  <- lapply(c(crashes = "crashes", injuries = "injuries", deaths = "deaths"),
                    function(o) fit_alpha_model(bins, o, terms[[o]], year_span, newdata = grid))

    out <- grid %>%
      mutate(
        mode         = mode_label,
        alpha_crash  = fits$crashes$alpha,
        alpha_injury = fits$injuries$alpha,
        alpha_death  = fits$deaths$alpha
      )

    bad <- out %>% filter(if_any(starts_with("alpha_"), ~ !is.finite(.)))
    if (nrow(bad) > 0) {
      stop("Appendix A: model couldn't produce alphas for ", mode_label, " ", loc_type)
    }

    factors <- bind_rows(lapply(names(fits), function(o) mutate(fits[[o]]$factors, outcome = o))) %>%
      mutate(location = loc_type, mode = mode_label) %>%
      select(Location = location, Mode = mode, Outcome = outcome, Term = term, Factor = factor)

    list(table = out, factors = factors)
  }

  # --- COMPILE FINAL TABLES ---
  res <- list(
    calculate_alphas(links,     crashes_seg, "Bike", "Roadway",      FALSE),
    calculate_alphas(links,     crashes_seg, "Walk", "Roadway",      FALSE),
    calculate_alphas(nodes_int, crashes_int, "Bike", "Intersection", TRUE),
    calculate_alphas(nodes_int, crashes_int, "Walk", "Intersection", TRUE)
  )

  appendix_a_links <- bind_rows(res[[1]]$table, res[[2]]$table) %>%
    select(
      `Mode` = mode, `Exposure Class` = exposure_class, `Functional Class` = functional,
      `Urban/Rural` = urban, `Prevalence (miles)` = prevalence,
      `α Crash` = alpha_crash, `α Injury` = alpha_injury, `α Death` = alpha_death
    )

  appendix_a_nodes <- bind_rows(res[[3]]$table, res[[4]]$table) %>%
    select(
      `Mode` = mode, `Exposure Class` = exposure_class, `Functional Class` = functional,
      `Urban/Rural` = urban, `Legs` = legs, `Prevalence (count)` = prevalence,
      `α Crash` = alpha_crash, `α Injury` = alpha_injury, `α Death` = alpha_death
    )

  # Model multipliers (exp of each coefficient) -- documentation of the table
  appendix_a_factors <- bind_rows(lapply(res, `[[`, "factors"))

  if(!dir.exists(dirname(output_path_links))) dir.create(dirname(output_path_links), recursive = TRUE)

  write_csv(appendix_a_links,   output_path_links)
  write_csv(appendix_a_nodes,   output_path_nodes)
  write_csv(appendix_a_factors, output_path_factors)

  return(c(output_path_links, output_path_nodes, output_path_factors))
}

#' Add the Appendix A alphas a NEW path would get in each context block.
#'
#' A drawn path is treated as a new off-street path (functional "Local Road",
#' as for the Track B volumes). For each block: urban/rural from the block's
#' centroid; volume class from the block's precomputed new-path volumes,
#' classified with the network's cut points; then the alphas looked up from the
#' Appendix A tables. Adds 18 columns, alpha_<bike|ped>_<link|int3|int4>_<crash|injury|death>:
#' link = the new path itself; int3 / int4 = a new intersection where 3 / 4+
#' links meet.
#' @param blocks              sf context blocks with pred_bike_vol_newpath / pred_ped_vol_newpath
#' @param urban_sf            polygons from load_urban_areas()
#' @param appendix_files      paths from generate_localized_appendix_a() (links, nodes, ...)
#' @param cut_points          exposure-class cut-point table from exposure_class_breaks()
add_block_alphas <- function(blocks, urban_sf, appendix_files, cut_points) {
  blocks <- flag_urban(blocks, urban_sf)

  # Read a lookup table; rename the three alpha columns by their ending (avoids
  # matching the Greek letter in the header).
  read_lookup <- function(path) {
    t <- readr::read_csv(path, show_col_types = FALSE)
    if ("Legs" %in% names(t)) t$Legs <- as.character(t$Legs)
    a <- grep(" (Crash|Injury|Death)$", names(t))
    names(t)[a] <- paste0("alpha_", tolower(sub(".* ", "", names(t)[a])))
    t
  }
  lk <- read_lookup(appendix_files[1])
  nd <- read_lookup(appendix_files[2])
  key <- function(...) paste(..., sep = "|")

  for (m in c("Bike", "Walk")) {
    tag <- if (m == "Bike") "bike" else "ped"
    vol <- blocks[[paste0("pred_", tag, "_vol_newpath")]]
    # Ped new-path volume is a node (crossing-scale) value; the path itself carries vol / PED_ALONG_K,
    # the same rule as network links (map_volumes_across_network).
    cls_link <- classify_exposure(if (tag == "ped") vol / PED_ALONG_K else vol, cut_points, "Roadway", m)
    cls_int  <- classify_exposure(vol, cut_points, "Intersection", m)

    idx <- match(key(m, cls_link, "Local Road", blocks$urban),
                 key(lk$Mode, lk$`Exposure Class`, lk$`Functional Class`, lk$`Urban/Rural`))
    for (o in c("crash", "injury", "death")) {
      blocks[[sprintf("alpha_%s_link_%s", tag, o)]] <- lk[[paste0("alpha_", o)]][idx]
    }
    for (legs in c("3", "4+")) {
      idx <- match(key(m, cls_int, "Local Road", blocks$urban, legs),
                   key(nd$Mode, nd$`Exposure Class`, nd$`Functional Class`, nd$`Urban/Rural`, nd$Legs))
      sfx <- if (legs == "3") "int3" else "int4"
      for (o in c("crash", "injury", "death")) {
        blocks[[sprintf("alpha_%s_%s_%s", tag, sfx, o)]] <- nd[[paste0("alpha_", o)]][idx]
      }
    }
  }

  alpha_cols <- grep("^alpha_(bike|ped)_", names(blocks), value = TRUE)
  if (any(!is.finite(as.matrix(sf::st_drop_geometry(blocks)[alpha_cols])))) {
    stop("add_block_alphas: some blocks did not match an Appendix A row")
  }
  blocks$urban <- NULL
  blocks
}

#' CA-wide age x sex distribution of nonfatal injured pedestrians and bicyclists.
#'
#' Counts SWITRS 2019-2023 victims by mode, sex and GBD 2023 age group. The
#' within-mode shares are the weights w_sam used to average GBD YLD per injury
#' in the Section 7.4 safety benefit, so outputs use the GBD labels (cause, sex,
#' age) and join directly to the GBD YLD / incidence data.
#'
#' Kept: VICTIM_ROLE 3 (pedestrian) and 4 (bicyclist); VICTIM_DEGREE_OF_INJURY
#' 2-7 (nonfatal injury: legacy SWITRS codes 2 severe, 3 other visible,
#' 4 complaint of pain, and CCRS codes 5 suspected serious, 6 suspected minor,
#' 7 possible). Killed (1) are excluded since deaths are valued at VSL.
#' Victims with unknown sex (not M/F) or age (missing or >= 998) are dropped and
#' shares are computed from the rest. All mode x sex x age cells are returned,
#' with n = 0 for empty cells.
#' @param victim_file path to the SWITRS VICTIM table CSV
#' @param output_path CSV to write
#' @return output_path (for a format = "file" target)
summarize_injury_age_sex <- function(victim_file, output_path) {
  age_breaks <- c(seq(0, 85, by = 5), Inf)
  age_labels <- c("<5 years",
                  paste0(seq(5, 80, by = 5), "-", seq(9, 84, by = 5), " years"),
                  "85+ years")
  modes <- c(bike = "Cyclist road injuries", ped = "Pedestrian road injuries")

  v <- read_csv(victim_file, show_col_types = FALSE,
                col_select = c(VICTIM_ROLE, VICTIM_SEX, VICTIM_AGE, VICTIM_DEGREE_OF_INJURY),
                col_types = cols(.default = col_character()))

  counts <- v %>%
    mutate(role   = suppressWarnings(as.integer(VICTIM_ROLE)),
           degree = suppressWarnings(as.integer(VICTIM_DEGREE_OF_INJURY)),
           age_n  = suppressWarnings(as.numeric(VICTIM_AGE))) %>%
    filter(role %in% c(3L, 4L),
           degree %in% 2:7,
           VICTIM_SEX %in% c("M", "F"),
           !is.na(age_n), age_n >= 0, age_n < 998) %>%
    mutate(mode = if_else(role == 4L, "bike", "ped"),
           sex  = if_else(VICTIM_SEX == "M", "Male", "Female"),
           age  = as.character(cut(age_n, age_breaks, labels = age_labels, right = FALSE))) %>%
    count(mode, sex, age, name = "n")

  out <- expand_grid(mode = names(modes), sex = c("Male", "Female"), age = age_labels) %>%
    left_join(counts, by = c("mode", "sex", "age")) %>%
    mutate(n     = replace_na(n, 0L),
           cause = unname(modes[mode])) %>%
    group_by(mode) %>%
    mutate(share = if (sum(n) > 0) n / sum(n) else NA_real_) %>%
    ungroup() %>%
    select(mode, cause, sex, age, n, share)

  if (!dir.exists(dirname(output_path))) dir.create(dirname(output_path), recursive = TRUE)
  write_csv(out, output_path)
  output_path
}
