# Data pipeline with R targets package on R 4.2.3
# requires...
library(targets)
library(tarchetypes)
library(furrr)
library(crew)

# Hard coding functions source becuase I'm sourcing from a local git repo while
# the pipeline runs with the working directory set to the cloud drive (Box) 
# Expected working dir to be cloud drive project root so that data paths 
# ("data_raw/...") and the _targets store live on the cloud drive.
tar_source("C:/Users/Dillon/projects/california-atbc-tool-data-pipeline/src/functions")

tar_option_set(
  packages = c("tidyverse", "sf", "lubridate", "osmextract", "nngeo", "zip",
               "readr", "purrr", "furrr", "httr", "jsonlite",
               "lightgbm", "terra", "prism", "rsample", "digest"),
  # 4 crew workers for the parallel (mapped) enrichment targets.
  controller = crew_controller_local(workers = 4),
  # transient: free each target's data once its dependents finish so the
  # memory-heavy main-process targets (topology, snap) don't accumulate every
  # upstream object in RAM (the old "persistent" setting paged at ~50 GB). If a
  # target turns out to need its deps kept resident, override per-target with
  # tar_target(..., memory = "persistent").
  memory = "transient",
  garbage_collection = TRUE
)


list(
  # ============================================================================
  # SECTION 1: NETWORK & INFRASTRUCTURE
  # ============================================================================
  tar_target(
    strava_zip_files, 
    list.files("data_raw/strava_caltrans_district_2023", 
               pattern = "all_edges_yearly_.*\\.zip$", 
               full.names = TRUE)
  ),
  
  tar_target(strava_raw, load_strava_network(strava_zip_files)),
  tar_target(osm_reference, get_statewide_osm()),
  tar_target(osm_processed, process_osm_tags(osm_reference)),
  
  tar_target(
    master_network,
    match_strava_to_osm(strava_raw, osm_processed)
  ),
  
  # ============================================================================
  # SECTION 2: CONTEXT LAYERS (SLD, WI, Crash, Weather)
  # ============================================================================
  # smart location data and national walk index data 
  tar_target(sld_shp_file, "data_raw/SLD/SmartLocationDb.shp", format = "file"),
  tar_target(wi_shp_file, "data_raw/SLD/Natl_WI.shp", format = "file"),
  
  tar_target(
    sld_data,
    st_read(sld_shp_file, layer = "SmartLocationDb") %>%
      select(
        GEOID10, 
        D1B,      # Population Density (Gross)
        D2A_JPHH, # Jobs per Household
        D3b,      # Street Network Density
        D4a,      # Distance to Transit
        geometry
      ) %>%
      st_transform(3310)
  ),
  
  tar_target(
    wi_data,
    st_read(wi_shp_file, quiet = TRUE) %>%
      st_transform(3310) %>%
      select(GEOID10, NatWalkInd)
  ),
  
  # PRISM 4km annual climate (ppt / tmin / tmax), auto-downloaded + cached.
  # Tracked as a file target (the three .bil paths).
  tar_target(
    prism_paths,
    get_prism_climate(2023),
    format = "file"
  ),
  
  # 2020 Census Urban Areas (TIGER/Line), auto-downloaded + cached; used to flag
  # links/nodes Urban vs Rural for the Appendix A safety lookup.
  tar_target(urban_areas_file, get_urban_areas(), format = "file"),
  tar_target(urban_areas, load_urban_areas(urban_areas_file)),

  # TIMS processed switrs data
  tar_target(switrs_file, "data_raw/switrs_2019_2023/CRASH_PED_BIKE_2019-2023_20240912.csv", format = "file"),
  tar_target(processed_crash, process_switrs_data(switrs_file)),
  
  tar_target(
    census_blocks,
    st_read("data_raw/census/blocks_optimized.gpkg", quiet = TRUE) %>% 
      st_transform(3310)
  ),
  # ============================================================================
  # SECTION 3: COUNT DATA (Ground Truth)
  # ============================================================================
  # files from UCB SafeTREC
  tar_target(ucb_bike_file, "data_raw/ucb_bike_AADB/Model_clean_data_july23_AADBT.csv", format = "file"),
  tar_target(ucb_ped_file, "data_raw/ucb_ped_AADP/PSIP_allvars_20200503_wSHS_newFC.csv", format = "file"),
  
  tar_target(ucb_bike_clean, load_ucb_bike(ucb_bike_file)),
  tar_target(ucb_ped_clean, load_ucb_ped(ucb_ped_file)),
  
  # files from https://data.ca.gov/dataset/at-count-dataset
  tar_target(caltrans_bike_files, list.files("data_raw/atd", pattern = "caltrans_bicycle.*\\.csv", full.names = TRUE),
             format = "file", cue = tar_cue(mode = "always")),   # re-list each run so new yearly files are picked up
  tar_target(caltrans_ped_files, list.files("data_raw/atd", pattern = "caltrans_pedestrian.*\\.csv", full.names = TRUE),
             format = "file", cue = tar_cue(mode = "always")),
  
  tar_target(caltrans_bike_clean, process_caltrans_counts(caltrans_bike_files, mode = "bike")),
  tar_target(caltrans_ped_clean, process_caltrans_counts(caltrans_ped_files, mode = "ped")),

  # CAT Data Portal counts (catdataportal.berkeley.edu) -- ~3,400 mostly-new sites
  # incl. Trail / Mid-block facilities the UCB data lacks. Hourly counts expanded
  # via the internal-seasonality method; de-duplicated against UCB sites.
  tar_target(
    catdp_dir,
    {
      d <- list.dirs("data_raw/catdp", recursive = FALSE)
      d <- sort(d[grepl("counts_export_[0-9]{8}$", d)])
      if (length(d) == 0) stop("No data_raw/catdp/counts_export_YYYYMMDD folder found")
      tail(d, 1)   # newest export (folder name date sorts lexically)
    },
    cue = tar_cue(mode = "always")   # only adds a newly added export folder
  ),
  tar_target(
    catportal_files,
    list.files(catdp_dir, pattern = "\\.csv\\.gz$|counts_zip_metadata\\.csv$", full.names = TRUE),
    format = "file"
  ),
  tar_target(
    catportal_clean,
    load_catportal_counts(
      catdp_dir = dirname(catportal_files[1]),
      ucb_sites = ucb_bike_clean %>% select(lat, lon),   # bike-only dedup (CAT ped screenlines != UCB ped crossings)
      dedup_dist_m = 30
    )
  ),
  tar_target(catportal_bike_clean, catportal_clean %>% filter(mode == "bike")),
  tar_target(catportal_ped_clean,  catportal_clean %>% filter(mode == "ped")),

  tar_target(all_bike_points, bind_rows(ucb_bike_clean, caltrans_bike_clean, catportal_bike_clean)),
  tar_target(all_ped_points, bind_rows(ucb_ped_clean, caltrans_ped_clean, catportal_ped_clean)),
  
  tar_target(ground_truth_counts, bind_rows(all_bike_points, all_ped_points)),
  
  # ============================================================================
  # SECTION 4: DATA ENRICHMENT
  # ============================================================================

  # Split the Strava target into 8 chunks for the parallel (mapped) enrichment.
  tar_group_count(
    strava_chunks,
    master_network,
    count = 8
  ),

  # Base Joins (OSM, SLD, WI, Weather - all together)
  tar_target(
    strava_base,
    enrich_base_network(strava_chunks, osm_processed, sld_data, wi_data, prism_paths),
    pattern = map(strava_chunks),
    iteration = "list"
  ),

  # Crashes
  tar_target(processed_crash_proj, st_transform(processed_crash, 3310)),

  tar_target(
    strava_with_crashes,
    enrich_crashes(strava_base, processed_crash_proj),
    pattern = map(strava_base),
    iteration = "list"
  ),

  # Census joins
  tar_target(
    strava_with_census,
    enrich_census(strava_with_crashes, census_blocks),
    pattern = map(strava_with_crashes),
    iteration = "list"
  ),

  # Final Model Feature Calculations
  tar_target(
    enriched_strava_chunks,
    calculate_model_features(strava_with_census),
    pattern = map(strava_with_census),
    iteration = "list"
  ),

  # Re-combine chunks into Master
  tar_target(
    enriched_bike_network,
    bind_rows(enriched_strava_chunks) %>% st_as_sf()
  ),

  # Build network topology (links from/to + node geometry/attributes) over the
  # full network. deployment="main"; memory="transient" (global) keeps upstream
  # objects from accumulating here.
  tar_target(
    network_topology,
    prep_network_topology(enriched_bike_network),
    deployment = "main"
  ),

  # Snap ground-truth counts onto the network (bike -> links via axis assignment,
  # ped -> nearest node). deployment="main".
  tar_target(
    partitioned_data,
    snap_counts_to_network(ground_truth_counts, network_topology),
    deployment = "main"
  ),
  
  # Ambient Strava demand field (raster focal-sum), added later -----------
  # Attempted vector operatoins that were far too computationally intensive, so 
  # shifted to raster with output stored as a .tif file target. All
  # ambient extractions below are fast lookups against it.
  tar_target(
    strava_grid,
    build_strava_grid(master_network, "data_processed/strava_grid.tif"),
    format = "file",
    deployment = "main"
  ),

  # ============================================================================
  # SECTION 5: MODELING (LightGBM Tweedie)
  # ============================================================================
  # --- Training data: snapped counts + ambient features ----------------------
  tar_target(
    bike_train,
    partitioned_data$links_train %>%
      mutate(across(where(is.numeric), ~tidyr::replace_na(., 0))) %>%
      bind_cols(extract_ambient(strava_grid, .))
  ),
  tar_target(
    ped_train,
    partitioned_data$nodes_train %>%
      # CAT along-link (screenline/path) counts -> crossing scale (see PED_ALONG_K in modeling.R)
      mutate(aadp = if_else(source == "CAT_Portal" & !(location_type %in% "Intersection"), aadp * PED_ALONG_K, aadp)) %>%
      mutate(across(where(is.numeric), ~tidyr::replace_na(., 0))) %>%
      bind_cols(extract_ambient(strava_grid, .))
  ),

  # --- Validation (spatial 10-fold; reports class accuracy + absolute error) -
  # Track A = existing network (with on-link Strava); Track B = new off-street
  # paths (Strava-free, for the web tool). crew runs these in parallel.
  tar_target(val_bike_A, validate_lgb(bike_train, PREDICTORS_A, "aadb")),
  tar_target(val_bike_B, validate_lgb(bike_train, PREDICTORS_B, "aadb")),
  tar_target(val_ped_A,  validate_lgb(ped_train,  PREDICTORS_A, "aadp")),
  tar_target(val_ped_B,  validate_lgb(ped_train,  PREDICTORS_B, "aadp")),

  # --- Final models trained on ALL data --------------------------------------
  tar_target(model_bike_A, train_lgb(bike_train, PREDICTORS_A, "aadb")),  # existing network
  tar_target(model_ped_A,  train_lgb(ped_train,  PREDICTORS_A, "aadp")),
  tar_target(model_bike_B, train_lgb(bike_train, PREDICTORS_B, "aadb")),  # new paths (web tool)
  tar_target(model_ped_B,  train_lgb(ped_train,  PREDICTORS_B, "aadp")),
  
  # ============================================================================
  # SECTION 6: PREDICTIONS
  # ============================================================================
  
  # Prediction networks + ambient features (fast lookup against strava_grid).
  tar_target(network_links,
             partitioned_data$links_predict %>% bind_cols(extract_ambient(strava_grid, .)),
             deployment = "main"
  ),
  tar_target(network_nodes,
             partitioned_data$nodes_predict %>% bind_cols(extract_ambient(strava_grid, .)),
             deployment = "main"
  ),

  # Generate Predictions (Track A models: on-link Strava available on the
  # existing network). Maps bike volumes to Links and ped volumes to Nodes.
  tar_target(
    final_predictions,
    predict_split_networks(
      bike_model = model_bike_A,
      ped_model  = model_ped_A,
      link_net   = network_links,
      node_net   = network_nodes
    )
  ),
  
  # ============================================================================
  # SECTION 7: WEBTOOL specific data prep and models
  # ============================================================================
  
  # Group Census Blocks for Parallel Processing
  # Split 400k blocks into 32 chunks
  tar_group_count(
    census_chunks,
    census_blocks,
    count = 32
  ),
  
  # Enrich Chunks in Parallel
  tar_target(
    web_blocks_raw_chunks,
    enrich_census_chunk(
      census_chunk = census_chunks,
      sld_sf       = sld_data,         
      wi_sf        = wi_data,          
      crash_sf     = processed_crash,
      prism_paths  = prism_paths
    ),
    pattern = map(census_chunks),
    iteration = "list"
  ),
  
  # Combine & Finalize
  tar_target(
    web_context_map,
    prepare_web_blocks(
      enriched_chunks = do.call(rbind,web_blocks_raw_chunks),
      min_sqm_threshold = 1000
    )
  ),

  # ============================================================================
  # SECTION 8: WEBTOOL OUTPUTS
  # ============================================================================

  # Prepare Web Context Blocks
  # Location-derived predictors (context + ambient Strava) for the web tool's
  # spatial join, and the precomputed Track B new-off-street-path volumes
  # (pred_bike_vol_newpath / pred_ped_vol_newpath), and the Appendix A safety
  # alphas a new path in each block would get (alpha_<bike|ped>_<link|int3|int4>_*).
  # The web tool reads those columns from its spatial join.
  tar_target(
    web_blocks_export_file,
    prepare_and_export_web_blocks(
      data = web_blocks_raw_chunks,
      strava_grid = strava_grid,
      bike_model = model_bike_B,
      ped_model  = model_ped_B,
      output_path = "data_processed/context_blocks.geojson",
      urban_sf = urban_areas,
      appendix_files = appendix_a_csvs,
      cut_points = cut_points
    ),
    format = "file"
  ),
  
  # Map Volumes Across Network
  # Spreads bike volumes to nodes, and ped volumes to links
  tar_target(
    web_ready_network,
    map_volumes_across_network(
      links = final_predictions$links,
      nodes = final_predictions$nodes
    )
  ),

  # Exposure-class (Low/Medium/High) volume cut points: used to classify the
  # network (finalize_web_network) and new-path volumes on the context blocks.
  tar_target(
    cut_points,
    exposure_class_breaks(web_ready_network$links, web_ready_network$nodes)
  ),

  # Finalize Web Network Attributes
  # Calculates exposure classes, maps functional classifications, calculates lengths, and renames fields
  tar_target(
    final_web_network,
    finalize_web_network(
      links = web_ready_network$links,
      nodes = web_ready_network$nodes,
      cut_points = cut_points
    )
  ),
  
  # Flag links and nodes Urban / Rural (inside a 2020 Census Urban Area).
  # Feeds the Appendix A lookup and the web-tool GeoJSON exports.
  tar_target(
    final_web_network_urban,
    list(
      links = flag_urban(final_web_network$links, urban_areas),
      nodes = flag_urban(final_web_network$nodes, urban_areas)
    )
  ),

  # Generates Localized Safety Appendix A (CSVs): links + nodes lookup tables
  # (alpha per bin from a Poisson model) and the model multipliers (factors)
  # for reference only.
  tar_target(
    appendix_a_csvs,
    generate_localized_appendix_a(
      links = final_web_network_urban$links,
      nodes = final_web_network_urban$nodes,
      processed_crash_proj = processed_crash_proj,
      output_path_links   = "data_processed/appendix_a_links.csv",
      output_path_nodes   = "data_processed/appendix_a_nodes.csv",
      output_path_factors = "data_processed/appendix_a_factors.csv"
    ),
    format = "file"
  ),
  
  # Export Final Network Layers (GeoJSON)
  tar_target(
    export_links_geojson,
    {
      path <- "data_processed/links.geojson"
      st_write(
        st_transform(final_web_network_urban$links, 4326),  # web data in lon/lat
        path,
        driver = "GeoJSON",
        delete_dsn = TRUE,
        quiet = TRUE
      )
      path
    },
    format = "file"
  ),
  
  # Save Intersections (Nodes) to geojson
  tar_target(
    export_nodes_geojson,
    {
      path <- "data_processed/nodes.geojson"
      st_write(
        # Remove `degree` from the nodes for export since 
        # `legs` ("3" / "4+" / empty = not an intersection) is already there.
        st_transform(dplyr::select(final_web_network_urban$nodes, -degree), 4326),
        path,
        driver = "GeoJSON",
        delete_dsn = TRUE,
        quiet = TRUE
      )
      path
    },
    format = "file"
  ),

  # CA-wide age x sex distribution of nonfatal injured pedestrians / bicyclists
  # (SWITRS 2019-2023 victims). Shares are the weights w_sam for YLD per injury
  # in the Section 7.4 safety benefit; age groups match GBD 2023 so the CSV
  # joins directly to GBD YLD / incidence.
  tar_target(switrs_victim_file,
             "data_raw/switrs_2019_2023/VICTIM_PED_BIKE_2019-2023_20240912.csv",
             format = "file"),
  tar_target(
    injury_age_sex_csv,
    summarize_injury_age_sex(switrs_victim_file,
                             output_path = "data_processed/injury_age_sex_ca.csv"),
    format = "file"
  )
)