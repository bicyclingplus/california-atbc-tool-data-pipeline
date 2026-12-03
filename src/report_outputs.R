# Report Section 4 tables + figures -> one Word document
#
# Builds every table and map for report Section 4 ("Estimate Existing Active
# Travel") from the targets store and stitches them into a single .docx, in
# report order with report numbering, for copy/paste into the report. Text for
# the section lives in README_Section4.md; its placeholders name the captions here.
#
# Run INTERACTIVELY in R 4.2.3 after config.R (working dir = Box project root,
# function library sourced). Rscript segfaults reading the Box RDS files.
#
# Output: data_processed/report/section4_outputs.docx
#         data_processed/report/section6_3_outputs.docx (safety-rate validation
#         table; needs src/model_tuning/safety_alpha_error_estimation.R output)
#         data_processed/report/appendix_a_outputs.docx (Appendix A safety tables)
library(targets)
library(dplyr)
library(tidyr)
library(ggplot2)
library(sf)
library(officer)
library(flextable)

# ============================================================================
# LABELS
# ============================================================================
SOURCE_LABELS <- c(
  UCB_GoldStandard     = "UC Berkeley SafeTREC",   # relabeled per mode below
  Caltrans_InternalExp = "Caltrans AT Count Dataset",
  CAT_Portal           = "CA Active Transportation Data Portal"
)

source_label <- function(source, mode) {
  lab <- unname(SOURCE_LABELS[source])
  lab[source == "UCB_GoldStandard" & mode == "bike"] <- "Statewide AADBT (Miah et al. 2024b)"
  lab[source == "UCB_GoldStandard" & mode == "ped"]  <- "SHS pedestrian model (Griswold et al. 2019)"
  lab[is.na(lab)] <- source[is.na(lab)]
  lab
}

MODEL_LABELS <- c(A = "Existing network (A)", B = "New facility (B)")

# One row per predictor in PREDICTORS_A (modeling.R). build_predictor_table()
# stops if a predictor is added to the model without a row here.
PREDICTOR_INFO <- tribble(
  ~code,              ~category,             ~source,                                   ~variable,                                                         ~type,
  "strava_vol_total", "Strava (on-link)",    "Strava Metro (2023)",                     "Annual trips on the link; at nodes, crossing volume of the meeting links", "Numeric",
  "amb_strava_250m",  "Ambient Strava",      "Strava Metro (2023), 100 m grid",         "Trips within 0-250 m (log)",                                      "Numeric",
  "amb_strava_500m",  "Ambient Strava",      "Strava Metro (2023), 100 m grid",         "Trips within 250-500 m ring (log)",                               "Numeric",
  "amb_strava_1000m", "Ambient Strava",      "Strava Metro (2023), 100 m grid",         "Trips within 500-1,000 m ring (log)",                             "Numeric",
  "amb_strava_2000m", "Ambient Strava",      "Strava Metro (2023), 100 m grid",         "Trips within 1,000-2,000 m ring (log)",                           "Numeric",
  "infra_type",       "Roadway / facility",  "OpenStreetMap",                           "Bicycle facility type",                                           "Categorical: separated path, buffered lane, bike lane, marked shared lane, quiet street, shared arterial, other",
  "functional",       "Roadway / facility",  "OpenStreetMap",                           "Road functional class",                                           "Categorical: Major, Minor, Local Road",
  "is_paved",         "Roadway / facility",  "OpenStreetMap",                           "Paved surface",                                                   "Categorical: yes, no",
  "speed_limit",      "Roadway / facility",  "OpenStreetMap",                           "Posted speed limit (mph; class default when untagged)",           "Numeric",
  "emp_density",      "Built environment",   "EPA Smart Location Database",             "Gross population density (D1B)",                                  "Numeric",
  "int_density",      "Built environment",   "EPA Smart Location Database",             "Street intersection density (D3B)",                               "Numeric",
  "walk_index",       "Built environment",   "EPA National Walkability Index",          "National Walkability Index",                                      "Numeric",
  "housing_total",    "Accessibility",       "PeopleForBikes BNA",                      "Housing units in census block",                                   "Numeric",
  "pop_low",          "Accessibility",       "PeopleForBikes BNA",                      "Population reachable, low-stress network",                        "Numeric",
  "pop_high",         "Accessibility",       "PeopleForBikes BNA",                      "Population reachable, all streets",                               "Numeric",
  "emp_low",          "Accessibility",       "PeopleForBikes BNA",                      "Jobs reachable, low-stress network",                              "Numeric",
  "emp_high",         "Accessibility",       "PeopleForBikes BNA",                      "Jobs reachable, all streets",                                     "Numeric",
  "schools_low",      "Accessibility",       "PeopleForBikes BNA",                      "K-12 schools reachable, low-stress network",                      "Numeric",
  "schools_high",     "Accessibility",       "PeopleForBikes BNA",                      "K-12 schools reachable, all streets",                             "Numeric",
  "colleges_low",     "Accessibility",       "PeopleForBikes BNA",                      "Colleges reachable, low-stress network",                          "Numeric",
  "colleges_high",    "Accessibility",       "PeopleForBikes BNA",                      "Colleges reachable, all streets",                                 "Numeric",
  "doctors_low",      "Accessibility",       "PeopleForBikes BNA",                      "Doctor offices reachable, low-stress network",                    "Numeric",
  "doctors_high",     "Accessibility",       "PeopleForBikes BNA",                      "Doctor offices reachable, all streets",                           "Numeric",
  "pharmacies_low",   "Accessibility",       "PeopleForBikes BNA",                      "Pharmacies reachable, low-stress network",                        "Numeric",
  "pharmacies_high",  "Accessibility",       "PeopleForBikes BNA",                      "Pharmacies reachable, all streets",                               "Numeric",
  "retail_low",       "Accessibility",       "PeopleForBikes BNA",                      "Retail centers reachable, low-stress network",                    "Numeric",
  "retail_high",      "Accessibility",       "PeopleForBikes BNA",                      "Retail centers reachable, all streets",                           "Numeric",
  "supermarket_low",  "Accessibility",       "PeopleForBikes BNA",                      "Supermarkets reachable, low-stress network",                      "Numeric",
  "supermarket_high", "Accessibility",       "PeopleForBikes BNA",                      "Supermarkets reachable, all streets",                             "Numeric",
  "parks_low",        "Accessibility",       "PeopleForBikes BNA",                      "Parks reachable, low-stress network",                             "Numeric",
  "parks_high",       "Accessibility",       "PeopleForBikes BNA",                      "Parks reachable, all streets",                                    "Numeric",
  "trails_low",       "Accessibility",       "PeopleForBikes BNA",                      "Trails reachable, low-stress network",                            "Numeric",
  "trails_high",      "Accessibility",       "PeopleForBikes BNA",                      "Trails reachable, all streets",                                   "Numeric",
  "community_low",    "Accessibility",       "PeopleForBikes BNA",                      "Community centers reachable, low-stress network",                 "Numeric",
  "community_high",   "Accessibility",       "PeopleForBikes BNA",                      "Community centers reachable, all streets",                        "Numeric",
  "transit_low",      "Accessibility",       "PeopleForBikes BNA",                      "Transit stops reachable, low-stress network",                     "Numeric",
  "transit_high",     "Accessibility",       "PeopleForBikes BNA",                      "Transit stops reachable, all streets",                            "Numeric",
  "precip_annual",    "Climate",             "PRISM 4 km (2023)",                       "Annual precipitation (mm)",                                       "Numeric",
  "temp_min",         "Climate",             "PRISM 4 km (2023)",                       "Mean daily minimum temperature (deg C)",                          "Numeric",
  "temp_max",         "Climate",             "PRISM 4 km (2023)",                       "Mean daily maximum temperature (deg C)",                          "Numeric"
)

# ============================================================================
# TABLE BUILDERS (return data frames)
# ============================================================================

# Tercile cut points, same definition as validate_lgb() (modeling.R).
tercile_breaks <- function(y) {
  y <- pmax(y[!is.na(y)], 0)
  stats::quantile(y, c(0, 1/3, 2/3, 1), names = FALSE)
}

classify_terciles <- function(x, q) {
  cls <- cut(x, q, include.lowest = TRUE, labels = c("low", "mid", "high"))
  cls[x > q[4]] <- "high"; cls[is.na(cls)] <- "high"
  cls
}

# Table 2: count data by mode x source.
build_count_table <- function(bike_train, ped_train) {
  one <- function(d, target, mode) {
    d <- sf::st_drop_geometry(d) %>% filter(!is.na(.data[[target]]))
    q <- tercile_breaks(d[[target]])
    d %>%
      mutate(y = pmax(.data[[target]], 0), low = y <= q[2]) %>%
      group_by(source) %>%
      summarise(
        Sites        = n_distinct(spatial_id),
        Observations = n(),
        Years        = if (min(year) == max(year)) as.character(min(year))
                       else paste0(min(year), "-", max(year)),
        `Median`     = round(median(y)),
        `IQR`        = paste0(round(quantile(y, 0.25)), "-", round(quantile(y, 0.75))),
        `% low tercile` = round(100 * mean(low)),
        .groups = "drop"
      ) %>%
      mutate(Mode = if (mode == "bike") "Bicycle (AADBT)" else "Pedestrian (AADPT)",
             Source = source_label(source, mode)) %>%
      arrange(desc(Sites)) %>%
      bind_rows(tibble(
        Mode = unique(.$Mode), Source = "Total",
        Sites = n_distinct(d$spatial_id), Observations = nrow(d),
        Years = paste0(min(d$year), "-", max(d$year)),
        Median = round(median(pmax(d[[target]], 0))),
        IQR = paste0(round(quantile(pmax(d[[target]], 0), 0.25)), "-",
                     round(quantile(pmax(d[[target]], 0), 0.75))),
        `% low tercile` = round(100 * mean(pmax(d[[target]], 0) <= q[2]))
      )) %>%
      select(Mode, Source, Sites, Observations, Years, Median, IQR, `% low tercile`)
  }
  bind_rows(one(bike_train, "aadb", "bike"), one(ped_train, "aadp", "ped"))
}

# Table 3: predictors, generated from the model's predictor sets.
build_predictor_table <- function(predictors_a = PREDICTORS_A,
                                  predictors_b = PREDICTORS_B) {
  missing <- setdiff(predictors_a, PREDICTOR_INFO$code)
  if (length(missing) > 0)
    stop("PREDICTOR_INFO has no row for: ", paste(missing, collapse = ", "))
  PREDICTOR_INFO %>%
    filter(code %in% predictors_a) %>%
    mutate(Models = if_else(code %in% predictors_b, "A, B", "A only")) %>%
    select(Category = category, `Data source` = source, Variable = variable,
           `Data type` = type, Models)
}

# Hyperparameters of the four models, straight from lgb_params().
build_hyperparam_table <- function() {
  nrounds <- eval(formals(train_lgb)$nrounds)
  combos <- expand.grid(track = c("A", "B"), target = c("aadb", "aadp"),
                        stringsAsFactors = FALSE)
  purrr::pmap_dfr(combos, function(track, target) {
    p <- lgb_params(target, track)
    tibble(
      Model = paste(if (target == "aadb") "Bicycle" else "Pedestrian", "-",
                    MODEL_LABELS[[track]]),
      `Tweedie power`       = p$tweedie_variance_power,
      `Leaves`              = p$num_leaves,
      `Min. obs. per leaf`  = p$min_data_in_leaf,
      `Feature fraction`    = p$feature_fraction,
      `Row fraction`        = p$bagging_fraction,
      `L1`                  = p$lambda_l1,
      `L2`                  = p$lambda_l2,
      `Learning rate`       = p$learning_rate,
      `Trees`               = nrounds
    )
  })
}

build_tercile_table <- function(bike_train, ped_train) {
  row <- function(d, target, mode) {
    q <- tercile_breaks(sf::st_drop_geometry(d)[[target]])
    tibble(Mode = mode,
           Low  = paste0("0-", round(q[2])),
           Medium = paste0(round(q[2]), "-", round(q[3])),
           High = paste0("> ", round(q[3])))
  }
  bind_rows(row(bike_train, "aadb", "Bicycle (AADBT)"),
            row(ped_train,  "aadp", "Pedestrian (AADPT)"))
}

# Performance of one mode's two models (Tables 4 and 6). Per-fold class accuracy
# gives the standard error used as the equivalence band in tuning.
build_performance_table <- function(val_A, val_B) {
  one <- function(v, track) {
    o <- v$oof
    q <- tercile_breaks(o$obs)
    fold_acc <- o %>%
      mutate(oc = classify_terciles(obs, q), pc = classify_terciles(pred, q)) %>%
      group_by(fold) %>%
      summarise(acc = mean(oc == pc), .groups = "drop") %>%
      pull(acc)
    mae <- v$median_abs_err
    tibble(
      Metric = c("Count locations", "Observations",
                 "Volume class accuracy", "Std. error of accuracy (across folds)",
                 "Severe misclassification (low <-> high)", "RMSE",
                 "Median absolute error, low tercile",
                 "Median absolute error, medium tercile",
                 "Median absolute error, high tercile"),
      value = c(
        format(n_distinct(o$spatial_id), big.mark = ","),
        format(nrow(o), big.mark = ","),
        sprintf("%.1f%%", 100 * v$class_accuracy),
        sprintf("%.1f%%", 100 * sd(fold_acc) / sqrt(length(fold_acc))),
        sprintf("%.1f%%", 100 * v$off_by_two),
        format(round(v$rmse), big.mark = ","),
        format(round(mae[["low"]], 1), big.mark = ","),
        format(round(mae[["mid"]]), big.mark = ","),
        format(round(mae[["high"]]), big.mark = ",")
      ),
      track = MODEL_LABELS[[track]]
    )
  }
  bind_rows(one(val_A, "A"), one(val_B, "B")) %>%
    pivot_wider(names_from = track, values_from = value)
}

# Error margins (Tables 5 and 7), same layout as the previous report tables.
build_error_margin_table <- function(val_A, val_B) {
  probs <- c(0.25, 0.50, 0.75, 0.99)
  one <- function(v, track) {
    ae <- abs(v$oof$pred - v$oof$obs)
    tibble(`% of locations predicted` = paste0(100 * probs, "%"),
           value = paste0("\u00B1", format(round(quantile(ae, probs, names = FALSE)),
                                           big.mark = ",", trim = TRUE)),
           track = MODEL_LABELS[[track]])
  }
  bind_rows(one(val_A, "A"), one(val_B, "B")) %>%
    pivot_wider(names_from = track, values_from = value)
}

# Confusion matrix: counts with row percentages.
build_confusion_table <- function(v, track) {
  cm <- v$confusion
  rp <- 100 * cm / rowSums(cm)
  out <- matrix(sprintf("%d (%.0f%%)", as.integer(cm), rp), nrow = nrow(cm))
  lv <- c(low = "Low", mid = "Medium", high = "High")
  tibble(Model = MODEL_LABELS[[track]], Observed = unname(lv[rownames(cm)])) %>%
    bind_cols(setNames(as.data.frame(out, stringsAsFactors = FALSE),
                       paste("Predicted", unname(lv[colnames(cm)]))))
}

# Gain importance, one-hot columns folded back to their predictor.
build_importance_table <- function(model_A, model_B, top_n = 15) {
  gain <- function(m, track) {
    imp <- lightgbm::lgb.importance(lgb_booster(m))
    preds <- m$predictors
    # longest matching predictor prefix (infra_type<level> -> infra_type)
    base <- vapply(imp$Feature, function(f) {
      hit <- preds[startsWith(f, preds)]
      if (length(hit) == 0) f else hit[which.max(nchar(hit))]
    }, character(1))
    tibble(code = base, gain = imp$Gain) %>%
      group_by(code) %>% summarise(gain = sum(gain), .groups = "drop") %>%
      mutate(gain = 100 * gain / sum(gain), track = track)
  }
  g <- bind_rows(gain(model_A, "A"), gain(model_B, "B"))
  keep <- g %>% group_by(code) %>% summarise(m = max(gain)) %>%
    slice_max(m, n = top_n) %>% pull(code)
  g %>%
    filter(code %in% keep) %>%
    mutate(gain = sprintf("%.1f", gain)) %>%
    pivot_wider(names_from = track, values_from = gain, values_fill = "-") %>%
    left_join(PREDICTOR_INFO %>% select(code, variable), by = "code") %>%
    mutate(ord = suppressWarnings(as.numeric(A))) %>%
    arrange(desc(ord)) %>%
    transmute(Predictor = coalesce(variable, code),
              `Model A gain (%)` = A, `Model B gain (%)` = B)
}

# ============================================================================
# FIGURES (return ggplot objects)
# ============================================================================
SOURCE_COLORS <- c("#0072B2", "#E69F00", "#009E73")   # Okabe-Ito, colorblind-safe

get_ca_outline <- function() {
  tryCatch(
    tigris::states(cb = TRUE, progress_bar = FALSE) %>%
      filter(NAME == "California") %>% st_transform(3310),
    error = function(e) { message("CA outline unavailable: ", conditionMessage(e)); NULL })
}

plot_count_sites <- function(train, mode, ca = NULL) {
  pts <- train %>%
    st_transform(3310) %>%
    mutate(geometry = st_point_on_surface(st_geometry(.))) %>%
    distinct(spatial_id, .keep_all = TRUE) %>%
    mutate(Source = source_label(source, mode))
  n_by <- count(st_drop_geometry(pts), Source)
  pts$Source <- factor(pts$Source, levels = n_by$Source[order(-n_by$n)],
                       labels = paste0(n_by$Source[order(-n_by$n)], " (n = ",
                                       format(sort(n_by$n, decreasing = TRUE), big.mark = ",", trim = TRUE), ")"))
  # draw the largest source first so smaller ones stay visible on top
  pts <- pts[order(pts$Source), ]
  ggplot() +
    { if (!is.null(ca)) geom_sf(data = ca, fill = "grey97", color = "grey40", linewidth = 0.3) } +
    geom_sf(data = pts, aes(color = Source), size = 0.9, alpha = 0.7) +
    scale_color_manual(values = SOURCE_COLORS, name = NULL) +
    coord_sf(datum = NA) +
    theme_minimal(base_size = 10) +
    theme(legend.position = "bottom", legend.direction = "vertical",
          panel.grid = element_blank()) +
    guides(color = guide_legend(override.aes = list(size = 2.5, alpha = 1)))
}

plot_obs_pred <- function(val_A, val_B, unit) {
  panel <- sub("\\(Track ", "(", MODEL_LABELS)
  d <- bind_rows(val_A$oof %>% mutate(Model = panel[["A"]]),
                 val_B$oof %>% mutate(Model = panel[["B"]]))
  q <- tercile_breaks(val_A$oof$obs)[2:3]
  brks <- c(0, 10, 100, 1000, 10000)
  ggplot(d, aes(obs, pred)) +
    geom_vline(xintercept = q, linetype = "dashed", color = "grey60", linewidth = 0.3) +
    geom_hline(yintercept = q, linetype = "dashed", color = "grey60", linewidth = 0.3) +
    geom_abline(slope = 1, intercept = 0, color = "grey30", linewidth = 0.4) +
    geom_point(alpha = 0.25, size = 0.7, color = "#0072B2") +
    facet_wrap(~Model) +
    scale_x_continuous(trans = "log1p", breaks = brks, labels = scales::comma) +
    scale_y_continuous(trans = "log1p", breaks = brks, labels = scales::comma) +
    coord_equal() +
    labs(x = paste("Observed", unit), y = paste("Predicted", unit)) +
    theme_minimal(base_size = 10) +
    theme(panel.grid.minor = element_blank())
}

# ============================================================================
# DOCX ASSEMBLY
# ============================================================================
ft_plain <- function(df) {
  flextable(df) %>%
    theme_booktabs() %>%
    fontsize(size = 9, part = "all") %>%
    font(fontname = "Calibri", part = "all") %>%
    bold(part = "header") %>%
    valign(valign = "top", part = "body") %>%
    set_table_properties(layout = "autofit", width = 1)
}

add_caption <- function(doc, text) {
  body_add_fpar(doc, fpar(ftext(text, fp_text(bold = TRUE, font.size = 10))))
}

add_table <- function(doc, caption, df, merge_col = NULL, note = NULL) {
  ft <- ft_plain(df)
  if (!is.null(merge_col)) ft <- merge_v(ft, j = merge_col)
  doc <- add_caption(doc, caption)
  doc <- body_add_flextable(doc, ft)
  if (!is.null(note)) doc <- body_add_par(doc, note, style = "Normal")
  body_add_par(doc, "")
}

add_figure <- function(doc, caption, p, width = 6.5, height = 5) {
  doc <- body_add_gg(doc, p, width = width, height = height, res = 300)
  doc <- add_caption(doc, caption)
  body_add_par(doc, "")
}

#' Build the Section 4 outputs document.
#' @param bike_train,ped_train snapped training sets (targets `bike_train`, `ped_train`)
#' @param val named list with val_bike_A, val_bike_B, val_ped_A, val_ped_B
#' @param models optional named list with model_bike_A/B, model_ped_A/B (importance appendix)
#' @param out_path destination .docx
build_section4_docx <- function(bike_train, ped_train, val, models = NULL,
                                out_path = "data_processed/report/section4_outputs.docx") {
  ca <- get_ca_outline()
  # plain bold headings (the default template's heading styles auto-number,
  # which clashes with the report's section numbers)
  h <- function(doc, text, size = 12) {
    body_add_fpar(doc, fpar(ftext(text, fp_text(bold = TRUE, font.size = size, color = "#1F3864"))))
  }

  doc <- read_docx()
  doc <- h(doc, "Section 4 tables and figures", size = 14)
  doc <- body_add_par(doc, paste("Generated", format(Sys.Date()), "by src/report_outputs.R.",
                                 "Captions match the placeholders in README_Section4.md."))

  doc <- h(doc, "Section 4 (introduction)")
  doc <- add_table(doc, "Table 2: Count data used to train the active travel models",
                   build_count_table(bike_train, ped_train), merge_col = "Mode",
                   note = paste("Sites are unique count locations after de-duplication and",
                                "matching to the network; observations are location-years",
                                "(bicycle counts at intersections contribute one observation",
                                "per street axis). Median and IQR are daily volumes. Low",
                                "tercile is relative to all counts of the same mode."))

  doc <- h(doc, "4.1.1 AADBT from bicycle counts")
  doc <- add_figure(doc, "Figure 1: Bicycle count locations by data source",
                    plot_count_sites(bike_train, "bike", ca), height = 6.5)

  doc <- h(doc, "4.1.2 AADPT from pedestrian counts")
  doc <- add_figure(doc, "Figure 2: Pedestrian count locations by data source",
                    plot_count_sites(ped_train, "ped", ca), height = 6.5)

  doc <- h(doc, "4.2 Explanatory variables")
  doc <- add_table(doc, "Table 3: Explanatory variables used in the active travel models",
                   build_predictor_table(), merge_col = c("Category", "Data source"),
                   note = paste("Models: A = existing-network model, B = new-facility",
                                "model. Bicycle and pedestrian models use the same",
                                "variables. Low-stress and all-streets access are within the",
                                "BNA bike-shed of the census block."))

  doc <- h(doc, "4.3 Data processing and modeling procedure")
  doc <- add_table(doc, "Table 4: Volume class (tercile) definitions",
                   build_tercile_table(bike_train, ped_train),
                   note = "Daily volume ranges. Terciles are computed from all training counts of each mode.")
  doc <- add_table(doc, "Table 5: Selected model hyperparameters", build_hyperparam_table())

  doc <- h(doc, "4.4 Bicycle model validation")
  doc <- add_table(doc, "Table 6: Bicycle model performance (10-fold cross-validation clustered by count location)",
                   build_performance_table(val$val_bike_A, val$val_bike_B))
  doc <- add_table(doc, "Table 7: Error margins of predicted AADBT",
                   build_error_margin_table(val$val_bike_A, val$val_bike_B),
                   note = "Absolute error of out-of-fold predictions; e.g., 50% of locations are predicted within the 50% margin.")
  doc <- add_table(doc, "Table 8: Bicycle volume class confusion matrices",
                   bind_rows(build_confusion_table(val$val_bike_A, "A"),
                             build_confusion_table(val$val_bike_B, "B")),
                   merge_col = "Model",
                   note = "Counts of locations with row percentages (share of each observed class).")
  doc <- add_figure(doc, "Figure 3: Observed vs predicted AADBT (out-of-fold predictions)",
                    plot_obs_pred(val$val_bike_A, val$val_bike_B, "AADBT"), height = 3.8)

  doc <- h(doc, "4.5 Pedestrian model validation")
  doc <- add_table(doc, "Table 9: Pedestrian model performance (10-fold cross-validation clustered by count location)",
                   build_performance_table(val$val_ped_A, val$val_ped_B))
  doc <- add_table(doc, "Table 10: Error margins of predicted AADPT",
                   build_error_margin_table(val$val_ped_A, val$val_ped_B),
                   note = "Absolute error of out-of-fold predictions.")
  doc <- add_table(doc, "Table 11: Pedestrian volume class confusion matrices",
                   bind_rows(build_confusion_table(val$val_ped_A, "A"),
                             build_confusion_table(val$val_ped_B, "B")),
                   merge_col = "Model",
                   note = "Counts of locations with row percentages (share of each observed class).")
  doc <- add_figure(doc, "Figure 4: Observed vs predicted AADPT (out-of-fold predictions)",
                    plot_obs_pred(val$val_ped_A, val$val_ped_B, "AADPT"), height = 3.8)

  if (!is.null(models)) {
    doc <- h(doc, "Appendix: predictor importance")
    doc <- add_table(doc, "Table A1: Top predictors by share of model gain, bicycle models",
                     build_importance_table(models$model_bike_A, models$model_bike_B))
    doc <- add_table(doc, "Table A2: Top predictors by share of model gain, pedestrian models",
                     build_importance_table(models$model_ped_A, models$model_ped_B))
  }

  dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
  print(doc, target = out_path)
  message("Wrote ", out_path)
  invisible(out_path)
}

# ============================================================================
# SECTION 6.3: accuracy of the Appendix A baseline safety rates
# ============================================================================
# Input: data_processed/report/safety_alpha_error_projects.rds, written by
# src/model_tuning/safety_alpha_error_estimation.R (one row per 0.5 mi
# pseudo-project, leave-one-district-out predictions, 2019-2023).
SAFETY_OUTCOMES <- c(crashes = "Crashes", injuries = "Injuries", deaths = "Deaths")

#' Prediction error of the baseline rates, by predicted risk group.
#' Within each mode, projects with link travel are sorted by predicted crash rate
#' per 100,000 person-miles and cut into `n_groups` groups that each hold an equal
#' share of person-miles (equal project counts would leave most groups with almost
#' no crashes). The same groups are used for crashes, injuries and deaths.
#' Error = (predicted - observed) / observed, pooled over the group's projects;
#' positive = over-prediction.
build_safety_rate_table <- function(proj, n_groups = 5) {
  fmt_rate <- function(x) formatC(signif(x, 2), format = "fg", digits = 2, flag = "#") %>% sub("\\.$", "", .)
  fmt_err  <- function(x) sub("-", "−", sprintf("%+.0f%%", 100 * x))
  pct <- 100 / n_groups

  d <- proj %>%
    filter(pmt > 0) %>%
    mutate(rate = 1e5 * pred_crashes / pmt) %>%
    group_by(mode) %>%
    arrange(rate, .by_group = TRUE) %>%
    mutate(group = pmin(n_groups, floor(n_groups * (cumsum(pmt) - pmt / 2) / sum(pmt)) + 1)) %>%
    ungroup()
  groups <- d %>%
    group_by(mode, group) %>%
    summarise(lo = min(rate), hi = max(rate), .groups = "drop") %>%
    group_by(mode) %>%
    mutate(range = case_when(group == 1 ~ paste("<", fmt_rate(hi)),
                             group == n_groups ~ paste(">", fmt_rate(lag(hi))),
                             TRUE ~ paste0(fmt_rate(lag(hi)), "–", fmt_rate(hi))),
           label = case_when(group == 1 ~ paste0("Lowest ", pct, "%"),
                             group == n_groups ~ paste0("Highest ", pct, "%"),
                             TRUE ~ paste0(pct * (group - 1), "–", pct * group, "%"))) %>%
    ungroup()

  err <- bind_rows(d, mutate(d, group = 0L)) %>%       # group 0 = all projects
    group_by(mode, group) %>%
    summarise(across(all_of(paste0("pred_", names(SAFETY_OUTCOMES))), sum),
              across(all_of(paste0("obs_", names(SAFETY_OUTCOMES))), sum), .groups = "drop")
  for (o in names(SAFETY_OUTCOMES)) err[[o]] <- fmt_err(err[[paste0("pred_", o)]] / err[[paste0("obs_", o)]] - 1)

  err %>%
    left_join(groups, by = c("mode", "group")) %>%
    mutate(label = coalesce(label, "All projects"), range = coalesce(range, "")) %>%
    arrange(mode, group == 0, group) %>%
    transmute(Mode = recode(mode, Bike = "Bicycle", Walk = "Pedestrian"),
              `Risk group (share of person-miles)` = label,
              `Predicted crashes per 100,000 person-miles` = range,
              !!!setNames(rlang::syms(names(SAFETY_OUTCOMES)), paste(SAFETY_OUTCOMES, "error")))
}

#' Build the Section 6.3 outputs document (validation table of the safety rates).
build_section6_3_docx <- function(proj, out_path = "data_processed/report/section6_3_outputs.docx") {
  info <- attr(proj, "info")
  doc <- read_docx()
  doc <- body_add_par(doc, "Section 6.3 tables", style = "heading 1")
  doc <- body_add_par(doc, paste("Generated", format(Sys.Date()), "by src/report_outputs.R from",
                                 "safety_alpha_error_estimation.R output."))
  doc <- add_table(
    doc, "Table 20: Prediction error of baseline crash, injury and death estimates, by predicted risk group",
    build_safety_rate_table(proj), merge_col = "Mode",
    note = paste0(
      "Error = (predicted − observed) / observed, summed over the projects in each group; ",
      "positive values are over-predictions, negative values under-predictions. ",
      "Projects are ", info$cell_mi, "-mile grid cells containing all links and intersections in the cell. ",
      "Predictions are out of sample: each Caltrans district is predicted by models fit without it, and compared ",
      "with ", min(info$years), "–", max(info$years), " crashes. ",
      "Risk groups: within each mode, projects are ranked by predicted crash rate per 100,000 person-miles and ",
      "split into five groups that each contain 20% of person-miles traveled; the same groups are used for ",
      "crashes, injuries and deaths. Person-miles = link length × predicted daily volume × 365 × ",
      length(info$years), " years. Counts include crashes at intersections within the project."))
  dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
  print(doc, target = out_path)
  message("Wrote ", out_path)
  invisible(out_path)
}

# ============================================================================
# APPENDIX A: baseline safety risk (alpha) tables
# ============================================================================
# Inputs: the CSVs written by generate_localized_appendix_a() (target
# appendix_a_csvs) and the volume-class cut points (target cut_points).
ALPHA_TERM_LABELS <- c(
  "exposure_classMedium"            = "Medium volume",
  "exposure_classHigh"              = "High volume",
  "functionalMinor Road"            = "Minor road",
  "functionalMajor Road"            = "Major road",
  "urbanRural"                      = "Rural",
  "functionalMinor Road:urbanRural" = "Minor road in rural area (extra multiplier)",
  "functionalMajor Road:urbanRural" = "Major road in rural area (extra multiplier)",
  "legs4+"                          = "4 or more legs"
)
APPENDIX_MODES    <- c(Bike = "Bicycle", Walk = "Pedestrian")
APPENDIX_OUTCOMES <- c(crashes = "Crashes", injuries = "Injuries", deaths = "Deaths")

# Volume class definitions: daily volume ranges by location and mode.
build_volume_class_table <- function(cut_points) {
  f <- function(x) format(round(x), big.mark = ",")
  cut_points %>%
    transmute(Location = location,
              Mode = APPENDIX_MODES[mode],
              Low = paste("<", f(low_medium)),
              Medium = paste0(f(low_medium), "–", f(medium_high)),
              High = paste(">", f(medium_high)))
}

# Model multipliers (exp of each coefficient), one column per mode x outcome.
build_alpha_factor_table <- function(factors, location) {
  base <- if (location == "Roadway")
    "Baseline rate: low volume, local road, urban (per mile per year)"
  else "Baseline rate: low volume, local road, urban, 3 legs (per intersection per year)"
  factors %>%
    filter(Location == location) %>%
    mutate(col = paste(APPENDIX_MODES[Mode], tolower(APPENDIX_OUTCOMES[Outcome])),
           Term = if_else(Term == "(Intercept)", base, unname(ALPHA_TERM_LABELS[Term])),
           value = if_else(startsWith(Term, "Baseline"),
                           formatC(Factor, format = "e", digits = 2),
                           formatC(Factor, format = "f", digits = 2))) %>%
    select(Term, col, value) %>%
    pivot_wider(names_from = col, values_from = value, values_fill = "–") %>%
    mutate(Term = factor(Term, levels = c(base, unname(ALPHA_TERM_LABELS)))) %>%
    arrange(Term) %>%
    mutate(Term = as.character(Term)) %>%
    rename(`Model term` = Term)
}

# Alpha lookup (one row per bin) for roadways or intersections.
build_alpha_lookup_table <- function(lookup) {
  a <- grep(" (Crash|Injury|Death)$", names(lookup), value = TRUE)   # the three alpha columns
  prev <- grep("^Prevalence", names(lookup), value = TRUE)
  keys <- intersect(c("Mode", "Functional Class", "Urban/Rural", "Legs", "Exposure Class"), names(lookup))
  lookup %>%
    mutate(Mode = factor(Mode, levels = names(APPENDIX_MODES), labels = APPENDIX_MODES),
           `Functional Class` = factor(`Functional Class`, levels = c("Local Road", "Minor Road", "Major Road")),
           `Urban/Rural` = factor(`Urban/Rural`, levels = c("Urban", "Rural")),
           `Exposure Class` = factor(`Exposure Class`, levels = c("Low", "Medium", "High")),
           across(any_of("Legs"), as.character),
           across(all_of(prev), ~ format(round(.x), big.mark = ",")),
           across(all_of(a), ~ sprintf("%.2f", .x))) %>%
    arrange(across(all_of(keys))) %>%
    mutate(across(where(is.factor), as.character)) %>%
    select(all_of(keys), all_of(prev), all_of(a)) %>%
    rename(`Volume class` = `Exposure Class`, `Road type` = `Functional Class`) %>%
    # rename by the column ending (avoids matching the Greek letter in the header)
    rename_with(~ paste("Alpha,", tolower(sub(".* ", "", .x))), all_of(a))
}

#' Build the Appendix A outputs document.
#' @param appendix_files paths to the links, nodes and factors CSVs (target appendix_a_csvs)
#' @param cut_points     volume-class cut points (target cut_points)
build_appendix_a_docx <- function(appendix_files = c("data_processed/appendix_a_links.csv",
                                                     "data_processed/appendix_a_nodes.csv",
                                                     "data_processed/appendix_a_factors.csv"),
                                  cut_points,
                                  out_path = "data_processed/report/appendix_a_outputs.docx") {
  rd <- function(p) readr::read_csv(p, show_col_types = FALSE)
  links <- rd(appendix_files[1]); nodes <- rd(appendix_files[2]); factors <- rd(appendix_files[3])
  model_note <- paste(
    "Each site's expected outcomes per year = exp(alpha) × L × V^0.4, where L is the link length in",
    "miles (L = 1 for an intersection) and V is the predicted daily bicycle or pedestrian volume.",
    "Alphas come from Poisson regressions of 2019–2023 SWITRS bicycle and pedestrian crashes,",
    "injuries and deaths on the bins below, with log(5 years × sum of L × V^0.4) as the offset.")

  doc <- read_docx()
  doc <- body_add_par(doc, "Appendix A tables", style = "heading 1")
  doc <- body_add_par(doc, paste("Generated", format(Sys.Date()), "by src/report_outputs.R from the",
                                 "appendix_a_*.csv pipeline outputs."))
  doc <- add_table(doc, "Table A1: Volume class definitions (predicted daily volume)",
                   build_volume_class_table(cut_points), merge_col = "Location",
                   note = paste("Cut points are the 33rd and 66th percentiles of non-zero predicted",
                                "daily volume on the statewide network (links for roadways;",
                                "intersections with 3 or more legs for intersections)."))
  for (loc in c("Roadway", "Intersection")) {
    n <- if (loc == "Roadway") "A2" else "A3"
    doc <- add_table(doc, sprintf("Table %s: %s safety model multipliers", n, loc),
                     build_alpha_factor_table(factors, loc),
                     note = paste(
                       "The baseline row is the expected number of outcomes per year at a volume of 1",
                       "(exp of the intercept). Other rows multiply that rate for sites that differ",
                       "from the baseline; for example, a value of 1.19 means 19% more outcomes for the",
                       "same volume. Multipliers for the same site are multiplied together.",
                       if (loc == "Intersection") paste("Intersection deaths have no road type ×",
                                                        "rural term (too few rural intersection deaths).")))
  }
  doc <- add_table(doc, "Table A4: Roadway alpha values", build_alpha_lookup_table(links),
                   merge_col = c("Mode", "Road type", "Urban/Rural"),
                   note = paste(model_note, "Prevalence is statewide network miles in the bin."))
  doc <- add_table(doc, "Table A5: Intersection alpha values", build_alpha_lookup_table(nodes),
                   merge_col = c("Mode", "Road type", "Urban/Rural", "Legs"),
                   note = paste(model_note, "Intersections are nodes where 3 or more links meet;",
                                "prevalence is the statewide number of intersections in the bin."))
  dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
  print(doc, target = out_path)
  message("Wrote ", out_path)
  invisible(out_path)
}

# ============================================================================
# RUN (interactive session after config.R)
# ============================================================================
if (interactive()) {
  build_section4_docx(
    bike_train = tar_read(bike_train),
    ped_train  = tar_read(ped_train),
    val = list(val_bike_A = tar_read(val_bike_A), val_bike_B = tar_read(val_bike_B),
               val_ped_A  = tar_read(val_ped_A),  val_ped_B  = tar_read(val_ped_B)),
    models = list(model_bike_A = tar_read(model_bike_A), model_bike_B = tar_read(model_bike_B),
                  model_ped_A  = tar_read(model_ped_A),  model_ped_B  = tar_read(model_ped_B))
  )
  # Section 6.3: run src/model_tuning/safety_alpha_error_estimation.R first
  safety_rds <- "data_processed/report/safety_alpha_error_projects.rds"
  if (file.exists(safety_rds)) build_section6_3_docx(readRDS(safety_rds))
  build_appendix_a_docx(tar_read(appendix_a_csvs), cut_points = tar_read(cut_points))
}
