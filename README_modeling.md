# Methods: Bicycle and Pedestrian Volume Estimation

## Overview

The basis for the estimates of annual average daily bicycle and pedestrian volumes for every segment and intersection of the California network, providing demand and exposure inputs for the Active Transportation Benefit–Cost Tool are described below. Models are trained on observed counts at several thousand locations and applied to the full network of approximately eight million links. The approach follows the direct-demand modeling tradition reviewed by Miah, Hyun, and Mattingly (2024a), in which volumes are predicted from local network, land-use, and crowd-sourced activity covariates.

## Count data and sources

Count data are assembled from four sources.

**Statewide bicycle AADT (Miah et al. 2024b).** Annual average daily bicycle traffic estimates produced by the UC Berkeley large-scale AADBT methodology. These form the primary bicycle training set and are concentrated at on-street urban locations.

**California SHS pedestrian exposure model (Griswold et al. 2019).** Annual pedestrian volume estimates for intersections on the California State Highway System, produced under a direct-demand framework. These form the primary pedestrian training set.

**Caltrans Active Transportation count dataset
([data.ca.gov](https://data.ca.gov/dataset/at-count-dataset)).** Continuous hourly counts from Caltrans district pilot programs on state highways, collected by vendors primarily with video analytics (2023–2025). These sites are low-volume but continuously observed, extending the sample into the low-demand areas that conventional count programs under-represent. The Data Portal (next source) holds a copy of part of this dataset under the agency "Caltrans". That copy is dropped, and the Caltrans files are used directly.

**California Active Transportation Data Portal
([catdataportal.berkeley.edu](https://catdataportal.berkeley.edu/)).** Additional bicycle and pedestrian count sites contributed by agencies statewide, the majority short-duration manual counts, some continuous data from Eco-counter.

### Inclusion, exclusion, and de-duplication

All sources are pooled into a single bicycle training set and a single
pedestrian training set. Data Portal bicycle sites within 30 m of a Miah et al. bicycle site are removed to avoid duplicate observations of the same location. Data Portal pedestrian sites are kept. Most count people walking along a street or path, while the Griswold et al. sites count crossings at intersections, so the two measure different things. Records lacking coordinates or a usable volume are dropped. The Caltrans sites are particularly helpful because they are predominantly low-volume, a recognized source of over-prediction error in the literature.

### Temporal expansion of short counts

Count durations range from a few hours to a full year and must be scaled to a common annual-average. Short counts are expanded in two stages. A count spanning only part of a day is first scaled to a full-day total. The scaling uses a statewide hour-of-day profile built from the Data Portal's permanent counters, with separate profiles by mode, by trail or street, and by weekday or weekend. Each count is divided by the profile's share of the hours it observed. The resulting daily estimates are then adjusted for seasonality with monthly factors built from each source's own continuous counters, separately for northern and southern California (Data Portal) and for coastal and inland sites (Caltrans). Each year of a multi-year counter is treated as its own site-year when building the factors, so that every site has an annual average daily volume. Sources already supplied as annual estimates (the bicycle AADT and pedestrian exposure datasets) are not expanded.

### Snapping counts to the network

Each count site is matched to its nearest network feature—bicycle counts to links, pedestrian counts to intersection nodes—by nearest-feature matching in a projected coordinate system.

## Predictors

Each location is characterized by network attributes (bicycle facility type, road functional class, surface type, speed limit), population and employment density, accessibility measures (PeopleForBikes Bike Network Analysis tool estimates of counts of destinations such as schools, retail, and transit within fixed buffers), weather, and strava metro data at the site and around the site. Bicycle facility type and road functional class are distinct axes: facility type describes the cycling infrastructure (separated path, bike lane, shared lane, and so on), while functional class describes the road hierarchy (major, minor, or local road) derived from the OpenStreetMap highway classification. At an intersection node, functional class is the highest class among the links meeting at the node, and facility type is the most protective facility among them.

## Models

Volumes are modeled with gradient-boosted decision trees (LightGBM) under a Tweedie objective, which is appropriate for the heavily right-skewed, non-negative, continuous (annual averages) distribution of volume data. Two models are estimated per mode:

- **Existing-network model (Track A).** Includes on-link Strava among its predictors. Its fitted volumes are written to the network output layers.
- **New-facility model (Track B).** Excludes on-link Strava and relies on ambient activity and contextual covariates, enabling prediction for proposed off-street paths that have no prior activity record. Its predictions for a new off-street path are precomputed per context block in the pipeline and included as columns on `context_blocks.geojson`, so the web tool reads a value from a user drawn path and nodes spatially joined to the context blocks.

Bike models are at the bi-directional volume roadway (link) level, and pedestrian modes at total crossing volume intersection (node) level. Pedestrian counts that measure people walking along a street or path (CAT Data Portal sites other than intersection counts) are converted to the crossing scale by doubling the volume before training, and a link's pedestrian volume is the average of its two end nodes divided by 2 to convert back to link level volume. The doubling/halving is a rough conversion to a unified crossing volme for modeling that worked well in cross-valition.

## Validation and performance metrics

Models are validated by spatial cross-validation, with folds grouped by location so that nearby observations do not appear in both training and test sets. Performance is assessed by classification accuracy across low, medium, and high volume terciles and by absolute prediction error, rather than by percentage error, which is undefined or unstable at low volumes. Volume-class accuracy is approximately 68 percent for the bicycle existing-network model and 65 percent for the bicycle new-facility model, and approximately 64 percent for both pedestrian models. Severe misclassification (low predicted as high, or the reverse) occurs in approximately one and a half to two and a half percent of cases across all models. The bicycle accuracies reflect the addition of road functional class as a predictor, which the cross-validation showed to be informative for bicycle volume.

Discrimination among individual low-volume sites is limited by the available covariates; the models reliably recover the volume class and approximate magnitude required by the tool but do not resolve fine distinctions within the low-volume areas.

## Hyperparameter selection

All model hyperparameters were selected by grid search under spatial five-fold cross-validation with early stopping. Tuning proceeded in two stages: the Tweedie variance power together with tree-complexity parameters (number of leaves, minimum observations per leaf, feature subsampling); and, holding those at their per-model winners, regularization (L1 and L2 penalties, row subsampling, and tree-depth limits).

Selection was not a single-metric optimization. It followed a priority order across three metrics: first **volume-class accuracy** (the quantity the tool reports); subject to a low **severe-misclassification rate** (predicting a low site as high, or the reverse), which is the error most consequential for planning; and, among configurations that were effectively tied on these, the lower **root-mean-square error**, which reflects calibration of the predicted magnitudes in the upper tail. The equivalence band on accuracy is grounded in the cross-validation itself: the standard error of the class-accuracy estimate across folds is approximately one accuracy point (0.008 to 0.017 depending on the model), so configurations differing by less than that are treated as statistically indistinguishable on accuracy and are separated by the secondary metrics instead.

This rule produces an asymmetry between the modes. For the bicycle models a heavier-tailed Tweedie power (1.9) is best on all three metrics simultaneously and is adopted. For the pedestrian models the higher Tweedie powers buy only a few thousandths of accuracy—well inside one standard error—while materially worsening both the severe-misclassification rate and the upper-tail RMSE; the pedestrian models therefore use a lower Tweedie power (1.7), trading no statistically meaningful accuracy for better-calibrated and safer predictions. Regularization produced at most small gains and was adopted only where it improved the secondary metrics without reducing accuracy: L1 and L2 penalties on the bicycle new-facility model, and a combination of penalties with light row subsampling on both pedestrian models (which, at the pedestrian models' lower Tweedie power, modestly improved both severe-misclassification and tail calibration). The bicycle existing-network model uses no regularization, as none improved on the unregularized fit. Tree-depth limits never helped. Overall, performance is insensitive to these parameters across a broad range, indicating the models are not overfitting. All parameters are specified explicitly in `lgb_params()` (`src/functions/modeling.R`).

## Network Prediction

The models are applied within the pipeline and their predictions are written to GeoJSON network layers. The new-facility models (Track B) are also applied within the pipeline: for a new off-street path the four facility predictors (`infra_type`, `functional`, `is_paved`, `speed_limit`) are held at fixed constants so each block's prediction is effectively a function of location. Those predictions are precomputed per context block and written as `pred_bike_vol_newpath` / `pred_ped_vol_newpath` columns on `context_blocks.geojson` (see `prepare_and_export_web_blocks()` in `src/functions/export.R`). The web tool spatially joins a drawn feature to a block and reads the value. The model inputs used to compute these predictions are not exported; the block carries only the new-path volumes and the new-path safety alphas (see README.md, Safety lookup).

---

## References

- Griswold, J. B., Medury, A., Schneider, R. J., Amos, D., Li, A., & Grembek, O.
  (2019). A Pedestrian Exposure Model for the California State Highway System.
  *Transportation Research Record,* 0361198119837235. (California SHS pedestrian
  exposure model; the pedestrian training data.
  [SafeTREC](https://safetrec.berkeley.edu/research/exposure-modeling/california-shs-pedestrian-exposure-model).)
- Miah, M. M., Hyun, K. K., & Mattingly, S. P. (2024a). A review of bike volume
  prediction studies. *Transportation Letters,* 16(10), 1406–1433.
- Miah, M. M., Griswold, J., Proulx, F., Bigham, J., Banerjee, I., & Grembek, O.
  (2024b). Methodology of Large-Scale Annual Average Daily Bicycle Traffic
  Estimation. *Journal of Transportation Engineering, Part A: Systems,* 151(11),
  04025088. (Statewide bicycle AADT training data.)
- Caltrans Active Transportation Count Dataset.
  [data.ca.gov/dataset/at-count-dataset](https://data.ca.gov/dataset/at-count-dataset).
- California Active Transportation Data Portal.
  [catdataportal.berkeley.edu](https://catdataportal.berkeley.edu/).

