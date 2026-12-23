# caltrans-bc-tool-data-pipeline

Data pipeline for all background data and models that support the Caltrans
Active Transportation Benefit–Cost (ATBC) Tool. Built use R package
[`targets`](https://books.ropensci.org/targets/).

## Repository layout: code here, data on cloud drive

This git repository holds **only the code** (`src/`). The **data and the
`targets` cache live on a private cloud share, available on request**:

```
[Cloud Root PATH]     <- run the pipeline from HERE
├── data_raw/         <- pipeline inputs
├── data_processed/   <- pipeline outputs (web-tool assets)
├── _targets/         <- the targets cache
└── _targets.yaml     <- points `script` at this repo's _targets.R on a local drive
```

1. Cloud's `_targets.yaml` → `script:` points at this repo's `src/_targets.R`.
2. Update and Run `config.R` → `setwd()` and loads the function library.

## Running the pipeline

Run with R 4.2.3 (the install with `targets` 1.11.4 + the model packages).
Update and Run `config.R` → `setwd()` and loads the function library.
Run `_targets.R` target by target or `tar_make()` for full pipeline
Approximately 6 hours on a Ryzen 7 1800X 8-core, 64GB RAM machine

## Simplified pipeline map

Raw counts + Strava + context layers → enriched statewide network → ambient Strava demand field → LightGBM volume models → predicted bike/ped volumes → web-tool outputs.

## Data vintages

**Crash data (SWITRS via TIMS): 2019–2023** (`data_raw/switrs_2019_2023/`, extract
2024-09-12), used for the Appendix A safety tables. A newer 2020–2025 extract
(`data_raw/SWITRS_PEDBIKE_2020-2025_20260318/`) is on the drive but deliberately
**not** used:

- **Matches the exposure data.** Strava Metro volumes are 2023, so 2019–2023
  crashes line up with the year the Strava-based volume estimates represent. The
  count data span 2013–2026 but are mostly 2016–2018 (median year 2017 for bike,
  2018 for ped).
- **Avoids provisional data.** The most recent SWITRS year is incomplete when
  extracted: 2025 in the newer file is about 9% below 2024, and recent years grew
  by about 3% between extracts as late reports arrived.

Revisit when the exposure data (Strava, counts) move to later years.

**Urban areas: 2020 Census Urban Areas** (TIGER/Line `tl_2020_us_uac20_corrected`,
the June 2023 corrected release), downloaded and cached automatically by
`get_urban_areas()` into `data_raw/census/urban_areas_2020/`. Urban areas are
redrawn only after each decennial census, so the 2020 delineation is the current
one for 2019–2023.

## Safety lookup (Appendix A)

The web tool estimates baseline bike/ped crashes, injuries and deaths per site as

```
exp(alpha) × V^0.4 × L
```

where V is the predicted daily bike or ped volume, L is length in miles (1 for
intersections), and 0.4 is the safety-in-numbers exponent (Elvik & Goel 2019).
`generate_localized_appendix_a()` (`src/functions/export.R`) builds the alpha
lookup:

- **Sites.** Road links; intersections are nodes where 3 or more links meet.
  Crashes flagged as intersection crashes snap to the nearest such node, all
  others to the nearest link.
- **Bins.** Volume class (Low/Medium/High) × functional class (Major/Minor/Local
  Road) × urban/rural, plus legs (3 / 4+) at intersections.
- **Alphas.** Each alpha comes from a Poisson regression on bin totals with offset
  log(5 years × Σ L·V^0.4), so the exponent stays 0.4 and every bin gets a finite
  alpha. Terms: volume + road type × urban (+ legs). Intersection deaths drop the
  road type × urban interaction because there are too few rural intersection
  deaths to split by road type. Crashes, injuries and deaths are separate fits.
  The terms are set in `ALPHA_MODEL_TERMS`; the model is `fit_alpha_model()`
  (both in `src/functions/modeling.R`).
- **Outputs.**
  - `appendix_a_links.csv`: key `Mode × Exposure Class × Functional Class × Urban/Rural`,
    then `Prevalence (miles)` and the three alphas (8 columns).
  - `appendix_a_nodes.csv`: the same keys plus `Legs`, then `Prevalence (count)` and
    the three alphas (9 columns).
  - `appendix_a_factors.csv`: each model multiplier (exp of each coefficient), e.g. the rural
    factor, as documentation of the table.

  The tables cover every key combination.
- **Network exports.** `links.geojson` carries `urban`. `nodes.geojson` carries
  `urban` and `legs`: "3", "4+", or empty for degree 1–2 nodes, which are not
  intersections. Node `degree` is used inside the pipeline but not exported.
- **New paths (context blocks).** `context_blocks.geojson` carries only what the
  tool reads for a drawn path: the new-path volumes `pred_bike_vol_newpath` /
  `pred_ped_vol_newpath`, and the alphas a new path would get in each block, in
  18 columns named
  `alpha_<bike|ped>_<link|int3|int4>_<crash|injury|death>`. A new path is treated
  as a Local Road off-street path, as for the Track B volumes. Its urban/rural
  status comes from the block. Its volume class comes from the block's
  `pred_*_vol_newpath`, classified with the cut points below. `pred_ped_vol_newpath`
  is on the intersection-crossing scale, like the nodes' `pred_ped_vol`. The path's
  walking volume is `pred_ped_vol_newpath / 2`, the same end-node rule as network
  links (`PED_ALONG_K` in `src/functions/modeling.R`). Its link alphas are classified
  with that value, and the tool uses it as the drawn path's walking volume.
  `int3` / `int4` are for a new intersection where 3 / 4+ links meet. A new path end points within 30 m
  of an existing intersection is assumed to connect and uses the legs from that
  intersection + 1. If the path end points are > 30 m from an existing intersection,
  legs are assumed to be 3.

### Volume (exposure) class cut points

Low / Medium / High are the 33rd and 66th percentiles of non-zero predicted
daily volume. Links use all links; intersections use nodes with degree ≥ 3
(`exposure_class_breaks()` builds the cut-point table and `classify_exposure()`
applies it; both in
`network_utils.R`). Current values are:

| Location | Mode | Low → Medium | Medium → High |
|---|---|---|---|
| Links | Bike | 47.4 | 104.1 |
| Links | Walk | 82.2 | 208.6 |
| Intersections | Bike | 76.9 | 169.7 |
| Intersections | Walk | 85.8 | 211.6 |

A volume at or below the first value is Low, at or below the second is Medium,
and above it is High.

## Modeling bike and pedestrian demand

See standalone README_modeling.md for details

### Function files

| File | Responsibility |
|---|---|
| `src/functions/network_utils.R` | Strava loader, OSM download/reclass, topology builder, link↔node volume mapping, web-network finalization |
| `src/functions/enrichment.R` | SWITRS/weather/urban-area loaders, base/crash/census enrichment, urban/rural flag, feature math, count snapping, web-block enrichment |
| `src/functions/process_counts.R` | UCB + Caltrans + CAT Portal count loaders; HOD + seasonality AADT expansion |
| `src/functions/ambient.R` | Ambient Strava raster (`build_strava_grid` → `.tif`, `extract_ambient` lookup) |
| `src/functions/modeling.R` | LightGBM Tweedie train / predict / spatial-CV validate; predictor sets; network prediction; Appendix A Poisson alpha model (`ALPHA_MODEL_TERMS`, `fit_alpha_model`) |
| `src/functions/export.R` | Web-tool exports (Appendix A safety lookup tables; context blocks with precomputed Track B new-path volumes and new-path safety alphas) |
