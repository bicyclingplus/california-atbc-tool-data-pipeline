# Monetization check

This code does two things:

1. Builds the lookup tables the web tool uses to monetize benefits.
2. Calculates the monetized benefits of one project from those same tables, to compare with the web tool.

It follows Sections 7.1–7.6 of the technical documentation. It is not part of the targets pipeline.

## How to run

1. Edit `src/monetization/project_inputs.R` with the project's inputs from the web tool. Change `project_name` too. The file comes filled in with a Shasta County **test case**, which is not a real project.
2. Run `src/run_monetization.R`.
3. To test, run `tests/test_monetization.R`. It prints PASS or FAIL for each check. It replaces the project inputs in the R session with test values, so use a new session (or repeat step 3) afterward.

Needs the `tidyverse` and `readxl` packages, plus `haven` for `brfss_baseline.R`.

## Scripts

| Script in `src/monetization/` | Purpose | Section |
|---|---|---|
| `parameters.R` | Constants, file paths, helper functions | all |
| `project_inputs.R` | Project inputs by effect size (low, average, high) | all |
| `prep_lookups.R` | Raw data to lookup tables | all |
| `ghg.R` | Greenhouse gas benefit | 7.1 |
| `air_quality.R` | PM2.5 benefit | 7.2 |
| `physical_activity.R` | Physical activity benefit | 7.3 |
| `safety.R` | Safety benefit | 7.5 |
| `total_benefit.R` | Total benefit | 7.6 |
| `brfss_baseline.R` | Shows where the baseline activity constants come from (16.3% sufficiently active, median 2.43 mMET-hours/week). Run on its own; takes about 2 minutes. | 7.3 |

## Raw data (`data_raw/` on Box)

| Folder | Source |
|---|---|
| `census/acs_2023_B01001/` | ACS 2023 5-year table B01001 (age by sex) for California tracts, its column labels, and the tract list |
| `county_health_rankings/` | 2025 County Health Rankings, life expectancy by county |
| `ihme_gbd_2023/` | Global Burden of Disease 2023, California: disease burden, and cyclist and pedestrian road injuries with YLDs |
| `ithim/` | ITHIM relative risks and PM2.5 deaths per ton, with the manual and source screenshots |
| `brfss_2023/` | BRFSS 2023 survey data and codebook (only for `brfss_baseline.R`) |
| `switrs_2019_2023/` | SWITRS pedestrian and bicyclist victims (also used by the pipeline) |

## Outputs (`data_processed/monetization/` on Box)

Each run overwrites these files.

### Lookup tables

| File | Contents |
|---|---|
| `clean_acs_lifeExpectancy_data.csv` | Population by sex and age group for each tract, with county life expectancy |
| `IHME-GBD_2023_RAW.csv` | Disease DALY and incidence rates by sex and age. Copy of the IHME download. |
| `gbd_switrs_safety_by_age_sex.csv` | Cyclist and pedestrian injury rates (IHME) and shares of injury victims (`w_sam`, SWITRS), by sex and age. Same columns as the IHME download. |
| `ITHIM_RR_TABLE.csv` | Relative risk per mMET-hour/week for each disease |
| `pm25_deaths_per_tonne_2020_2050.csv` | Deaths per short ton (`pm25_mortality_per_ton`) and per metric tonne (`pm25_mortality_per_tonne`) of on-road PM2.5, by year. Use `pm25_mortality_per_tonne` with emissions in metric tonnes. |
| `scc_2025usd_per_tonne.csv` | Social cost of carbon by year, 2025 USD per metric tonne |

The two GBD files have one number per row. `cause`, `age`, `sex` and `measure` say what the number is, and `val` is the number:

| `measure` | `val` | In file |
|---|---|---|
| `DALYs (Disability-Adjusted Life Years)` | Rate per 100,000 people | both |
| `Incidence` | Rate per 100,000 people | both |
| `YLDs (Years Lived with Disability)` | Rate per 100,000 people | safety |
| `w_sam` | Share of non-fatal injury victims, SWITRS 2019–2023. Sums to 1 over both sexes and all ages within a cause. | safety |

Values per case are calculated from these rows, for the same cause, age and sex:

- DALYs per case (physical activity) = DALYs / Incidence, or 0 where incidence is 0
- YLDs per case, d_sam (safety) = YLDs / Incidence

The value of one avoided injury for a mode is V_DALY × the sum of w_sam × d_sam over both sexes and all ages.

### Check results

| File | Contents |
|---|---|
| `monetized_benefits.csv` | Benefit by category and in total, for 1 and 20 years and each effect size |
| `monetization_intermediates.csv` | Intermediate values by report section, to find where a difference from the web tool starts |

## Rules to know

- Reductions are **positive**: outcomes avoided and emissions reduced. A negative input is an increase.
- Inputs are annual values. Emissions can be one value or one value per year.
- Year 1 is discounted: the factor for year y is 1 / (1 + 0.04)^y.
- The social cost of carbon is $185 per tonne for 2020 emissions (2020 USD), converted to 2025 USD with the GDP deflator. It grows 2% per year of emission from 2020, in real terms.
- PM2.5 deaths per tonne hold the 2020 value before 2020 and the 2050 value after 2050.
- Tract IDs have 10 digits and no leading zero (`6089010300`).
- w_sam uses injury degree codes 2–7: codes 2–4 are the older SWITRS codes and 5–7 the newer CCRS codes. `summarize_injury_age_sex()` in `src/functions/export.R` has the same rules, so change both together. The test compares them.
- Hypertensive heart disease is in the lookup tables but not in the calculation, because GBD has no California incidence for it (the disease table has only its DALY rows).
- BRFSS statistics are unweighted (the survey weight isn't applied).
