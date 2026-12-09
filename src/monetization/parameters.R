# Monetization: constants and file paths (report Sections 7.1-7.6)
#
# Sourced by src/run_monetization.R. Helper functions are in helpers.R; project inputs
# are in project_inputs.R.

# ---------------------------------------------------------------------------
# Constants from the report
# ---------------------------------------------------------------------------
r       <- 0.04            # annual real discount rate (7.1-7.5), year 1 (opening year) is not discounted
dollar_year <- 2025       # all benefits and the B/C cost are in 2025 USD
Y_list  <- c(1, 20)        # analysis horizons (years) reported by the tool
k_list  <- c("low", "average", "high")   # effect sizes
VSL     <- 14200000        # Value of a Statistical Life, 2025 USD (U.S. DOT, 2025)

# 7.1 Social cost of carbon
SCC_source_value <- 185    # USD per tonne CO2e, 2020 dollars (Rennert et al., 2022)
SCC_emission_year <- 2020  # $185 is the SCC for a tonne emitted in 2020
SCC_growth <- 0.02         # real growth per year of emission (Cal-B/C 8.1 Parameter Guide, p. 15)
SCC_years  <- 2020:2075    # years in the SCC lookup table

# 7.2 PM2.5: ITHIM Table 1.1, deaths per SHORT ton of on-road PM2.5 (screenshot in
# data_raw/ithim). 2020-2030 are from EPA OAQPS; 2035-2050 are ITHIM's linear
# extrapolation.
ithim_pm25_anchors <- tribble(
  ~year, ~pm25_mortality_per_ton,
  2020,  0.044000,
  2025,  0.048000,
  2030,  0.051000,
  2035,  0.053856,
  2040,  0.056858,
  2045,  0.059860,
  2050,  0.062862)
short_ton_per_tonne <- 0.9071847   # 1 short ton = 0.9071847 metric tonnes

# 7.3 Physical activity
avg_bicycling_distance <- 1.94  # miles, mean trip distance (CHTS 2012, Table 6; same as 4.6.1)
avg_walking_distance   <- 0.55  # miles, mean trip distance (CHTS 2012, Table 6; same as 4.6.1)
baseline_weekly_mmet   <- 2.43  # baseline mMET-hours/week (BRFSS 2023, CA; brfss_baseline.R)
proportion_sufficiently_active   <- 0.163                                # brfss_baseline.R
proportion_insufficiently_active <- 1 - proportion_sufficiently_active   # q = 0.837
mmet_cap <- 10                  # cap on TOTAL weekly mMET-hours (baseline + project)

# 7.4 Value of a DALY
VSL_reference_age <- 40         # VSL = value at reference age 40 (Kearley, 2025)

# Age groups used by GBD 2023
age_breaks <- c(seq(0, 85, by = 5), Inf)
age_labels <- c("<5 years",
                paste0(seq(5, 80, by = 5), "-", seq(9, 84, by = 5), " years"),
                "85+ years")

# ---------------------------------------------------------------------------
# Raw data (relative to the Box project root)
# ---------------------------------------------------------------------------
raw_acs_file        <- "data_raw/census/acs_2023_B01001/ACSDT5Y2023.B01001-Data.csv"
raw_tract_file      <- "data_raw/census/acs_2023_B01001/shp_CA.csv"
raw_life_exp_file   <- "data_raw/county_health_rankings/2025 County Health Rankings California Data - v3.xlsx"
raw_gbd_disease_file <- "data_raw/ihme_gbd_2023/IHME-GBD_2023_RAW.csv"
raw_gbd_injury_file <- "data_raw/ihme_gbd_2023/IHME-GBD_2023_DATA-bike-ped-withYLD.csv"
raw_rr_file         <- "data_raw/ithim/ITHIM_RR_TABLE.csv"
# GDP implicit price deflator, annual, 2017 = 100 (U.S. BEA, FRED series A191RD3A086NBEA),
# for 7.1 and 7.6. After a new download from FRED, change the date in the file name
# so that we maintain the histor. BEA will revise historical deflators with new
# releases, so the date needs to be changed and this line edited with updates.
raw_deflator_file   <- "data_raw/BEA/A191RD3A086NBEA_20261208.csv"

# ---------------------------------------------------------------------------
# Outputs
# ---------------------------------------------------------------------------
out_dir <- "data_processed/monetization"

# Lookup tables: written by prep_lookups.R, read by the modules and the web tool
acs_file        <- file.path(out_dir, "clean_acs_lifeExpectancy_data.csv")
gbd_disease_file <- file.path(out_dir, "IHME-GBD_2023_RAW.csv")
gbd_safety_file <- file.path(out_dir, "IHME-GBD_2023_DATA-bike-ped-withYLD.csv")
rr_file         <- file.path(out_dir, "ITHIM_RR_TABLE.csv")
pm25_file       <- file.path(out_dir, "pm25_deaths_per_tonne_2020_2050.csv")
scc_file        <- file.path(out_dir, "scc_2025usd_per_tonne.csv")
# copy of current raw_deflator_file no date so webtool code doesn't need to change
deflator_file   <- file.path(out_dir, "A191RD3A086NBEA.csv")    

# Check results: written by run_monetization.R
benefits_file      <- file.path(out_dir, "monetized_benefits.csv")
intermediates_file <- file.path(out_dir, "monetization_intermediates.csv")
