# Monetization: constants, file paths and helpers (report Sections 7.1-7.6)
#
# Sourced by src/run_monetization.R. Project inputs are in project_inputs.R.

# ---------------------------------------------------------------------------
# Constants from the report
# ---------------------------------------------------------------------------
r       <- 0.04            # annual real discount rate (7.1-7.5)
Y_list  <- c(1, 20)        # analysis horizons (years) reported by the tool
k_list  <- c("low", "average", "high")   # effect sizes
VSL     <- 14200000        # Value of a Statistical Life, 2025 USD (U.S. DOT, 2025)

# 7.1 Social cost of carbon
SCC_source_value <- 185    # USD per tonne CO2e, 2020 dollars (Rennert et al., 2022)
deflator_2020 <- 105.377   # GDP implicit price deflator, 2020 (U.S. BEA, 2026)
deflator_2025 <- 128.893   # GDP implicit price deflator, 2025 (U.S. BEA, 2026); ratio = 1.223161, aligns SCC with VSL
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
avg_bicycling_distance <- 1.9   # miles, one-way trip (CHTS 2012)
avg_walking_distance   <- 0.55  # miles, one-way trip (CHTS 2012)
baseline_weekly_mmet   <- 2.43  # baseline mMET-hours/week (BRFSS 2023, CA; brfss_baseline.R)
proportion_sufficiently_active   <- 0.163                                # brfss_baseline.R
proportion_insufficiently_active <- 1 - proportion_sufficiently_active   # q = 0.837
mmet_cap <- 10                  # cap on TOTAL weekly mMET-hours (baseline + project)

# 7.3.7 Value of a DALY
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

# Check results: written by run_monetization.R
benefits_file      <- file.path(out_dir, "monetized_benefits.csv")
intermediates_file <- file.path(out_dir, "monetization_intermediates.csv")

# ---------------------------------------------------------------------------
# Helper Functions
# ---------------------------------------------------------------------------

# Present value of annual values: sum over y = 1..Y of annual_y / (1 + r)^y
# 'annual' is one number (same value every year) or a vector of length Y.
pv_sum <- function(annual, Y, r) {
  y <- 1:Y
  sum(annual / (1 + r)^y)
}

# Expand an annual input to one value per year, y = 1..Y.
annual_values <- function(x, Y) {
  if (length(x) == 1) return(rep(x, Y))
  if (length(x) < Y) stop("An annual input has ", length(x), " values but the horizon is ", Y, " years")
  x[1:Y]
}

# County life expectancy at birth (County Health Rankings 2025)
county_life_expectancy <- function(county) {
  LE <- read_csv(acs_file, show_col_types = FALSE) %>%
    filter(County == county) %>%
    pull(`Life Expectancy`) %>%
    mean()
  if (is.na(LE)) stop("No life expectancy found for county: ", county)
  LE
}

# Population fractions f_sam = N_sam / sum_s sum_a N_sam over the tracts in one mode's
# buffer (ACS 2023). Used for physical activity (7.3.4) and safety (7.5).
# One row per age group with Male_pop_factor and Female_pop_factor, which sum to 1 over
# both sexes and all ages.
population_fractions <- function(tracts) {
  acs <- read_csv(acs_file, show_col_types = FALSE, col_types = cols(GEO_ID = col_character()))
  missing_tracts <- setdiff(tracts, acs$GEO_ID)
  if (length(missing_tracts) > 0) {
    stop("Tracts not in the ACS table (use 10 digits, no leading zero): ", paste(missing_tracts, collapse = ", "))
  }
  acs %>%
    filter(GEO_ID %in% tracts) %>%
    select(GEO_ID, matches("^(Male|Female) ")) %>%
    pivot_longer(cols = -GEO_ID, names_to = "sex_age", values_to = "population") %>%
    mutate(sex = word(sex_age, 1),
           age = str_remove(sex_age, "^(Male|Female) ")) %>%
    group_by(age, sex) %>%
    summarise(pop = sum(population), .groups = "drop") %>%
    mutate(pop_factor = pop / sum(pop)) %>%
    select(age, sex, pop_factor) %>%
    pivot_wider(names_from = sex, values_from = pop_factor, names_glue = "{sex}_pop_factor")
}

# Stop if missing project inputs
check_inputs <- function(...) {
  vals <- list(...)
  missing <- names(vals)[sapply(vals, function(x) any(is.na(x)))]
  if (length(missing) > 0) {
    stop("Fill in these inputs in project_inputs.R: ", paste(missing, collapse = ", "))
  }
}
