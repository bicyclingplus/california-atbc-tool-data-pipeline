# Tests for the monetization check (src/run_monetization.R, report Sections 7.1-7.6)
#
# Compares the lookup tables with the raw data, and each module with values worked out
# from the report equations. Prints PASS / FAIL for each check.
#
# Run after src/config.R and src/run_monetization.R. Reads the lookup tables in
# data_processed/monetization and writes nothing there. It replaces the project inputs
# in the R session with TEST VALUES, so run run_monetization.R again before using them.
library(tidyverse)

monetization_dir <- paste0(project_src,"/monetization")

source(file.path(monetization_dir, "parameters.R"))
source(file.path(monetization_dir, "helpers.R"))

n_pass <- 0
n_fail <- 0

check <- function(description, condition) {
  if (isTRUE(condition)) {
    cat("PASS:", description, "\n")
    n_pass <<- n_pass + 1
  } else {
    cat("FAIL:", description, "\n")
    n_fail <<- n_fail + 1
  }
}

near_rel <- function(a, b, tol = 1e-8) abs(a - b) <= tol * pmax(1, abs(b))

run_module <- function(file) source(file.path(monetization_dir, file))

# ---------------------------------------------------------------------------
cat("\n== Lookup table: tract population by age and sex ==\n")
acs_table <- read_csv(acs_file, show_col_types = FALSE, col_types = cols(GEO_ID = col_character()))

# Age groups worked out from the census column labels, not from prep_lookups.R
acs_labels <- read_csv("data_raw/census/acs_2023_B01001/Column-Metadata.csv", show_col_types = FALSE)
names(acs_labels)[1:2] <- c("variable", "label")
acs_labels <- acs_labels %>%
  filter(str_detect(label, "^Estimate!!Total:!!(Male|Female):!!")) %>%
  mutate(sex       = str_extract(label, "Male|Female"),
         age_label = str_remove(label, "^.*!!"),
         age_low   = if_else(age_label == "Under 5 years", 0, as.numeric(str_extract(age_label, "^[0-9]+"))),
         sex_age   = paste(sex, cut(age_low, age_breaks, labels = age_labels, right = FALSE)))
check("46 census age columns (23 per sex)", nrow(acs_labels) == 46)

acs_expected <- read_csv(raw_acs_file, show_col_types = FALSE) %>%
  mutate(GEO_ID = str_remove(GEO_ID, "^1400000US0")) %>%
  select(GEO_ID, all_of(acs_labels$variable)) %>%
  pivot_longer(-GEO_ID, names_to = "variable", values_to = "population") %>%
  left_join(acs_labels %>% select(variable, sex_age), by = "variable") %>%
  group_by(GEO_ID, sex_age) %>%
  summarise(expected = sum(population), .groups = "drop")

acs_compare <- acs_table %>%
  select(GEO_ID, matches("^(Male|Female) ")) %>%
  pivot_longer(-GEO_ID, names_to = "sex_age", values_to = "population") %>%
  left_join(acs_expected, by = c("GEO_ID", "sex_age"))
check("36 sex x age columns", n_distinct(acs_compare$sex_age) == 36)
check("every tract x sex x age population matches the census column labels",
      all(acs_compare$population == acs_compare$expected))
check("tract IDs are 10 digits, no leading zero, no duplicates",
      all(str_detect(acs_table$GEO_ID, "^6[0-9]{9}$")) & !any(duplicated(acs_table$GEO_ID)))

# ---------------------------------------------------------------------------
cat("\n== Lookup table: PM2.5 deaths per ton ==\n")
pm25_table_file <- read_csv(pm25_file, show_col_types = FALSE)
check("columns are year, pm25_mortality_per_ton, pm25_mortality_per_tonne",
      identical(names(pm25_table_file), c("year", "pm25_mortality_per_ton", "pm25_mortality_per_tonne")))
check("per metric tonne = per short ton / 0.9071847",
      all(near_rel(pm25_table_file$pm25_mortality_per_tonne, pm25_table_file$pm25_mortality_per_ton / 0.9071847)))

# ---------------------------------------------------------------------------
cat("\n== Lookup table: disease burden by age and sex ==\n")
gbd_id <- c("cause", "age", "sex", "measure")
disease_table   <- read_csv(gbd_disease_file, show_col_types = FALSE)
disease_compare <- inner_join(disease_table, read_csv(raw_gbd_disease_file, show_col_types = FALSE),
                              by = gbd_id, suffix = c("", "_raw"))
check("918 rows, one per cause x age x sex x measure",
      nrow(disease_table) == 918 & !any(duplicated(disease_table[gbd_id])))
check("every value matches the IHME file",
      nrow(disease_compare) == 918 & all(near_rel(disease_compare$val, disease_compare$val_raw, 1e-12)))

# ---------------------------------------------------------------------------
cat("\n== Lookup table: safety by age and sex ==\n")
safety_table <- read_csv(gbd_safety_file, show_col_types = FALSE)

safety_compare <- inner_join(safety_table, read_csv(raw_gbd_injury_file, show_col_types = FALSE),
                             by = gbd_id, suffix = c("", "_raw"))
check("one row per cause x age x sex x measure, and every value matches the IHME file",
      !any(duplicated(safety_table[gbd_id])) & nrow(safety_compare) == nrow(safety_table) &
      all(near_rel(safety_compare$val, safety_compare$val_raw, 1e-12)))

# One row per mode x age x sex (without the "All ages" rows)
safety_cells <- safety_table %>%
  filter(age != "All ages") %>%
  mutate(measure = word(measure, 1)) %>%
  select(cause, age, sex, measure, val) %>%
  pivot_wider(names_from = measure, values_from = val)
check("72 cells (2 modes x 18 ages x 2 sexes) with DALYs, YLDs and Incidence, no missing values",
      nrow(safety_cells) == 72 & setequal(safety_cells$age, age_labels) &
      !any(is.na(safety_cells[c("DALYs", "YLDs", "Incidence")])))
check("YLDs are not larger than DALYs", all(safety_cells$YLDs <= safety_cells$DALYs))

# ---------------------------------------------------------------------------
cat("\n== Lookup table: GDP deflator ==\n")
check("the deflator lookup is an exact copy of the FRED download",
      identical(readLines(deflator_file), readLines(raw_deflator_file)))

# Read here without read_deflator(), so the test doesn't rely on the code it checks
deflator_raw <- read.csv(raw_deflator_file, colClasses = "character")
deflator_raw <- data.frame(year  = as.integer(substr(deflator_raw$observation_date, 1, 4)),
                           value = as.numeric(deflator_raw$A191RD3A086NBEA))
T_last <- max(deflator_raw$year)
PI_by_hand <- function(year) {
  PI_T <- deflator_raw$value[deflator_raw$year == T_last]
  if (year <= T_last) return(deflator_raw$value[deflator_raw$year == year])
  PI_T * (PI_T / deflator_raw$value[deflator_raw$year == T_last - 1])^(year - T_last)
}
check("one value per year, no gaps, no missing values",
      !any(is.na(deflator_raw)) & all(diff(deflator_raw$year) == 1))
# The report's worked examples use the download of 2026-12-08 (2024 = 125.587, 2025 = 128.893)
deflator_is_2026_12_08 <- T_last == 2025 & PI_by_hand(2024) == 125.587 & PI_by_hand(2025) == 128.893

# ---------------------------------------------------------------------------
cat("\n== Results of the last run ==\n")
benefits <- read_csv(benefits_file, show_col_types = FALSE)
check("6 rows (2 horizons x 3 effect sizes), no missing values", nrow(benefits) == 6 & !any(is.na(benefits)))
check("Total = GHG + air quality + physical activity + safety",
      all(near_rel(benefits$Total_USD, benefits$GHG_b_CO2e + benefits$AQB_PM25 + benefits$HB_total + benefits$SB_k)))
check("B/C ratio = Total / project cost in 2025 USD", all(near_rel(benefits$BCR, benefits$Total_USD / benefits$Cost_2025USD)))

# Totals for the test case that ships in project_inputs.R
if (all(benefits$project == "Shasta test case")) {
  expected_totals <- tribble(
    ~Y, ~k,        ~expected,
    1,  "low",     159737.91,
    1,  "average", 667869.44,
    1,  "high",    1349130.99,
    20, "low",     2257815.71,
    20, "average", 9440005.46,
    20, "high",    19069315.08)
  totals <- left_join(expected_totals, benefits, by = c("Y", "k"))
  check("Shasta test case totals", all(abs(totals$Total_USD - totals$expected) < 0.01))
  check("Shasta test case cost: $2,500,000 in 2025 USD (no conversion)",
        all(near_rel(benefits$Cost_2025USD, 2.5e6)))
} else {
  cat("SKIP: Shasta test case totals (the last run was another project)\n")
}

# ---------------------------------------------------------------------------
# Test inputs for the modules (not a real project)
# ---------------------------------------------------------------------------
project_county     <- "Shasta"
project_opening_year <- 2025
project_cost       <- 1000000
cost_estimate_year <- 2027
E_CO2e_annual      <- 1        # 1 tonne per year
E_PM25_annual      <- 1        # 1 tonne per year

daily_bmt           <- 100
daily_wmt           <- 50
bicycling_1yrs_mmet <- 10000
walking_1yrs_mmet   <- 8000
biking_tracts  <- c("6089010300", "6089010900", "6089011300")
walking_tracts <- c("6089010300")

# average: 1 bike death avoided;  high: 1 bike injury avoided;  low: nothing
safety_outcomes <- expand_grid(mode = c("Biking", "Walking"), outcome = c("death", "injury"), k = k_list) %>%
  mutate(OC = case_when(mode == "Biking" & outcome == "death"  & k == "average" ~ 1,
                        mode == "Biking" & outcome == "injury" & k == "high"    ~ 1,
                        TRUE ~ 0))

annuity_20 <- (1 - 1.04^-20) / 0.04 * 1.04   # 14.1339: 20 years, year 1 not discounted

# ---------------------------------------------------------------------------
cat("\n== Discounting ==\n")
check("pv_sum(1, 20, 0.04) = 14.1339", near_rel(pv_sum(1, 20, 0.04), annuity_20))
check("pv_sum(1, 1, 0.04) = 1: the opening year is not discounted", near_rel(pv_sum(1, 1, 0.04), 1))
check("pv_sum(1, 2, 0.04) = 1 + 1 / 1.04", near_rel(pv_sum(1, 2, 0.04), 1 + 1 / 1.04))

# ---------------------------------------------------------------------------
cat("\n== GHG (7.1) ==\n")
run_module("ghg.R")

# SCC for a tonne emitted in a given year, 2025 USD
scc_by_hand <- function(year) 185 * PI_by_hand(2025) / PI_by_hand(2020) * 1.02^(year - 2020)
check("SCC for 2020 emissions = 185 x PI_2025 / PI_2020 (2020 to 2025 USD, GDP deflator)",
      near_rel(scc_table$SCC_2025USD_per_tonne[scc_table$year == 2020], scc_by_hand(2020)))
if (deflator_is_2026_12_08) {
  check("SCC for 2020 emissions = 185 x 1.223161 = 226.2848 (2026-12-08 deflator download)",
        near_rel(scc_table$SCC_2025USD_per_tonne[scc_table$year == 2020], 226.2848, tol = 1e-6))
} else {
  cat("SKIP: SCC 226.2848 (the deflator file is a newer download)\n")
}
check("SCC grows 2% per year of emission from 2020",
      all(near_rel(scc_table$SCC_2025USD_per_tonne, scc_by_hand(scc_table$year), tol = 1e-6)))
check("VSL = $14.2M (U.S. DOT, 2025 base year)", VSL == 14200000)
check("Y = 1: 1 tonne -> SCC_2025 (opening year 2025, not discounted)",
      near_rel(ghg_results$GHG_b_CO2e[ghg_results$Y == 1], scc_by_hand(2025), tol = 1e-6))
check("Y = 20: 1 tonne/yr -> sum of SCC_y / 1.04^(y - 1), 2025-2044",
      near_rel(ghg_results$GHG_b_CO2e[ghg_results$Y == 20], sum(scc_by_hand(2025:2044) / 1.04^(0:19)), tol = 1e-6))

E_CO2e_annual <- 1:20   # one value per year
run_module("ghg.R")
check("Yearly values: sum of y * SCC_y / 1.04^(y - 1)",
      near_rel(ghg_results$GHG_b_CO2e[ghg_results$Y == 20], sum(1:20 * scc_by_hand(2025:2044) / 1.04^(0:19)), tol = 1e-6))
E_CO2e_annual <- 1

project_opening_year <- 2045   # runs past 2050
run_module("ghg.R")
check("No missing values when the analysis runs past 2050", all(!is.na(ghg_results$GHG_b_CO2e)))

project_opening_year <- 2070   # runs past the SCC table
run_module("ghg.R")
check("Years outside the SCC table give NA, not a partial sum",
      is.na(ghg_results$GHG_b_CO2e[ghg_results$Y == 20]))
project_opening_year <- 2025
run_module("ghg.R")          # restore results for the total check

# ---------------------------------------------------------------------------
cat("\n== PM2.5 (7.2) ==\n")
run_module("air_quality.R")

c_2025 <- 0.048 / 0.9071847
check("c_2025 = 0.048 / 0.9071847 deaths per tonne",
      near_rel(pm25_full_table$c_y[pm25_full_table$year == 2025], c_2025))
check("c_2027 interpolated between 2025 and 2030",
      near_rel(pm25_full_table$c_y[pm25_full_table$year == 2027], (0.048 + 2 / 5 * (0.051 - 0.048)) / 0.9071847))
check("Y = 1: 1 tonne -> c_2025 * VSL (not discounted)",
      near_rel(aqb_results$AQB_PM25[aqb_results$Y == 1], c_2025 * VSL))

project_opening_year <- 2045
run_module("air_quality.R")
check("Years after 2050 use the 2050 value",
      near_rel(pm25_table$c_y[pm25_table$year == 2060], 0.062862 / 0.9071847))
check("No missing values when the analysis runs past 2050", all(!is.na(pm25_table$c_y)))
project_opening_year <- 2025
run_module("air_quality.R")  # restore results for the total check

# ---------------------------------------------------------------------------
cat("\n== Physical activity (7.3) ==\n")
run_module("physical_activity.R")

check("7.3.1: P_bike = daily BMT / 1.94", near_rel(project_bicycling_population, 100 / 1.94))
check("7.3.2: dMMHW_bike = mMET / (365 * P) * 7",
      near_rel(weekly_biking_mmet_per_capita, 10000 / (365 * 100 / 1.94) * 7))
check("7.3.3: final mMHW = baseline + project (below cap)",
      near_rel(final_biking_mmet, 2.43 + weekly_biking_mmet_per_capita))

colon <- rr_table %>% filter(cause_name == "Colon and rectum cancer")
check("7.3.3: RRR colon = 1 - 0.994^(final - 2.43)",
      near_rel(colon$rrr_bike, 1 - 0.994^(final_biking_mmet - 2.43)))
check("7.3.3: RRR = 1 - RR_proj / RR_base (all diseases)",
      all(near_rel(rr_table$rrr_walk, 1 - rr_table$rr_with_project_walk / rr_table$rr_baseline)))
check("7.3.3: hypertensive heart disease excluded",
      !("Hypertensive heart disease" %in% rr_table$cause_name) &
      !("Hypertensive heart disease" %in% gbd_by_age_sex$cause))
check("7.3.3: 8 diseases", nrow(rr_table) == 8)

check("7.3.4: bike population fractions sum to 1",
      near_rel(sum(biking_pop_factors$Male_pop_factor + biking_pop_factors$Female_pop_factor), 1))
check("7.3.4: walk population fractions sum to 1",
      near_rel(sum(walking_pop_factors$Male_pop_factor + walking_pop_factors$Female_pop_factor), 1))
check("7.3.4: q = 0.837", near_rel(proportion_insufficiently_active, 0.837))
check("7.3.4-7.3.6: no missing values in DALYs recovered",
      !any(is.na(dalys_recovered_bicycling)) & !any(is.na(dalys_recovered_walking)))

one <- dalys_recovered_bicycling %>% filter(cause == "Ischemic heart disease", age == "60-64 years")
check("7.3.4-7.3.6: one stratum by hand (IHD, male 60-64, bike)",
      near_rel(one$Male_DALYs_recovered,
               (one$Male_Incidence / 100000) * one$Male_pop_factor * (100 / 1.94) * 0.837 *
                 (1 - 0.9764^(final_biking_mmet - 2.43)) * one$Male_DALYs_per_case))

le_shasta <- unique(acs_table$`Life Expectancy`[acs_table$County == "Shasta"])
v_daly_by_hand <- VSL / ((1 - 1.04^-(le_shasta - 40)) / 0.04)   # VSL spread over LE - 40 years at 4%
check("7.4: V_DALY = VSL / [(1 - 1.04^-(LE_Shasta - 40)) / 0.04]", near_rel(V_DALY, v_daly_by_hand))
check("7.4: HB_total (Y = 1) = DALY_total * V_DALY (not discounted)",
      near_rel(hb_results$HB_total[hb_results$Y == 1], DALY_total * V_DALY))
check("7.4: HB_total (Y = 20) = DALY_total * V_DALY * 14.1339",
      near_rel(hb_results$HB_total[hb_results$Y == 20], DALY_total * V_DALY * annuity_20))

bicycling_1yrs_mmet <- 1e7   # very large -> cap binds
run_module("physical_activity.R")
check("7.3.3: total weekly mMET capped at 10", near_rel(final_biking_mmet, 10))
check("7.3.3: RRR at the cap = 1 - RR^(10 - 2.43)",
      near_rel(rr_table$rrr_bike[rr_table$cause_name == "Stroke"], 1 - 0.9697^(10 - 2.43)))
bicycling_1yrs_mmet <- 10000
run_module("physical_activity.R")   # restore results for the total check

# ---------------------------------------------------------------------------
cat("\n== Safety (7.5) ==\n")
run_module("safety.R")

safety_value <- function(k, Y) safety_results$SB_k[safety_results$k == k & safety_results$Y == Y]

# f_sam by hand from the ACS table: population share by sex and age in a mode's tracts
yld_per_injury_by_hand <- function(injury_cause, tracts) {
  pop <- acs_table %>% filter(GEO_ID %in% tracts) %>% select(matches("^(Male|Female) ")) %>% colSums()
  f   <- tibble(sex_age = names(pop), f_sam = pop / sum(pop))
  cells <- safety_cells %>%
    filter(cause == injury_cause) %>%
    mutate(sex_age = paste(sex, age)) %>%
    left_join(f, by = "sex_age")
  sum(cells$f_sam * cells$YLDs / cells$Incidence)
}
bike_yld <- yld_per_injury_by_hand("Cyclist road injuries",    biking_tracts)
walk_yld <- yld_per_injury_by_hand("Pedestrian road injuries", walking_tracts)

check("V_DALY matches Section 7.4", near_rel(V_DALY, v_daly_by_hand))
check("low: zero outcomes -> 0", all(safety_results$SB_k[safety_results$k == "low"] == 0))
check("average, Y = 1: 1 death avoided -> VSL", near_rel(safety_value("average", 1), VSL))
check("average, Y = 20: 1 death/yr avoided -> VSL * 14.1339", near_rel(safety_value("average", 20), VSL * annuity_20))
check("f_sam sums to 1 for each mode, over both sexes and all ages",
      all(near_rel(tapply(injury_strata$f_sam, injury_strata$mode, sum), 1)))
check("f_sam is the same as the physical activity fractions (7.3.4)",
      all(near_rel(sort(injury_strata$f_sam[injury_strata$mode == "Biking"]),
                   sort(c(biking_pop_factors$Male_pop_factor, biking_pop_factors$Female_pop_factor)))))
check("bike YLD per injury = sum(f * d), f from the biking tracts",
      near_rel(injury_value$YLD_per_injury[injury_value$mode == "Biking"], bike_yld))
check("pedestrian YLD per injury = sum(f * d), f from the walking tracts",
      near_rel(injury_value$YLD_per_injury[injury_value$mode == "Walking"], walk_yld))
check("high, Y = 1: 1 bike injury avoided -> V_DALY * sum(f * d)",
      near_rel(safety_value("high", 1), v_daly_by_hand * bike_yld))
check("YLD per injury is below 1 year (sanity check)", all(injury_value$YLD_per_injury < 1))

# ---------------------------------------------------------------------------
cat("\n== Total (7.6) ==\n")
ghg_by_k <- expand_grid(k = k_list, ghg_results)
aqb_by_k <- expand_grid(k = k_list, aqb_results)
hb_by_k  <- expand_grid(k = k_list, hb_results)
run_module("total_benefit.R")
check("Total has 6 rows (2 horizons x 3 effect sizes)", nrow(total_results) == 6)
check("average, Y = 1: sum of the four benefits",
      near_rel(total_results$Total_USD[total_results$k == "average" & total_results$Y == 1],
               scc_by_hand(2025) + c_2025 * VSL + DALY_total * V_DALY + VSL, tol = 1e-6))

# ---------------------------------------------------------------------------
cat("\n== Project cost and B/C ratio (7.6) ==\n")
check("PI for every year in the file is the FRED value",
      all(sapply(deflator_raw$year, price_index) == deflator_raw$value))
check("PI after the last year T: PI_T * (PI_T / PI_(T-1))^(S - T), 1 and 5 years out",
      near_rel(price_index(T_last + 1), PI_by_hand(T_last + 1)) & near_rel(price_index(T_last + 5), PI_by_hand(T_last + 5)))
err <- tryCatch({ price_index(min(deflator_raw$year) - 1); "no error" }, error = function(e) conditionMessage(e))
check("A cost estimate year before the file stops with a message", grepl("starts in", err))

if (deflator_is_2026_12_08) {
  check("PI_2027 = 128.893 * (128.893 / 125.587)^2 = 135.768 (2026-12-08 download)", abs(price_index(2027) - 135.768) < 0.001)
  check("$1,000,000 in 2027 USD = $949,360 in 2025 USD (report 7.6 example)",
        abs(1e6 * price_index(2025) / price_index(2027) - 949360) < 1)
  check("$1,000,000 in 2024 USD = $1,026,324 in 2025 USD (report 7.6 example)",
        abs(1e6 * price_index(2025) / price_index(2024) - 1026324) < 1)
  check("PI_2025 / PI_2020 = 1.223161 (SCC conversion)", near_rel(price_index(2025) / price_index(2020), 1.223161, tol = 1e-6))
} else {
  cat("SKIP: report 7.6 worked examples (the deflator file is a newer download)\n")
}

check("C_2025 = C_S * PI_2025 / PI_S (S = 2027)",
      all(near_rel(total_results$Cost_2025USD, 1e6 * PI_by_hand(2025) / PI_by_hand(2027))))
check("BCR = Total / C_2025", all(near_rel(total_results$BCR, total_results$Total_USD / total_results$Cost_2025USD)))
check("average, Y = 1: BCR by hand",
      near_rel(total_results$BCR[total_results$k == "average" & total_results$Y == 1],
               (scc_by_hand(2025) + c_2025 * VSL + DALY_total * V_DALY + VSL) / (1e6 * PI_by_hand(2025) / PI_by_hand(2027)), tol = 1e-6))

# ---------------------------------------------------------------------------
cat("\n== Input errors ==\n")
E_CO2e_annual <- NA
err <- tryCatch({ run_module("ghg.R"); "no error" }, error = function(e) conditionMessage(e))
check("A missing input stops with a message", grepl("Fill in these inputs", err))
E_CO2e_annual <- 1

project_cost <- NA
err <- tryCatch({ run_module("total_benefit.R"); "no error" }, error = function(e) conditionMessage(e))
check("A missing project cost stops with a message", grepl("Fill in these inputs", err))
project_cost <- 1000000

biking_tracts <- "06089010300"   # leading zero
err <- tryCatch({ run_module("physical_activity.R"); "no error" }, error = function(e) conditionMessage(e))
check("A tract ID that isn't in the table stops with a message", grepl("Tracts not in the ACS table", err))
err <- tryCatch({ run_module("safety.R"); "no error" }, error = function(e) conditionMessage(e))
check("Safety also stops for a tract ID that isn't in the table", grepl("Tracts not in the ACS table", err))

cat("\n", n_pass, "passed,", n_fail, "failed\n")
