# Physical activity monetization (report Section 7.3)
#
# Inputs: daily miles and annual mMET-hours by mode, the census tracts in each
# mode's buffer, and the project county (see project_inputs.R).

check_inputs(daily_bmt = daily_bmt, daily_wmt = daily_wmt,
             bicycling_1yrs_mmet = bicycling_1yrs_mmet, walking_1yrs_mmet = walking_1yrs_mmet,
             biking_tracts = biking_tracts, walking_tracts = walking_tracts,
             project_county = project_county)

acs_raw <- read_csv(acs_file, show_col_types = FALSE,
                    col_types = cols(GEO_ID = col_character()))

missing_tracts <- setdiff(c(biking_tracts, walking_tracts), acs_raw$GEO_ID)
if (length(missing_tracts) > 0) {
  stop("Tracts not in the ACS table (use 10 digits, no leading zero): ", paste(missing_tracts, collapse = ", "))
}

# Step 1 (7.3.1): Project population  P_m = Daily MT_m / d_m
project_bicycling_population <- daily_bmt / avg_bicycling_distance
project_walking_population   <- daily_wmt / avg_walking_distance

# Step 2 (7.3.2): Weekly mMET-hours per capita (project-induced only)
#   dMMHW_m = mMET_annual_m / (365 * P_m) * 7
weekly_biking_mmet_per_capita  <- (bicycling_1yrs_mmet / (365 * project_bicycling_population)) * 7
weekly_walking_mmet_per_capita <- (walking_1yrs_mmet   / (365 * project_walking_population)) * 7

# Step 3 (7.3.3): Post-project activity, TOTAL capped at 10 mMET-hours/week
#   mMHW_proj = min(mMHW_base + dMMHW_m, 10)
final_biking_mmet  <- min(baseline_weekly_mmet + weekly_biking_mmet_per_capita,  mmet_cap)
final_walking_mmet <- min(baseline_weekly_mmet + weekly_walking_mmet_per_capita, mmet_cap)

# Step 4 (7.3.3): Relative risk per mMET-hour/week (ITHIM USA)
# Hypertensive heart disease is excluded: GBD has no CA incidence for it.
#   RR_base = RR_d ^ mMHW_base,   RR_proj = RR_d ^ mMHW_proj
#   RRR     = 1 - RR_proj / RR_base
rr_table <- read_csv(rr_file, show_col_types = FALSE) %>%
  filter(cause_name != "Hypertensive heart disease") %>%
  mutate(
    rr_baseline          = RR_per_unit ^ baseline_weekly_mmet,
    rr_with_project_bike = RR_per_unit ^ final_biking_mmet,
    rr_with_project_walk = RR_per_unit ^ final_walking_mmet,
    rrr_bike = 1 - rr_with_project_bike / rr_baseline,
    rrr_walk = 1 - rr_with_project_walk / rr_baseline)

# Step 5: GBD incidence (per 100,000) and DALYs per case by age and sex (CA 2023)
#   DALYs per case = DALY rate / incidence rate; 0 where incidence is 0 (no cases to avoid)
gbd_by_age_sex <- read_csv(gbd_disease_file, show_col_types = FALSE) %>%
  filter(cause %in% rr_table$cause_name, sex %in% c("Male", "Female")) %>%
  mutate(measure = word(measure, 1)) %>%     # "DALYs (Disability-Adjusted Life Years)" -> "DALYs"
  select(age, cause, sex, measure, val) %>%
  pivot_wider(names_from = c(sex, measure), values_from = val) %>%
  mutate(Male_DALYs_per_case   = if_else(Male_Incidence   > 0, Male_DALYs   / Male_Incidence,   0),
         Female_DALYs_per_case = if_else(Female_Incidence > 0, Female_DALYs / Female_Incidence, 0))

# Step 6 (7.3.4): Population fractions f_sam = N_sam / sum_s sum_a N_sam in the buffer tracts
population_fractions <- function(tracts) {
  acs_raw %>%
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

biking_pop_factors  <- population_fractions(biking_tracts)
walking_pop_factors <- population_fractions(walking_tracts)

# Steps 7-9 (7.3.4-7.3.6), for one mode:
#   C_base         = Incidence / 100,000 * P_m * f_sam * q    (q = insufficiently active share)
#   cases avoided  = C_base * RRR
#   DALYs recovered = cases avoided * DALYs per case
dalys_recovered <- function(pop_factors, project_population, rrr) {
  gbd_by_age_sex %>%
    left_join(pop_factors, by = "age") %>%
    left_join(tibble(cause = rr_table$cause_name, rrr = rrr), by = "cause") %>%
    mutate(
      Male_baseline_cases   = (Male_Incidence   / 100000) * Male_pop_factor   * project_population * proportion_insufficiently_active,
      Female_baseline_cases = (Female_Incidence / 100000) * Female_pop_factor * project_population * proportion_insufficiently_active,
      Male_cases_avoided_1yr   = Male_baseline_cases   * rrr,
      Female_cases_avoided_1yr = Female_baseline_cases * rrr,
      Male_DALYs_recovered   = Male_cases_avoided_1yr   * Male_DALYs_per_case,
      Female_DALYs_recovered = Female_cases_avoided_1yr * Female_DALYs_per_case)
}

dalys_recovered_bicycling <- dalys_recovered(biking_pop_factors,  project_bicycling_population, rr_table$rrr_bike)
dalys_recovered_walking   <- dalys_recovered(walking_pop_factors, project_walking_population,   rr_table$rrr_walk)

# Step 10 (7.3.6): Total annual DALYs recovered
DALY_b <- sum(dalys_recovered_bicycling$Male_DALYs_recovered + dalys_recovered_bicycling$Female_DALYs_recovered)
DALY_w <- sum(dalys_recovered_walking$Male_DALYs_recovered   + dalys_recovered_walking$Female_DALYs_recovered)
DALY_total <- DALY_b + DALY_w

# Step 11 (7.3.7): Value of one DALY  V_DALY = VSL / (LE_county - 40)
LE_county <- county_life_expectancy(project_county)
V_DALY    <- VSL / (LE_county - VSL_reference_age)

# Step 12 (7.3.7): HB_total = sum over y = 1..Y of DALY_total * V_DALY / (1 + r)^y
DALY_benefits_1yr <- DALY_total * V_DALY   # undiscounted annual benefit

hb_results <- tibble(Y = Y_list, HB_total = NA_real_)
for (i in seq_along(Y_list)) {
  hb_results$HB_total[i] <- pv_sum(DALY_benefits_1yr, Y_list[i], r)
}

# Summary
pa_summary <- tibble(
  mode = c("Biking", "Walking"),
  project_population = c(project_bicycling_population, project_walking_population),
  delta_weekly_mmet  = c(weekly_biking_mmet_per_capita, weekly_walking_mmet_per_capita),
  final_weekly_mmet  = c(final_biking_mmet, final_walking_mmet),
  annual_DALYs       = c(DALY_b, DALY_w))
