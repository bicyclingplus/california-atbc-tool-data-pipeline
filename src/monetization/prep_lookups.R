# Build the monetization lookup tables: raw data -> data_processed/monetization/
#
# The modules read these same tables, so the check uses exactly what is handed to
# the web tool. Needs parameters.R.

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---------------------------------------------------------------------------
# 1. Social cost of carbon by year of emission (7.1): 2020 USD -> 2025 USD with the GDP
#    deflator, then real growth from 2020
# ---------------------------------------------------------------------------
scc_lookup <- tibble(year = SCC_years) %>%
  mutate(SCC_2025USD_per_tonne = SCC_source_value * (deflator_2025 / deflator_2020) *
           (1 + SCC_growth)^(year - SCC_emission_year))

write_csv(scc_lookup, scc_file)

# ---------------------------------------------------------------------------
# 2. PM2.5 deaths per tonne by year, c_y (7.2): interpolate the ITHIM values, then
#    convert from per short ton to per metric tonne
# ---------------------------------------------------------------------------
pm25_lookup <- tibble(year = 2020:2050) %>%
  mutate(deaths_per_short_ton = approx(x = ithim_pm25_anchors$year,
                                       y = ithim_pm25_anchors$deaths_per_short_ton,
                                       xout = year)$y,
         deaths_per_tonne = deaths_per_short_ton / short_ton_per_tonne)

write_csv(pm25_lookup, pm25_file)

# ---------------------------------------------------------------------------
# 3. Relative risk per mMET-hour/week (7.3.3), ITHIM USA: same as the raw table
# ---------------------------------------------------------------------------
write_csv(read_csv(raw_rr_file, show_col_types = FALSE), rr_file)

# ---------------------------------------------------------------------------
# 4. Tract population by age and sex (7.3.4) with county life expectancy (7.3.7)
# ---------------------------------------------------------------------------
# ACS table B01001 male lines -> GBD age groups (labels in Column-Metadata.csv).
# The female line for the same ages is the male line + 24.
acs_age_groups <- tribble(
  ~line, ~age,
  3,     "<5 years",
  4,     "5-9 years",
  5,     "10-14 years",
  6,     "15-19 years",   # 15-17
  7,     "15-19 years",   # 18-19
  8,     "20-24 years",   # 20
  9,     "20-24 years",   # 21
  10,    "20-24 years",   # 22-24
  11,    "25-29 years",
  12,    "30-34 years",
  13,    "35-39 years",
  14,    "40-44 years",
  15,    "45-49 years",
  16,    "50-54 years",
  17,    "55-59 years",
  18,    "60-64 years",   # 60-61
  19,    "60-64 years",   # 62-64
  20,    "65-69 years",   # 65-66
  21,    "65-69 years",   # 67-69
  22,    "70-74 years",
  23,    "75-79 years",
  24,    "80-84 years",
  25,    "85+ years")

acs_lines <- bind_rows(
  acs_age_groups %>% mutate(sex = "Male"),
  acs_age_groups %>% mutate(sex = "Female", line = line + 24)) %>%
  transmute(variable = sprintf("B01001_%03dE", as.integer(line)),
            sex_age  = paste(sex, age))

acs_population <- read_csv(raw_acs_file, show_col_types = FALSE) %>%
  separate(NAME, into = c("Census_Tract", "County", "State"), sep = ";") %>%
  mutate(GEO_ID       = str_remove(GEO_ID, "^1400000US0"),   # 10 digits, no leading zero
         Census_Tract = str_trim(Census_Tract),
         County       = str_trim(str_remove(County, " County$")),
         State        = str_trim(State)) %>%
  select(GEO_ID, Census_Tract, County, State, all_of(acs_lines$variable)) %>%
  pivot_longer(all_of(acs_lines$variable), names_to = "variable", values_to = "population") %>%
  left_join(acs_lines, by = "variable") %>%
  group_by(GEO_ID, Census_Tract, County, State, sex_age) %>%
  summarise(population = sum(population), .groups = "drop") %>%
  pivot_wider(names_from = sex_age, values_from = population)

life_expectancy <- readxl::read_excel(raw_life_exp_file) %>%
  transmute(County = str_trim(str_remove(County, " County$")), `Life Expectancy`)

acs_lookup <- read_csv(raw_tract_file, show_col_types = FALSE) %>%
  mutate(GEO_ID = as.character(GEOID)) %>%
  left_join(acs_population, by = "GEO_ID") %>%
  left_join(life_expectancy, by = "County")

if (any(is.na(acs_lookup))) stop("Some tracts have no ACS population or county life expectancy")

write_csv(acs_lookup, acs_file)

# ---------------------------------------------------------------------------
# 5. GBD disease burden by age and sex (7.3.4, 7.3.6): CA 2023 rates per 100,000
# ---------------------------------------------------------------------------
# DALYs per case = DALY rate / incidence rate; 0 where incidence is 0 (no cases to
# avoid). Hypertensive heart disease has no CA incidence in GBD, so its incidence and
# DALYs per case are missing; physical_activity.R excludes it.
gbd_wide <- function(gbd, values) {
  gbd %>%
    mutate(measure = str_remove(measure, " \\(.*\\)$")) %>%     # "DALYs (Disability-...)" -> "DALYs"
    pivot_wider(id_cols = c(location, age, cause, metric, year),
                names_from = c(sex, measure), values_from = all_of(values),
                names_glue = if (length(values) > 1) "{sex}_{measure}_{.value}" else "{sex}_{measure}")
}

gbd_pa_lookup <- read_csv(raw_gbd_pa_file, show_col_types = FALSE) %>%
  gbd_wide(c("val", "upper", "lower")) %>%
  mutate(Male_DALYs_per_case   = if_else(Male_Incidence_val   > 0, Male_DALYs_val   / Male_Incidence_val,   0),
         Female_DALYs_per_case = if_else(Female_Incidence_val > 0, Female_DALYs_val / Female_Incidence_val, 0)) %>%
  select(location, age, cause, metric, year,
         paste0(c("Male", "Female", "Both"), "_DALYs_val"),   paste0(c("Male", "Female", "Both"), "_Incidence_val"),
         paste0(c("Male", "Female", "Both"), "_DALYs_upper"), paste0(c("Male", "Female", "Both"), "_Incidence_upper"),
         paste0(c("Male", "Female", "Both"), "_DALYs_lower"), paste0(c("Male", "Female", "Both"), "_Incidence_lower"),
         Male_DALYs_per_case, Female_DALYs_per_case)

write_csv(gbd_pa_lookup, gbd_pa_file)

# ---------------------------------------------------------------------------
# 6. Road injury burden and SWITRS injury shares by age and sex (7.5)
# ---------------------------------------------------------------------------
# w_sam = n_sam / sum_s sum_a n_sam: share of non-fatal injury victims, SWITRS
# 2019-2023. Sums to 1 over both sexes and all ages within a mode.
# Same rules as summarize_injury_age_sex() in src/functions/export.R (keep the two
# in step):
#   VICTIM_ROLE 3 = pedestrian, 4 = bicyclist
#   VICTIM_DEGREE_OF_INJURY 2-7 = non-fatal (2-4 legacy SWITRS codes, 5-7 CCRS codes);
#   1 = killed is excluded because deaths are valued at VSL
#   unknown sex or age dropped
victim_counts <- read_csv(raw_switrs_file, show_col_types = FALSE,
                          col_select = c(VICTIM_ROLE, VICTIM_SEX, VICTIM_AGE, VICTIM_DEGREE_OF_INJURY),
                          col_types = cols(.default = col_character())) %>%
  mutate(role   = suppressWarnings(as.integer(VICTIM_ROLE)),
         degree = suppressWarnings(as.integer(VICTIM_DEGREE_OF_INJURY)),
         age_n  = suppressWarnings(as.numeric(VICTIM_AGE))) %>%
  filter(role %in% c(3, 4),
         degree %in% 2:7,
         VICTIM_SEX %in% c("M", "F"),
         !is.na(age_n), age_n >= 0, age_n < 998) %>%
  mutate(cause = if_else(role == 4, "Cyclist road injuries", "Pedestrian road injuries"),
         sex   = if_else(VICTIM_SEX == "M", "Male", "Female"),
         age   = as.character(cut(age_n, age_breaks, labels = age_labels, right = FALSE))) %>%
  count(cause, sex, age, name = "n_sam")

injury_weights <- expand_grid(cause = c("Pedestrian road injuries", "Cyclist road injuries"),
                              sex   = c("Male", "Female"),
                              age   = age_labels) %>%
  left_join(victim_counts, by = c("cause", "sex", "age")) %>%
  mutate(n_sam = replace_na(n_sam, 0)) %>%
  group_by(cause) %>%
  mutate(w_sam = n_sam / sum(n_sam)) %>%
  ungroup() %>%
  select(cause, age, sex, w_sam) %>%
  pivot_wider(names_from = sex, values_from = w_sam, names_glue = "{sex}_w_sam")

# GBD rates per 100,000 (CA 2023). YLDs_per_case = YLD rate / incidence rate = d_sam.
gbd_safety_lookup <- read_csv(raw_gbd_injury_file, show_col_types = FALSE) %>%
  filter(age != "All ages", sex %in% c("Male", "Female")) %>%
  gbd_wide("val") %>%
  mutate(Male_DALYs_per_case   = Male_DALYs   / Male_Incidence,
         Female_DALYs_per_case = Female_DALYs / Female_Incidence,
         Male_YLDs_per_case    = Male_YLDs    / Male_Incidence,
         Female_YLDs_per_case  = Female_YLDs  / Female_Incidence) %>%
  left_join(injury_weights, by = c("cause", "age")) %>%
  select(location, age, cause, metric, year,
         Male_DALYs, Female_DALYs, Male_Incidence, Female_Incidence,
         Male_DALYs_per_case, Female_DALYs_per_case,
         Male_YLDs, Female_YLDs, Male_YLDs_per_case, Female_YLDs_per_case,
         Male_w_sam, Female_w_sam)

if (any(is.na(gbd_safety_lookup))) stop("The safety table has missing values")

write_csv(gbd_safety_lookup, gbd_safety_file)
