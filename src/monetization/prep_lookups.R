# Build the monetization lookup tables: raw data -> data_processed/monetization/
#
# The modules read these same tables, so the check uses exactly what is handed to
# the web tool. Needs parameters.R and helpers.R.

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# ---------------------------------------------------------------------------
# GDP implicit price deflator by year (7.1, 7.6): copy of the FRED download
# ---------------------------------------------------------------------------
if (!file.copy(raw_deflator_file, deflator_file, overwrite = TRUE)) 
stop("Could not copy ", raw_deflator_file)

deflator_check <- read_deflator()
if (any(is.na(deflator_check)) || any(diff(deflator_check$year) != 1)) {
  stop("The GDP deflator file has missing values or missing years: ", raw_deflator_file)
}

# ---------------------------------------------------------------------------
# Social cost of carbon by year of emission (7.1): 2020 USD -> 2025 USD with the GDP
#    deflator, then real growth from 2020
# ---------------------------------------------------------------------------
scc_lookup <- tibble(year = SCC_years) %>%
  mutate(SCC_2025USD_per_tonne = SCC_source_value * (price_index(dollar_year) / price_index(SCC_emission_year)) *
           (1 + SCC_growth)^(year - SCC_emission_year))

write_csv(scc_lookup, scc_file)

# ---------------------------------------------------------------------------
# PM2.5 deaths per tonne by year, c_y (7.2): interpolate the ITHIM values, then
#    convert from per short ton to per metric tonne
# ---------------------------------------------------------------------------
pm25_lookup <- tibble(year = 2020:2050) %>%
  mutate(pm25_mortality_per_ton = approx(x = ithim_pm25_anchors$year,
                                         y = ithim_pm25_anchors$pm25_mortality_per_ton,
                                         xout = year)$y,                        # per short ton
         pm25_mortality_per_tonne = pm25_mortality_per_ton / short_ton_per_tonne)   # per metric tonne

write_csv(pm25_lookup, pm25_file)

# ---------------------------------------------------------------------------
# Relative risk per mMET-hour/week (7.3.3), ITHIM USA: same as the raw table
# ---------------------------------------------------------------------------
write_csv(read_csv(raw_rr_file, show_col_types = FALSE), rr_file)

# ---------------------------------------------------------------------------
# Tract population by age and sex (7.3.4) with county life expectancy (7.3.7)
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
# GBD disease burden by age and sex (7.3.4, 7.3.6): CA 2023 rates per 100,000
# ---------------------------------------------------------------------------
# Copy of the IHME download: one number (val) per measure, sex, age and cause.
# physical_activity.R calculates DALYs per case from these rows.
# Hypertensive heart disease has no incidence rows (no CA incidence in GBD).
if (!file.copy(raw_gbd_disease_file, gbd_disease_file, overwrite = TRUE)) stop("Could not copy ", raw_gbd_disease_file)

# ---------------------------------------------------------------------------
# Road injury burden by age and sex (7.5): CA 2023 rates per 100,000
# ---------------------------------------------------------------------------
# Copy of the IHME download: DALYs, YLDs and Incidence for pedestrian and cyclist road
# injuries, by sex and age, plus "All ages" rows. safety.R calculates YLDs per case,
# d_sam, from these rows and weights them by the buffer population (f_sam).
if (!file.copy(raw_gbd_injury_file, gbd_safety_file, overwrite = TRUE)) stop("Could not copy ", raw_gbd_injury_file)
