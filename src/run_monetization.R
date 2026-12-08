# ============================================================================
# run_monetization.R  --  monetized benefits check (report Sections 7.1-7.6)
# ----------------------------------------------------------------------------
# Not part of the targets pipeline. Run after src/config.R (working dir = Box
# project root). Set the project in src/monetization/project_inputs.R first.
#
# 1. Builds the lookup tables the web tool uses from data_raw/.
# 2. Computes GHG, air quality, physical activity and safety benefits for one
#    project from those same tables, for comparison with the web tool.
#
# Output (data_processed/monetization/):
#   lookup tables  see prep_lookups.R
#   monetized_benefits.csv          benefits, cost in 2025 USD and B/C ratio by horizon (Y)
#                                   and effect size (k)
#   monetization_intermediates.csv  intermediate values by report section
# ============================================================================
library(tidyverse)
library(readxl)

monetization_dir <- paste0(project_src,"/monetization")

source(file.path(monetization_dir, "parameters.R"))
source(file.path(monetization_dir, "helpers.R"))
source(file.path(monetization_dir, "project_inputs.R"))

# ---------------------------------------------------------------------------
# 1. Lookup tables
# ---------------------------------------------------------------------------
source(file.path(monetization_dir, "prep_lookups.R"))

# ---------------------------------------------------------------------------
# 2. GHG, air quality and physical activity, for each effect size
# ---------------------------------------------------------------------------
ghg_by_k <- tibble()
aqb_by_k <- tibble()
hb_by_k  <- tibble()
pa_by_k  <- tibble()
rrr_by_k <- tibble()

for (kk in k_list) {
  E_CO2e_annual <- E_CO2e_by_k[[kk]]
  E_PM25_annual <- E_PM25_by_k[[kk]]

  activity_k <- activity_inputs %>% filter(k == kk)
  daily_bmt           <- activity_k$daily_bmt
  daily_wmt           <- activity_k$daily_wmt
  bicycling_1yrs_mmet <- activity_k$annual_mmet_bike
  walking_1yrs_mmet   <- activity_k$annual_mmet_walk

  source(file.path(monetization_dir, "ghg.R"))
  source(file.path(monetization_dir, "air_quality.R"))
  source(file.path(monetization_dir, "physical_activity.R"))

  ghg_by_k <- bind_rows(ghg_by_k, ghg_results %>% mutate(k = kk))
  aqb_by_k <- bind_rows(aqb_by_k, aqb_results %>% mutate(k = kk))
  hb_by_k  <- bind_rows(hb_by_k,  hb_results  %>% mutate(k = kk))
  pa_by_k  <- bind_rows(pa_by_k,  pa_summary  %>% mutate(k = kk))
  rrr_by_k <- bind_rows(rrr_by_k, rr_table    %>% mutate(k = kk))
}

# ---------------------------------------------------------------------------
# 3. Safety (all effect sizes at once) and total
# ---------------------------------------------------------------------------
source(file.path(monetization_dir, "safety.R"))
source(file.path(monetization_dir, "total_benefit.R"))

# ---------------------------------------------------------------------------
# 4. Write results
# ---------------------------------------------------------------------------
benefits <- total_results %>% mutate(project = project_name, .before = 1)
write_csv(benefits, benefits_file)

# Intermediates in one long table: section, item, mode, k, value, units
opening_lookup_year <- min(max(project_opening_year, 2020), 2050)

intermediates <- bind_rows(
  tibble(section = "7.1", item = "SCC in opening year", units = "2025 USD/tonne",
         value = scc_lookup$SCC_2025USD_per_tonne[scc_lookup$year == project_opening_year]),
  tibble(section = "7.2", item = "PM2.5 c_y in opening year", units = "deaths/tonne",
         value = pm25_lookup$pm25_mortality_per_tonne[pm25_lookup$year == opening_lookup_year]),
  tibble(section = "7.3.7", item = "County life expectancy", units = "years",   value = LE_county),
  tibble(section = "7.3.7", item = "V_DALY",                 units = "USD/DALY", value = V_DALY),

  pa_by_k %>%
    pivot_longer(-c(mode, k), names_to = "item") %>%
    mutate(section = recode(item, project_population = "7.3.1", delta_weekly_mmet = "7.3.2",
                            final_weekly_mmet = "7.3.3", annual_DALYs = "7.3.6"),
           units   = recode(item, project_population = "people", delta_weekly_mmet = "mMET-hours/week",
                            final_weekly_mmet = "mMET-hours/week", annual_DALYs = "DALYs/year"),
           item    = recode(item, project_population = "Project population P_m",
                            delta_weekly_mmet = "Project weekly mMET-hours per person",
                            final_weekly_mmet = "Total weekly mMET-hours per person (capped)",
                            annual_DALYs = "DALYs recovered")),

  rrr_by_k %>%
    select(cause_name, k, Biking = rrr_bike, Walking = rrr_walk) %>%
    pivot_longer(c(Biking, Walking), names_to = "mode") %>%
    transmute(section = "7.3.3", item = paste("Relative risk reduction:", cause_name),
              mode, k, value, units = "fraction"),

  injury_value %>%
    pivot_longer(-mode, names_to = "item") %>%
    mutate(section = "7.5",
           units = recode(item, YLD_per_injury = "YLD/injury", VO_injury = "USD/injury"),
           item  = recode(item, YLD_per_injury = "YLD per injury", VO_injury = "Value per injury avoided")),

  annual_safety %>%
    transmute(section = "7.5", item = paste("Annual safety benefit:", outcome), mode, k,
              value = annual_benefit_USD, units = "USD/year, undiscounted"),

  tibble(section = "7.6",
         item  = c("Project cost as entered", "Cost estimate year S", "Price index PI_S",
                   "Price index PI_2025", "Cost factor PI_2025 / PI_S", "Project cost C_2025"),
         units = c(paste(cost_estimate_year, "USD"), "year", "index (2017 = 100)",
                   "index (2017 = 100)", "ratio", "2025 USD"),
         value = c(project_cost, cost_estimate_year, PI_S, PI_2025, cost_factor, C_2025))) %>%
  mutate(project = project_name) %>%
  select(project, section, item, mode, k, value, units) %>%
  arrange(section)

write_csv(intermediates, intermediates_file, na = "")

cat("\nProject:", project_name, "(", project_county, "County, opening year", project_opening_year,
    "; cost", format(project_cost, big.mark = ",", scientific = FALSE), "in", cost_estimate_year, "USD )\n")
print(benefits %>% select(-project), width = Inf)
cat("\nWrote lookup tables and results to", out_dir, "\n")
