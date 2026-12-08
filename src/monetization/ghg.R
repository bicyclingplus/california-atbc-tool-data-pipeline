# GHG monetization (report Section 7.1)
#
#   GHGb_CO2e = sum over y = 1..Y of  E_CO2e_annual * SCC_y / (1 + r)^(y - 1)
#   y = 1 is the opening year; SCC_y is for calendar year O + y - 1
#
# E_CO2e_annual: CO2e reduced (tonnes/year), one value or one value per year.

check_inputs(E_CO2e_annual = E_CO2e_annual, project_opening_year = project_opening_year)

# Step 1: SCC by year, 2025 USD per tonne
scc_table <- read_csv(scc_file, show_col_types = FALSE)

# Step 2: GHG benefit for each analysis horizon
ghg_results <- tibble(Y = Y_list, GHG_b_CO2e = NA_real_)

for (i in seq_along(Y_list)) {
  Y <- Y_list[i]

  ghg_table <- tibble(y = 1:Y) %>%
    mutate(year   = project_opening_year + y - 1,
           E_CO2e = annual_values(E_CO2e_annual, Y)) %>%            # tonnes in year y
    left_join(scc_table, by = "year") %>%                           # SCC_y
    mutate(discount_factor = 1 / (1 + r)^(y - 1),
           annual_GHG_benefit_USD = E_CO2e * SCC_2025USD_per_tonne,
           discounted_GHG_benefit_USD = annual_GHG_benefit_USD * discount_factor)

  ghg_results$GHG_b_CO2e[i] <- sum(ghg_table$discounted_GHG_benefit_USD)
}
