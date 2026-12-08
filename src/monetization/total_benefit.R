# Total project monetary benefits and benefit-cost ratio (report Section 7.6)
#
#   Total  = GHGb_CO2e + AQB_PM25 + HB_total + SB_k       (2025 USD, present value in the opening year)
#   C_2025 = C_S * PI_2025 / PI_S                         (project cost in 2025 USD)
#   BCR_k  = Total_k / C_2025
#
# PI = GDP implicit price deflator (price_index() in helpers.R); a cost estimate
# year after the last year in the table is extrapolated with the latest annual change.
# For each horizon Y and effect size k. Needs ghg_by_k, aqb_by_k and hb_by_k
# (module results with a k column), safety_results, project_cost and cost_estimate_year.

# check_inputs() from helpers.R
check_inputs(project_cost = project_cost, cost_estimate_year = cost_estimate_year)

# Project cost in 2025 USD
PI_2025     <- price_index(dollar_year)
PI_S        <- price_index(cost_estimate_year)
cost_factor <- PI_2025 / PI_S
C_2025      <- project_cost * cost_factor

total_results <- safety_results %>%
  left_join(ghg_by_k, by = c("Y", "k")) %>%
  left_join(aqb_by_k, by = c("Y", "k")) %>%
  left_join(hb_by_k,  by = c("Y", "k")) %>%
  mutate(Total_USD = GHG_b_CO2e + AQB_PM25 + HB_total + SB_k,
         Cost_2025USD = C_2025,
         BCR = Total_USD / C_2025) %>%
  select(Y, k, GHG_b_CO2e, AQB_PM25, HB_total, SB_k, Total_USD, Cost_2025USD, BCR)
