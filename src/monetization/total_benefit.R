# Total project monetary benefits (report Section 7.6)
#
#   Total = GHGb_CO2e + AQB_PM25 + HB_total + SB_k
#
# For each horizon Y and effect size k. Needs ghg_by_k, aqb_by_k and hb_by_k
# (module results with a k column) and safety_results.

total_results <- safety_results %>%
  left_join(ghg_by_k, by = c("Y", "k")) %>%
  left_join(aqb_by_k, by = c("Y", "k")) %>%
  left_join(hb_by_k,  by = c("Y", "k")) %>%
  mutate(Total_USD = GHG_b_CO2e + AQB_PM25 + HB_total + SB_k) %>%
  select(Y, k, GHG_b_CO2e, AQB_PM25, HB_total, SB_k, Total_USD)
