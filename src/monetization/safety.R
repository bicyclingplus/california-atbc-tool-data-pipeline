# Safety monetization (report Section 7.5)
#
#   SB_k  = sum over y = 1..Y, modes m, outcomes o of  (OC_mok * VO_mo) / (1 + r)^y
#           OC > 0 = outcomes avoided
#
#   VO_mo = VSL                                    if o = death
#         = V_DALY * sum_a sum_s w_sam * d_sam      if o = injury
#
#   w_sam = share of SWITRS 2019-2023 non-fatal injury victims (measure "w_sam")
#   d_sam = GBD 2023 YLD per incident road injury (YLDs / Incidence)
#
# YLD is used, not DALYs, because deaths are already valued at VSL.

check_inputs(project_county = project_county, safety_outcomes = safety_outcomes$OC)

# Step 1: V_DALY (same as Section 7.3.7)
LE_county <- county_life_expectancy(project_county)
V_DALY    <- VSL / (LE_county - VSL_reference_age)

# Step 2: Value per avoided injury = V_DALY * sum_a sum_s w_sam * d_sam
injury_value <- read_csv(gbd_safety_file, show_col_types = FALSE) %>%
  mutate(measure = word(measure, 1),         # "YLDs (Years Lived with Disability)" -> "YLDs"
         mode    = if_else(cause == "Cyclist road injuries", "Biking", "Walking")) %>%
  select(mode, age, sex, measure, val) %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  mutate(d_sam = YLDs / Incidence) %>%
  group_by(mode) %>%
  summarise(YLD_per_injury = sum(w_sam * d_sam), .groups = "drop") %>%
  mutate(VO_injury = V_DALY * YLD_per_injury)

value_per_outcome <- bind_rows(
  tibble(mode = c("Biking", "Walking"), outcome = "death", VO = VSL),
  injury_value %>% transmute(mode, outcome = "injury", VO = VO_injury))

# Step 3: SB_k = sum over y, m, o of (OC_mok * VO_mo) / (1 + r)^y
annual_safety <- safety_outcomes %>%
  left_join(value_per_outcome, by = c("mode", "outcome")) %>%
  mutate(annual_benefit_USD = OC * VO)

safety_results <- expand_grid(Y = Y_list, k = k_list) %>%
  mutate(SB_k = NA_real_)

for (i in seq_len(nrow(safety_results))) {
  annual_k <- sum(annual_safety$annual_benefit_USD[annual_safety$k == safety_results$k[i]])
  safety_results$SB_k[i] <- pv_sum(annual_k, safety_results$Y[i], r)
}
