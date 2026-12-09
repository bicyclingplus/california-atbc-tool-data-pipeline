# Safety monetization (report Section 7.5)
#
#   SB_k  = sum over y = 1..Y, modes m, outcomes o of  (OC_mok * VO_mo) / (1 + r)^(y - 1)
#           OC > 0 = outcomes avoided
#
#   VO_mo = VSL                                    if o = death
#         = V_DALY * sum_a sum_s f_sam * d_sam      if o = injury
#
#   f_sam = population share by sex and age in mode m's buffer tracts (ACS 2023),
#           the same fractions as physical activity (7.3.4)
#   d_sam = GBD 2023 YLD per incident road injury (YLDs / Incidence)
#
# YLD is used, not DALYs, because deaths are already valued at VSL.

check_inputs(project_county = project_county, biking_tracts = biking_tracts,
             walking_tracts = walking_tracts, safety_outcomes = safety_outcomes$OC)

# Step 1: V_DALY = VSL / [(1 - (1 + r)^-(LE_county - 40)) / r] (same as Section 7.4)
LE_county <- county_life_expectancy(project_county)
V_DALY    <- value_per_daly(VSL, LE_county, VSL_reference_age, r)

# Step 2: f_sam for each mode's buffer (bike injuries: biking tracts; pedestrian
# injuries: walking tracts)
f_sam <- bind_rows(
  population_fractions(biking_tracts)  %>% mutate(mode = "Biking"),
  population_fractions(walking_tracts) %>% mutate(mode = "Walking")) %>%
  pivot_longer(c(Male_pop_factor, Female_pop_factor), names_to = "sex", values_to = "f_sam") %>%
  mutate(sex = str_remove(sex, "_pop_factor"))

# Step 3: d_sam = YLDs / Incidence by mode, sex and age (GBD, CA 2023)
injury_strata <- read_csv(gbd_safety_file, show_col_types = FALSE) %>%
  filter(age != "All ages") %>%
  mutate(measure = word(measure, 1),         # "YLDs (Years Lived with Disability)" -> "YLDs"
         mode    = if_else(cause == "Cyclist road injuries", "Biking", "Walking")) %>%
  select(mode, age, sex, measure, val) %>%
  pivot_wider(names_from = measure, values_from = val) %>%
  mutate(d_sam = YLDs / Incidence) %>%
  left_join(f_sam, by = c("mode", "age", "sex"))

if (any(is.na(injury_strata$f_sam)) || any(is.na(injury_strata$d_sam))) {
  stop("Safety: the GBD and ACS age or sex groups don't match")
}

# Step 4: Value per avoided injury = V_DALY * sum_a sum_s f_sam * d_sam
injury_value <- injury_strata %>%
  group_by(mode) %>%
  summarise(YLD_per_injury = sum(f_sam * d_sam), .groups = "drop") %>%
  mutate(VO_injury = V_DALY * YLD_per_injury)

value_per_outcome <- bind_rows(
  tibble(mode = c("Biking", "Walking"), outcome = "death", VO = VSL),
  injury_value %>% transmute(mode, outcome = "injury", VO = VO_injury))

# Step 5: SB_k = sum over y, m, o of (OC_mok * VO_mo) / (1 + r)^(y - 1)
annual_safety <- safety_outcomes %>%
  left_join(value_per_outcome, by = c("mode", "outcome")) %>%
  mutate(annual_benefit_USD = OC * VO)

safety_results <- expand_grid(Y = Y_list, k = k_list) %>%
  mutate(SB_k = NA_real_)

for (i in seq_len(nrow(safety_results))) {
  annual_k <- sum(annual_safety$annual_benefit_USD[annual_safety$k == safety_results$k[i]])
  safety_results$SB_k[i] <- pv_sum(annual_k, safety_results$Y[i], r)
}
