# PM2.5 air quality monetization (report Section 7.2)
#
#   AQB_PM25 = sum over y = 1..Y of  E_PM25_annual * c_y * VSL / (1 + r)^(y - 1)
#   y = 1 is the opening year; c_y is for calendar year O + y - 1
#
# E_PM25_annual: PM2.5 reduced (tonnes/year), one value or one value per year.
# c_y: deaths per metric tonne of on-road PM2.5 in year y.

check_inputs(E_PM25_annual = E_PM25_annual, project_opening_year = project_opening_year)

# Step 1: c_y by year (2020-2050)
pm25_full_table <- read_csv(pm25_file, show_col_types = FALSE) %>%
  select(year, c_y = pm25_mortality_per_tonne)

# Step 2: PM2.5 benefit for each analysis horizon
aqb_results <- tibble(Y = Y_list, AQB_PM25 = NA_real_)

for (i in seq_along(Y_list)) {
  Y <- Y_list[i]

  pm25_table <- tibble(y = 1:Y) %>%
    mutate(year        = project_opening_year + y - 1,
           E_PM25      = annual_values(E_PM25_annual, Y),           # tonnes in year y
           lookup_year = pmin(pmax(year, 2020), 2050)) %>%          # hold 2020 / 2050 values outside the table
    left_join(pm25_full_table, by = c("lookup_year" = "year")) %>%
    mutate(deaths_avoided  = E_PM25 * c_y,
           annual_AQB_USD  = deaths_avoided * VSL,
           discount_factor = 1 / (1 + r)^(y - 1),
           discounted_AQB_USD = annual_AQB_USD * discount_factor)

  aqb_results$AQB_PM25[i] <- sum(pm25_table$discounted_AQB_USD)
}
