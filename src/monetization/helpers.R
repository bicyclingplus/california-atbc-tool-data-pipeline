# Monetization: helper functions (report Sections 7.1-7.6)
#
# Sourced by src/run_monetization.R after parameters.R. Some helpers read file paths
# set in parameters.R (acs_file, deflator_file) when they run.

# Present value in the opening year: sum over y = 1..Y of annual_y / (1 + r)^(y - 1)
# Year 1 is the opening year and is not discounted.
# 'annual' is one number (same value every year) or a vector of length Y.
pv_sum <- function(annual, Y, r) {
  y <- 1:Y
  sum(annual / (1 + r)^(y - 1))
}

# GDP deflator by year from a FRED download (columns observation_date, A191RD3A086NBEA)
read_deflator <- function(file = deflator_file) {
  read_csv(file, show_col_types = FALSE, col_types = cols(.default = col_character())) %>%
    transmute(year         = as.integer(str_sub(observation_date, 1, 4)),
              gdp_deflator = suppressWarnings(as.numeric(A191RD3A086NBEA)))
}

# Price index PI for a year (7.1, 7.6), from the deflator lookup. A year after the last
# year T in the table is extrapolated with the latest annual change:
#   PI_S = PI_T * (PI_T / PI_(T-1))^(S - T)
price_index <- function(year) {
  deflator   <- read_deflator()
  first_year <- min(deflator$year)
  T_last     <- max(deflator$year)
  if (year < first_year) stop("The price index table starts in ", first_year, "; no value for ", year)
  if (year <= T_last) return(deflator$gdp_deflator[deflator$year == year])
  PI_T  <- deflator$gdp_deflator[deflator$year == T_last]
  PI_T1 <- deflator$gdp_deflator[deflator$year == T_last - 1]
  PI_T * (PI_T / PI_T1)^(year - T_last)
}

# Expand an annual input to one value per year, y = 1..Y.
annual_values <- function(x, Y) {
  if (length(x) == 1) return(rep(x, Y))
  if (length(x) < Y) stop("An annual input has ", length(x), " values but the horizon is ", Y, " years")
  x[1:Y]
}

# Value of one DALY (7.4): VSL spread over the remaining life years, discounted at r
#   V_DALY = VSL / [(1 - (1 + r)^-(LE - ref_age)) / r]
# The bracket is the present value of $1 a year for LE - ref_age years. Used for
# physical activity (7.4) and avoided injuries (7.5).
value_per_daly <- function(VSL, LE, ref_age, r) {
  n <- LE - ref_age
  if (n <= 0) stop("Life expectancy (", LE, ") must be above the VSL reference age (", ref_age, ")")
  VSL / ((1 - (1 + r)^(-n)) / r)
}

# County life expectancy at birth (County Health Rankings 2025)
county_life_expectancy <- function(county) {
  LE <- read_csv(acs_file, show_col_types = FALSE) %>%
    filter(County == county) %>%
    pull(`Life Expectancy`) %>%
    mean()
  if (is.na(LE)) stop("No life expectancy found for county: ", county)
  LE
}

# Population fractions f_sam = N_sam / sum_s sum_a N_sam over the tracts in one mode's
# buffer (ACS 2023). Used for physical activity (7.3.4) and safety (7.5).
# One row per age group with Male_pop_factor and Female_pop_factor, which sum to 1 over
# both sexes and all ages.
population_fractions <- function(tracts) {
  acs <- read_csv(acs_file, show_col_types = FALSE, col_types = cols(GEO_ID = col_character()))
  missing_tracts <- setdiff(tracts, acs$GEO_ID)
  if (length(missing_tracts) > 0) {
    stop("Tracts not in the ACS table (use 10 digits, no leading zero): ", paste(missing_tracts, collapse = ", "))
  }
  acs %>%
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

# Stop if missing project inputs
check_inputs <- function(...) {
  vals <- list(...)
  missing <- names(vals)[sapply(vals, function(x) any(is.na(x)))]
  if (length(missing) > 0) {
    stop("Fill in these inputs in project_inputs.R: ", paste(missing, collapse = ", "))
  }
}
