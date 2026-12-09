# Monetization: project inputs, by effect size (low / average / high)
#
# Replace these values with a web tool run to check the tool. Change project_name
# too: it is written to the result files.
#
# The values below are a TEST CASE, not a real project: the hand-built Shasta County
# project carried through report Sections 4.6.1-6.4 (end-to-end test case, 2026-12-01).
# Emissions are from the drafted CARB method (Section 6.2).

project_name       <- "Shasta test case"
project_county     <- "Shasta"          # county name as in the ACS lookup table, without "County"
project_opening_year <- 2026          # expected opening year O: year y = 1 is calendar year O

# Project cost (7.6), in dollars of the cost estimate year S. Shasta test case: $2.5M in 2025 USD.
project_cost       <- 2500000
cost_estimate_year <- 2025

# Census tracts that intersect each mode's buffer (Sections 7.3.4 and 7.5).
# 10 digits, no leading zero.
biking_tracts  <- c("6089010300", "6089011300", "6089010803", "6089010900")   # 1.0-mile buffer
walking_tracts <- c("6089011300")                                             # 0.25-mile buffer

# Physical activity (Sections 7.3.1 / 7.3.2), project-induced, route shift excluded:
# daily miles and annual mMET-hours
activity_inputs <- tribble(
  ~k,        ~daily_bmt,    ~daily_wmt,    ~annual_mmet_bike, ~annual_mmet_walk,
  "low",     30.24619152,        3.9875,   5299.132754,       1212.864583,
  "average", 144.2510673,   7.929166667,   25272.78698,       2411.788194,
  "high",    304.7885453,        11.825,   53398.95314,       3596.770833)

# Outcomes avoided per year (OC_mok, Section 6.4). Reductions are POSITIVE; a negative
# value is an increase.
safety_outcomes <- tribble(
  ~mode,      ~outcome,  ~low,              ~average,          ~high,
  "Biking",   "death",   -4.165289142e-06,  0.0001343276592,   0.0003952039026,
  "Biking",   "injury",  0.02061346149,     0.01485010175,     0.009752962076,
  "Walking",  "death",   0.001138003597,    0.00549492887,     0.00982402593,
  "Walking",  "injury",  0.03512342217,     0.04077006138,     0.04645986885)
safety_outcomes <- safety_outcomes %>%
  pivot_longer(c(low, average, high), names_to = "k", values_to = "OC")

# Emission reductions (Sections 6.2 / 7.1 / 7.2), metric tonnes per year.
# One value (same every year) or one value per year y = 1..20.
E_CO2e_by_k <- list(
  low     = c(1.597099633, 1.563092828,  1.53099143, 1.500184963, 1.470626922,
              1.442265839, 1.414996792, 1.388810938, 1.363318875, 1.338562695,
               1.31466704, 1.291370537, 1.268856456, 1.246736772, 1.225121761,
              1.203996633,   1.1830679, 1.162365847, 1.141745312, 1.121126192),
  average = c(6.742880554,   6.5993054, 6.463774788, 6.333711315, 6.208918638,
               6.08917946, 5.974050809, 5.863495349, 5.755869039, 5.651349595,
              5.550463249, 5.452106495, 5.357053088,  5.26366481, 5.172407234,
              5.083217925, 4.994857786, 4.907454679, 4.820395736, 4.733342769),
  high    = c(13.85854532, 13.56345738, 13.28490326, 13.01758568, 12.76110108,
              12.51500288, 12.27838062, 12.05115757, 11.82995477, 11.61513746,
               11.4077872, 11.20563598, 11.01027409,  10.8183345, 10.63077412,
              10.44746462, 10.26585929, 10.08622095, 9.907289957, 9.728371246))

E_PM25_by_k <- list(
  low     = c(0.0001045360043, 0.0001040621081, 0.0001035410339, 0.0001030079172, 0.0001024793419,
              0.000101973393, 0.0001014790745, 0.0001010118524, 0.0001005517998, 0.0001001157534,
              9.971640568e-05, 9.933674101e-05, 9.898388791e-05, 9.864793938e-05, 9.834033746e-05,
              9.806713783e-05, 9.781177364e-05, 9.757303308e-05, 9.734551393e-05, 9.712802955e-05),
  average = c(0.0004413461601, 0.0004393453925, 0.0004371454414, 0.0004348946473, 0.0004326630271,
              0.0004305269344, 0.0004284399446, 0.0004264673546, 0.0004245250335, 0.000422684066,
              0.0004209980385, 0.0004193951119, 0.0004179053825, 0.0004164870233, 0.0004151883423,
              0.0004140349062, 0.0004129567704, 0.0004119488188, 0.0004109882435, 0.0004100700345),
  high    = c(0.0009070924088, 0.0009029802599, 0.000898458732, 0.0008938327072, 0.0008892460905,
              0.0008848558099, 0.0008805664498, 0.0008765122139, 0.0008725201894, 0.0008687364753,
              0.0008652712073, 0.0008619767353, 0.0008589149159, 0.0008559997828, 0.0008533306223,
              0.0008509599817, 0.0008487441048, 0.0008466724764, 0.0008446982198, 0.0008428110381))
