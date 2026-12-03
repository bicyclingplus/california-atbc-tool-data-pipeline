# Baseline physical activity of California adults, BRFSS 2023 (report Section 7.3)
#
# Documents where two constants in parameters.R come from:
#   proportion_sufficiently_active = 0.163   share above 8.75 mMET-hours/week
#   baseline_weekly_mmet           = 2.43    median mMET-hours/week
#
# Standalone: not part of run_monetization.R. Run after src/config.R (working dir =
# Box project root). Reads a 1.2 GB file from inside the zip, so it takes a few minutes.
# Statistics are unweighted (the BRFSS survey weight _LLCPWT is not applied).

library(tidyverse)
library(haven)

brfss_file <- "data_raw/brfss_2023/LLCP2023XPT.zip"

pa_ca <- read_xpt(brfss_file,
                  col_select = c(`_STATE`, SEXVAR, METVL12_, METVL22_, PA3MIN_, PAMIN13_, PAMIN23_)) %>%
  filter(`_STATE` == 6)

# Correction factors for self-reported minutes (Tucker et al., 2011, NHANES 2005-06):
# accelerometer minutes / self-reported minutes
CF_MODERATE <- 45.1 / 324.5   # moderate (< 6 METs)
CF_VIGOROUS <- 18.6 / 73.6    # vigorous (>= 6 METs)

TRUNCATION_HOURS <- 21        # cap on corrected hours per week, both activities combined
ACTIVE_THRESHOLD <- 8.75      # mMET-hours/week = 2.5 hours x 3.5 mMETs (brisk walking, WHO minimum)

pa_met <- pa_ca %>%
  filter(!is.na(PA3MIN_)) %>%
  mutate(
    # MET values have 1 implied decimal place
    MET1 = ifelse(!is.na(METVL12_) & METVL12_ > 0, METVL12_ / 10, 0),
    MET2 = ifelse(!is.na(METVL22_) & METVL22_ > 0, METVL22_ / 10, 0),

    # Marginal METs (above resting)
    MARGINAL_MET1 = ifelse(MET1 > 1, MET1 - 1, 0),
    MARGINAL_MET2 = ifelse(MET2 > 1, MET2 - 1, 0),

    # Step 1: hours per week, corrected for self-report bias by intensity
    HOURS1 = ifelse(!is.na(PAMIN13_), PAMIN13_ / 60, 0) * ifelse(MET1 >= 6, CF_VIGOROUS, CF_MODERATE),
    HOURS2 = ifelse(!is.na(PAMIN23_), PAMIN23_ / 60, 0) * ifelse(MET2 >= 6, CF_VIGOROUS, CF_MODERATE),

    # Step 2: cap combined hours, scaling both activities proportionally
    TOTAL_HOURS  = HOURS1 + HOURS2,
    SCALE_FACTOR = ifelse(TOTAL_HOURS > 0, pmin(TOTAL_HOURS, TRUNCATION_HOURS) / TOTAL_HOURS, 1),

    # Step 3: marginal MET-hours per week
    TOTAL_MARGINAL_MET_HOURS = SCALE_FACTOR * (HOURS1 * MARGINAL_MET1 + HOURS2 * MARGINAL_MET2))

brfss_summary <- pa_met %>%
  filter(!is.na(SEXVAR)) %>%
  summarise(
    n                       = n(),
    pct_sufficiently_active = mean(TOTAL_MARGINAL_MET_HOURS > ACTIVE_THRESHOLD),
    mean   = mean(TOTAL_MARGINAL_MET_HOURS),
    median = median(TOTAL_MARGINAL_MET_HOURS),
    sd     = sd(TOTAL_MARGINAL_MET_HOURS))

print(brfss_summary)   # expected: 0.163, mean 5.15, median 2.43, sd 8.23
