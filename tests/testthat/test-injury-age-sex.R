# Tests for summarize_injury_age_sex() in src/functions/export.R
# (CA-wide age x sex weights for YLD per injury, Section 7.4).

# Write a tiny SWITRS-style victim CSV and return the summary table.
run_summary <- function(victims) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  in_path  <- file.path(dir, "victims.csv")
  out_path <- file.path(dir, "out", "injury_age_sex.csv")
  readr::write_csv(victims, in_path)
  expect_equal(summarize_injury_age_sex(in_path, out_path), out_path)
  readr::read_csv(out_path, show_col_types = FALSE)
}

victim <- function(role, sex, age, degree) {
  data.frame(CASE_ID = seq_along(role), PARTY_NUMBER = 1,
             VICTIM_ROLE = role, VICTIM_SEX = sex, VICTIM_AGE = age,
             VICTIM_DEGREE_OF_INJURY = degree, VICTIM_SEATING_POSITION = "-")
}

cell <- function(out, mode, sex, age) out$n[out$mode == mode & out$sex == sex & out$age == age]

test_that("only nonfatal injured pedestrians and bicyclists are counted", {
  out <- run_summary(victim(
    role   = c(3, 4, 1, 2, 3, 4, 3),
    sex    = "M",
    age    = 30,
    degree = c(3, 3, 3, 3, 1, 1, 0)   # drivers, passengers, killed, uninjured dropped
  ))
  expect_equal(cell(out, "ped",  "Male", "30-34 years"), 1)
  expect_equal(cell(out, "bike", "Male", "30-34 years"), 1)
  expect_equal(sum(out$n), 2)
})

test_that("both legacy SWITRS (2-4) and CCRS (5-7) injury codes are counted", {
  out <- run_summary(victim(role = 3, sex = "F", age = 50, degree = 2:7))
  expect_equal(cell(out, "ped", "Female", "50-54 years"), 6)
})

test_that("victims with unknown sex or age are dropped", {
  out <- run_summary(victim(
    role   = 4,
    sex    = c("M", "-", "X", "F", "F"),
    age    = c(20, 20, 20, 998, NA),
    degree = 4
  ))
  expect_equal(sum(out$n), 1)
  expect_equal(cell(out, "bike", "Male", "20-24 years"), 1)
})

test_that("ages map to GBD age groups at the bin edges", {
  out <- run_summary(victim(role = 3, sex = "M", age = c(0, 4, 5, 84, 85, 100), degree = 3))
  expect_equal(cell(out, "ped", "Male", "<5 years"), 2)
  expect_equal(cell(out, "ped", "Male", "5-9 years"), 1)
  expect_equal(cell(out, "ped", "Male", "80-84 years"), 1)
  expect_equal(cell(out, "ped", "Male", "85+ years"), 2)
})

test_that("output is the full grid with GBD labels and shares summing to 1 by mode", {
  out <- run_summary(victim(role = c(3, 3, 4), sex = c("M", "F", "F"),
                            age = c(10, 70, 40), degree = 3))
  expect_equal(nrow(out), 2 * 2 * 18)
  expect_setequal(unique(out$cause), c("Cyclist road injuries", "Pedestrian road injuries"))
  expect_setequal(unique(out$sex), c("Male", "Female"))
  expect_true(all(c("<5 years", "40-44 years", "85+ years") %in% out$age))
  expect_equal(sum(out$n == 0), 72 - 3)
  expect_equal(as.numeric(tapply(out$share, out$mode, sum)), c(1, 1))
  expect_equal(out$share[out$mode == "ped" & out$sex == "Male" & out$age == "10-14 years"], 0.5)
})
