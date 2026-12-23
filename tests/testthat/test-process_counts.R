# Tests for src/functions/process_counts.R -- count loaders + AADT expansion.

test_that("load_ucb_bike maps columns and aadt", {
  csv <- tempfile(fileext = ".csv")
  readr::write_csv(data.frame(Lat = 38.5, Long = -121.7, AADB = 100, year = 2023), csv)
  out <- load_ucb_bike(csv)
  expect_equal(out$aadt, 100)
  expect_equal(out$mode, "bike")
  expect_equal(out$source, "UCB_GoldStandard")
  expect_true(all(c("spatial_id", "lat", "lon", "aadt", "mode", "source", "year") %in% names(out)))
})

test_that("load_ucb_ped divides annual estimate by 365", {
  csv <- tempfile(fileext = ".csv")
  readr::write_csv(data.frame(ID = "p1", Latitude = 37.8, Longitude = -122.3,
                              AnnualEst = 36500), csv)
  out <- load_ucb_ped(csv)
  expect_equal(out$aadt, 100)          # 36500 / 365
  expect_equal(out$mode, "ped")
  expect_equal(out$year, 2018)
})

test_that("load_ucb_ped drops rows with missing coords or aadt", {
  csv <- tempfile(fileext = ".csv")
  readr::write_csv(data.frame(
    ID = c("a", "b"),
    Latitude = c(37.8, NA), Longitude = c(-122.3, -122.4),
    AnnualEst = c(365, 730)), csv)
  out <- load_ucb_ped(csv)
  expect_equal(nrow(out), 1)
  expect_equal(out$aadt, 1)
})

test_that("process_caltrans_counts expands a flat-seasonality site to its daily mean", {
  # One site, counted one day per month all 12 months, 50 trips/day every time.
  # With no seasonal variation the expansion factor is 1, so AADT == 50.
  dates <- as.Date(paste0("2023-", sprintf("%02d", 1:12), "-15"))
  raw <- data.frame(
    latitude = 38.5, longitude = -121.7,
    date = as.character(dates),
    direction = "Northbound",
    count = 50, mode = "bike"
  )
  f <- tempfile(fileext = ".csv"); readr::write_csv(raw, f)
  out <- process_caltrans_counts(f, mode = "bike")
  expect_equal(nrow(out), 1)
  expect_equal(round(out$aadt), 50)
  expect_equal(out$source, "Caltrans_InternalExp")
})

test_that("process_caltrans_counts treats a multi-year site as full site-years", {
  # Daily volumes are 480 in Jun-Aug, 48 in Nov-Dec, 240 otherwise (mean of the 12
  # monthly means is 268, so the July factor is 480 / 268 = 1.79).
  #   A: two complete years.  B1-B3: Jan-Oct of one year (partial-year control sites).
  #   C: one July day at 480 -> seasonally adjusted to ~268.
  #   D: a dead counter (a full year of zeros); must be ignored, not turn the curve NA.
  vol  <- function(d) { m <- as.integer(format(d, "%m")); ifelse(m %in% 6:8, 480, ifelse(m %in% 11:12, 48, 240)) }
  days <- function(from, to) seq(as.Date(from), as.Date(to), by = "day")
  site <- function(d, lat, count = vol(d)) data.frame(latitude = lat, longitude = -121.5, date = as.character(d),
                                                      direction = "Northbound", count = count, mode = "Bicycle")
  b_days <- days("2023-01-01", "2023-10-31")
  raw <- rbind(site(days("2022-01-01", "2023-12-31"), 38.0),                                  # A
               site(b_days, 38.2), site(b_days, 38.4), site(b_days, 38.6),                    # B1-B3
               site(days("2023-01-01", "2023-12-31"), 38.8, count = 0),                       # D
               site(as.Date("2023-07-12"), 39.0))                                             # C
  f <- tempfile(fileext = ".csv"); readr::write_csv(raw, f)
  out <- process_caltrans_counts(f, mode = "bike")
  c_site <- out[out$lat == 39.0, ]
  expect_equal(nrow(c_site), 1)
  expect_equal(c_site$aadt, 268, tolerance = 0.02)
})

test_that("load_catportal_counts HOD-expands a 2-hour count to a full day", {
  # Build a metadata + one PERMANENT (24h) site and one 2-hour HUMAN-OBS site.
  # The permanent site defines the HOD profile; the 2-hour site must be inflated.
  dir <- tempfile(); dir.create(dir)
  meta <- data.frame(
    Filename = c("perm.csv.gz", "short.csv.gz"),
    Year = 2023, `Agency ID` = c(1, 2), Agency = c("P", "S"),
    Mode = 2, `Mode Label` = "Bicycle",
    Method = c(3, 1),
    `Method Label` = c("Permanent automated counter", "Human Observation"),
    check.names = FALSE
  )
  readr::write_csv(meta, file.path(dir, "counts_zip_metadata.csv"))

  # Permanent site: 24 hourly rows, 10/hr, over many days -> defines HOD shape (flat).
  perm_rows <- do.call(rbind, lapply(1:20, function(d) {
    data.frame(
      interval_start = sprintf("1/%d/2023, %d:00:00 %s", d, ((0:23) %% 12) + 1,
                               ifelse(0:23 < 12, "AM", "PM")),
      interval_length = 60, volume = 10,
      latitude = 38.0, longitude = -121.0, bearing_dir = "North",
      location_type = "Trail", agency_name = "P"
    )
  }))
  readr::write_csv(perm_rows, gzfile(file.path(dir, "perm.csv.gz")))

  # Short site: a single day, 2 hours only (hours 8 and 9), 10/hr = 20 observed.
  short_rows <- data.frame(
    interval_start = c("6/1/2023, 8:00:00 AM", "6/1/2023, 9:00:00 AM"),
    interval_length = 60, volume = 10,
    latitude = 39.0, longitude = -122.0, bearing_dir = "North",
    location_type = "Trail", agency_name = "S"
  )
  readr::write_csv(short_rows, gzfile(file.path(dir, "short.csv.gz")))

  out <- load_catportal_counts(dir, ucb_sites = NULL)
  short <- out[out$lat == 39.0, ]
  expect_equal(nrow(short), 1)
  # The 2-hour count (20 trips) must be inflated well above 20 toward a full day.
  # With a ~flat 24h profile, 2 of 24 hours ~ 1/12 of the day -> ~240.
  expect_gt(short$aadt, 20)
  expect_true("weight" %in% names(out))
  expect_true("location_type" %in% names(out))
})

# Writes a mini CAT export to a temp folder for the dedup tests (one mode):
#  - s.csv.gz:    a 1-hour manual count at (38, -121), the site placed on a UCB site
#  - perm.csv.gz: a permanent counter at (39, -122), 24 h/day for 20 days. Needed only
#                 because load_catportal_counts stops if no permanent counter covers
#                 every hour (weekday + weekend) for a mode that has counts.
write_dedup_fixture <- function(mode_code, mode_label) {
  dir <- tempfile(); dir.create(dir)
  meta <- data.frame(
    Filename = c("s.csv.gz", "perm.csv.gz"), Year = 2023, `Agency ID` = c(1, 2),
    Agency = c("S", "P"), Mode = mode_code, `Mode Label` = mode_label, Method = c(1, 3),
    `Method Label` = c("Human Observation", "Permanent automated counter"), check.names = FALSE)
  readr::write_csv(meta, file.path(dir, "counts_zip_metadata.csv"))
  rows <- data.frame(
    interval_start = "6/1/2023, 8:00:00 AM", interval_length = 60, volume = 5,
    latitude = 38.0, longitude = -121.0, bearing_dir = NA, location_type = "Mid-block",
    agency_name = "S")
  readr::write_csv(rows, gzfile(file.path(dir, "s.csv.gz")))
  perm_rows <- do.call(rbind, lapply(1:20, function(d) data.frame(
    interval_start = sprintf("1/%d/2023, %d:00:00 %s", d, ((0:23) %% 12) + 1,
                             ifelse(0:23 < 12, "AM", "PM")),
    interval_length = 60, volume = 10, latitude = 39.0, longitude = -122.0,
    bearing_dir = NA, location_type = "Mid-block", agency_name = "P")))
  readr::write_csv(perm_rows, gzfile(file.path(dir, "perm.csv.gz")))
  dir
}

test_that("load_catportal_counts de-duplicates CAT bike sites near existing UCB bike sites", {
  dir <- write_dedup_fixture(2, "Bicycle")
  # A UCB bike site at the exact same coordinate -> the CAT bike site should be dropped.
  ucb <- data.frame(lat = 38.0, lon = -121.0)
  out <- load_catportal_counts(dir, ucb_sites = ucb, dedup_dist_m = 30)
  expect_false(any(out$lat == 38.0))
  expect_true(any(out$lat == 39.0))   # permanent site far from UCB is kept
})

test_that("load_catportal_counts keeps CAT ped sites near UCB sites (screenlines != crossings)", {
  dir <- write_dedup_fixture(1, "Pedestrian")
  ucb <- data.frame(lat = 38.0, lon = -121.0)
  out <- load_catportal_counts(dir, ucb_sites = ucb, dedup_dist_m = 30)
  expect_true(any(out$lat == 38.0))
})
