# Tests for the 2020 Census Urban Area helpers in src/functions/enrichment.R
# (get_urban_areas, load_urban_areas, flag_urban). No downloads: the download
# path is only exercised with an invalid URL to check the error.

# A 100 m square "urban area" in CRS 3310
square_ua <- function() {
  sq <- st_polygon(list(rbind(c(0, 0), c(100, 0), c(100, 100), c(0, 100), c(0, 0))))
  st_sf(NAME20 = "Test City, CA", geometry = st_sfc(sq, crs = 3310))
}

test_that("flag_urban labels points and links inside the urban area as Urban, others Rural", {
  ua <- square_ua()

  pts <- st_sf(id = 1:2, geometry = st_sfc(st_point(c(50, 50)), st_point(c(500, 500)), crs = 3310))
  expect_equal(flag_urban(pts, ua)$urban, c("Urban", "Rural"))

  # Links are tested at their centroid
  lines <- st_sf(id = 1:2, geometry = st_sfc(
    st_linestring(rbind(c(10, 10), c(90, 10))),    # centroid (50, 10): inside
    st_linestring(rbind(c(200, 0), c(400, 0))),    # centroid (300, 0): outside
    crs = 3310))
  expect_equal(flag_urban(lines, ua)$urban, c("Urban", "Rural"))
})

test_that("flag_urban works when the features are in a different CRS than the urban areas", {
  ua <- square_ua()
  pts <- st_sf(id = 1, geometry = st_sfc(st_point(c(50, 50)), crs = 3310)) %>% st_transform(4326)
  expect_equal(flag_urban(pts, ua)$urban, "Urban")
})

test_that("load_urban_areas keeps California areas (incl. cross-state) and returns EPSG:3310", {
  sq <- function(x0) st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 1), c(x0, 1), c(x0, 0))))
  ua <- st_sf(
    NAME20 = c("San Jose, CA", "Lake Tahoe, CA--NV", "Reno, NV", "Cary, NC"),
    geometry = st_sfc(sq(-122), sq(-120), sq(-119), sq(-78), crs = 4269)
  )
  path <- file.path(tempfile(), "tl_2020_us_uac20_corrected.shp")
  dir.create(dirname(path))
  st_write(ua, path, quiet = TRUE)

  out <- load_urban_areas(path)
  expect_setequal(out$NAME20, c("San Jose, CA", "Lake Tahoe, CA--NV"))   # NC and NV-only dropped
  expect_equal(st_crs(out)$epsg, 3310L)
})

test_that("get_urban_areas uses a cached shapefile (preferring the corrected file) without downloading", {
  dir <- tempfile(); dir.create(dir)
  file.create(file.path(dir, "tl_2020_us_uac20.shp"))
  file.create(file.path(dir, "tl_2020_us_uac20_corrected.shp"))
  # An invalid URL proves no download is attempted when the cache is populated
  out <- get_urban_areas(cache_dir = dir, url = "http://invalid.invalid/none.zip")
  expect_equal(basename(out), "tl_2020_us_uac20_corrected.shp")
})

test_that("get_urban_areas errors clearly when nothing is cached and the download fails", {
  dir <- tempfile()
  expect_error(
    suppressWarnings(get_urban_areas(cache_dir = dir, url = "http://invalid.invalid/none.zip")),
    "download failed"
  )
})
