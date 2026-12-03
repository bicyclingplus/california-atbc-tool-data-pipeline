# Tests for the Appendix A alpha model: fit_alpha_model() (modeling.R) and
# generate_localized_appendix_a() / add_block_alphas() (export.R).
# Like the pipeline, the model tests always read alphas predicted over the full
# grid of key combinations, including combinations that have no sites.

# The full grid of keys for these tests: exposure class x urban/rural
grid_2x2 <- function() {
  expand.grid(exposure_class = c("Low", "High"), urban = c("Urban", "Rural"),
              stringsAsFactors = FALSE)
}

# Bin totals for the combinations that have sites (one row per bin)
bins_2x2 <- function(counts) {
  data.frame(
    exposure_class = c("Low", "High", "Low", "High"),
    urban          = c("Urban", "Urban", "Rural", "Rural"),
    exposure       = c(100, 200, 50, 80),
    n              = counts
  )
}

# Grid alphas lined up with the rows of `bins`
alpha_for <- function(fit, grid, bins) {
  fit$alpha[match(paste(bins$exposure_class, bins$urban), paste(grid$exposure_class, grid$urban))]
}

test_that("one alpha per grid combination, in grid order", {
  g <- grid_2x2()
  fit <- fit_alpha_model(bins_2x2(c(40, 90, 5, 12)), "n", ~ exposure_class + urban, year_span = 5, newdata = g)
  expect_length(fit$alpha, nrow(g))
  expect_true(all(is.finite(fit$alpha)))
})

test_that("a saturated model reproduces each bin's raw rate: alpha = log(count / (years * exposure))", {
  g <- grid_2x2(); b <- bins_2x2(c(40, 90, 5, 12))
  fit <- fit_alpha_model(b, "n", ~ exposure_class * urban, year_span = 5, newdata = g)
  expect_equal(alpha_for(fit, g, b), log(b$n / (5 * b$exposure)), tolerance = 1e-8)
})

test_that("a combination with no sites gets alpha = baseline + its factors", {
  g <- grid_2x2()
  b <- bins_2x2(c(40, 90, 5, 12))[-4, ]              # no rural high-volume sites
  fit <- fit_alpha_model(b, "n", ~ exposure_class + urban, year_span = 5, newdata = g)
  f <- setNames(log(fit$factors$factor), fit$factors$term)
  missing_alpha <- fit$alpha[g$exposure_class == "High" & g$urban == "Rural"]
  expect_true(is.finite(missing_alpha))
  expect_equal(missing_alpha, unname(f["(Intercept)"] + f["exposure_classHigh"] + f["urbanRural"]),
               tolerance = 1e-8)
})

test_that("a bin with zero events still gets a finite alpha (main-effects model)", {
  g <- grid_2x2(); b <- bins_2x2(c(40, 90, 0, 12))
  fit <- fit_alpha_model(b, "n", ~ exposure_class + urban, year_span = 5, newdata = g)
  a <- alpha_for(fit, g, b)
  expect_true(all(is.finite(fit$alpha)))
  expect_true(a[3] < a[1])                            # rural low bin borrows the rural factor
})

test_that("predicted totals add up to observed totals for each modeled level (Poisson property)", {
  g <- grid_2x2(); b <- bins_2x2(c(40, 90, 3, 12))
  fit <- fit_alpha_model(b, "n", ~ exposure_class + urban, year_span = 5, newdata = g)
  pred <- 5 * b$exposure * exp(alpha_for(fit, g, b))
  expect_equal(tapply(pred, b$urban, sum), tapply(b$n, b$urban, sum), tolerance = 1e-6)
  expect_equal(tapply(pred, b$exposure_class, sum), tapply(b$n, b$exposure_class, sum), tolerance = 1e-6)
})

test_that("baseline levels are Low volume / Urban, so factors read relative to them", {
  fit <- fit_alpha_model(bins_2x2(c(40, 90, 5, 12)), "n", ~ exposure_class + urban, year_span = 5,
                         newdata = grid_2x2())
  expect_setequal(fit$factors$term, c("(Intercept)", "exposure_classHigh", "urbanRural"))
  expect_true(all(fit$factors$factor > 0))
})

test_that("an interaction with an empty cell triggers the separation warning", {
  b <- bins_2x2(c(40, 90, 0, 12))
  expect_warning(fit_alpha_model(b, "n", ~ exposure_class * urban, year_span = 5, newdata = grid_2x2()),
                 "separation")
})

test_that("a very small baseline rate (very negative intercept) does not trigger the separation warning", {
  b <- bins_2x2(c(40, 90, 5, 12))
  b$exposure <- b$exposure * 1e5                 # real-world scale: rates ~ e^-9 per unit exposure
  expect_no_warning(fit_alpha_model(b, "n", ~ exposure_class + urban, year_span = 5, newdata = grid_2x2()))
})

test_that("a factor with only one level errors instead of silently dropping its term", {
  b <- bins_2x2(c(40, 90, 5, 12))
  b$urban <- "Urban"                              # e.g. a table with no rural sites
  g <- unique(b[, c("exposure_class", "urban")])
  expect_error(fit_alpha_model(b, "n", ~ exposure_class + urban, year_span = 5, newdata = g),
               "2 or more levels")
})

# --- generate_localized_appendix_a on a synthetic network -------------------

# Alpha column by its ending ("Crash" / "Injury" / "Death")
# Errors if no single column matches (no silent pass).
alpha_col <- function(tab, outcome) {
  col <- grep(paste0(" ", outcome, "$"), names(tab))
  if (length(col) != 1) stop("alpha_col: no single '", outcome, "' alpha column in: ",
                              paste(names(tab), collapse = ", "))
  tab[[col]]
}

make_network <- function(seed = 1) {
  set.seed(seed)
  n <- 300; m <- 200
  x0 <- runif(n, 0, 5e4); y0 <- runif(n, 0, 5e4); len <- runif(n, 50, 800)
  links <- st_sf(
    edge_uid = paste0("e", 1:n),
    length_ft = len * 3.28084,
    functional = sample(c("Major Road", "Minor Road", "Local Road"), n, TRUE),
    urban = sample(c("Urban", "Rural"), n, TRUE, prob = c(0.7, 0.3)),
    bicycle_exposure_class = sample(c("Low", "Medium", "High"), n, TRUE),
    pedestrian_exposure_class = sample(c("Low", "Medium", "High"), n, TRUE),
    pred_bike_vol = rlnorm(n, 3, 1.5), pred_ped_vol = rlnorm(n, 3, 1.5),
    geometry = st_sfc(lapply(1:n, function(i)
      st_linestring(rbind(c(x0[i], y0[i]), c(x0[i] + len[i], y0[i])))), crs = 3310))
  deg <- sample(1:5, m, TRUE)
  nodes <- st_sf(
    node_id = paste0("n", 1:m), degree = deg,
    legs = ifelse(deg >= 4, "4+", ifelse(deg == 3, "3", NA_character_)),
    functional = sample(c("Major Road", "Minor Road", "Local Road"), m, TRUE),
    urban = sample(c("Urban", "Rural"), m, TRUE, prob = c(0.7, 0.3)),
    bicycle_exposure_class = sample(c("Low", "Medium", "High"), m, TRUE),
    pedestrian_exposure_class = sample(c("Low", "Medium", "High"), m, TRUE),
    pred_bike_vol = rlnorm(m, 3, 1.5), pred_ped_vol = rlnorm(m, 3, 1.5),
    geometry = st_sfc(lapply(1:m, function(i) st_point(runif(2, 0, 5e4))), crs = 3310))

  # Crashes placed exactly on link centroids / intersection nodes
  k <- 1500
  at_int <- runif(k) < 0.4
  pts <- c(st_geometry(suppressWarnings(st_centroid(links)))[sample(n, sum(!at_int), TRUE)],
           st_geometry(nodes)[sample(which(deg >= 3), sum(at_int), TRUE)])
  bike <- sample(c("Y", "N"), k, TRUE)
  crashes <- st_sf(
    ACCIDENT_YEAR = sample(2019:2023, k, TRUE),
    INTERSECTION = c(rep("N", sum(!at_int)), rep("Y", sum(at_int))),
    BICYCLE_ACCIDENT = bike, PEDESTRIAN_ACCIDENT = ifelse(bike == "Y", "N", "Y"),
    NUMBER_INJURED = rpois(k, 1), NUMBER_KILLED = rbinom(k, 1, 0.05),
    geometry = pts)
  list(links = links, nodes = nodes, crashes = crashes)
}

run_appendix <- function(net) {
  out <- file.path(tempfile(), c("links.csv", "nodes.csv", "factors.csv"))
  paths <- suppressWarnings(generate_localized_appendix_a(
    net$links, net$nodes, net$crashes,
    output_path_links = out[1], output_path_nodes = out[2], output_path_factors = out[3]))
  lapply(setNames(paths, c("links", "nodes", "factors")),
         function(p) readr::read_csv(p, show_col_types = FALSE))
}

test_that("generate_localized_appendix_a writes the links, nodes and factors tables with the new keys", {
  t <- run_appendix(make_network())
  expect_equal(ncol(t$links), 8)    # Mode, Exposure, Functional, Urban/Rural, Prevalence, 3 alphas
  expect_equal(ncol(t$nodes), 9)    # + Legs
  expect_true(all(c("Urban/Rural") %in% names(t$links)))
  expect_true(all(c("Urban/Rural", "Legs") %in% names(t$nodes)))
  expect_true(all(t$nodes$Legs %in% c("3", "4+")))          # only real intersections (degree >= 3)
  expect_setequal(unique(t$factors$Outcome), c("crashes", "injuries", "deaths"))
  expect_true(all(t$factors$Factor > 0))
})

test_that("every alpha is finite, even for bins with no deaths", {
  t <- run_appendix(make_network())
  alphas <- c(alpha_col(t$links, "Crash"), alpha_col(t$links, "Injury"), alpha_col(t$links, "Death"),
              alpha_col(t$nodes, "Crash"), alpha_col(t$nodes, "Injury"), alpha_col(t$nodes, "Death"))
  expect_length(alphas, nrow(t$links) * 3 + nrow(t$nodes) * 3)
  expect_true(all(is.finite(alphas)))
})

test_that("the tool's predictions exp(alpha) * V^0.4 * L add up to observed crashes for urban and rural", {
  net <- make_network()
  t <- run_appendix(net)
  # Bike links: rebuild per-site predictions from the lookup and compare totals by urban/rural
  tab <- t$links[t$links$Mode == "Bike", ]
  d <- st_drop_geometry(net$links)
  d$alpha <- alpha_col(tab, "Crash")[match(paste(d$bicycle_exposure_class, d$functional, d$urban),
                                    paste(tab[["Exposure Class"]], tab[["Functional Class"]], tab[["Urban/Rural"]]))]
  d$pred_py <- exp(d$alpha) * d$pred_bike_vol^0.4 * d$length_ft / 5280
  # Observed: bike non-intersection crashes per year, by the urban flag of the link they snap to
  seg <- net$crashes[net$crashes$INTERSECTION != "Y" & net$crashes$BICYCLE_ACCIDENT == "Y", ]
  urb <- net$links$urban[st_nearest_feature(seg, net$links)]
  obs_py <- table(factor(urb, levels = c("Rural", "Urban"))) / 5
  expect_equal(as.numeric(tapply(d$pred_py, factor(d$urban, levels = c("Rural", "Urban")), sum)),
               as.numeric(obs_py), tolerance = 1e-6)
})

test_that("the lookup covers every key combination, even ones with no sites (full grid)", {
  net <- make_network()
  # Remove every rural major-road link: that combination now has no sites
  net$links <- net$links[!(net$links$urban == "Rural" & net$links$functional == "Major Road"), ]
  t <- run_appendix(net)
  bike <- t$links[t$links$Mode == "Bike", ]
  expect_equal(nrow(bike), 3 * 3 * 2)                      # volume x road x urban
  empty <- bike[bike[["Functional Class"]] == "Major Road" & bike[["Urban/Rural"]] == "Rural", ]
  expect_equal(nrow(empty), 3)
  expect_true(all(empty[["Prevalence (miles)"]] == 0))     # no sites ...
  expect_true(all(is.finite(alpha_col(empty, "Crash"))))           # ... but the model still gives an alpha
})

test_that("add_block_alphas gives each context block the alphas a new path there would get", {
  net <- make_network()
  t_paths <- {
    out <- file.path(tempfile(), c("links.csv", "nodes.csv", "factors.csv"))
    suppressWarnings(generate_localized_appendix_a(net$links, net$nodes, net$crashes, out[1], out[2], out[3]))
  }
  # Two blocks: one inside the urban square, one outside
  sq <- function(x0) st_polygon(list(rbind(c(x0, 0), c(x0 + 10, 0), c(x0 + 10, 10), c(x0, 10), c(x0, 0))))
  blocks <- st_sf(pred_bike_vol_newpath = c(50, 50), pred_ped_vol_newpath = c(80, 80),
                  geometry = st_sfc(sq(0), sq(1000), crs = 3310))
  ua <- st_sf(NAME20 = "Test, CA", geometry = st_sfc(sq(-5) %>% st_buffer(20), crs = 3310))
  breaks <- tibble::tibble(location = c("Roadway", "Roadway", "Intersection", "Intersection"),
                           mode = c("Bike", "Walk", "Bike", "Walk"),
                           low_medium = 10, medium_high = 100)    # volume 50/80 -> "Medium"

  out <- add_block_alphas(blocks, ua, t_paths, breaks)
  alpha_cols <- grep("^alpha_", names(out), value = TRUE)
  expect_length(alpha_cols, 18)                                  # 2 modes x 3 site types x 3 outcomes
  expect_true(all(is.finite(as.matrix(st_drop_geometry(out)[alpha_cols]))))
  expect_false("urban" %in% names(out))                          # only the alphas are added

  # Block 1 is urban, block 2 rural: their alphas must equal the matching lookup rows
  lk <- readr::read_csv(t_paths[1], show_col_types = FALSE)
  pick <- function(u) alpha_col(lk, "Crash")[lk$Mode == "Bike" & lk[["Exposure Class"]] == "Medium" &
                                        lk[["Functional Class"]] == "Local Road" & lk[["Urban/Rural"]] == u]
  expect_equal(out$alpha_bike_link_crash, c(pick("Urban"), pick("Rural")), tolerance = 1e-8)
})

test_that("generate_localized_appendix_a stops if the urban or legs columns are missing", {
  net <- make_network()
  expect_error(generate_localized_appendix_a(net$links[, setdiff(names(net$links), "urban")],
                                             net$nodes, net$crashes, tempfile(), tempfile(), tempfile()),
               "urban")
  expect_error(generate_localized_appendix_a(net$links, net$nodes[, setdiff(names(net$nodes), "legs")],
                                             net$crashes, tempfile(), tempfile(), tempfile()),
               "legs")
})
