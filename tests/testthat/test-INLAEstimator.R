test_that("pe_inla() validates arguments", {
  est <- pe_inla()
  expect_s4_class(est, "INLAEstimator")
  expect_s4_class(est, "Estimator")

  expect_error(pe_inla(formula = y ~ x), "one-sided formula")
  expect_error(pe_inla(formula = ~ x), "Covariates in `formula` are not yet supported")
  expect_error(pe_inla(grid_n = 0), "positive integer")
  expect_error(pe_inla(grid_res = -5), "positive number")
  expect_error(pe_inla(prior_range = c(-1, 0.5)), "prior_range")
  expect_error(pe_inla(prior_sigma = c(1, 1.2)), "prior_sigma")
})

test_that("INLAEstimator rejects geographic CRS", {
  skip_if_not_installed("sf")
  con <- setup_status_test_db()

  DBI::dbExecute(con, "ALTER TABLE PLOT ADD COLUMN LON DOUBLE")
  DBI::dbExecute(con, "ALTER TABLE PLOT ADD COLUMN LAT DOUBLE")
  DBI::dbExecute(con, "UPDATE PLOT SET LON = -72.5, LAT = 43.5")

  wh <- window_handler(con)
  expect_error(
    fiaplyr:::.inla_resolve_crs(wh, pe_inla(crs = 4269)),
    "projected CRS"
  )
  expect_error(
    fiaplyr:::.inla_resolve_crs(wh, pe_inla()),
    "projected CRS is required"
  )
})

test_that(".inla_prepare_data() and .inla_build_grid() prepare projected data and grid", {
  skip_if_not_installed("sf")
  con <- DBI::dbConnect(duckdb::duckdb(), fiadb_vt_mini_path(), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  win_4269 <- sf::st_sf(
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(
        c(-73.0, 43.0), c(-73.0, 44.0), c(-72.0, 44.0),
        c(-72.0, 43.0), c(-73.0, 43.0)
      ))),
      crs = 4269
    )
  )
  win <- sf::st_transform(win_4269, crs = 26918)
  wh <- window_handler(con, geometry = win)

  crs_obj <- fiaplyr:::.inla_resolve_crs(wh, pe_inla())
  prep <- fiaplyr:::.inla_prepare_data(wh, list(tree(VOLCFGRS)), crs_obj)

  expect_s3_class(prep$data, "sf")
  expect_true("VOLCFGRS" %in% prep$targets)
  expect_true(nrow(prep$data) > 0)

  domain <- fiaplyr:::.inla_window_domain(wh, prep$data, crs_obj)
  grid <- fiaplyr:::.inla_build_grid(domain, grid_n = 100L)

  expect_true(nrow(grid$coords) > 0)
  expect_true(grid$area_acres > 0)
})

test_that("estimate() with pe_inla() errors cleanly if INLA is not installed", {
  skip_if(requireNamespace("INLA", quietly = TRUE))
  con <- setup_status_test_db()
  wh <- window_handler(con)

  expect_error(
    wh |> estimate(tree(VOLCFGRS), estimator = pe_inla()),
    class = "fiaplyr_missing_dependency"
  )
})

test_that("estimate() with pe_inla() produces Gaussian spatial estimates", {
  skip_if_not_installed("sf")
  skip_if_not_installed("fmesher")
  skip_if_not_installed("INLA")

  con <- DBI::dbConnect(duckdb::duckdb(), fiadb_vt_mini_path(), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  win_4269 <- sf::st_sf(
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(
        c(-73.0, 43.0), c(-73.0, 44.0), c(-72.0, 44.0),
        c(-72.0, 43.0), c(-73.0, 43.0)
      ))),
      crs = 4269
    )
  )
  win <- sf::st_transform(win_4269, crs = 26918)
  wh <- window_handler(con, geometry = win)

  res_mean <- wh |> estimate(tree(VOLCFGRS), estimator = pe_inla(grid_n = 200L))
  res_total <- wh |> estimate(tree(VOLCFGRS), estimator = pe_inla(grid_n = 200L), output = "total")

  expect_equal(colnames(res_mean), c("var", "estimate", "se"))
  expect_true(is.finite(res_mean$estimate) && res_mean$se > 0)
  expect_true(res_total$estimate > res_mean$estimate)
})

test_that("plot_inla_grid() returns a ggplot without requiring INLA", {
  skip_if_not_installed("sf")
  skip_if_not_installed("ggplot2")

  con <- DBI::dbConnect(duckdb::duckdb(), fiadb_vt_mini_path(), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  win_4269 <- sf::st_sf(
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(
        c(-73.0, 43.0), c(-73.0, 44.0), c(-72.0, 44.0),
        c(-72.0, 43.0), c(-73.0, 43.0)
      ))),
      crs = 4269
    )
  )
  win <- sf::st_transform(win_4269, crs = 26918)
  wh <- window_handler(con, geometry = win)

  p <- plot_inla_grid(wh, tree(VOLCFGRS), estimator = pe_inla(grid_n = 100L))
  expect_s3_class(p, "ggplot")
})

test_that("plot_inla_surface() returns a ggplot when INLA is installed", {
  skip_if_not_installed("sf")
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("fmesher")
  skip_if_not_installed("INLA")

  con <- DBI::dbConnect(duckdb::duckdb(), fiadb_vt_mini_path(), read_only = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))

  win_4269 <- sf::st_sf(
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(
        c(-73.0, 43.0), c(-73.0, 44.0), c(-72.0, 44.0),
        c(-72.0, 43.0), c(-73.0, 43.0)
      ))),
      crs = 4269
    )
  )
  win <- sf::st_transform(win_4269, crs = 26918)
  wh <- window_handler(con, geometry = win)

  p_mean <- plot_inla_surface(wh, tree(VOLCFGRS), estimator = pe_inla(grid_n = 100L), what = "mean")
  p_sd <- plot_inla_surface(wh, tree(VOLCFGRS), estimator = pe_inla(grid_n = 100L), what = "sd")

  expect_s3_class(p_mean, "ggplot")
  expect_s3_class(p_sd, "ggplot")
})
