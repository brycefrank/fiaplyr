#' INLA Spatial Estimator Class
#'
#' Model-based spatial estimator using INLA SPDE (Gaussian observation model)
#' and block linear combinations over a prediction grid inside a
#' [WindowHandler][WindowHandler-class] spatial window.
#'
#' @slot formula One-sided formula specifying fixed-effect terms (default `~ 1`).
#' @slot crs Optional projected EPSG code or `sf::st_crs()` object used for the
#'   SPDE mesh and prediction grid. Defaults to the window CRS when projected.
#' @slot grid_n Target number of grid points inside the window when `grid_res` is
#'   `NULL`.
#' @slot grid_res Optional grid spacing in units of `crs`. Overrides `grid_n`
#'   when supplied.
#' @slot prior_range Optional PC prior `c(range0, prob)` for the spatial range.
#'   When `NULL`, defaults to `c(0.25 * window_diameter, 0.5)`.
#' @slot prior_sigma Optional PC prior `c(sigma0, prob)` for the marginal
#'   spatial SD. When `NULL`, defaults to `c(sd(y), 0.5)`.
#' @export
setClass(
  "INLAEstimator",
  contains = "Estimator",
  slots = list(
    formula = "formula",
    crs = "ANY",
    grid_n = "integer",
    grid_res = "ANY",
    prior_range = "ANY",
    prior_sigma = "ANY"
  )
)

#' Configure a Gaussian INLA Spatial Estimator
#'
#' Creates an [INLAEstimator][INLAEstimator-class] specification for use with
#' [window_handler()][window_handler] and [estimate()][estimate]. Fits a
#' Gaussian SPDE model (`y ~ 1 + f(spatial, model = spde)`) to plot-level
#' aggregates and integrates over a regular grid inside the window using
#' `INLA::inla.make.lincomb()` to estimate the window mean or total and its
#' posterior standard error.
#'
#' @param formula One-sided formula for fixed effects (currently only `~ 1` is
#'   supported).
#' @param crs Optional projected CRS (EPSG code or `crs` object) for the mesh
#'   and grid. If `NULL`, uses `handler@window$crs` when available and projected.
#' @param grid_n Approximate number of prediction grid points inside the window
#'   (default `2500L`). Ignored if `grid_res` is supplied.
#' @param grid_res Optional grid spacing in units of `crs`.
#' @param prior_range Optional length-2 numeric vector `c(range0, prob)` for the
#'   Matérn PC-prior on spatial range.
#' @param prior_sigma Optional length-2 numeric vector `c(sigma0, prob)` for the
#'   Matérn PC-prior on spatial SD.
#'
#' @return An [INLAEstimator][INLAEstimator-class] object.
#' @export
#'
#' @examples
#' \dontrun{
#' wh <- window_handler(con, geometry = win, crs = 26918)
#' wh |> estimate(tree(VOLCFGRS), estimator = pe_inla(), output = "total")
#' }
pe_inla <- function(
  formula = ~1,
  crs = NULL,
  grid_n = 2500L,
  grid_res = NULL,
  prior_range = NULL,
  prior_sigma = NULL
) {
  if (!inherits(formula, "formula") || length(formula) != 2L) {
    rlang::abort("`formula` must be a one-sided formula such as `~ 1`.")
  }
  if (!identical(all.vars(formula), character(0))) {
    rlang::abort(
      "Covariates in `formula` are not yet supported; use `~ 1`."
    )
  }

  if (!is.numeric(grid_n) || length(grid_n) != 1L || is.na(grid_n) || grid_n < 1) {
    rlang::abort("`grid_n` must be a single positive integer.")
  }
  if (!is.null(grid_res) && (!is.numeric(grid_res) || length(grid_res) != 1L || is.na(grid_res) || grid_res <= 0)) {
    rlang::abort("`grid_res` must be a single positive number or NULL.")
  }
  .inla_validate_pc_prior(prior_range, "prior_range")
  .inla_validate_pc_prior(prior_sigma, "prior_sigma")

  new(
    "INLAEstimator",
    handler = NULL,
    formula = formula,
    crs = crs,
    grid_n = as.integer(grid_n),
    grid_res = grid_res,
    prior_range = prior_range,
    prior_sigma = prior_sigma
  )
}

.inla_validate_pc_prior <- function(prior, name) {
  if (is.null(prior)) {
    return(invisible(NULL))
  }
  if (
    !is.numeric(prior) ||
      length(prior) != 2L ||
      anyNA(prior) ||
      prior[1] <= 0 ||
      prior[2] <= 0 ||
      prior[2] >= 1
  ) {
    rlang::abort(sprintf(
      "`%s` must be `c(threshold, prob)` with threshold > 0 and 0 < prob < 1.",
      name
    ))
  }
}

.inla_require_pkgs <- function() {
  for (pkg in c("sf", "fmesher", "INLA")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      rlang::abort(
        sprintf(
          "`pe_inla()` requires the '%s' package.",
          pkg
        ),
        class = "fiaplyr_missing_dependency"
      )
    }
  }
}

.inla_resolve_crs <- function(handler, estimator) {
  crs <- if (!is.null(estimator@crs)) estimator@crs else handler@window$crs
  if (is.null(crs)) {
    rlang::abort(
      paste0(
        "A projected CRS is required for `pe_inla()`. ",
        "Supply `crs` to `window_handler()` or `pe_inla(crs = ...)`."
      )
    )
  }
  crs_obj <- sf::st_crs(crs)
  if (is.na(crs_obj) || sf::st_is_longlat(crs_obj)) {
    rlang::abort(
      paste0(
        "`pe_inla()` requires a projected CRS (not longitude/latitude) ",
        "for SPDE distances and area calculations."
      )
    )
  }
  crs_obj
}

#' Prepare plot-level aggregates and projected sf coordinates
#' @noRd
.inla_prepare_data <- function(handler, target_args, crs_obj) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    rlang::abort("`pe_inla()` requires the 'sf' package.")
  }

  agg_tbl <- do.call(aggregate, c(list(handler = handler), target_args)) %>%
    dplyr::collect()

  coords_sf <- coordinates(handler, as_sf = TRUE) %>%
    sf::st_transform(crs = crs_obj)

  plot_cols <- intersect(.plot_keys, colnames(agg_tbl))
  domain_vars <- setdiff(
    colnames(agg_tbl),
    c(plot_cols, attr(agg_tbl, "groups"))
  )

  # Identify target columns from the aggregated table (anything beyond plot keys and domains)
  active_domains <- unlist(lapply(
    c("plot", "cond", "dwm", "tree", "tree_history"),
    function(s) vapply(.pipeline_domains(handler, s), rlang::as_name, character(1))
  ))
  active_domains <- intersect(active_domains, colnames(agg_tbl))
  targets <- setdiff(colnames(agg_tbl), c(plot_cols, active_domains))

  if (length(targets) == 0) {
    rlang::abort("No target columns produced by `aggregate()` for `pe_inla()`.")
  }

  joined <- agg_tbl %>%
    dplyr::inner_join(
      coords_sf %>% dplyr::select("CN"),
      by = c("PLT_CN" = "CN")
    ) %>%
    sf::st_as_sf()

  list(
    data = joined,
    targets = targets,
    domain_vars = active_domains
  )
}

#' Resolve the spatial domain polygon for mesh and grid construction
#' @noRd
.inla_window_domain <- function(handler, pts_sf, crs_obj) {
  geom <- handler@window$geometry
  if (!is.null(geom)) {
    sfc <- if (inherits(geom, "sf")) sf::st_geometry(geom) else geom
    domain <- sf::st_union(sf::st_transform(sfc, crs = crs_obj))
  } else {
    domain <- sf::st_convex_hull(sf::st_union(pts_sf))
  }
  domain
}

#' Build a regular prediction grid inside the domain polygon
#' @noRd
.inla_build_grid <- function(domain, grid_n = 2500L, grid_res = NULL) {
  area_m2 <- as.numeric(sf::st_area(domain))
  if (!is.finite(area_m2) || area_m2 <= 0) {
    rlang::abort("Window domain has zero or invalid area.")
  }

  cellsize <- if (!is.null(grid_res)) {
    grid_res
  } else {
    sqrt(area_m2 / as.numeric(grid_n))
  }

  grid_pts <- sf::st_make_grid(domain, cellsize = cellsize, what = "centers")
  inside <- lengths(sf::st_intersects(grid_pts, domain, sparse = TRUE)) > 0
  grid_pts <- grid_pts[inside]

  if (length(grid_pts) == 0) {
    grid_pts <- sf::st_centroid(domain)
  }

  list(
    coords = sf::st_coordinates(grid_pts)[, 1:2, drop = FALSE],
    area_acres = area_m2 / 4046.8564224
  )
}

#' Fit a Gaussian SPDE model and integrate over the window grid via lincomb
#' @noRd
.inla_fit_gaussian_one <- function(
  y,
  obs_coords,
  domain,
  grid_coords,
  area_acres,
  output,
  prior_range = NULL,
  prior_sigma = NULL,
  return_grid = FALSE
) {
  valid <- !is.na(y)
  y <- y[valid]
  obs_coords <- obs_coords[valid, , drop = FALSE]

  if (length(y) < 3L) {
    rlang::abort("At least 3 non-NA observations are required to fit `pe_inla()`.")
  }

  # Center and scale coordinates to km for numerical conditioning of SPDE matrices
  origin_km <- colMeans(grid_coords) / 1000
  obs_km <- sweep(obs_coords / 1000, 2, origin_km, "-")
  grid_km <- sweep(grid_coords / 1000, 2, origin_km, "-")

  diam_km <- max(
    diff(range(grid_km[, 1])),
    diff(range(grid_km[, 2])),
    1
  )
  max_edge <- max(diam_km / 12, 1e-3)

  mesh <- fmesher::fm_mesh_2d(
    loc = obs_km,
    max.edge = c(max_edge, 3 * max_edge),
    offset = c(max_edge, 3 * max_edge),
    cutoff = max_edge / 5
  )

  # Standardize response so INLA's fixed-effect and Gaussian priors are scale-invariant
  y_mean <- mean(y)
  y_sd <- stats::sd(y)
  if (!is.finite(y_sd) || y_sd <= 0) {
    y_sd <- 1
  }
  y_z <- (y - y_mean) / y_sd

  pr <- if (is.null(prior_range)) c(0.25 * diam_km, 0.5) else prior_range / 1000
  ps <- if (is.null(prior_sigma)) c(1, 0.5) else c(prior_sigma[1] / y_sd, prior_sigma[2])

  spde <- INLA::inla.spde2.pcmatern(
    mesh = mesh,
    prior.range = pr,
    prior.sigma = ps
  )

  A_obs <- fmesher::fm_basis(mesh, loc = obs_km)
  A_grid <- fmesher::fm_basis(mesh, loc = grid_km)

  stack <- INLA::inla.stack(
    data = list(y = y_z),
    A = list(A_obs, 1),
    effects = list(
      list(spatial = seq_len(spde$n.spde)),
      list(intercept = rep(1, length(y_z)))
    ),
    tag = "obs"
  )

  if (return_grid) {
    n_grid <- nrow(grid_km)
    stack_pred <- INLA::inla.stack(
      data = list(y = NA_real_),
      A = list(A_grid, 1),
      effects = list(
        list(spatial = seq_len(spde$n.spde)),
        list(intercept = rep(1, n_grid))
      ),
      tag = "pred"
    )
    stack <- INLA::inla.stack(stack, stack_pred)
  }

  # Block mean over the K grid cells: intercept weight = 1, spatial weight = colMeans(A_grid)
  w_spatial <- Matrix::colMeans(A_grid)
  lc <- INLA::inla.make.lincomb(
    intercept = 1,
    spatial = as.numeric(w_spatial)
  )
  names(lc) <- "window_mean"

  fit <- INLA::inla(
    y ~ -1 + intercept + f(spatial, model = spde),
    family = "gaussian",
    data = INLA::inla.stack.data(stack),
    control.predictor = list(A = INLA::inla.stack.A(stack), compute = TRUE),
    control.fixed = list(prec = 0.01),
    lincomb = lc
  )

  est_mean <- y_mean + y_sd * fit$summary.lincomb.derived["window_mean", "mean"]
  se_mean <- y_sd * fit$summary.lincomb.derived["window_mean", "sd"]

  idx_obs <- INLA::inla.stack.index(stack, "obs")$data
  y_hat <- y_mean + y_sd * fit$summary.fitted.values[idx_obs, "mean"]
  rmse <- sqrt(mean((y - y_hat)^2))

  hp <- fit$summary.hyperpar
  obs_prec <- hp["Precision for the Gaussian observations", "mean"]
  params <- list(
    intercept = y_mean + y_sd * fit$summary.fixed["intercept", "mean"],
    range_km = hp["Range for spatial", "mean"],
    spatial_sd = y_sd * hp["Stdev for spatial", "mean"],
    obs_sd = y_sd / sqrt(obs_prec)
  )

  scale <- if (identical(output, "total")) area_acres else 1
  out <- list(
    estimate = est_mean * scale,
    se = se_mean * scale,
    mean_est = est_mean,
    mean_se = se_mean,
    total_est = est_mean * area_acres,
    total_se = se_mean * area_acres,
    rmse = rmse,
    params = params
  )

  if (return_grid) {
    idx_pred <- INLA::inla.stack.index(stack, "pred")$data
    out$grid <- tibble::tibble(
      x = grid_coords[, 1],
      y = grid_coords[, 2],
      mean = y_mean + y_sd * fit$summary.fitted.values[idx_pred, "mean"],
      sd = y_sd * fit$summary.fitted.values[idx_pred, "sd"]
    )
  }

  out
}

#' @describeIn estimate Estimate parameters from a WindowHandler using INLA
#' @export
setMethod(
  "estimate",
  signature(object = "WindowHandler", estimator = "INLAEstimator"),
  function(
    object,
    ...,
    output = "mean",
    margins = FALSE,
    estimator = pe_inla(),
    var_est = "auto"
  ) {
    .inla_require_pkgs()

    output <- match.arg(output, c("mean", "total"))
    if (!identical(margins, FALSE)) {
      rlang::abort("`margins = TRUE` is not yet supported for `pe_inla()`.")
    }

    target_args <- list(...)
    if (length(target_args) == 0) {
      rlang::abort("Must provide at least one target helper, such as `tree(VOLCFNET)`.")
    }

    crs_obj <- .inla_resolve_crs(object, estimator)
    prep <- .inla_prepare_data(object, target_args, crs_obj)
    domain <- .inla_window_domain(object, prep$data, crs_obj)
    grid <- .inla_build_grid(domain, grid_n = estimator@grid_n, grid_res = estimator@grid_res)

    obs_coords <- sf::st_coordinates(prep$data)[, 1:2, drop = FALSE]
    dat <- sf::st_drop_geometry(prep$data)
    dom_vars <- prep$domain_vars

    if (length(dom_vars) == 0) {
      rows <- lapply(prep$targets, function(tgt) {
        res <- .inla_fit_gaussian_one(
          y = dat[[tgt]],
          obs_coords = obs_coords,
          domain = domain,
          grid_coords = grid$coords,
          area_acres = grid$area_acres,
          output = output,
          prior_range = estimator@prior_range,
          prior_sigma = estimator@prior_sigma
        )
        tibble::tibble(var = tgt, estimate = res$estimate, se = res$se)
      })
      return(dplyr::bind_rows(rows))
    }

    dom_keys <- dplyr::distinct(dat, dplyr::across(dplyr::all_of(dom_vars)))
    rows <- list()
    for (r in seq_len(nrow(dom_keys))) {
      key_row <- dom_keys[r, , drop = FALSE]
      idx <- rep(TRUE, nrow(dat))
      for (dv in dom_vars) {
        val <- key_row[[dv]][[1]]
        idx <- idx & (if (is.na(val)) is.na(dat[[dv]]) else dat[[dv]] == val)
      }
      for (tgt in prep$targets) {
        res <- .inla_fit_gaussian_one(
          y = dat[[tgt]][idx],
          obs_coords = obs_coords[idx, , drop = FALSE],
          domain = domain,
          grid_coords = grid$coords,
          area_acres = grid$area_acres,
          output = output,
          prior_range = estimator@prior_range,
          prior_sigma = estimator@prior_sigma
        )
        rows[[length(rows) + 1L]] <- dplyr::bind_cols(
          key_row,
          tibble::tibble(var = tgt, estimate = res$estimate, se = res$se)
        )
      }
    }

    dplyr::bind_rows(rows)
  }
)

.inla_require_ggplot2 <- function() {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    rlang::abort(
      "This visualization requires the 'ggplot2' package.",
      class = "fiaplyr_missing_dependency"
    )
  }
}

#' Plot WindowHandler Prediction Grid and Observed Plots
#'
#' Visualizes the spatial window boundary, prediction grid centers, and
#' observed FIA plot locations colored by the aggregated target value. Does not
#' require `INLA` to be installed.
#'
#' @param handler A [WindowHandler][WindowHandler-class] object.
#' @param ... A scope specifying the target to aggregate, e.g. `tree(VOLCFGRS)`.
#' @param estimator An [INLAEstimator][INLAEstimator-class] specification
#'   controlling the projected CRS and grid density.
#' @param show_grid Logical; whether to draw prediction grid centers.
#' @param show_plots Logical; whether to draw observed plot locations.
#'
#' @return A `ggplot` object.
#' @export
plot_inla_grid <- function(
  handler,
  ...,
  estimator = pe_inla(),
  show_grid = TRUE,
  show_plots = TRUE
) {
  .inla_require_ggplot2()
  if (!requireNamespace("sf", quietly = TRUE)) {
    rlang::abort("`plot_inla_grid()` requires the 'sf' package.")
  }

  target_args <- list(...)
  if (length(target_args) == 0) {
    rlang::abort("Must provide a target helper, such as `tree(VOLCFGRS)`.")
  }

  crs_obj <- .inla_resolve_crs(handler, estimator)
  prep <- .inla_prepare_data(handler, target_args, crs_obj)
  domain <- .inla_window_domain(handler, prep$data, crs_obj)
  grid <- .inla_build_grid(domain, grid_n = estimator@grid_n, grid_res = estimator@grid_res)

  tgt <- prep$targets[[1]]
  domain_sf <- sf::st_sf(geometry = domain)
  grid_df <- data.frame(x = grid$coords[, 1], y = grid$coords[, 2])

  p <- ggplot2::ggplot() +
    ggplot2::geom_sf(data = domain_sf, fill = NA, color = "grey30", linewidth = 0.6)

  if (show_grid) {
    p <- p + ggplot2::geom_point(
      data = grid_df,
      ggplot2::aes(x = .data[["x"]], y = .data[["y"]]),
      color = "grey70",
      size = 0.6,
      alpha = 0.6
    )
  }

  if (show_plots) {
    p <- p + ggplot2::geom_sf(
      data = prep$data,
      ggplot2::aes(color = .data[[tgt]]),
      size = 2
    )
  }

  p +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      title = sprintf("INLA Window & Prediction Grid (%s)", tgt),
      subtitle = sprintf("%d plots, %d grid points (%.0f acres)", nrow(prep$data), nrow(grid_df), grid$area_acres),
      color = tgt,
      x = NULL,
      y = NULL
    )
}

#' Plot Gaussian INLA Posterior Surface Over a Window
#'
#' Fits the Gaussian SPDE model from [pe_inla()][pe_inla] and plots the
#' interpolated posterior mean and/or posterior standard deviation across the
#' window prediction grid, annotated with parameter estimates and model RMSE.
#'
#' @param handler A [WindowHandler][WindowHandler-class] object.
#' @param ... A scope specifying the target to aggregate, e.g. `tree(VOLCFGRS)`.
#' @param estimator An [INLAEstimator][INLAEstimator-class] specification.
#' @param what Surface(s) to display: `"both"` (two-pane mean and SD, default),
#'   `"mean"`, or `"sd"`.
#' @param show_plots Logical; whether to overlay observed plot locations.
#'   Defaults to `FALSE`.
#' @param title Optional plot title. Defaults to an automatic title for the
#'   target variable.
#'
#' @return A `ggplot` (or `patchwork`) object.
#' @export
plot_inla_surface <- function(
  handler,
  ...,
  estimator = pe_inla(),
  what = c("both", "mean", "sd"),
  show_plots = FALSE,
  title = NULL
) {
  .inla_require_ggplot2()
  .inla_require_pkgs()
  what <- match.arg(what)

  target_args <- list(...)
  if (length(target_args) == 0) {
    rlang::abort("Must provide a target helper, such as `tree(VOLCFGRS)`.")
  }

  crs_obj <- .inla_resolve_crs(handler, estimator)
  prep <- .inla_prepare_data(handler, target_args, crs_obj)
  domain <- .inla_window_domain(handler, prep$data, crs_obj)
  grid <- .inla_build_grid(domain, grid_n = estimator@grid_n, grid_res = estimator@grid_res)

  tgt <- prep$targets[[1]]
  obs_coords <- sf::st_coordinates(prep$data)[, 1:2, drop = FALSE]
  dat <- sf::st_drop_geometry(prep$data)

  fit_res <- .inla_fit_gaussian_one(
    y = dat[[tgt]],
    obs_coords = obs_coords,
    domain = domain,
    grid_coords = grid$coords,
    area_acres = grid$area_acres,
    output = "mean",
    prior_range = estimator@prior_range,
    prior_sigma = estimator@prior_sigma,
    return_grid = TRUE
  )

  domain_sf <- sf::st_sf(geometry = domain)
  grid_sf <- sf::st_as_sf(fit_res$grid, coords = c("x", "y"), crs = crs_obj)

  make_pane <- function(col_name, pane_title, fill_label, option) {
    p <- ggplot2::ggplot() +
      ggplot2::geom_sf(
        data = grid_sf,
        ggplot2::aes(color = .data[[col_name]]),
        size = 1.6,
        shape = 15
      ) +
      ggplot2::geom_sf(data = domain_sf, fill = NA, color = "grey20", linewidth = 0.6) +
      ggplot2::scale_color_viridis_c(option = option)

    if (show_plots) {
      p <- p + ggplot2::geom_sf(
        data = prep$data,
        color = "black",
        size = 0.8,
        alpha = 0.5
      )
    }

    p +
      ggplot2::theme_minimal() +
      ggplot2::labs(
        title = pane_title,
        color = fill_label,
        x = NULL,
        y = NULL
      )
  }

  pr <- fit_res$params
  main_title <- if (is.null(title)) sprintf("INLA Gaussian Spatial Fit (%s)", tgt) else title
  sub_line <- sprintf(
    "Window mean = %.2f (SE = %.2f) | Total = %.2e (SE = %.2e) | RMSE = %.2f",
    fit_res$mean_est,
    fit_res$mean_se,
    fit_res$total_est,
    fit_res$total_se,
    fit_res$rmse
  )
  cap_line <- sprintf(
    "Parameters: intercept = %.2f, range = %.1f km, spatial SD = %.2f, obs SD = %.2f (n = %d plots, %d grid pts)",
    pr$intercept,
    pr$range_km,
    pr$spatial_sd,
    pr$obs_sd,
    nrow(dat),
    nrow(fit_res$grid)
  )

  if (what == "mean") {
    return(
      make_pane("mean", main_title, paste(tgt, "mean"), "viridis") +
        ggplot2::labs(subtitle = sub_line, caption = cap_line)
    )
  }
  if (what == "sd") {
    return(
      make_pane("sd", main_title, paste(tgt, "SD"), "magma") +
        ggplot2::labs(subtitle = sub_line, caption = cap_line)
    )
  }

  p_mean <- make_pane("mean", "Posterior Mean", "Mean", "viridis")
  p_sd <- make_pane("sd", "Prediction SD", "SD", "magma")

  if (requireNamespace("patchwork", quietly = TRUE)) {
    return(
      (p_mean | p_sd) +
        patchwork::plot_annotation(
          title = main_title,
          subtitle = sub_line,
          caption = cap_line
        )
    )
  }

  p_mean + ggplot2::labs(title = main_title, subtitle = sub_line, caption = cap_line)
}
