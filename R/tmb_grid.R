## Integration over one outer parameter of a TMB model --------------------------

#' Integrate Over One Outer Parameter of a TMB Model, for Developers
#'
#' Refine the joint Gaussian approximation to the posterior of a
#' model fitted with TMB, by integrating numerically over one scalar
#' "outer" parameter (a TMB fixed effect) whose Laplace-approximated
#' marginal posterior is poorly described by a normal distribution,
#' for instance because it is skewed. The other parameters are
#' Gaussian given that parameter.
#'
#' - `.tmb_grid()` profiles the Laplace-approximated marginal of the
#'   parameter on an adaptive grid: steps of `step` posterior
#'   standard deviations outwards from the mode, with the other outer
#'   parameters re-optimised (warm starts), until the log marginal
#'   has fallen by `drop` on each side. At each grid point it stores
#'   the joint Gaussian of the other free parameters given the
#'   parameter: their mode, and the factorisation of their precision
#'   (TMB's joint precision at that point, without the parameter's
#'   row and column).
#' - `.draws_tmb_grid()` makes draws: the parameter from the profiled
#'   marginal (a natural spline of the log density, by inverse CDF on
#'   a fine grid), and the other free parameters from the Gaussian
#'   given the parameter, with the mean interpolated linearly between
#'   the neighbouring grid points and the precision of the nearer
#'   one. Fixed parameters are copied.
#' - `.tmb_grid_check()` checks the linear approximation behind
#'   `.draws_tmb_grid()`. For `n` draws of the outer parameters, it
#'   compares the mean of the inner parameters (TMB's random effects)
#'   implied by the stored Gaussians with the inner mode that TMB
#'   finds at those values. The difference is measured in the
#'   Gaussian's conditional standard deviations: the root mean square
#'   of the whitened difference.
#'
#' `.tmb_grid()` and `.tmb_grid_check()` evaluate `f`, changing its
#' internal state; call them after the fit is complete, and free `f`
#' afterwards.
#'
#' @inheritParams fit_tmb
#' @param est,is_free,chol Point estimates, free parameters, and
#' factorisation of the precision matrix of the free parameters at
#' the mode, as returned by [.fit_tmb()].
#' @param par Name of a scalar outer parameter.
#' @param drop Fall in the log marginal at which the grid stops, on
#' each side of the mode. Default is `8`.
#' @param step Step between grid points, in posterior standard
#' deviations of the parameter under the Gaussian approximation.
#' Default is `0.5`.
#' @param max_steps Largest number of steps on each side. Default is
#' `30`.
#' @param keep_prec Whether to keep the conditional precision matrices
#' (needed by `.tmb_grid_check()`). Default is `TRUE`.
#' @param grid Output of `.tmb_grid()`.
#' @param n Number of draws.
#'
#' @returns
#' - `.tmb_grid()`: A list with elements `par`, `i_free` (position of
#'   the parameter among the free parameters), `value` (grid values),
#'   `log_marginal` (log marginal at the grid values, relative to
#'   its maximum), `mode` (matrix, one row per free parameter, one
#'   column per grid value), `chol` (list of factorisations), `prec`
#'   (list of precision matrices, or `NULL`), `is_random` (logical,
#'   one element per free parameter), and `secs`.
#' - `.draws_tmb_grid()`: A matrix with one row per value in
#'   `unlist(est)` and `n` columns.
#' - `.tmb_grid_check()`: A data frame with one row per draw, with
#'   columns `value` (the parameter) and `rms` (root mean square
#'   whitened difference in the inner parameters).
#'
#' @seealso [.fit_tmb()], [.draws_free_fixed()], [.tmb_outer_is()]
#'
#' @name tmb_grid
NULL


#' @rdname tmb_grid
#' @export
.tmb_grid <- function(f, est, is_free, chol, par, drop = 8, step = 0.5, max_steps = 30L,
                      keep_prec = TRUE, max_jitter = 1e-4) {
  rlang::check_installed("TMB")
  check_tmb_object(f)
  t_start <- Sys.time()
  i_outer <- which(names(f$par) == par)
  if (length(i_outer) != 1L)
    cli::cli_abort("{.arg par} must be the name of a scalar outer parameter.")
  val <- unlist(est)
  free <- val[is_free]
  n_free <- length(free)
  is_random <- seq_len(n_free) %in% f$env$random
  i_free <- which(!is_random)[[i_outer]]
  theta_hat <- free[!is_random]
  e <- numeric(n_free)
  e[[i_free]] <- 1
  sd <- sqrt(as.numeric(Matrix::solve(chol, e, system = "A"))[[i_free]])
  if (!is.finite(sd) || sd <= 0)
    cli::cli_abort("Internal error: posterior sd of {.val {par}} is not positive.")
  point_at <- function(value, rest) {
    theta <- theta_hat
    theta[[i_outer]] <- value
    if (length(theta) > 1L) {
      g <- function(r) {
        theta[-i_outer] <- r
        f$fn(theta)
      }
      gr <- function(r) {
        theta[-i_outer] <- r
        f$gr(theta)[-i_outer]
      }
      opt <- suppressWarnings(stats::nlminb(rest, objective = g, gradient = gr))
      theta[-i_outer] <- opt$par
    }
    h <- f$fn(theta)
    if (!is.finite(h))
      stop("non-finite marginal")
    sdr <- TMB::sdreport(f, par.fixed = theta, getJointPrecision = length(f$env$random) > 0L)
    if (length(f$env$random) > 0L)
      Q <- sdr$jointPrecision
    else
      Q <- methods::as(solve(sdr$cov.fixed), "CsparseMatrix")
    ## estimates only: as.list() also computes sds, which can be NaN
    ## away from the mode, with a warning; they are not used
    mode <- unlist(suppressWarnings(as.list(sdr, what = "Est")))[is_free]
    mode[[i_free]] <- value
    Q_rest <- Q[-i_free, -i_free, drop = FALSE]
    list(value = value,
         h = h,
         rest = theta[-i_outer],
         mode = mode,
         chol = .chol_prec(Q_rest, max_jitter = max_jitter),
         prec = if (keep_prec) Q_rest else NULL)
  }
  pt0 <- point_at(theta_hat[[i_outer]], theta_hat[-i_outer])
  pts <- list(pt0)
  for (direction in c(-1, 1)) {
    rest <- pt0$rest
    for (k in seq_len(max_steps)) {
      value <- pt0$value + direction * k * step * sd
      pt <- tryCatch(point_at(value, rest), error = function(e) NULL)
      if (is.null(pt))
        break
      pts <- c(pts, list(pt))
      rest <- pt$rest
      if (pt$h - pt0$h > drop)
        break
    }
  }
  if (length(pts) < 3L)
    cli::cli_abort("Could not profile the marginal of {.val {par}}: fewer than three grid points.")
  pts <- pts[order(vapply(pts, function(p) p$value, 0))]
  h <- vapply(pts, function(p) p$h, 0)
  list(par = par,
       i_free = i_free,
       value = vapply(pts, function(p) p$value, 0),
       log_marginal = -(h - min(h)),
       mode = do.call(cbind, lapply(pts, function(p) p$mode)),
       chol = lapply(pts, function(p) p$chol),
       prec = if (keep_prec) lapply(pts, function(p) p$prec) else NULL,
       is_random = is_random,
       secs = as.double(difftime(Sys.time(), t_start, units = "secs")))
}


#' @rdname tmb_grid
#' @export
.draws_tmb_grid <- function(grid, est, is_free, n) {
  check_n(n = n, nm_n = "n", min = 1L, max = NULL, divisible_by = NULL)
  n <- as.integer(n)
  val <- unlist(est)
  storage.mode(val) <- "double"
  value <- draws_grid_value(grid, n = n)
  pos <- grid_position(grid, value = value)
  i <- grid$i_free
  n_free <- sum(is_free)
  mean <- grid$mode[, pos$lower, drop = FALSE] * rep(1 - pos$t, each = n_free) +
    grid$mode[, pos$lower + 1L, drop = FALSE] * rep(pos$t, each = n_free)
  ans_free <- matrix(0, nrow = n_free, ncol = n)
  ans_free[i, ] <- value
  for (k in unique(pos$nearest)) {
    cols <- which(pos$nearest == k)
    noise <- .rmvnorm_prec_chol(n = length(cols), mean = rep(0, n_free - 1L), chol = grid$chol[[k]])
    ans_free[-i, cols] <- mean[-i, cols, drop = FALSE] + noise
  }
  ans <- matrix(val, nrow = length(val), ncol = n, dimnames = list(names(val), NULL))
  ans[is_free, ] <- ans_free
  ans
}


#' @rdname tmb_grid
#' @export
.tmb_grid_check <- function(f, grid, est, is_free, n = 20L) {
  rlang::check_installed("TMB")
  check_tmb_object(f)
  if (is.null(grid$prec))
    cli::cli_abort("{.arg grid} must be created with {.code keep_prec = TRUE}.")
  if (!any(grid$is_random))
    return(data.frame(value = numeric(), rms = numeric()))
  draws <- .draws_tmb_grid(grid, est = est, is_free = is_free, n = n)[is_free, , drop = FALSE]
  i <- grid$i_free
  is_random_rest <- grid$is_random[-i]
  is_outer <- !grid$is_random
  pos <- grid_position(grid, value = draws[i, ])
  n_free <- sum(is_free)
  chol_rr <- list()
  rms <- numeric(n)
  for (d in seq_len(n)) {
    k <- pos$nearest[[d]]
    t <- pos$t[[d]]
    m <- (1 - t) * grid$mode[, pos$lower[[d]]] + t * grid$mode[, pos$lower[[d]] + 1L]
    m_rest <- m[-i]
    P <- grid$prec[[k]]
    P_rr <- P[is_random_rest, is_random_rest, drop = FALSE]
    P_ro <- P[is_random_rest, !is_random_rest, drop = FALSE]
    key <- as.character(k)
    if (is.null(chol_rr[[key]]))
      chol_rr[[key]] <- .chol_prec(P_rr)
    x_rest <- draws[-i, d]
    o_dev <- x_rest[!is_random_rest] - m_rest[!is_random_rest]
    mean_a <- m_rest[is_random_rest] -
      as.numeric(Matrix::solve(chol_rr[[key]], P_ro %*% o_dev, system = "A"))
    f$fn(draws[is_outer, d])
    mode_b <- f$env$last.par[f$env$random]
    diff <- mean_a - mode_b
    rms[[d]] <- sqrt(as.numeric(crossprod(diff, P_rr %*% diff)) / length(diff))
  }
  data.frame(value = draws[i, ], rms = rms)
}


## Helpers ----------------------------------------------------------------------

#' Draw values of the grid parameter from its profiled marginal
#'
#' Natural spline of the log marginal, evaluated on a fine grid, then
#' inverse CDF by linear interpolation.
#'
#' @param grid Output of .tmb_grid()
#' @param n Number of draws
#'
#' @returns Numeric vector of length n
#'
#' @noRd
draws_grid_value <- function(grid, n) {
  sp <- stats::splinefun(grid$value, grid$log_marginal, method = "natural")
  fine <- seq(min(grid$value), max(grid$value), length.out = 4000L)
  dens <- exp(sp(fine) - max(sp(fine)))
  cdf <- c(0, cumsum((dens[-1L] + dens[-length(dens)]) / 2))
  cdf <- cdf / cdf[[length(cdf)]]
  u <- stats::runif(n)
  stats::approx(x = cdf, y = fine, xout = u, ties = "ordered")$y
}


#' Position of values on the grid
#'
#' @param grid Output of .tmb_grid()
#' @param value Values of the grid parameter
#'
#' @returns List with `lower` (index of the grid point below), `t`
#' (fraction of the way to the next point), and `nearest` (index of
#' the nearer grid point)
#'
#' @noRd
grid_position <- function(grid, value) {
  n_grid <- length(grid$value)
  lower <- findInterval(value, grid$value, all.inside = TRUE)
  t <- (value - grid$value[lower]) / (grid$value[lower + 1L] - grid$value[lower])
  t <- pmin(pmax(t, 0), 1)
  list(lower = lower,
       t = t,
       nearest = ifelse(t < 0.5, lower, lower + 1L))
}
