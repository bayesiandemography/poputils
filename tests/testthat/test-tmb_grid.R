## .tmb_grid(), .draws_tmb_grid(), .tmb_grid_check()

test_that("generics refine_fit() and is_refined() dispatch", {
  x <- structure(list(), class = "testmod")
  expect_error(refine_fit(x), "no applicable method")
  expect_error(is_refined(x), "no applicable method")
})

test_that("with an exactly Gaussian posterior, the grid reproduces the Gaussian", {
  map <- list(log_sd_u = factor(NA), log_sd_y = factor(NA))
  f <- make_tmb_test_f(map = map)
  fitted <- .fit_tmb(f, map = map)
  grid <- .tmb_grid(f, est = fitted$est, is_free = fitted$is_free, chol = fitted$chol, par = "mu")
  ## log marginal quadratic: -(mu - mu_hat)^2 / (2 sd^2)
  e <- c(1, rep(0, sum(fitted$is_free) - 1L))
  sd <- sqrt(as.numeric(Matrix::solve(fitted$prec, e))[[1L]])
  mu_hat <- fitted$est$mu
  expect_equal(grid$log_marginal, -(grid$value - mu_hat)^2 / (2 * sd^2), tolerance = 1e-5)
  expect_true(min(grid$log_marginal) < -8)
  expect_identical(grid$i_free, 1L)
  ## draws: mean and covariance as the joint Gaussian
  set.seed(1)
  x <- .draws_tmb_grid(grid, est = fitted$est, is_free = fitted$is_free, n = 20000)
  y <- .draws_free_fixed(est = fitted$est, is_free = fitted$is_free, chol = fitted$chol, n = 20000)
  expect_identical(dim(x), dim(y))
  expect_equal(rowMeans(x), rowMeans(y), tolerance = 0.01)
  expect_equal(apply(x, 1L, sd)[fitted$is_free], apply(y, 1L, sd)[fitted$is_free], tolerance = 0.03)
  expect_identical(x[!fitted$is_free, 1L], unlist(fitted$est)[!fitted$is_free])
  ## check: the linear approximation is exact
  set.seed(2)
  chk <- .tmb_grid_check(f, grid = grid, est = fitted$est, is_free = fitted$is_free, n = 10)
  expect_identical(names(chk), c("value", "rms"))
  expect_true(all(chk$rms < 1e-4))
  TMB::FreeADFun(f)
})

test_that("draws of the grid parameter follow the profiled marginal, with a skewed marginal", {
  map <- list(log_sd_y = factor(NA))
  f <- make_tmb_test_f(map = map)
  fitted <- .fit_tmb(f, map = map)
  grid <- .tmb_grid(f, est = fitted$est, is_free = fitted$is_free, chol = fitted$chol,
                    par = "log_sd_u")
  expect_true(all(diff(grid$value) > 0))
  expect_equal(max(grid$log_marginal), 0)
  expect_true(grid$log_marginal[[1L]] < -8 || grid$log_marginal[[length(grid$value)]] < -8)
  set.seed(3)
  x <- .draws_tmb_grid(grid, est = fitted$est, is_free = fitted$is_free, n = 20000)
  value <- x["log_sd_u", ]
  ## compare the draws' distribution with the profiled density
  sp <- stats::splinefun(grid$value, grid$log_marginal, method = "natural")
  fine <- seq(min(grid$value), max(grid$value), length.out = 2000)
  dens <- exp(sp(fine))
  mean_profile <- sum(fine * dens) / sum(dens)
  expect_equal(mean(value), mean_profile, tolerance = 0.01)
  ## inner parameters given the grid parameter: means interpolated
  expect_true(all(is.finite(x)))
  set.seed(4)
  chk <- .tmb_grid_check(f, grid = grid, est = fitted$est, is_free = fitted$is_free, n = 10)
  expect_true(all(is.finite(chk$rms)))
  expect_true(all(chk$rms < 0.5))
  TMB::FreeADFun(f)
})

test_that(".tmb_grid() checks 'par', and .tmb_grid_check() needs the precisions", {
  map <- list(log_sd_u = factor(NA), log_sd_y = factor(NA))
  f <- make_tmb_test_f(map = map)
  fitted <- .fit_tmb(f, map = map)
  expect_error(.tmb_grid(f, est = fitted$est, is_free = fitted$is_free, chol = fitted$chol, par = "u"),
               "scalar outer parameter")
  grid <- .tmb_grid(f, est = fitted$est, is_free = fitted$is_free, chol = fitted$chol, par = "mu",
                    keep_prec = FALSE)
  expect_null(grid$prec)
  expect_error(.tmb_grid_check(f, grid = grid, est = fitted$est, is_free = fitted$is_free),
               "keep_prec")
  TMB::FreeADFun(f)
})

test_that("grid_position() locates values between grid points", {
  grid <- list(value = c(0, 1, 2))
  pos <- grid_position(grid, value = c(0, 0.2, 0.7, 1.5, 2))
  expect_identical(pos$lower, c(1L, 1L, 1L, 2L, 2L))
  expect_equal(pos$t, c(0, 0.2, 0.7, 0.5, 1))
  expect_identical(pos$nearest, c(1L, 1L, 2L, 3L, 3L))
})
