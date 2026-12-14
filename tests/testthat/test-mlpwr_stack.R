dat_from <- function(ns, k, sd_fun, voe = NULL, n_fail = 0L) {
  set.seed(1)
  lapply(ns, function(n) {
    y <- stats::rnorm(k, 0.8, sd_fun(n))
    if (n_fail > 0L) y[seq_len(n_fail)] <- voe
    list(x = n, y = y)
  })
}

test_that("smooth_noise returns one variance per design and opts in to all designs", {
  nf <- smooth_noise("assurance", value_on_error = -1)
  expect_true(isTRUE(attr(nf, "all_designs")))
  dat <- dat_from(c(100, 200, 400, 800), 20, function(n) 2 / sqrt(n))
  v <- nf(dat)
  expect_length(v, 4)
  expect_true(all(is.finite(v) & v > 0))
  # Larger n, smaller SD, smaller variance.
  expect_true(all(diff(v) < 0))
})

test_that("smooth_noise leaves the global RNG untouched", {
  nf <- smooth_noise("assurance", value_on_error = -1)
  dat <- dat_from(c(100, 200, 400, 800), 20, function(n) 2 / sqrt(n))
  set.seed(42)
  before <- .Random.seed
  nf(dat)
  expect_identical(.Random.seed, before)
})

test_that("smooth_noise drops failed replicates", {
  nf <- smooth_noise("mean", value_on_error = -1)
  clean <- dat_from(c(100, 200, 400), 20, function(n) 1 / sqrt(n))
  failed <- clean
  failed[[1]]$y <- c(failed[[1]]$y, rep(-1, 5))
  expect_equal(nf(failed), nf(clean))
})

test_that("smooth_noise works for designs above the integer seed range", {
  nf <- smooth_noise("assurance", value_on_error = -1)
  dat <- dat_from(c(2e5, 4e5, 8e5), 20, function(n) 2 / sqrt(n))
  expect_no_error(nf(dat))
})

test_that("mlpwr_off_cluster flags a pick away from the sampled designs", {
  design <- function(p) matrix(p, 1, 1)
  d <- c(
    lapply(c(50, 400, 120, 300), function(n) list(x = n, y = rep(0, 20))),
    lapply(c(200, 210, 220, 230), function(n) list(x = n, y = rep(0, 40)))
  )
  off <- mlpwr_off_cluster(list(dat = d, final = list(design = design(50))))
  expect_true(off$off)
  expect_equal(off$wmed, 210)
  on <- mlpwr_off_cluster(list(dat = d, final = list(design = design(215))))
  expect_false(on$off)
  # Fewer than 3 designs chosen by the search: nothing to compare with.
  few <- mlpwr_off_cluster(list(dat = d[1:6], final = list(design = design(50))))
  expect_false(few$off)
})

test_that("check_result flags an mlpwr answer on the lower bound", {
  evaluator <- list(failures = function() {
    data.frame(
      purpose = character(0), n = numeric(0), reps = integer(0),
      failed = integer(0), warnings = integer(0), first_error = character(0)
    )
  })
  output <- list(
    min_n = 100, perf_n = 0.8,
    search = list(bounds = c(100, 400), at_bound = "lower", flag_lower_bound = TRUE)
  )
  out <- suppressMessages(check_result(output, evaluator, 0.8, "mean", verify_reps = 0))
  expect_identical(out$status, "ok")
  expect_identical(out$diagnostics$flag, "lower_bound")

  output$search$at_bound <- NA_character_
  out <- check_result(output, evaluator, 0.8, "mean", verify_reps = 0)
  expect_true(is.na(out$diagnostics$flag))

  # Other engines are not flagged.
  output$search <- list(bounds = c(100, 400), at_bound = "lower")
  out <- suppressMessages(check_result(output, evaluator, 0.8, "mean", verify_reps = 0))
  expect_true(is.na(out$diagnostics$flag))
})

test_that("calculate_mlpwr switches the stage-1 plateau stop off", {
  seen <- NULL
  local_mocked_bindings(
    compute_start_sample_sizes = function(...) list(start_min_sample_size = 50),
    calculate_adaptive_bounds = function(...) {
      seen <<- list(...)$plateau_k
      list(min_sample_size = 50, max_sample_size = 100)
    },
    get_summaries = function(...) list(mean = 0.8),
    .package = "pmsims"
  )
  local_mocked_bindings(
    find.design = function(...) {
      list(
        dat = list(list(x = 50, y = c(0.79, 0.81))),
        fit = list(), boundaries = c(50, 100),
        final = list(design = matrix(60, 1, 1), power = 0.8),
        aggregate_fun = function(x) mean(x, na.rm = TRUE)
      )
    },
    .package = "mlpwr"
  )
  data_function <- function(n) data.frame(y = rep(0, n), x1 = rep(0, n))
  model_function <- function(data) NULL
  metric_function <- function(test_data, fit, model) 0.8
  attr(model_function, "model") <- "glm"
  attr(metric_function, "metric") <- "auc"
  suppressMessages(calculate_mlpwr(
    test_n = 100, n_reps_total = 20, n_reps_per = 5, se_final = NULL,
    min_sample_size = NULL, max_sample_size = NULL, target_performance = 0.75,
    c_statistic = 0.8, mean_or_assurance = "mean", n_init = 4, progress = FALSE,
    verbose = FALSE, data_function = data_function,
    model_function = model_function, metric_function = metric_function,
    value_on_error = 0.5
  ))
  expect_identical(seen, Inf)
})
