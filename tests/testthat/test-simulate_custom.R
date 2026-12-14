test_that("parse_inputs", {
  # Binary
  inputs <- parse_inputs(
    data_spec = list(
      type = "binary",
      args = list(
        n_signal_parameters = 5,
        noise_parameters = 5,
        predictor_type = "continuous",
        mu_lp = stats::qlogis(0.1),
        beta_signal = 0.1,
        baseline_prob = 0.1
      )
    ),
    metric = "auc",
    model = "glm"
  )
  expect_equal(length(inputs), 3)

  # Continuous

  inputs <- parse_inputs(
    data_spec = list(
      type = "continuous",
      args = list(
        n_signal_parameters = 5,
        noise_parameters = 5,
        predictor_type = "continuous",
        beta_signal = 0.1
      )
    ),
    metric = "r2",
    model = "lm"
  )
  expect_equal(length(inputs), 3)

  # Survival
  inputs <- parse_inputs(
    data_spec = list(
      type = "survival",
      args = list(
        n_signal_parameters = 5,
        noise_parameters = 5,
        predictor_type = "continuous",
        beta_signal = 0.1,
        baseline_hazard = 0.01,
        censoring_rate = 0.3
      )
    ),
    metric = "auc",
    model = "coxph"
  )
  expect_equal(length(inputs), 3)
})

test_that("simulate_custom", {
  set.seed(1234)
  data_opts <- list(
    type = "binary",
    args = list(
      n_signal_parameters = 5,
      noise_parameters = 0,
      predictor_type = "continuous",
      baseline_prob = 0.2,
      mu_lp = stats::qlogis(0.2),
      beta_signal = 0.5
    )
  )
  data_function <- default_data_generators(data_opts)
  outcome_type <- attr(data_function, "outcome")
  model_function <- default_model_generators(outcome_type, model = "glm")

  metric_function <- default_metric_generator(
    "auc",
    data_function
  )

  sim_results_mlpwr <- suppressWarnings(simulate_custom(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    target_performance = 0.73,
    c_statistic = 0.8,
    test_n = 2000,
    min_sample_size = 75,
    max_sample_size = 200,
    n_reps_total = 40,
    n_reps_per = 10,
    method = "mlpwr",
    verbose = FALSE
  ))

  expect_s3_class(sim_results_mlpwr, "pmsims")
  expect_true(is.numeric(sim_results_mlpwr$min_n))
  expect_gt(sim_results_mlpwr$min_n, 0)
  expect_true(is.list(sim_results_mlpwr$summaries))
  expect_equal(sim_results_mlpwr$mean_or_assurance, "assurance")
  expect_identical(sim_results_mlpwr$n_reps_total, 40)
  expect_identical(sim_results_mlpwr$n_reps_per, 10)
  expect_identical(sim_results_mlpwr$test_n, 2000)
  expect_identical(sim_results_mlpwr$method, "mlpwr")
  expect_identical(sim_results_mlpwr$min_sample_size, 75)
  expect_identical(sim_results_mlpwr$max_sample_size, 200)
  expect_identical(sim_results_mlpwr$c_statistic, 0.8)

  sim_results_mlpwr_bs <- suppressWarnings(simulate_custom(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    target_performance = 0.73,
    c_statistic = 0.8,
    test_n = 2000,
    min_sample_size = 75,
    max_sample_size = 200,
    n_reps_total = 40,
    n_reps_per = 10,
    method = "mlpwr-bs",
    verbose = FALSE
  ))

  expect_s3_class(sim_results_mlpwr_bs, "pmsims")
  expect_true(is.numeric(sim_results_mlpwr_bs$min_n))
  expect_gt(sim_results_mlpwr_bs$min_n, 0)
})

test_that("simulate_custom returns bisection history when verbose is TRUE", {
  set.seed(1234)
  data_opts <- list(
    type = "binary",
    args = list(
      n_signal_parameters = 5,
      noise_parameters = 0,
      predictor_type = "continuous",
      baseline_prob = 0.2,
      mu_lp = stats::qlogis(0.2),
      beta_signal = 0.5
    )
  )
  data_function <- default_data_generators(data_opts)
  outcome_type <- attr(data_function, "outcome")
  model_function <- default_model_generators(outcome_type, model = "glm")
  metric_function <- default_metric_generator("auc", data_function)

  sim_results_bisection <- suppressWarnings(simulate_custom(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    target_performance = 0.73,
    c_statistic = 0.8,
    test_n = 2000,
    min_sample_size = 75,
    max_sample_size = 200,
    n_reps_total = 40,
    n_reps_per = 10,
    method = "bisection",
    verbose = TRUE
  ))

  expect_true(is.list(sim_results_bisection$history))
  expect_true(length(sim_results_bisection$history) > 0)
})

test_that("simulate_custom can suppress the mlpwr progress bar", {
  set.seed(1234)
  data_opts <- list(
    type = "binary",
    args = list(
      n_signal_parameters = 5,
      noise_parameters = 0,
      predictor_type = "continuous",
      baseline_prob = 0.2,
      mu_lp = stats::qlogis(0.2),
      beta_signal = 0.5
    )
  )
  data_function <- default_data_generators(data_opts)
  outcome_type <- attr(data_function, "outcome")
  model_function <- default_model_generators(outcome_type, model = "glm")
  metric_function <- default_metric_generator("auc", data_function)

  capture_path <- tempfile(fileext = ".txt")
  old_sink <- sink.number(type = "output")
  capture <- file(capture_path, open = "wt")
  sink(capture, type = "output")
  on.exit(
    {
      if (sink.number(type = "output") > old_sink) {
        sink(type = "output")
      }
      if (inherits(try(close(capture), silent = TRUE), "try-error")) {
        invisible(NULL)
      }
      if (file.exists(capture_path)) {
        unlink(capture_path)
      }
    },
    add = TRUE
  )

  # Status updates are signalled as messages (stderr) so that they can be
  # suppressed; the progress bar is written to stdout.
  messages <- capture_messages(
    suppressWarnings(
      simulate_custom(
        data_function = data_function,
        model_function = model_function,
        metric_function = metric_function,
        target_performance = 0.73,
        c_statistic = 0.8,
        test_n = 2000,
        min_sample_size = 75,
        max_sample_size = 200,
        n_reps_total = 40,
        n_reps_per = 10,
        method = "mlpwr",
        progress = FALSE,
        verbose = FALSE
      )
    )
  )

  if (sink.number(type = "output") > old_sink) {
    sink(type = "output")
  }
  close(capture)
  output <- readLines(capture_path, warn = FALSE)

  # min_sample_size and max_sample_size define the search space, so the
  # adaptive first stage is skipped (see test-engines.R).
  expect_false(any(grepl("Estimating first stage", messages)))
  expect_true(any(grepl("Estimating second stage", messages)))
  expect_false(any(grepl("sims \\(", output)))
})

test_that("simulate_custom forwards options to every engine", {
  captured <- list()
  engine_output <- function() {
    list(
      min_n = 50,
      perf_n = 0.8,
      mlpwr_ds = NULL,
      summaries = list(),
      results = matrix(0.8, nrow = 1, dimnames = list("50", NULL))
    )
  }

  local_mocked_bindings(
    calculate_mlpwr = function(...) {
      captured$mlpwr <<- list(...)
      engine_output()
    },
    calculate_bisection = function(...) {
      captured$bisection <<- list(...)
      engine_output()
    },
    calculate_mlpwr_bs = function(...) {
      captured$mlpwr_bs <<- list(...)
      engine_output()
    },
    .package = "pmsims"
  )

  data_function <- function(n) data.frame(y = rep(0, n), x1 = rep(0, n))
  model_function <- function(data) NULL
  metric_function <- function(test_data, fit, model) 0.8
  attr(data_function, "outcome") <- "binary"
  attr(model_function, "model") <- "glm"
  attr(metric_function, "metric") <- "auc"

  common <- list(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    target_performance = 0.8,
    n_reps_total = 20,
    n_reps_per = 5
  )

  do.call(
    simulate_custom,
    c(common, list(method = "mlpwr", ci_perc = 0.9))
  )
  do.call(
    simulate_custom,
    c(common, list(method = "bisection", tol = 0.25))
  )
  do.call(
    simulate_custom,
    c(common, list(method = "mlpwr-bs", ci_perc = 0.85))
  )

  expect_identical(captured$mlpwr$ci_perc, 0.9)
  expect_identical(captured$bisection$tol, 0.25)
  expect_identical(captured$mlpwr_bs$ci_perc, 0.85)
})

test_that("resolve_value_on_error preserves current defaults and supports custom overrides", {
  builtin_metric <- function(test_data, fitted_model, model_name) 0.8
  attr(builtin_metric, "metric") <- "auc"

  custom_metric <- function(test_data, fitted_model, model_name) 0.8
  attr(custom_metric, "metric") <- "my_custom_metric"
  attr(custom_metric, "value_on_error") <- -Inf

  unknown_metric <- function(test_data, fitted_model, model_name) 0.8
  attr(unknown_metric, "metric") <- "my_other_metric"

  invalid_metric <- function(test_data, fitted_model, model_name) 0.8
  attr(invalid_metric, "value_on_error") <- c(0.1, 0.2)

  csse_metric <- function(test_data, fitted_model, model_name) -0.01
  attr(csse_metric, "metric") <- "csse"

  expect_identical(resolve_value_on_error(builtin_metric), 0.5)
  # CSSE is <= 0 with 0 perfect: a failed fit must score worse than any fit.
  expect_identical(resolve_value_on_error(csse_metric), -1)
  expect_identical(resolve_value_on_error(custom_metric), -Inf)
  expect_identical(resolve_value_on_error(unknown_metric), 0.5)
  expect_error(
    resolve_value_on_error(invalid_metric),
    'attr(metric_function, "value_on_error") must be a single non-missing numeric value.',
    fixed = TRUE
  )
})

test_that("simulate_custom rejects an invalid number of cores", {
  data_function <- function(n) data.frame(n = n)
  model_function <- function(d) d
  metric_function <- function(test_data, fit, model) 0.9
  attr(metric_function, "metric") <- "auc"
  for (cores in list(NA, 0, 1.5, c(1, 2), "2", NULL)) {
    expect_error(
      suppressMessages(simulate_custom(
        data_function,
        model_function,
        metric_function,
        target_performance = 0.8,
        cores = cores,
        progress = FALSE
      )),
      "single positive whole number"
    )
  }
})

# --- Fully custom workflows ---------------------------------------------------
# User-written data, model and metric functions with the documented
# function(n) / function(data) / function(test, fit, model) interfaces.

custom_lm_components <- function() {
  data_fun <- function(n) {
    x1 <- stats::rnorm(n)
    x2 <- stats::rnorm(n)
    x3 <- stats::rnorm(n)
    y <- (x1 + x2 + x3) / sqrt(3) + stats::rnorm(n)
    data.frame(y = y, x1 = x1, x2 = x2, x3 = x3)
  }
  model_fun <- function(dat) stats::lm(y ~ ., data = dat)
  metric_fun <- function(test_data, fit, model) {
    preds <- stats::predict(fit, newdata = test_data)
    unname(stats::coef(stats::lm(test_data$y ~ preds))[2])
  }
  attr(metric_fun, "metric") <- "calibration_slope"
  list(data = data_fun, model = model_fun, metric = metric_fun)
}

run_custom_lm <- function(..., seed = 1) {
  f <- custom_lm_components()
  set.seed(seed)
  suppressMessages(simulate_custom(
    data_function = f$data,
    model_function = f$model,
    metric_function = f$metric,
    target_performance = 0.9,
    n_reps_total = 120,
    n_reps_per = 20,
    test_n = 2000,
    verify_reps = 0,
    progress = FALSE,
    ...
  ))
}

test_that("a custom workflow runs without search bounds on every engine", {
  skip_on_cran()
  for (method in c("curve", "bisection", "mlpwr")) {
    out <- suppressWarnings(run_custom_lm(method = method))
    expect_s3_class(out, "pmsims")
    expect_true(is.finite(out$min_n), info = method)
    expect_gt(out$min_n, 10)
    expect_lt(out$min_n, 1000)
    expect_identical(out$outcome, "continuous")
    expect_identical(
      out$components,
      c(data = "custom", model = "custom", metric = "custom")
    )
  }
})

test_that("custom workflows are reproducible and do not depend on cores", {
  a <- run_custom_lm(seed = 1)
  b <- run_custom_lm(seed = 1)
  expect_identical(a$min_n, b$min_n)
  expect_identical(a$data, b$data)
  skip_on_os("windows")
  skip_on_cran()
  c2 <- run_custom_lm(seed = 1, cores = 2)
  expect_identical(a$min_n, c2$min_n)
  expect_identical(a$data, c2$data)
})

test_that("custom results print, summarise and plot without attributes", {
  f <- custom_lm_components()
  metric <- f$metric
  attr(metric, "metric") <- NULL
  set.seed(3)
  out <- suppressMessages(simulate_custom(
    data_function = f$data,
    model_function = f$model,
    metric_function = metric,
    target_performance = 0.9,
    n_reps_total = 100,
    test_n = 1000,
    verify_reps = 0,
    progress = FALSE
  ))
  text <- capture_pmsims_output(print(out))
  expect_match(text, "Performance")
  expect_match(text, "Custom")
  expect_no_error(capture_pmsims_output(summary(out)))
  pd <- plot(out, plot = FALSE)
  expect_true(nrow(pd$observed_data) > 0)
})

test_that("failing and non-finite replicates count as failures", {
  f <- custom_lm_components()
  # Fails below n = 40, and returns NA one time in five above it.
  flaky_model <- function(dat) {
    if (nrow(dat) < 40) {
      stop("too small")
    }
    stats::lm(y ~ ., data = dat)
  }
  flaky_metric <- function(test_data, fit, model) {
    if (stats::runif(1) < 0.2) {
      return(NA_real_)
    }
    f$metric(test_data, fit, model)
  }
  attr(flaky_metric, "metric") <- "calibration_slope"
  set.seed(4)
  out <- suppressWarnings(suppressMessages(simulate_custom(
    data_function = f$data,
    model_function = flaky_model,
    metric_function = flaky_metric,
    target_performance = 0.9,
    n_reps_total = 160,
    test_n = 1000,
    verify_reps = 0,
    progress = FALSE
  )))
  reps <- out$diagnostics$replicates
  expect_gt(out$diagnostics$failed_replicates, 0L)
  expect_true(any(reps$first_error == "too small", na.rm = TRUE))
  expect_true(all(reps$failed[reps$n < 40] == reps$reps[reps$n < 40]))

  always_fails <- function(dat) stop("cannot fit")
  set.seed(4)
  expect_warning(
    failed <- suppressMessages(simulate_custom(
      data_function = f$data,
      model_function = always_fails,
      metric_function = f$metric,
      target_performance = 0.9,
      n_reps_total = 100,
      test_n = 1000,
      progress = FALSE
    )),
    "cannot fit"
  )
  expect_identical(failed$status, "replicates_failed")
  expect_true(is.na(failed$min_n))
})

test_that("simulate_custom validates its components and target", {
  f <- custom_lm_components()
  expect_error(
    simulate_custom(NULL, f$model, f$metric, target_performance = 0.9),
    "data_function"
  )
  expect_error(
    simulate_custom(1, f$model, f$metric, target_performance = 0.9),
    "must be a function"
  )
  expect_error(
    simulate_custom(f$data, 42, f$metric, target_performance = 0.9),
    "model_function"
  )
  expect_error(
    simulate_custom(f$data, f$model, f$metric, target_performance = "high"),
    "single number"
  )
  # A data frame is synthesised (see test-data_from.R), so a dataset without
  # predictors is reported as such.
  skip_if_not_installed("synthpop")
  expect_error(
    suppressMessages(simulate_custom(
      data.frame(y = 1),
      f$model,
      f$metric,
      target_performance = 0.9
    )),
    "no predictor columns"
  )
})

test_that("start values use the outcome of custom data", {
  binary_data <- function(n) {
    x <- stats::rnorm(n)
    data.frame(y = stats::rbinom(n, 1, stats::plogis(-1 + x)), x = x)
  }
  auc <- function(test, fit, model) 0.7
  attr(auc, "metric") <- "auc"
  # Untagged custom data have no heuristic: the generic start value.
  untagged <- compute_start_sample_sizes(
    binary_data,
    auc,
    target_performance = 0.7,
    mean_or_assurance = "mean"
  )
  expect_true(is.na(untagged$start_max_sample_size))
  # Tagged as binary (as simulate_custom() does), the prevalence is probed
  # and the binary AUC heuristic applies.
  attr(binary_data, "outcome") <- "binary"
  tagged <- compute_start_sample_sizes(
    binary_data,
    auc,
    target_performance = 0.7,
    mean_or_assurance = "mean"
  )
  expect_false(is.na(tagged$start_max_sample_size))
  # A calibration-slope target without the anticipated C-statistic falls back
  # to the generic start rather than failing.
  slope <- auc
  attr(slope, "metric") <- "calibration_slope"
  expect_no_error(
    fallback <- compute_start_sample_sizes(
      binary_data,
      slope,
      target_performance = 0.9,
      mean_or_assurance = "assurance"
    )
  )
  expect_true(is.na(fallback$start_max_sample_size))
})
