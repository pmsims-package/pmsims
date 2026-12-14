test_that("get_perf computes means and quantiles and validates inputs", {
  results <- matrix(
    c(0.6, 0.7, 0.8, 0.7, 0.8, 0.9),
    nrow = 2,
    byrow = TRUE
  )

  expect_equal(get_perf(results, mean = TRUE), c(0.7, 0.8))
  expect_equal(get_perf(results, p = 0.5), c(0.7, 0.8))
  expect_error(
    get_perf(results),
    "Either p or mean must be specified",
    fixed = TRUE
  )
})

test_that("get_summaries returns named summary vectors", {
  results <- matrix(
    c(0.6, 0.7, 0.8, 0.7, 0.8, 0.9),
    nrow = 2,
    byrow = TRUE
  )

  summaries <- get_summaries(results)

  expect_named(
    summaries,
    c(
      "mean_performance",
      "median_performance",
      "quant20_performance",
      "quant5_performance",
      "quant95_performance"
    )
  )
  expect_equal(length(summaries$mean_performance), 2)
})

test_that("adaptive_startvalues falls back when no interval crosses the target", {
  low_output <- list(
    track_bisection = list(
      list(x = 100, y = c(0.50, 0.52, 0.53)),
      list(x = 150, y = c(0.54, 0.55, 0.56))
    )
  )

  adaptive <- adaptive_startvalues(
    output = low_output,
    aggregate_fun = function(x) mean(x, na.rm = TRUE),
    var_bootstrap = function(x) stats::var(x) / max(1, length(x)),
    target = 0.8
  )

  expect_equal(adaptive$min_value, 150)
  expect_equal(adaptive$max_value, 180)
})

test_that("calculate_adaptive_bounds finds bounds in mean mode", {
  data_function <- function(n) {
    data.frame(y = seq_len(n))
  }
  model_function <- function(data) {
    list(n = nrow(data))
  }
  attr(model_function, "model") <- "glm"
  metric_function <- function(data, fit, model) {
    fit$n / 100
  }

  output <- calculate_adaptive_bounds(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    value_on_error = -1,
    start_n = 20,
    test_n = 10,
    n_reps_per = 3,
    n_reps_total = 12,
    target_performance = 0.6,
    threshold = 0,
    mean_or_assurance = "mean",
    verbose = FALSE
  )

  expect_equal(output$min_sample_size, 40)
  expect_equal(output$max_sample_size, 80)
  expect_length(output$track, 3)
})

test_that("calculate_adaptive_bounds uses the fallback value on repeated errors", {
  data_function <- function(n) {
    data.frame(y = seq_len(n))
  }
  model_function <- function(data) {
    stop("boom")
  }
  attr(model_function, "model") <- "glm"
  metric_function <- function(data, fit, model) {
    0.5
  }

  output <- calculate_adaptive_bounds(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    value_on_error = 0.1,
    start_n = 10,
    test_n = 10,
    n_reps_per = 2,
    n_reps_total = 4,
    target_performance = 0.5,
    threshold = 0,
    mean_or_assurance = "assurance",
    verbose = FALSE
  )

  expect_equal(output$track[[1]]$performance, 0.1)
})

test_that("calculate_adaptive_bounds uses the fallback value for non-finite metrics", {
  data_function <- function(n) {
    data.frame(y = seq_len(n))
  }
  model_function <- function(data) {
    list(n = nrow(data))
  }
  attr(model_function, "model") <- "glm"
  # Fails without raising an error, like a calibration slope on constant
  # predictions. Returning NA must not drop the replicate from the summary.
  metric_function <- function(data, fit, model) {
    NA_real_
  }

  output <- calculate_adaptive_bounds(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    value_on_error = 0.1,
    start_n = 10,
    test_n = 10,
    n_reps_per = 2,
    n_reps_total = 4,
    target_performance = 0.5,
    threshold = 0,
    mean_or_assurance = "assurance",
    verbose = FALSE
  )

  expect_equal(output$track[[1]]$performance, 0.1)
  expect_equal(output$track[[1]]$raw, c(0.1, 0.1))
})

test_that("metric_or_fallback keeps single finite values only", {
  expect_identical(metric_or_fallback(0.8, -1), 0.8)
  expect_identical(metric_or_fallback(NA_real_, -1), -1)
  expect_identical(metric_or_fallback(NaN, -1), -1)
  expect_identical(metric_or_fallback(Inf, -1), -1)
  expect_identical(metric_or_fallback(numeric(0), -1), -1)
  expect_identical(metric_or_fallback(c(0.1, 0.2), -1), -1)
  expect_identical(metric_or_fallback(NULL, -1), -1)
})

test_that("calculate_adaptive_bounds errors clearly on non-finite summaries", {
  data_function <- function(n) {
    data.frame(y = seq_len(n))
  }
  model_function <- function(data) {
    list(n = nrow(data))
  }
  attr(model_function, "model") <- "glm"
  metric_function <- function(data, fit, model) {
    NA_real_
  }

  expect_error(
    calculate_adaptive_bounds(
      data_function = data_function,
      model_function = model_function,
      metric_function = metric_function,
      value_on_error = NA_real_,
      start_n = 10,
      test_n = 10,
      n_reps_per = 2,
      n_reps_total = 4,
      target_performance = 0.5,
      threshold = 0,
      mean_or_assurance = "mean",
      verbose = FALSE
    ),
    "Adaptive start value search produced a non-finite performance summary at n = 10",
    fixed = TRUE
  )
})

test_that("compute_start_sample_sizes covers binary continuous and survival branches", {
  auc_metric <- make_metric_stub("auc")
  slope_metric <- make_metric_stub("calibration_slope")
  cindex_metric <- make_metric_stub("cindex")

  binary <- compute_start_sample_sizes(
    data_function = make_binary_data_function(baseline_prob = 0.2),
    metric_function = slope_metric,
    target_performance = 0.9,
    c_statistic = 0.65,
    mean_or_assurance = "assurance"
  )
  expect_equal(binary$start_max_sample_size, 5 * binary$start_min_sample_size)

  binary_auc <- compute_start_sample_sizes(
    data_function = make_binary_data_function(baseline_prob = 0.3),
    metric_function = auc_metric,
    target_performance = 0.75,
    c_statistic = 0.75,
    mean_or_assurance = "mean"
  )
  expect_equal(binary_auc$start_max_sample_size, 100 * binary_auc$npar)

  continuous <- compute_start_sample_sizes(
    data_function = make_continuous_data_function(),
    metric_function = slope_metric,
    target_performance = 0.9,
    mean_or_assurance = "mean"
  )
  expect_equal(continuous$start_max_sample_size, 100 * continuous$npar)

  continuous_r2 <- compute_start_sample_sizes(
    data_function = make_continuous_data_function(),
    metric_function = make_metric_stub("r2"),
    target_performance = 0.5,
    mean_or_assurance = "mean"
  )
  expect_equal(continuous_r2$start_max_sample_size, 200 * continuous_r2$npar)

  custom_metric <- function(data, fit, model) 0.8
  custom <- compute_start_sample_sizes(
    data_function = make_continuous_data_function(),
    metric_function = custom_metric,
    target_performance = 0.5,
    mean_or_assurance = "mean"
  )
  expect_null(custom$metric_used)
  expect_equal(custom$start_min_sample_size, 10 * custom$npar)
  expect_true(is.na(custom$start_max_sample_size))

  survival <- compute_start_sample_sizes(
    data_function = make_survival_data_function(censoring_rate = 0.3),
    metric_function = cindex_metric,
    target_performance = 0.75,
    mean_or_assurance = "mean"
  )
  expect_equal(survival$start_max_sample_size, 100 * survival$npar)
})

test_that("compute_start_sample_sizes validates data function metadata", {
  bad_data_function <- function(n, baseline_prob = 2) {
    data.frame(y = seq_len(n), x = seq_len(n))
  }
  attr(bad_data_function, "outcome") <- "binary"

  expect_error(
    compute_start_sample_sizes(
      data_function = bad_data_function,
      metric_function = make_metric_stub("auc"),
      target_performance = 0.75
    ),
    "baseline_prob must be between 0 and 1",
    fixed = TRUE
  )
})

test_that("get_min_sample_size warns on invalid prevalence inputs", {
  expect_warning(
    binary_n <- get_min_sample_size(
      npar = 4,
      prevalence = NULL,
      c_stat = 0.7,
      epv_value = 10,
      outcome_type = "binary"
    ),
    "Prevalence not provided or invalid; assuming 50% events.",
    fixed = TRUE
  )
  expect_true(binary_n > 0)

  expect_warning(
    survival_n <- get_min_sample_size(
      npar = 4,
      prevalence = NULL,
      c_stat = 0.7,
      epv_value = 10,
      outcome_type = "survival"
    ),
    "Event proportion not provided; assuming 50% events.",
    fixed = TRUE
  )
  expect_true(survival_n > 0)
})

# Out-of-reach stop (reach_rule): performance is a known function of n plus
# noise, so whether the target can be reached is known.
reach_ladder <- function(perf, target, rule, sd = 0.01) {
  data_function <- function(n) data.frame(y = seq_len(n))
  model_function <- function(data) list(n = nrow(data))
  attr(model_function, "model") <- "glm"
  metric_function <- function(data, fit, model) {
    p <- perf(fit$n)
    if (sd > 0 && p != 0.5) p + stats::rnorm(1, 0, sd) else p
  }
  set.seed(11)
  calculate_adaptive_bounds(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    value_on_error = 0,
    start_n = 40,
    test_n = 10,
    n_reps_per = 20,
    n_reps_total = 600,
    target_performance = target,
    threshold = 0.0001,
    mean_or_assurance = "assurance",
    plateau_k = Inf,
    verbose = FALSE,
    reach_rule = rule
  )
}
top_n <- function(out) max(vapply(out$track, `[[`, numeric(1), "n"))

test_that("an unreachable target stops the ladder early, by either rule", {
  flat <- function(n) 0.70 - 2 / sqrt(n)
  for (rule in c("curve", "gap_gain")) {
    out <- reach_ladder(flat, target = 0.9, rule = rule)
    expect_true(out$stop_reason %in% c("ceiling_below_target", "beyond_max_n", "gap_gain"))
    expect_false(is.null(out$reach_status))
    expect_lt(top_n(out), 1e5)
  }
  none <- reach_ladder(flat, target = 0.9, rule = "none")
  expect_null(none$reach_status)
  expect_gt(top_n(none), 1e5)
})

test_that("a target reached far out is not called unreachable", {
  # The 20th percentile crosses 0.78 near n = 30,000.
  slow <- function(n) 0.80 - 2 / sqrt(n)
  for (rule in c("curve", "gap_gain")) {
    out <- reach_ladder(slow, target = 0.78, rule = rule)
    expect_null(out$reach_status)
    expect_identical(out$stop_reason, "target_bracketed")
  }
})

test_that("a model that predicts a constant at small n is not called unreachable", {
  # Performance exactly 0.5 with no spread until n = 320, then a jump, as for
  # xgboost whose min_child_weight allows no split in small samples.
  step <- function(n) if (n < 320) 0.5 else 0.8 - 1 / sqrt(n)
  for (rule in c("curve", "gap_gain")) {
    out <- reach_ladder(step, target = 0.75, rule = rule)
    expect_null(out$reach_status)
    expect_identical(out$stop_reason, "target_bracketed")
  }
})
