# Built-in component constructors, and mixing built-in and custom components
# in simulate_custom().

# Small, fast settings for end-to-end runs.
quick_custom <- function(...) {
  simulate_custom(
    ...,
    n_reps_total = 120,
    n_reps_per = 20,
    test_n = 2000,
    verify_reps = 0,
    progress = FALSE
  )
}

custom_binary_data <- function(n) {
  X <- matrix(stats::rnorm(n * 4), n)
  data.frame(y = stats::rbinom(n, 1, stats::plogis(X %*% rep(0.6, 4))), X)
}

custom_survival_data <- function(n) {
  X <- matrix(stats::rnorm(n * 3), n)
  t <- stats::rexp(n, exp(X %*% rep(0.5, 3)))
  cens <- stats::rexp(n, 0.5)
  data.frame(time = pmin(t, cens), event = as.numeric(t <= cens), X)
}

custom_continuous_data <- function(n) {
  X <- matrix(stats::rnorm(n * 3), n)
  data.frame(y = drop(X %*% c(1, 1, 1)) / sqrt(3) + stats::rnorm(n), X)
}

# --- Constructors -----------------------------------------------------------

test_that("pmsims_model returns the built-in model with its outcome", {
  m <- pmsims_model("glm")
  expect_true(is.function(m))
  expect_identical(attr(m, "model"), "glm")
  expect_identical(attr(m, "outcome"), "binary")
  expect_s3_class(m, "pmsims_component")
  expect_identical(
    attr(pmsims_model("lasso", "survival"), "outcome"),
    "survival"
  )
  expect_error(pmsims_model("lasso"), "Set `outcome`")
  expect_error(pmsims_model("glm", "continuous"), "no built-in model")
  expect_error(pmsims_model("nnet"), "not a built-in model")
  expect_error(pmsims_model("glm", "count"), "must be one of")
})

test_that("pmsims_metric returns the built-in metric and its direction", {
  m <- pmsims_metric("r2")
  expect_identical(attr(m, "outcome"), "continuous")
  expect_identical(attr(m, "metric"), "r2")
  expect_true(attr(m, "higher_is_better"))
  expect_false(attr(pmsims_metric("brier_score"), "higher_is_better"))
  expect_error(pmsims_metric("auc"), "Set `outcome`")
  expect_error(pmsims_metric("rmse", "continuous"), "not a built-in metric")
})

test_that("pmsims_data matches the generator the wrappers build", {
  set.seed(1)
  gen <- pmsims_data(
    "binary",
    signal_parameters = 4,
    outcome_prevalence = 0.3,
    maximum_achievable_cstatistic = 0.75
  )
  expect_identical(attr(gen, "outcome"), "binary")
  expect_identical(attr(gen, "maximum_achievable_performance"), 0.75)
  d <- gen(50)
  expect_named(d, c("y", paste0("x", 1:4)))
  expect_error(
    pmsims_data("binary", signal_parameters = 4, outcome_prevalence = 0.3),
    "maximum_achievable_cstatistic"
  )
  expect_error(
    pmsims_data(
      "survival",
      signal_parameters = 4,
      maximum_achievable_cindex = 0.7
    ),
    "censoring_rate"
  )
})

test_that("components print a short description", {
  expect_output(
    print(pmsims_model("glm")),
    "built-in model Logistic regression"
  )
  expect_output(print(pmsims_metric("cindex")), "survival outcome")
})

test_that("pmsims_predict gives predictions on the metric scale", {
  set.seed(2)
  d <- custom_binary_data(300)
  fit <- pmsims_model("glm")(d)
  p <- pmsims_predict(fit, d, "glm", "binary")
  expect_length(p, 300)
  expect_true(all(p >= 0 & p <= 1))
  expect_equal(p, unname(stats::fitted(fit)), tolerance = 1e-8)

  s <- custom_survival_data(300)
  cox <- pmsims_model("coxph")(s)
  lp <- pmsims_predict(cox, s, "coxph", "survival")
  expect_equal(lp, unname(stats::predict(cox, type = "lp")), tolerance = 1e-8)
})

# --- Resolution -------------------------------------------------------------

test_that("character shorthand resolves to built-in components", {
  r <- suppressMessages(resolve_components(custom_binary_data, "glm", "auc"))
  expect_identical(r$outcome, "binary")
  expect_identical(attr(r$model_function, "model"), "glm")
  expect_identical(attr(r$metric_function, "metric"), "auc")
  expect_identical(
    r$builtin,
    c(data = FALSE, model = TRUE, metric = TRUE)
  )
  expect_identical(attr(r$data_function, "outcome"), "binary")
})

test_that("the outcome is inferred from the data and reported", {
  expect_message(
    resolve_components(custom_survival_data, "coxph", "cindex"),
    "survival, from the data"
  )
  expect_message(
    resolve_components(custom_continuous_data, "lm", "r2"),
    "continuous, from the data"
  )
  # No message when the outcome is given.
  expect_no_message(
    resolve_components(custom_binary_data, "glm", "auc", outcome = "binary")
  )
  # Fully custom components need no outcome, and get no message.
  expect_no_message(
    resolve_components(custom_binary_data, function(d) 1, function(...) 1)
  )
})

test_that("components for different outcomes are rejected", {
  tagged <- custom_binary_data
  attr(tagged, "outcome") <- "binary"
  expect_error(
    resolve_components(tagged, pmsims_model("lm"), "auc"),
    "different outcome types"
  )
  # Untagged data take the model's outcome, so the metric must exist for it.
  expect_error(
    resolve_components(custom_binary_data, pmsims_model("lm"), "auc"),
    "no built-in metric \"auc\" for continuous"
  )
  expect_error(
    resolve_components(custom_binary_data, "glm", "auc", outcome = "survival"),
    "different outcome types|no built-in model"
  )
})

test_that("custom data are checked against built-in models and metrics", {
  no_y <- function(n) data.frame(outcome = stats::rbinom(n, 1, 0.5), x = 1)
  expect_error(
    resolve_components(no_y, "glm", "auc", outcome = "binary"),
    "no column \"y\""
  )
  not_01 <- function(n) {
    data.frame(y = sample(1:2, n, TRUE), x = stats::rnorm(n))
  }
  expect_error(
    resolve_components(not_01, "glm", "auc", outcome = "binary"),
    "coded 0/1"
  )
  factors <- function(n) {
    data.frame(y = stats::rbinom(n, 1, 0.5), x = factor(sample(1:3, n, TRUE)))
  }
  expect_error(
    suppressMessages(resolve_components(factors, "lasso", "auc")),
    "needs numeric predictors"
  )
  # glm handles factors itself.
  expect_no_error(suppressMessages(resolve_components(factors, "glm", "auc")))
  matrix_data <- function(n) as.matrix(custom_binary_data(n))
  expect_error(
    resolve_components(matrix_data, "glm", "auc", outcome = "binary"),
    "return a data frame"
  )
  failing <- function(n) stop("no data")
  expect_error(
    resolve_components(failing, "glm", "auc", outcome = "binary"),
    "failed when called"
  )
})

test_that("custom models scored by built-in metrics are wrapped", {
  probit <- function(d) stats::glm(y ~ ., data = d, family = binomial("probit"))
  r <- suppressMessages(resolve_components(custom_binary_data, probit, "auc"))
  expect_identical(attr(r$model_function, "model"), "custom")
  set.seed(3)
  d <- custom_binary_data(400)
  fit <- r$model_function(d)
  expect_s3_class(fit, "pmsims_custom_fit")
  p <- predict_custom(d[-1], NULL, fit, "custom", type = "response")
  expect_equal(p, unname(stats::fitted(fit$fit)), tolerance = 1e-8)
  link <- predict_custom(d[-1], NULL, fit, "custom", type = "link")
  expect_equal(link, stats::qlogis(p), tolerance = 1e-6)
  expect_true(is.finite(r$metric_function(d, fit, "custom")))

  # A custom metric gets the model's own fit.
  r2 <- suppressMessages(
    resolve_components(custom_binary_data, probit, function(...) 1)
  )
  expect_identical(r2$model_function, probit)
})

test_that("a custom model's predict attribute is used and checked", {
  constant <- function(d) list()
  attr(constant, "predict") <- function(fit, newdata) rep(0.5, nrow(newdata))
  fit <- wrap_custom_model(constant, "binary")(NULL)
  expect_identical(
    predict_custom_fit(fit, data.frame(x = 1:3), "response"),
    rep(0.5, 3)
  )

  attr(constant, "predict") <- function(fit, newdata) 1:2
  fit <- wrap_custom_model(constant, "binary")(NULL)
  expect_error(
    predict_custom_fit(fit, data.frame(x = 1:3), "response"),
    "one value per row"
  )

  attr(constant, "predict") <- function(fit, newdata) rep(2, nrow(newdata))
  fit <- wrap_custom_model(constant, "binary")(NULL)
  expect_error(
    predict_custom_fit(fit, data.frame(x = 1:3), "response"),
    "between 0 and 1"
  )

  no_predict <- function(d) structure(list(), class = "no_predict_method")
  fit <- wrap_custom_model(no_predict, "binary")(NULL)
  expect_error(
    predict_custom_fit(fit, data.frame(x = 1:3), "response"),
    "attr\\(model_function, \"predict\"\\)"
  )

  attr(constant, "predict") <- "not a function"
  expect_error(wrap_custom_model(constant, "binary"), "must be a function")
})

# --- End to end -------------------------------------------------------------

test_that("built-in data, custom model and built-in metric run end to end", {
  set.seed(4)
  gen <- pmsims_data(
    "binary",
    signal_parameters = 4,
    outcome_prevalence = 0.3,
    maximum_achievable_cstatistic = 0.8
  )
  probit <- function(d) stats::glm(y ~ ., data = d, family = binomial("probit"))
  out <- quick_custom(
    data_function = gen,
    model_function = probit,
    metric_function = "auc",
    target_performance = 0.76,
    mean_or_assurance = "mean"
  )
  expect_identical(out$status, "ok")
  expect_identical(out$outcome, "binary")
  expect_identical(out$diagnostics$failed_replicates, 0L)
  expect_identical(
    out$components,
    c(data = "built-in", model = "custom", metric = "built-in")
  )
  expect_match(capture_pmsims_output(print(out)), "Custom")
})

test_that("a custom metric can score a built-in model with pmsims_predict", {
  my_auc <- function(test, fit, model) {
    rank_auc(test$y, pmsims_predict(fit, test, model, "binary"))
  }
  attr(my_auc, "metric") <- "auc"
  set.seed(5)
  custom <- quick_custom(
    data_function = custom_binary_data,
    model_function = "glm",
    metric_function = my_auc,
    target_performance = 0.75,
    mean_or_assurance = "mean",
    outcome = "binary"
  )
  set.seed(5)
  builtin <- quick_custom(
    data_function = custom_binary_data,
    model_function = "glm",
    metric_function = "auc",
    target_performance = 0.75,
    mean_or_assurance = "mean",
    outcome = "binary"
  )
  expect_identical(custom$min_n, builtin$min_n)
  expect_identical(custom$components[["metric"]], "custom")
})

test_that("simulate_custom with built-in components reproduces the wrappers", {
  skip_on_cran()
  settings <- list(
    n_reps_total = 120,
    test_n = 2000,
    verify_reps = 0,
    progress = FALSE,
    mean_or_assurance = "mean"
  )
  set.seed(6)
  wrapper <- do.call(
    simulate_binary,
    c(
      list(
        signal_parameters = 4,
        outcome_prevalence = 0.3,
        maximum_achievable_cstatistic = 0.8,
        model = "glm",
        metric = "auc",
        target_performance = 0.76
      ),
      settings
    )
  )
  set.seed(6)
  gen <- pmsims_data(
    "binary",
    signal_parameters = 4,
    outcome_prevalence = 0.3,
    maximum_achievable_cstatistic = 0.8
  )
  custom <- do.call(
    simulate_custom,
    c(list(gen, "glm", "auc", target_performance = 0.76), settings)
  )
  expect_identical(custom$min_n, wrapper$min_n)
  expect_identical(custom$data, wrapper$data)
})

test_that("built-in penalised models search calibration slope on the CSSE scale", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  set.seed(7)
  gen <- pmsims_data(
    "continuous",
    signal_parameters = 3,
    maximum_achievable_rsquared = 0.5
  )
  out <- quick_custom(
    data_function = gen,
    model_function = "ridge",
    metric_function = "calibration_slope",
    target_performance = 0.9
  )
  expect_true(isTRUE(out$internal_csse))
  expect_identical(out$metric, "calibration_slope")
  expect_identical(out$target_performance, 0.9)
  if (is.finite(out$perf_n)) {
    expect_gt(out$perf_n, 0.5)
  }
})

test_that("metrics where smaller is better are searched correctly", {
  set.seed(8)
  gen <- pmsims_data(
    "binary",
    signal_parameters = 4,
    outcome_prevalence = 0.3,
    maximum_achievable_cstatistic = 0.8
  )
  out <- quick_custom(
    data_function = gen,
    model_function = "glm",
    metric_function = "brier_score",
    target_performance = 0.18,
    mean_or_assurance = "mean"
  )
  expect_identical(out$status, "ok")
  expect_false(out$higher_is_better)
  expect_true(out$negated_scale)
  expect_identical(out$target_performance, 0.18)
  expect_lte(out$perf_n, 0.18 + 1e-6)
  expect_gt(out$min_n, 20)
  expect_match(
    capture_pmsims_output(print(out)),
    paste("Brier score", cli::symbol$leq, "0.180"),
    fixed = TRUE
  )
  # The plot data are on the Brier-score scale, falling with n.
  pd <- plot(out, plot = FALSE)
  expect_true(all(pd$observed_data$y > 0))
  expect_lt(
    pd$observed_data$y[which.max(pd$observed_data$n)],
    pd$observed_data$y[which.min(pd$observed_data$n)]
  )

  # The same search with a custom metric declared lower-is-better.
  my_brier <- function(test, fit, model) {
    mean((test$y - stats::predict(fit, test, type = "response"))^2)
  }
  attr(my_brier, "higher_is_better") <- FALSE
  set.seed(8)
  gen2 <- pmsims_data(
    "binary",
    signal_parameters = 4,
    outcome_prevalence = 0.3,
    maximum_achievable_cstatistic = 0.8
  )
  custom <- suppressMessages(quick_custom(
    data_function = gen2,
    model_function = "glm",
    metric_function = my_brier,
    target_performance = 0.18,
    mean_or_assurance = "mean"
  ))
  expect_false(custom$higher_is_better)
  expect_lte(custom$perf_n, 0.18 + 1e-6)
})

test_that("custom survival models give a Cox calibration slope", {
  skip_on_cran()
  weibull <- function(d) {
    survival::survreg(survival::Surv(time, event) ~ ., data = d)
  }
  attr(weibull, "predict") <- function(fit, newdata) {
    -stats::predict(fit, newdata = newdata, type = "lp") / fit$scale
  }
  set.seed(9)
  out <- suppressMessages(quick_custom(
    data_function = custom_survival_data,
    model_function = weibull,
    metric_function = "calibration_slope",
    target_performance = 0.9
  ))
  expect_identical(out$outcome, "survival")
  expect_identical(out$status, "ok")
  expect_identical(out$diagnostics$failed_replicates, 0L)
})

# --- Printed results of custom runs -----------------------------------------

fake_custom_result <- function(...) {
  x <- list(
    outcome = "binary",
    min_n = 64,
    perf_n = 0.046,
    status = "ok",
    target_performance = 0.047,
    metric = "brier_score",
    model = "custom",
    higher_is_better = FALSE,
    components = c(data = "dataset", model = "custom", metric = "built-in"),
    component_names = c(data = "breast", model = "elastic_net", metric = NA),
    value_on_error = 0.25,
    mean_or_assurance = "mean",
    n_reps_total = 200,
    data_source = list(
      type = "dataset",
      rows_used = 683,
      source_rows = 699,
      predictors = 9,
      pool_size = 1e5
    ),
    diagnostics = list(
      curve = list(n_ci = c(49, 83)),
      failed_replicates = 0L,
      total_replicates = 220L,
      replicates = data.frame(first_error = NA_character_)
    )
  )
  # Replace whole elements (NULL removes one).
  args <- list(...)
  for (nm in names(args)) {
    x[nm] <- list(args[[nm]])
    if (is.null(args[[nm]])) x[[nm]] <- NULL
  }
  class(x) <- "pmsims"
  x
}

test_that("print() describes a dataset, names a custom model and gives the interval", {
  out <- capture_pmsims_output(print(fake_custom_result()))
  expect_match(out, "Synthetic, from 683 complete rows of 699")
  expect_match(out, "Synthetic population\\s+100,000 rows")
  expect_match(out, "Predictors\\s+9")
  expect_match(out, "Custom \\(elastic_net\\)")
  expect_match(out, "Minimum sample size\\s+64\\s+\\(interval 49 to 83\\)")
  expect_no_match(out, "Failed replicates")
})

test_that("print() reports failed replicates with the fallback and first error", {
  x <- fake_custom_result(
    diagnostics = list(
      failed_replicates = 18L,
      total_replicates = 320L,
      replicates = data.frame(first_error = c(NA, "boom: did not converge"))
    )
  )
  out <- capture_pmsims_output(print(x))
  expect_match(out, "Failed replicates\\s+18 of 320")
  expect_match(out, "given the value 0.25")
  expect_match(out, "First\\s+error: \"boom: did not converge\"")
})

test_that("print() names custom data and metrics, and handles open intervals", {
  x <- fake_custom_result(
    metric = NULL,
    model = NULL,
    components = c(data = "custom", model = "custom", metric = "custom"),
    component_names = c(data = "my_data", model = NA, metric = "my_r2"),
    data_source = list(type = "custom", predictors = 3),
    diagnostics = list(curve = list(n_ci = c(125, Inf)))
  )
  out <- capture_pmsims_output(print(x))
  expect_match(out, "Data\\s+Custom \\(my_data\\)")
  expect_match(out, "Predictors\\s+3")
  expect_match(out, "Model\\s+Custom\n")
  expect_match(out, "my_r2 ")
  expect_match(out, "interval 125 to unbounded")
})

test_that("simulate_custom() records component names and the data source", {
  f <- custom_components_for_names()
  my_data <- f$data
  my_model <- f$model
  set.seed(1)
  res <- suppressMessages(simulate_custom(
    my_data,
    my_model,
    "r2",
    target_performance = 0.4,
    mean_or_assurance = "mean",
    n_reps_total = 60,
    test_n = 1000,
    progress = FALSE,
    verify_reps = 10
  ))
  expect_equal(res$component_names[["data"]], "my_data")
  expect_equal(res$component_names[["model"]], "my_model")
  expect_true(is.na(res$component_names[["metric"]]))
  expect_equal(res$data_source, list(type = "custom", predictors = 2L))
  expect_equal(res$value_on_error, 0)

  # A built-in generator passed to simulate_custom() is described as the
  # wrappers describe it.
  gen <- pmsims_data(
    "binary",
    signal_parameters = 4,
    outcome_prevalence = 0.2,
    maximum_achievable_cstatistic = 0.75
  )
  set.seed(1)
  res2 <- suppressMessages(simulate_custom(
    gen,
    "glm",
    "auc",
    target_performance = 0.7,
    mean_or_assurance = "mean",
    n_reps_total = 60,
    test_n = 1000,
    progress = FALSE,
    verify_reps = 10
  ))
  expect_equal(res2$outcome_prevalence, 0.2)
  expect_equal(res2$signal_parameters, 4)
  expect_equal(res2$maximum_achievable_cstatistic, 0.75)
  out <- capture_pmsims_output(print(res2))
  expect_match(out, "Prevalence\\s+0.20")
  expect_match(out, "Large-sample C-statistic\\s+0.750")
})
