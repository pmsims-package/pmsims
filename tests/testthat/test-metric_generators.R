predict.fake_rf <- function(object, newdata, ...) {
  rep(0.4, nrow(newdata))
}

test_that("metric generators retain canonical metric names", {
  metric_function <- default_metric_generator(
    "calibration_slope",
    make_binary_data_function()
  )
  expect_identical(attr(metric_function, "metric"), "calibration_slope")
})

make_continuous_inputs <- function(metric) {
  parse_inputs(
    data_spec = list(
      type = "continuous",
      args = list(
        n_signal_parameters = 5,
        noise_parameters = 5,
        predictor_type = "continuous",
        beta_signal = 0.1
      )
    ),
    metric = metric,
    model = "lm"
  )
}

make_survival_inputs <- function(metric) {
  parse_inputs(
    data_spec = list(
      type = "survival",
      args = list(
        n_signal_parameters = 5,
        noise_parameters = 5,
        predictor_type = "continuous",
        beta_signal = 0.1,
        baseline_hazard = 0.01,
        censoring_rate = 0.2
      )
    ),
    metric = metric,
    model = "coxph"
  )
}

test_that("default_metric_generator dispatches by outcome and validates metrics", {
  binary_fn <- default_metric_generator(
    "brier_score",
    make_binary_data_function()
  )
  expect_equal(attr(binary_fn, "metric"), "brier_score")

  continuous_fn <- default_metric_generator(
    "r2",
    make_continuous_data_function()
  )

  survival_fn <- default_metric_generator(
    "cindex",
    make_survival_data_function()
  )

  probs <- c(0.25, 0.70, 0.62, 0.65, 0.60, 0.40)
  y_hat_continuous <- c(1.05, 1.55, 1.95, 2.55, 2.95, 3.45)
  y_hat_survival <- seq(
    -0.75,
    0.75,
    length.out = nrow(make_survival_fixture_data())
  )
  local_mocked_bindings(
    predict_custom = function(x, y, fit, model, type = "response") {
      if (nrow(x) == length(probs)) {
        if (type == "response") {
          return(probs)
        }
        return(stats::qlogis(probs))
      }

      if (nrow(x) == length(y_hat_continuous)) {
        return(y_hat_continuous)
      }

      if (nrow(x) == length(y_hat_survival)) {
        return(y_hat_survival)
      }

      stop("Unexpected input shape in test stub.")
    },
    .package = "pmsims"
  )

  binary_data <- make_binary_fixture_data()
  continuous_data <- make_continuous_fixture_data()
  survival_data <- make_survival_fixture_data()

  expect_equal(
    binary_fn(binary_data, fit = NULL, model = "glm"),
    binary_brier_score(binary_data, fit = NULL, model = "glm")
  )
  expect_equal(
    continuous_fn(continuous_data, fit = NULL, model = "lm"),
    continuous_r2(continuous_data, fit = NULL, model = "lm")
  )
  expect_equal(
    survival_fn(survival_data, fit = NULL, model = "coxph"),
    survival_cindex(survival_data, fit = NULL, model = "coxph")
  )

  expect_error(
    default_metric_generator("does_not_exist", make_binary_data_function()),
    "Default metric does_not_exist for binary outcomes does not exist.",
    fixed = TRUE
  )
})

test_that("predict_custom returns response predictions for lm", {
  inputs <- make_continuous_inputs("r2")
  set.seed(1234)
  data <- inputs$data_function(300)
  fit <- inputs$model_function(data)
  x <- data[, names(data) != "y", drop = FALSE]

  preds <- pmsims:::predict_custom(
    x,
    fit = fit,
    model = "lm",
    type = "response"
  )

  expect_type(preds, "double")
  expect_length(preds, nrow(x))
  expect_false(anyNA(preds))
})

test_that("predict_custom returns linear predictors for coxph without attaching survival", {
  inputs <- make_survival_inputs("auc")
  set.seed(1234)
  data <- inputs$data_function(300)
  fit <- inputs$model_function(data)
  x <- data[, !(names(data) %in% c("time", "event", "id")), drop = FALSE]

  preds <- pmsims:::predict_custom(x, fit = fit, model = "coxph", type = "lp")

  expect_type(preds, "double")
  expect_length(preds, nrow(x))
  expect_false(anyNA(preds))
})

test_that("predict_custom covers error and fallback branches", {
  x <- data.frame(x1 = c(0, 1, 2))

  # Mock the S3 method rather than the `stats::predict` binding itself: mocking
  # the binding patches it into the import environments of other packages
  # (glmnet among them) and is not reliably restored, which breaks their
  # `predict()` dispatch for the rest of the session.
  local_mocked_s3_method(
    "predict",
    "fake_rf",
    function(object, newdata, ...) rep(0.4, nrow(newdata))
  )
  expect_equal(
    predict_custom(x, fit = structure(list(), class = "fake_rf"), model = "rf"),
    rep(0.4, 3)
  )

  expect_error(
    predict_custom(x, fit = list(), model = "lasso", type = "survival"),
    "Type 'survival' not supported for lasso.",
    fixed = TRUE
  )

  expect_error(
    predict_custom(x, fit = list(), model = "unknown"),
    "predict_custom: unknown model type 'unknown'.",
    fixed = TRUE
  )
})

test_that("binary metric functions return finite values", {
  data <- make_binary_fixture_data()
  probs <- c(0.25, 0.70, 0.62, 0.65, 0.60, 0.40)
  links <- stats::qlogis(probs)
  expected_auc <- as.numeric(pROC::auc(data$y, probs, quiet = TRUE))

  local_mocked_bindings(
    predict_custom = function(x, y, fit, model, type = "response") {
      if (type == "response") {
        probs
      } else {
        links
      }
    },
    .package = "pmsims"
  )

  expect_equal(binary_auc_metric(data, fit = NULL, model = "glm"), expected_auc)
  expect_equal(
    binary_brier_score(data, fit = NULL, model = "glm"),
    mean((data$y - probs)^2)
  )
  expect_equal(
    binary_brier_score_scaled(data, fit = NULL, model = "glm"),
    1 - mean((data$y - probs)^2) / mean((data$y - mean(data$y))^2)
  )
  expect_true(is.finite(binary_calib_slope(data, fit = NULL, model = "glm")))
  expect_true(is.finite(binary_calib_itl(data, fit = NULL, model = "glm")))
})

test_that("continuous metrics use the current metric API", {
  for (metric_name in c(
    "r2",
    "calibration_slope",
    "calibration_in_the_large"
  )) {
    inputs <- make_continuous_inputs(metric_name)
    set.seed(1234)
    data <- inputs$data_function(300)
    test_data <- inputs$data_function(300)
    fit <- inputs$model_function(data)

    metric <- inputs$metric_function(test_data, fit, "lm")

    expect_type(metric, "double")
    expect_false(is.na(metric))
  }
})

test_that("survival metrics cover finite and fallback paths", {
  data <- make_survival_fixture_data()
  y_hat <- seq(-0.75, 0.75, length.out = nrow(data))

  local_mocked_bindings(
    predict_custom = function(x, y, fit, model, type = "response") {
      y_hat
    },
    .package = "pmsims"
  )

  expect_true(is.finite(survival_cindex(data, fit = NULL, model = "coxph")))
  expect_true(is.finite(survival_calib_slope(
    data,
    fit = NULL,
    model = "coxph"
  )))

  expect_true(is.finite(survival_auc(data, fit = NULL, model = "coxph")))
})

test_that("ipcw_auc_at_time() matches timeROC", {
  skip_if_not_installed("timeROC")
  # timeROC calls Surv() unqualified, so survival must be attached for it.
  if (!"package:survival" %in% search()) {
    suppressPackageStartupMessages(attachNamespace("survival"))
    on.exit(detach("package:survival"), add = TRUE)
  }
  set.seed(31)
  n <- 2000
  lp <- rnorm(n)
  event_time <- rexp(n, 0.1 * exp(lp))
  censor_time <- runif(n, 0, 30)
  data <- data.frame(
    time = pmin(event_time, censor_time),
    event = as.numeric(event_time <= censor_time)
  )
  markers <- list(
    lp + rnorm(n, sd = 0.5),
    round(lp), # tied markers
    -lp # reversed
  )
  reference <- function(data, marker, t) {
    unname(timeROC::timeROC(
      T = data$time,
      delta = data$event,
      marker = marker,
      times = t,
      cause = 1,
      weighting = "marginal"
    )$AUC[2])
  }
  # timeROC counts cases as time < t and pmsims as time <= t, so the time
  # points are chosen to fall between observed times.
  times <- c(2.05, 7.33, 15.17)
  for (marker in markers) {
    for (t in times) {
      expect_equal(
        ipcw_auc_at_time(data, marker, t),
        reference(data, marker, t),
        tolerance = 1e-12
      )
    }
  }
  # With tied times the censoring Kaplan-Meier estimates differ slightly
  # (survival here, prodlim in timeROC).
  data$time <- round(data$time, 1)
  for (marker in markers) {
    for (t in times) {
      expect_equal(
        ipcw_auc_at_time(data, marker, t),
        reference(data, marker, t),
        tolerance = 1e-3
      )
    }
  }
})

test_that("ipcw_auc_at_time() handles direction and degenerate cases", {
  data <- data.frame(time = c(1, 2, 3, 4, 5, 6), event = c(1, 1, 0, 1, 0, 0))
  risk <- c(6, 5, 4, 3, 2, 1)
  expect_equal(ipcw_auc_at_time(data, risk, 4.5), 1)
  expect_equal(ipcw_auc_at_time(data, -risk, 4.5), 0)
  expect_equal(ipcw_auc_at_time(data, rep(1, 6), 4.5), 0.5)
  expect_true(is.nan(ipcw_auc_at_time(data, risk, 0.5))) # no cases
  expect_true(is.nan(ipcw_auc_at_time(data, risk, 6))) # no controls
})

test_that("survival_auc returns a finite probability-scale value", {
  inputs <- make_survival_inputs("auc")
  set.seed(1234)
  data <- inputs$data_function(400)
  test_data <- inputs$data_function(400)
  fit <- inputs$model_function(data)

  metric <- inputs$metric_function(test_data, fit, "coxph")

  expect_type(metric, "double")
  expect_false(is.na(metric))
  expect_gte(metric, 0)
  expect_lte(metric, 1)
})

test_that("survival metric helpers return NaN on unsupported probability paths", {
  data <- make_survival_fixture_data()

  local_mocked_bindings(
    predict_custom = function(...) NULL,
    .package = "pmsims"
  )

  expect_warning(
    metric <- survival_calib_slope_free(data, fit = NULL, model = "xgboost"),
    "predicted survival not available",
    fixed = FALSE
  )
  expect_true(is.nan(metric))
})

test_that("survival_cindex returns NaN when prediction fails", {
  data <- make_survival_fixture_data()

  local_mocked_bindings(
    predict_custom = function(...) stop("boom"),
    .package = "pmsims"
  )

  expect_true(is.nan(survival_cindex(data, fit = NULL, model = "coxph")))
})


test_that("binary AUC is oriented: reversed scores fall below 0.5", {
  set.seed(11)
  y <- rbinom(400, 1, 0.4)
  score <- y + rnorm(400, sd = 0.5)
  auc_fwd <- rank_auc(y, score)
  auc_rev <- rank_auc(y, -score)
  expect_gt(auc_fwd, 0.5)
  expect_lt(auc_rev, 0.5)
  expect_equal(auc_rev, 1 - auc_fwd)
  expect_equal(rank_auc(y, rep(1, 400)), 0.5)
  pauc <- pROC::auc(y, -score, levels = c(0, 1), direction = "<", quiet = TRUE)
  expect_equal(auc_rev, as.numeric(pauc))
})

test_that("rank_auc() does not overflow on large test sets", {
  set.seed(2)
  y <- rbinom(120000, 1, 0.4)
  expect_true(is.finite(rank_auc(y, y + rnorm(120000))))
})

test_that("survival calibration slope depends on the model, not the metric name", {
  inputs <- make_survival_inputs("calibration_slope")
  set.seed(2027)
  train <- inputs$data_function(400)
  test <- inputs$data_function(2000)
  fit <- inputs$model_function(train)

  # coxph: the Cox slope, coxph(Surv ~ lp), under both metric names.
  x <- test[, !(names(test) %in% c("time", "event", "id")), drop = FALSE]
  lp <- as.numeric(predict_custom(x, NULL, fit, "coxph", type = "lp"))
  cox_slope <- unname(stats::coef(survival::coxph(
    survival::Surv(test$time, test$event) ~ lp
  )))
  expect_equal(survival_calib_slope(test, fit, "coxph"), cox_slope)
  expect_equal(survival_csse(test, fit, "coxph"), -(1 - cox_slope)^2)
})

# Out-of-bag recalibration of the continuous random forest --------------------

rf_test_data <- function(n, p = 10, r2 = 0.6, seed = 1) {
  set.seed(seed)
  x <- matrix(stats::rnorm(n * p), n, p)
  signal <- as.numeric(x %*% rep(1, p)) / sqrt(p)
  y <- sqrt(r2) * signal + sqrt(1 - r2) * stats::rnorm(n)
  data.frame(y = y, x)
}

test_that("the default continuous forest carries its training outcome", {
  skip_if_not_installed("ranger")
  d <- rf_test_data(200)
  fit <- default_models$continuous$rf(d)
  expect_identical(fit$pmsims_train$y, d$y)
  rc <- rf_recal_continuous(fit)
  expect_named(rc, c("a", "b"))
  expect_gt(rc$b, 0)
})

test_that("recalibration brings the continuous forest's slope close to 1", {
  skip_if_not_installed("ranger")
  train <- rf_test_data(400, seed = 2)
  test <- rf_test_data(20000, seed = 3)
  fit <- default_models$continuous$rf(train)

  raw_fit <- fit
  raw_fit$pmsims_train <- NULL
  raw <- continuous_calib_slope(test, raw_fit, "rf")
  recal <- continuous_calib_slope(test, fit, "rf")

  # A raw forest at high R-squared shrinks its predictions: slope above 1.
  expect_gt(raw, 1.05)
  expect_lt(abs(recal - 1), abs(raw - 1))
  expect_lt(abs(recal - 1), 0.08)

  # The map is linear with a positive slope: ranking is unchanged.
  x <- test[, names(test) != "y", drop = FALSE]
  expect_equal(
    stats::cor(
      predict_custom(x, fit = raw_fit, model = "rf"),
      predict_custom(x, fit = fit, model = "rf")
    ),
    1
  )
})

test_that("the continuous forest is left alone when the map is unusable", {
  skip_if_not_installed("ranger")
  d <- rf_test_data(100, seed = 4)
  fit <- default_models$continuous$rf(d)

  # No training outcome: raw forest.
  no_hook <- fit
  no_hook$pmsims_train <- NULL
  expect_null(rf_recal_continuous(no_hook))

  # Out-of-bag predictions that run against the outcome: slope not positive.
  reversed <- fit
  reversed$predictions <- -fit$pmsims_train$y
  expect_null(rf_recal_continuous(reversed))

  # Constant out-of-bag predictions, too few pairs, mismatched lengths.
  flat <- fit
  flat$predictions <- rep(0, length(fit$predictions))
  expect_null(rf_recal_continuous(flat))
  short <- fit
  short$predictions[-(1:10)] <- NaN
  expect_null(rf_recal_continuous(short))
  wrong <- fit
  wrong$pmsims_train <- list(y = d$y[-1])
  expect_null(rf_recal_continuous(wrong))

  # A probability forest is not handled here.
  b <- data.frame(y = as.integer(d$y > 0), d[, -1])
  expect_null(rf_recal_continuous(default_models$binary$rf(b)))
})
