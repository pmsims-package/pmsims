suppressMessages(pkgload::load_all(".", quiet = TRUE))
run <- function(label, expr) {
  cat("\n=====", label, "\n")
  t0 <- Sys.time()
  res <- tryCatch(
    withCallingHandlers(expr, warning = function(w) {
      cat("  WARNING:", conditionMessage(w), "\n"); invokeRestart("muffleWarning")
    }),
    error = function(e) { cat("  ERROR:", conditionMessage(e), "\n"); NULL }
  )
  if (!is.null(res)) {
    cat(sprintf("  min_n=%s status=%s outcome=%s model=%s metric=%s (%.1fs)\n",
      res$min_n, res$status, format(res$outcome), format(res$model), format(res$metric),
      as.numeric(difftime(Sys.time(), t0, units = "secs"))))
  }
  invisible(res)
}

data_fun <- function(n) {
  x1 <- rnorm(n); x2 <- rnorm(n); x3 <- rnorm(n)
  data.frame(y = (x1 + x2 + x3) / sqrt(3) + rnorm(n), x1 = x1, x2 = x2, x3 = x3)
}
model_fun <- function(dat) stats::lm(y ~ ., data = dat)
metric_fun <- function(test_data, fit, model) {
  preds <- stats::predict(fit, newdata = test_data)
  unname(stats::coef(stats::lm(test_data$y ~ preds))[2])
}
attr(metric_fun, "metric") <- "calibration_slope"
common <- list(n_reps_total = 200, n_reps_per = 20, test_n = 5000,
               progress = FALSE, verify_reps = 20)

set.seed(1)
r1 <- run("1 help example, bounds", do.call(simulate_custom, c(list(data_fun, model_fun, metric_fun,
  target_performance = 0.9, min_sample_size = 25, max_sample_size = 1000), common)))
set.seed(1)
r2 <- run("2 no bounds (curve)", do.call(simulate_custom, c(list(data_fun, model_fun, metric_fun,
  target_performance = 0.9), common)))
if (!is.null(r2)) { print(r2); try(print(summary(r2))) }

metric_noattr <- function(test_data, fit, model) {
  preds <- stats::predict(fit, newdata = test_data)
  unname(stats::coef(stats::lm(test_data$y ~ preds))[2])
}
set.seed(1)
r3 <- run("3 metric without attr", do.call(simulate_custom, c(list(data_fun, model_fun, metric_noattr,
  target_performance = 0.9), common)))
if (!is.null(r3)) print(r3)

for (m in c("mlpwr", "bisection", "mlpwr-bs")) {
  set.seed(1)
  run(paste("4 method", m), do.call(simulate_custom, c(list(data_fun, model_fun, metric_fun,
    target_performance = 0.9, method = m), common)))
}

# Binary custom workflow
bin_data <- function(n) {
  X <- matrix(rnorm(n * 5), n); lp <- X %*% rep(0.5, 5)
  data.frame(y = rbinom(n, 1, plogis(lp)), X)
}
bin_model <- function(d) glm(y ~ ., data = d, family = binomial)
bin_auc <- function(test, fit, model) {
  p <- predict(fit, newdata = test, type = "response")
  as.numeric(pROC::auc(test$y, p, quiet = TRUE))
}
attr(bin_auc, "metric") <- "auc"
set.seed(2)
r5 <- run("5 binary custom auc", do.call(simulate_custom, c(list(bin_data, bin_model, bin_auc,
  target_performance = 0.8), common)))

# Built-in metric with custom model: no "model" attr -> predict_custom dispatch?
set.seed(2)
r6 <- run("6 custom glm + built-in binary_auc_metric", do.call(simulate_custom, c(list(bin_data, bin_model,
  default_metric_generator("auc", structure(function(n) NULL, outcome = "binary")),
  target_performance = 0.8), common)))
bin_model_tagged <- bin_model; attr(bin_model_tagged, "model") <- "glm"
set.seed(2)
r7 <- run("7 custom glm tagged 'glm' + built-in auc", do.call(simulate_custom, c(list(bin_data, bin_model_tagged,
  default_metric_generator("auc", structure(function(n) NULL, outcome = "binary")),
  target_performance = 0.8), common)))
if (!is.null(r6)) print(r6$diagnostics$replicates[1:3, ])

# Lower-is-better metric not flagged
brier <- function(test, fit, model) mean((test$y - predict(fit, test, type = "response"))^2)
set.seed(2)
r8 <- run("8 brier (lower better) no attr", do.call(simulate_custom, c(list(bin_data, bin_model, brier,
  target_performance = 0.2), common)))

# Data function returning a matrix
mat_data <- function(n) as.matrix(data_fun(n))
mat_model <- function(d) lm.fit(cbind(1, d[, -1]), d[, 1])
mat_metric <- function(test, fit, model) {
  p <- cbind(1, test[, -1]) %*% fit$coefficients
  unname(coef(lm(test[, 1] ~ p))[2])
}
attr(mat_metric, "metric") <- "calibration_slope"
set.seed(1)
run("9 matrix data", do.call(simulate_custom, c(list(mat_data, mat_model, mat_metric,
  target_performance = 0.9), common)))

# Metric arg names not used: positional only? named fitted_model
set.seed(1)
run("10 cores = 2", do.call(simulate_custom, c(list(data_fun, model_fun, metric_fun,
  target_performance = 0.9, cores = 2), common)))
