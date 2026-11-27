# Mixed built-in and custom components in simulate_custom(). Run from the
# repository root: Rscript scripts/custom-workflows/smoke-mixed-components.R
suppressMessages(pkgload::load_all(".", quiet = TRUE))
run <- function(label, expr) {
  cat("\n=====", label, "\n")
  t0 <- Sys.time()
  res <- tryCatch(
    withCallingHandlers(expr, warning = function(w) {
      cat("  WARNING:", conditionMessage(w), "\n")
      invokeRestart("muffleWarning")
    }),
    error = function(e) {
      cat("  ERROR:", conditionMessage(e), "\n")
      NULL
    }
  )
  if (inherits(res, "pmsims")) {
    cat(sprintf(
      "  min_n=%s perf_n=%s status=%s outcome=%s model=%s metric=%s components=%s (%.1fs)\n",
      res$min_n, signif(res$perf_n, 4), res$status, format(res$outcome),
      format(res$model), format(res$metric),
      paste(names(res$components), res$components, sep = ":", collapse = ","),
      as.numeric(difftime(Sys.time(), t0, units = "secs"))
    ))
  }
  invisible(res)
}
common <- list(
  n_reps_total = 300, n_reps_per = 20, test_n = 5000,
  progress = FALSE, verify_reps = 20
)
sc <- function(...) do.call(simulate_custom, c(list(...), common))

gen_bin <- pmsims_data(
  "binary",
  signal_parameters = 5, outcome_prevalence = 0.3,
  maximum_achievable_cstatistic = 0.8
)
print(gen_bin)
print(pmsims_model("lasso", "binary"))
print(pmsims_metric("auc", "binary"))

probit <- function(d) glm(y ~ ., data = d, family = binomial("probit"))
set.seed(1)
run("A built-in data + custom probit + 'auc'", sc(gen_bin, probit, "auc",
  target_performance = 0.77, mean_or_assurance = "mean"))

probit_pred <- probit
attr(probit_pred, "predict") <- function(fit, newdata) {
  predict(fit, newdata = newdata, type = "response")
}
set.seed(1)
run("B same, with a predict attribute", sc(gen_bin, probit_pred, "auc",
  target_performance = 0.77, mean_or_assurance = "mean"))

set.seed(1)
run("B2 custom probit + 'calibration_slope'", sc(gen_bin, probit, "calibration_slope",
  target_performance = 0.9))

my_auc <- function(test, fit, model) {
  p <- pmsims_predict(fit, test, model, "binary")
  rank_auc(test$y, p)
}
attr(my_auc, "metric") <- "auc"
set.seed(1)
run("C built-in data + 'glm' + custom metric (pmsims_predict)", sc(gen_bin, "glm", my_auc,
  target_performance = 0.77, mean_or_assurance = "mean"))
set.seed(1)
run("C' all built-in, same settings", sc(gen_bin, "glm", "auc",
  target_performance = 0.77, mean_or_assurance = "mean"))

custom_bin <- function(n) {
  X <- matrix(rnorm(n * 5), n)
  data.frame(y = rbinom(n, 1, plogis(-1 + X %*% rep(0.4, 5))), X)
}
set.seed(2)
run("D custom data + 'lasso' + 'calibration_slope' (CSSE path)", sc(custom_bin, "lasso",
  "calibration_slope", target_performance = 0.9))

set.seed(3)
e <- run("E built-in data + 'glm' + 'brier_score' (lower is better)", sc(gen_bin, "glm",
  "brier_score", target_performance = 0.175))
if (!is.null(e)) {
  print(e)
  pd <- plot(e, plot = FALSE)
  print(head(pd$observed_data))
}

custom_surv <- function(n) {
  X <- matrix(rnorm(n * 4), n)
  t <- rexp(n, exp(X %*% rep(0.5, 4)))
  c <- rexp(n, 0.5)
  data.frame(time = pmin(t, c), event = as.numeric(t <= c), X)
}
set.seed(4)
run("F custom survival data + 'coxph' + 'cindex'", sc(custom_surv, "coxph", "cindex",
  target_performance = 0.7, mean_or_assurance = "mean"))
weibull <- function(d) survival::survreg(survival::Surv(time, event) ~ ., data = d)
attr(weibull, "predict") <- function(fit, newdata) {
  # survreg's linear predictor is on the log-time scale; minus it is log-hazard
  # up to the Weibull scale (shape / scale).
  -predict(fit, newdata = newdata, type = "lp") / fit$scale
}
set.seed(4)
run("F2 custom survival data + custom Weibull + 'calibration_slope'", sc(custom_surv,
  weibull, "calibration_slope", target_performance = 0.9))

custom_cont <- function(n) {
  X <- matrix(rnorm(n * 3), n)
  data.frame(y = drop(X %*% c(1, 1, 1)) / sqrt(3) + rnorm(n), X)
}
set.seed(5)
run("G custom continuous + 'lm' + 'r2' (outcome inferred)", sc(custom_cont, "lm", "r2",
  target_performance = 0.45, mean_or_assurance = "mean"))

cat("\n===== H error cases\n")
no_y <- function(n) data.frame(outcome = rbinom(n, 1, 0.5), x = rnorm(n))
run("H1 no y column", sc(no_y, "glm", "auc", target_performance = 0.6, outcome = "binary"))
fac <- function(n) data.frame(y = rbinom(n, 1, 0.5), x = factor(sample(letters[1:3], n, TRUE)))
run("H2 factor predictors + lasso", sc(fac, "lasso", "auc", target_performance = 0.6))
run("H3 outcome mismatch", sc(gen_bin, pmsims_model("lm"), "auc", target_performance = 0.6))
run("H4 ambiguous outcome name", pmsims_model("lasso"))
run("H5 unknown metric", pmsims_metric("rmse", "continuous"))
bad_pred <- probit
attr(bad_pred, "predict") <- function(fit, newdata) 1:3
set.seed(1)
r <- run("H6 predict returns wrong length", sc(gen_bin, bad_pred, "auc", target_performance = 0.7))

cat("\n===== I wrapper equivalence\n")
set.seed(10)
w <- simulate_binary(
  signal_parameters = 5, outcome_prevalence = 0.3,
  maximum_achievable_cstatistic = 0.8, model = "glm", metric = "auc",
  target_performance = 0.77, mean_or_assurance = "mean",
  n_reps_total = 300, test_n = 5000, progress = FALSE, verify_reps = 20
)
set.seed(10)
cst <- simulate_custom(gen_bin, "glm", "auc",
  target_performance = 0.77, mean_or_assurance = "mean", c_statistic = 0.8,
  n_reps_total = 300, n_reps_per = 20, test_n = 5000, progress = FALSE, verify_reps = 20
)
cat(sprintf("  simulate_binary min_n=%s, simulate_custom min_n=%s, identical=%s\n",
  w$min_n, cst$min_n, identical(w$min_n, cst$min_n)))
