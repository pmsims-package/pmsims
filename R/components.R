# =============================================================================
# Simulation components: built-in constructors and their resolution in
# simulate_custom()
#
# A simulation needs three components: a data generator, a model-fitting
# function and a metric. pmsims has built-in versions of each (the ones the
# simulate_binary(), simulate_continuous() and simulate_survival() wrappers
# use), and simulate_custom() accepts user-written ones. This file lets the two
# be mixed:
#
#   pmsims_data()    tuned built-in data generator
#   pmsims_model()   built-in model-fitting function
#   pmsims_metric()  built-in metric
#   pmsims_predict() predictions from a built-in model, for custom metrics
#
# and resolve_components(), which simulate_custom() calls to turn character
# shorthand ("glm", "auc") into built-in components, settle the outcome type,
# check that custom data suit any built-in model or metric, and let built-in
# metrics score custom models.
#
# The contract between components:
#   - Built-in models and metrics expect a data frame with outcome column `y`
#     (binary 0/1, or continuous), or `time` and `event` (survival), and every
#     other column a predictor.
#   - Built-in metrics get predictions on one scale per outcome: the
#     probability that y = 1 (binary), the predicted mean (continuous), or the
#     linear predictor on the log-hazard scale, higher meaning higher risk
#     (survival). Built-in models are predicted by name (predict_custom()); a
#     custom model is predicted by its "predict" attribute, else predict().
# =============================================================================

pmsims_outcomes <- c("binary", "continuous", "survival")

# Built-in metric names by outcome (see default_metric_generator()).
builtin_metrics <- list(
  binary = c(
    "auc",
    "calibration_slope",
    "calibration_in_the_large",
    "brier_score",
    "brier_score_scaled",
    "csse"
  ),
  continuous = c("r2", "calibration_slope", "calibration_in_the_large", "csse"),
  survival = c(
    "cindex",
    "auc",
    "calibration_slope",
    "calibration_slope_free",
    "csse"
  )
)

builtin_models <- function() {
  lapply(default_models, names)
}

# Models whose predictions predict_custom() knows how to make, by name.
predictable_models <- c(
  "glm",
  "lm",
  "coxph",
  "lasso",
  "ridge",
  "rf",
  "ranger",
  "rfsrc",
  "xgboost"
)

# Outcomes for which a built-in component name exists.
outcomes_with <- function(name, table) {
  names(Filter(function(v) name %in% v, table))
}

# Settle the outcome for a constructor: the one given, or the only outcome
# with a component of this name.
constructor_outcome <- function(name, outcome, table, kind) {
  available <- outcomes_with(name, table)
  if (!length(available)) {
    cli::cli_abort(c(
      "{.val {name}} is not a built-in {kind}.",
      "i" = "Built-in {kind}s: {.val {sort(unique(unlist(table)))}}."
    ))
  }
  if (is.null(outcome)) {
    if (length(available) > 1L) {
      cli::cli_abort(c(
        "The built-in {kind} {.val {name}} exists for {.val {available}} outcomes.",
        "i" = "Set {.arg outcome} to choose one."
      ))
    }
    return(available)
  }
  outcome <- check_outcome(outcome)
  if (!outcome %in% available) {
    cli::cli_abort(
      "There is no built-in {kind} {.val {name}} for {outcome} outcomes."
    )
  }
  outcome
}

check_outcome <- function(outcome, arg = "outcome") {
  if (
    !is.character(outcome) ||
      length(outcome) != 1L ||
      is.na(outcome) ||
      !outcome %in% pmsims_outcomes
  ) {
    cli::cli_abort(
      "{.arg {arg}} must be one of {.val {pmsims_outcomes}}."
    )
  }
  outcome
}

as_component <- function(f, component) {
  attr(f, "component") <- component
  attr(f, "builtin") <- TRUE
  class(f) <- unique(c(
    paste0("pmsims_", component),
    "pmsims_component",
    class(f)
  ))
  f
}

is_builtin <- function(f) {
  is.function(f) && isTRUE(attr(f, "builtin", exact = TRUE))
}

#' Built-in model-fitting function
#'
#' Returns one of the model-fitting functions used by [simulate_binary()],
#' [simulate_continuous()] and [simulate_survival()], for use as the
#' `model_function` of [simulate_custom()], for example alongside a custom data
#' generator or metric. In `simulate_custom()`, `model_function = "glm"` is a
#' shorthand for `pmsims_model("glm")`.
#'
#' The function takes a data frame with outcome column `y` (binary 0/1 or
#' continuous) or `time` and `event` (survival), and treats every other column
#' as a predictor. The penalised and tree-based models need numeric
#' predictors.
#'
#' @param model Model name: `"glm"` (binary), `"lm"` (continuous), `"coxph"`
#'   (survival), or `"lasso"`, `"ridge"`, `"rf"` or `"xgboost"` (any outcome).
#' @param outcome Outcome type: `"binary"`, `"continuous"` or `"survival"`.
#'   Needed only for models available for more than one outcome.
#'
#' @return A function of one argument, the training data, returning the fitted
#'   model, with attributes `model` and `outcome`.
#' @seealso [pmsims_data()], [pmsims_metric()], [pmsims_predict()]
#' @examples
#' fit_lasso <- pmsims_model("lasso", outcome = "binary")
#' fit_lasso
#' @export
pmsims_model <- function(model, outcome = NULL) {
  if (!is.character(model) || length(model) != 1L || is.na(model)) {
    cli::cli_abort("{.arg model} must be a single character string.")
  }
  outcome <- constructor_outcome(model, outcome, builtin_models(), "model")
  f <- default_model_generators(outcome, model)
  attr(f, "outcome") <- outcome
  as_component(f, "model")
}

#' Built-in performance metric
#'
#' Returns one of the metrics used by [simulate_binary()],
#' [simulate_continuous()] and [simulate_survival()], for use as the
#' `metric_function` of [simulate_custom()], for example to score a custom
#' model. In `simulate_custom()`, `metric_function = "auc"` is a shorthand for
#' `pmsims_metric("auc")`.
#'
#' Built-in metrics score the predictions of a model on the test data. For a
#' built-in model they are obtained by name; for a custom model, from the
#' function stored in `attr(model_function, "predict")`, called as
#' `predict(fit, newdata)`, or else from [stats::predict()]. The predictions
#' must be on one scale per outcome:
#' \describe{
#'   \item{binary}{the probability that `y = 1`;}
#'   \item{continuous}{the predicted mean of `y`;}
#'   \item{survival}{the linear predictor on the log-hazard scale (higher
#'     means higher risk). The calibration slope of a custom survival model is
#'     the Cox calibration slope of this linear predictor.}
#' }
#'
#' @param metric Metric name. Binary: `"auc"`, `"calibration_slope"`,
#'   `"calibration_in_the_large"`, `"brier_score"`, `"brier_score_scaled"`,
#'   `"csse"`. Continuous: `"r2"`, `"calibration_slope"`,
#'   `"calibration_in_the_large"`, `"csse"`. Survival: `"cindex"`, `"auc"`,
#'   `"calibration_slope"`, `"calibration_slope_free"`, `"csse"`.
#' @param outcome Outcome type: `"binary"`, `"continuous"` or `"survival"`.
#'   Needed only for metrics available for more than one outcome.
#'
#' @return A function `(test_data, fit, model)` returning a single number, with
#'   attributes `metric`, `outcome` and `higher_is_better`.
#' @seealso [pmsims_data()], [pmsims_model()]
#' @examples
#' pmsims_metric("auc", outcome = "binary")
#' @export
pmsims_metric <- function(metric, outcome = NULL) {
  if (!is.character(metric) || length(metric) != 1L || is.na(metric)) {
    cli::cli_abort("{.arg metric} must be a single character string.")
  }
  outcome <- constructor_outcome(metric, outcome, builtin_metrics, "metric")
  f <- builtin_metric(metric, outcome)
  attr(f, "outcome") <- outcome
  attr(f, "higher_is_better") <- !metric %in% lower_is_better_metrics
  as_component(f, "metric")
}

#' Built-in data generator
#'
#' Returns the tuned data-generating function that [simulate_binary()],
#' [simulate_continuous()] or [simulate_survival()] would use for the same
#' arguments, for use as the `data_function` of [simulate_custom()], for
#' example with a custom model or metric. The effect sizes are tuned when the
#' generator is created, so that a model fitted to a very large sample
#' reaches the stated maximum achievable performance.
#'
#' @param outcome Outcome type: `"binary"`, `"continuous"` or `"survival"`.
#' @inheritParams simulate_binary
#' @param outcome_prevalence Binary outcomes: the proportion with `y = 1`.
#' @param maximum_achievable_cstatistic Binary outcomes: the C-statistic of the
#'   true model.
#' @param maximum_achievable_rsquared Continuous outcomes: the R-squared of the
#'   true model.
#' @param maximum_achievable_cindex Survival outcomes: the C-index of the true
#'   model.
#' @param censoring_rate Survival outcomes: the proportion of observations
#'   censored.
#' @param baseline_hazard Survival outcomes: the baseline hazard rate.
#'
#' @return A function of one argument, `n`, returning a data frame with
#'   outcome column `y` (or `time` and `event`) and predictors `x1`, `x2`,
#'   ..., with attribute `outcome`.
#' @seealso [pmsims_model()], [pmsims_metric()], [simulate_custom()]
#' @examples
#' \donttest{
#' gen <- pmsims_data(
#'   "binary",
#'   signal_parameters = 5,
#'   outcome_prevalence = 0.2,
#'   maximum_achievable_cstatistic = 0.75
#' )
#' head(gen(10))
#' }
#' @export
pmsims_data <- function(
  outcome,
  signal_parameters,
  noise_parameters = 0,
  complexity = 1,
  data_control = NULL,
  outcome_prevalence = NULL,
  maximum_achievable_cstatistic = NULL,
  maximum_achievable_rsquared = NULL,
  maximum_achievable_cindex = NULL,
  censoring_rate = NULL,
  baseline_hazard = 1
) {
  outcome <- check_outcome(outcome)
  required <- switch(
    outcome,
    binary = list(
      outcome_prevalence = outcome_prevalence,
      maximum_achievable_cstatistic = maximum_achievable_cstatistic
    ),
    continuous = list(
      maximum_achievable_rsquared = maximum_achievable_rsquared
    ),
    survival = list(
      maximum_achievable_cindex = maximum_achievable_cindex,
      censoring_rate = censoring_rate
    )
  )
  missing_args <- names(required)[vapply(required, is.null, logical(1))]
  if (length(missing_args)) {
    cli::cli_abort(
      "{.arg {missing_args}} must be supplied for {outcome} outcomes."
    )
  }
  build_data_generator(
    outcome = outcome,
    signal_parameters = signal_parameters,
    noise_parameters = noise_parameters,
    complexity = complexity,
    data_control = data_control,
    outcome_prevalence = outcome_prevalence,
    maximum_achievable_cstatistic = maximum_achievable_cstatistic,
    maximum_achievable_rsquared = maximum_achievable_rsquared,
    maximum_achievable_cindex = maximum_achievable_cindex,
    censoring_rate = censoring_rate,
    baseline_hazard = baseline_hazard
  )$data_function
}

#' Tune and build a built-in data generator
#'
#' Shared by pmsims_data() and the simulate_*() wrappers, so that the two
#' cannot drift apart. Returns the generator and the resolved data control
#' (which the wrappers record on the result).
#' @keywords internal
#' @noRd
build_data_generator <- function(
  outcome,
  signal_parameters,
  noise_parameters = 0,
  complexity = 1,
  data_control = NULL,
  outcome_prevalence = NULL,
  maximum_achievable_cstatistic = NULL,
  maximum_achievable_rsquared = NULL,
  maximum_achievable_cindex = NULL,
  censoring_rate = NULL,
  baseline_hazard = 1
) {
  validate_complexity(complexity, signal_parameters)
  if (outcome == "binary") {
    validate_outcome_prevalence(outcome_prevalence)
  }
  dc <- resolve_data_control(data_control, complexity)

  candidate_features <- signal_parameters + noise_parameters
  proportion_noise_features <- noise_parameters / candidate_features

  # Tune the data-generating function under the SAME data configuration.
  tuning <- switch(
    outcome,
    binary = list(
      tuner = binary_tuning,
      required = list(
        target_prevalence = outcome_prevalence,
        target_performance = maximum_achievable_cstatistic
      )
    ),
    continuous = list(
      tuner = continuous_tuning,
      required = list(r2 = maximum_achievable_rsquared)
    ),
    survival = list(
      tuner = survival_tuning,
      required = list(
        target_prevalence = 1 - censoring_rate,
        target_performance = maximum_achievable_cindex
      )
    )
  )
  tune_param <- call_tuner(
    tuning$tuner,
    required = c(
      tuning$required,
      list(
        candidate_features = candidate_features,
        proportion_noise_features = proportion_noise_features,
        .complexity = complexity
      )
    ),
    dc = dc
  )

  extra <- switch(
    outcome,
    binary = list(
      mu_lp = get_param(tune_param, "mu_lp"),
      beta_signal = get_param(tune_param, "beta_signal"),
      baseline_prob = outcome_prevalence
    ),
    continuous = list(beta_signal = get_param(tune_param, "beta_signal")),
    survival = list(
      baseline_hazard = baseline_hazard,
      beta_signal = get_param(tune_param, "beta_signal"),
      censoring_rate = censoring_rate
    )
  )
  data_spec <- list(
    type = outcome,
    args = make_data_args(
      signal_parameters,
      noise_parameters,
      complexity,
      dc,
      extra = extra
    )
  )
  f <- default_data_generators(data_spec)
  # The large-sample performance, used by the start-value heuristics as
  # simulate_custom()'s `c_statistic`.
  attr(f, "maximum_achievable_performance") <- switch(
    outcome,
    binary = maximum_achievable_cstatistic,
    continuous = maximum_achievable_rsquared,
    survival = maximum_achievable_cindex
  )
  attr(f, "settings") <- list(
    signal_parameters = signal_parameters,
    noise_parameters = noise_parameters,
    complexity = complexity,
    data_control = dc,
    outcome_prevalence = outcome_prevalence,
    censoring_rate = censoring_rate,
    baseline_hazard = if (outcome == "survival") baseline_hazard
  )
  list(data_function = as_component(f, "data"), dc = dc)
}

#' @export
print.pmsims_component <- function(x, ...) {
  component <- attr(x, "component", exact = TRUE)
  outcome <- attr(x, "outcome", exact = TRUE)
  if (identical(attr(x, "source", exact = TRUE), "synthpop")) {
    s <- attr(x, "settings", exact = TRUE)
    big <- function(v) format(v, big.mark = ",", scientific = FALSE)
    cat(sprintf(
      "<pmsims data generator from a dataset, %s outcome>\n",
      outcome
    ))
    cat(sprintf(
      "  synthetic population of %s rows (synthpop, %s): %s training, %s test\n",
      big(attr(x, "pool_size", exact = TRUE)),
      paste(unique(s$method), collapse = "/"),
      big(attr(x, "train_pool_size", exact = TRUE)),
      big(attr(x, "test_pool_size", exact = TRUE))
    ))
    cat(sprintf(
      "  from %s complete rows of %s; %d predictor column%s\n",
      big(s$rows_used),
      big(s$source_rows),
      length(s$predictors),
      if (length(s$predictors) == 1L) "" else "s"
    ))
    return(invisible(x))
  }
  what <- switch(
    component,
    model = sprintf(
      "model %s",
      pmsims_model_label(attr(x, "model", exact = TRUE), outcome) %||%
        attr(x, "model", exact = TRUE)
    ),
    metric = sprintf(
      "metric %s",
      pmsims_metric_label(attr(x, "metric", exact = TRUE), outcome) %||%
        attr(x, "metric", exact = TRUE)
    ),
    data = "data generator",
    component
  )
  cat(sprintf("<pmsims built-in %s, %s outcome>\n", what, outcome))
  if (identical(component, "data")) {
    s <- attr(x, "settings", exact = TRUE)
    cat(sprintf(
      "  %s signal and %s noise predictors, complexity %s\n",
      s$signal_parameters,
      s$noise_parameters,
      s$complexity
    ))
  }
  invisible(x)
}

#' Predictions from a built-in model
#'
#' For custom metrics that score built-in models: returns the predictions of a
#' model fitted by [pmsims_model()] on the scale the built-in metrics use. In a
#' metric function `function(test_data, fit, model)`, call
#' `pmsims_predict(fit, test_data, model, outcome)`.
#'
#' @param fit A model fitted by a built-in model function.
#' @param newdata Data frame of new data. Outcome columns (`y`, `time`,
#'   `event`) are dropped.
#' @param model The built-in model name (the third argument a metric function
#'   receives).
#' @param outcome Outcome type: `"binary"`, `"continuous"` or `"survival"`.
#'
#' @return Numeric vector: the probability that `y = 1` (binary), the predicted
#'   mean (continuous), or the linear predictor on the log-hazard scale
#'   (survival).
#' @seealso [pmsims_model()], [pmsims_metric()]
#' @examples
#' d <- data.frame(y = rbinom(200, 1, 0.3), x1 = rnorm(200), x2 = rnorm(200))
#' fit <- pmsims_model("glm")(d)
#' head(pmsims_predict(fit, d, "glm", "binary"))
#' @export
pmsims_predict <- function(fit, newdata, model, outcome) {
  outcome <- check_outcome(outcome)
  if (!is.data.frame(newdata)) {
    newdata <- as.data.frame(newdata)
  }
  x <- newdata[, !names(newdata) %in% c("y", "time", "event"), drop = FALSE]
  type <- if (outcome == "survival") "lp" else "response"
  as.numeric(predict_custom(x, NULL, fit, model, type = type))
}

# -----------------------------------------------------------------------------
# Custom models scored by built-in metrics
# -----------------------------------------------------------------------------

# Wrap a custom model function so that its fits carry how to predict them.
# predict_custom() recognises the wrapper whatever the model is called.
wrap_custom_model <- function(model_function, outcome) {
  predict_function <- attr(model_function, "predict", exact = TRUE)
  if (!is.null(predict_function) && !is.function(predict_function)) {
    cli::cli_abort(
      "{.code attr(model_function, \"predict\")} must be a function {.code function(fit, newdata)}."
    )
  }
  force(model_function)
  force(outcome)
  wrapped <- function(data) {
    structure(
      list(
        fit = model_function(data),
        predict = predict_function,
        outcome = outcome
      ),
      class = "pmsims_custom_fit"
    )
  }
  attr(wrapped, "model") <- attr(model_function, "model", exact = TRUE) %||%
    "custom"
  attr(wrapped, "outcome") <- outcome
  wrapped
}

custom_prediction_scale <- function(outcome) {
  switch(
    outcome,
    binary = "the probability that y = 1",
    continuous = "the predicted mean of y",
    survival = "the linear predictor on the log-hazard scale"
  )
}

predict_custom_fit <- function(fit, x, type) {
  outcome <- fit$outcome
  pred <- tryCatch(
    if (!is.null(fit$predict)) {
      fit$predict(fit$fit, x)
    } else {
      switch(
        outcome,
        binary = stats::predict(fit$fit, newdata = x, type = "response"),
        continuous = stats::predict(fit$fit, newdata = x),
        survival = stats::predict(fit$fit, newdata = x, type = "lp")
      )
    },
    error = function(e) {
      cli::cli_abort(
        c(
          "Could not predict from the custom model for a built-in metric: {conditionMessage(e)}",
          "i" = "Set {.code attr(model_function, \"predict\")} to {.code function(fit, newdata)} returning {custom_prediction_scale(outcome)}."
        ),
        call = NULL
      )
    }
  )
  pred <- drop(pred)
  if (!is.numeric(pred) || length(pred) != nrow(x)) {
    cli::cli_abort(
      c(
        "The custom model's predictions must be a numeric vector with one value per row of {.arg newdata}.",
        "i" = "Set {.code attr(model_function, \"predict\")} to {.code function(fit, newdata)} returning {custom_prediction_scale(outcome)}."
      ),
      call = NULL
    )
  }
  pred <- as.numeric(pred)
  if (outcome == "binary") {
    if (any(pred < 0 | pred > 1, na.rm = TRUE)) {
      cli::cli_abort(
        "Predictions from a custom binary model must be probabilities between 0 and 1.",
        call = NULL
      )
    }
    if (type == "link") {
      eps <- 1e-12
      return(stats::qlogis(pmin(pmax(pred, eps), 1 - eps)))
    }
    return(pred)
  }
  if (outcome == "survival" && !type %in% c("lp", "link")) {
    cli::cli_abort(
      "Custom survival models give only a linear predictor, not {.val {type}} predictions.",
      call = NULL
    )
  }
  pred
}

# -----------------------------------------------------------------------------
# Resolving components in simulate_custom()
# -----------------------------------------------------------------------------

# Draw a small sample from a data function without disturbing the RNG. Returns
# NULL if the data function fails.
probe_data <- function(data_function, n = 200L) {
  tryCatch(
    with_rng_restored(data_function(n)),
    error = function(e) NULL
  )
}

# The outcome type a sample of data implies, or NULL with the reason.
infer_outcome <- function(sample) {
  if (!is.data.frame(sample) && !is.matrix(sample)) {
    return(NULL)
  }
  cols <- colnames(sample)
  if (all(c("time", "event") %in% cols)) {
    return("survival")
  }
  if ("y" %in% cols) {
    y <- sample[, "y"]
    if (is.numeric(y) || is.logical(y)) {
      y <- as.numeric(y)
      if (all(y[!is.na(y)] %in% c(0, 1))) {
        return("binary")
      }
      return("continuous")
    }
  }
  NULL
}

# Check that custom data suit the built-in model and/or metric they are used
# with. Errors name what is wrong.
check_data_contract <- function(sample, outcome, model = NULL) {
  if (is.null(sample)) {
    cli::cli_abort(
      "{.arg data_function} failed when called with a small sample size, so its output could not be checked."
    )
  }
  if (!is.data.frame(sample)) {
    cli::cli_abort(c(
      "Built-in models and metrics need {.arg data_function} to return a data frame.",
      "x" = "It returned an object of class {.cls {class(sample)}}."
    ))
  }
  outcome_cols <- if (outcome == "survival") c("time", "event") else "y"
  missing_cols <- setdiff(outcome_cols, names(sample))
  if (length(missing_cols)) {
    cli::cli_abort(c(
      "Built-in models and metrics for {outcome} outcomes need column{?s} {.val {outcome_cols}}.",
      "x" = "The data have no column{?s} {.val {missing_cols}}."
    ))
  }
  binary_col <- switch(outcome, binary = "y", survival = "event", NULL)
  if (!is.null(binary_col)) {
    v <- sample[[binary_col]]
    if (!(is.numeric(v) || is.logical(v)) || !all(v[!is.na(v)] %in% c(0, 1))) {
      cli::cli_abort(
        "Column {.val {binary_col}} must be coded 0/1 for built-in {outcome} models and metrics."
      )
    }
  }
  predictors <- setdiff(names(sample), outcome_cols)
  if (!length(predictors)) {
    cli::cli_abort("The data have no predictor columns.")
  }
  if (!is.null(model) && !model %in% c("glm", "lm", "coxph")) {
    numeric_ok <- vapply(
      sample[predictors],
      function(v) is.numeric(v) || is.logical(v),
      logical(1)
    )
    if (!all(numeric_ok)) {
      cli::cli_abort(c(
        "The built-in {.val {model}} model needs numeric predictors.",
        "x" = "Not numeric: {.val {predictors[!numeric_ok]}}.",
        "i" = "Convert factors to indicator columns, e.g. with {.fn model.matrix}."
      ))
    }
  }
  invisible(TRUE)
}

#' Resolve the three components of a custom simulation
#'
#' Turns character shorthand into built-in components, settles the outcome
#' type, checks that custom data suit any built-in model or metric, and wraps
#' custom models scored by built-in metrics. Returns the components and a
#' record of which were built in.
#' @keywords internal
#' @noRd
resolve_components <- function(
  data_function,
  model_function,
  metric_function,
  outcome = NULL
) {
  if (missing(data_function) || is.null(data_function)) {
    cli::cli_abort("{.arg data_function} is missing.")
  }
  if (!is.null(outcome)) {
    outcome <- check_outcome(outcome)
  }
  # A dataset in place of a generator: a synthetic population with the
  # default settings (see R/data_from.R).
  if (is.data.frame(data_function)) {
    cli::cli_alert_info(c(
      "Building a synthetic population from the data with {.fn pmsims_data_from}. ",
      "Call it yourself to set the pool size or to reuse the population."
    ))
    data_function <- pmsims_data_from(data_function, outcome = outcome)
  }
  if (!is.function(data_function)) {
    cli::cli_abort(
      "{.arg data_function} must be a function of the sample size {.arg n}, or a data frame."
    )
  }
  for (arg in c("model_function", "metric_function")) {
    value <- get(arg)
    ok <- is.function(value) ||
      (is.character(value) && length(value) == 1L && !is.na(value))
    if (!ok) {
      cli::cli_abort(
        "{.arg {arg}} must be a function or the name of a built-in {sub('_function', '', arg)}."
      )
    }
  }

  # The outcome, from the argument or the components' attributes.
  declared <- c(
    outcome = outcome,
    data_function = attr(data_function, "outcome", exact = TRUE),
    model_function = if (is.function(model_function)) {
      attr(model_function, "outcome", exact = TRUE)
    },
    metric_function = if (is.function(metric_function)) {
      attr(metric_function, "outcome", exact = TRUE)
    }
  )
  if (length(unique(declared)) > 1L) {
    cli::cli_abort(c(
      "The components are for different outcome types.",
      stats::setNames(
        sprintf("%s: %s", names(declared), declared),
        rep("*", length(declared))
      )
    ))
  }
  outcome <- if (length(declared)) unname(declared[[1]])

  needs_builtin <- is.character(model_function) ||
    is.character(metric_function)
  custom_data <- !is_builtin(data_function)
  sample <- NULL
  if (is.null(outcome) || (custom_data && needs_builtin)) {
    sample <- probe_data(data_function)
  }
  if (is.null(outcome)) {
    outcome <- infer_outcome(sample)
    if (needs_builtin) {
      if (is.null(outcome)) {
        cli::cli_abort(c(
          "Could not tell the outcome type, which built-in components need.",
          "i" = "Set {.arg outcome} to {.val {pmsims_outcomes}}."
        ))
      }
      cli::cli_alert_info(
        "Treating the outcome as {outcome}, from the data. Set {.arg outcome} to override."
      )
    }
  }

  if (is.character(model_function)) {
    model_function <- pmsims_model(model_function, outcome)
  }
  if (is.character(metric_function)) {
    metric_function <- pmsims_metric(metric_function, outcome)
  }

  builtin <- c(
    data = is_builtin(data_function),
    model = is_builtin(model_function),
    metric = is_builtin(metric_function)
  )
  model_name <- attr(model_function, "model", exact = TRUE)

  if (custom_data && (builtin[["model"]] || builtin[["metric"]])) {
    if (is.null(sample)) {
      sample <- probe_data(data_function)
    }
    check_data_contract(
      sample,
      outcome,
      model = if (builtin[["model"]]) model_name
    )
  }

  # A built-in metric predicts by model name; a model it cannot name is
  # predicted through its "predict" attribute or predict().
  if (
    builtin[["metric"]] &&
      !(length(model_name) == 1L && model_name %in% predictable_models)
  ) {
    model_function <- wrap_custom_model(model_function, outcome)
  }

  # Record the outcome on the data function, for the start-value heuristics
  # and the result. Attributes on the local copy do not change its formals.
  if (!is.null(outcome) && is.null(attr(data_function, "outcome"))) {
    attr(data_function, "outcome") <- outcome
  }

  list(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    outcome = outcome,
    builtin = builtin
  )
}

# The name a component was passed under, when it was passed as a variable
# (`model_function = elastic_net`), for printed results. NA otherwise.
component_call_name <- function(expr) {
  if (is.symbol(expr)) as.character(expr) else NA_character_
}

# Describe the data generator on the result, for print(): the settings of a
# built-in generator (as the wrappers record them), or the source and
# predictor count of a dataset or custom generator.
describe_data_source <- function(result, data_function, builtin_data) {
  if (identical(attr(data_function, "source", exact = TRUE), "synthpop")) {
    s <- attr(data_function, "settings", exact = TRUE)
    result$data_source <- list(
      type = "dataset",
      rows_used = s$rows_used,
      source_rows = s$source_rows,
      predictors = length(s$predictors),
      pool_size = attr(data_function, "pool_size", exact = TRUE)
    )
  } else if (isTRUE(builtin_data)) {
    s <- attr(data_function, "settings", exact = TRUE)
    dc <- s$data_control
    large_sample <- attr(
      data_function,
      "maximum_achievable_performance",
      exact = TRUE
    )
    outcome <- attr(data_function, "outcome", exact = TRUE)
    fields <- list(
      signal_parameters = s$signal_parameters,
      noise_parameters = s$noise_parameters,
      complexity = s$complexity,
      nonlinear_strength = dc$effective_nonlinear_strength,
      correlation = dc$correlation,
      predictor_distribution = dc$effective_distribution,
      predictor_type = dc$predictor_type,
      binary_predictor_prevalence = dc$binary_prevalence,
      outcome_prevalence = s$outcome_prevalence,
      censoring_rate = s$censoring_rate,
      baseline_hazard = s$baseline_hazard
    )
    large_sample_field <- switch(
      outcome %||% "",
      binary = "maximum_achievable_cstatistic",
      continuous = "maximum_achievable_rsquared",
      survival = "maximum_achievable_cindex",
      NULL
    )
    if (!is.null(large_sample_field)) {
      fields[[large_sample_field]] <- large_sample
    }
    # The wrappers set these fields themselves afterwards; fill only gaps.
    for (nm in names(fields)) {
      if (is.null(result[[nm]]) && !is.null(fields[[nm]])) {
        result[[nm]] <- fields[[nm]]
      }
    }
    result$data_source <- list(type = "built-in")
  } else {
    # A small sample, with the RNG restored, gives the predictor count.
    sample <- probe_data(data_function, 20L)
    cols <- if (is.data.frame(sample) || is.matrix(sample)) colnames(sample)
    result$data_source <- list(
      type = "custom",
      predictors = if (length(cols)) {
        sum(!cols %in% c("y", "time", "event"))
      }
    )
  }
  result
}
