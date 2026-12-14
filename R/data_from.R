# =============================================================================
# A dataset in place of a data generator
#
# pmsims_data_from() turns a dataset into a data generator for
# simulate_custom(). synthpop fits its sequential models to the data once and
# generates a large synthetic population (the "pool"); each replicate then
# samples rows from the pool. Synthesis is slow (about a minute for a million
# rows of ten columns) but sampling is fast, so the search itself costs no more
# than with a simulated generator.
#
# The pool stands in for the population, so it must be large next to the
# training sets: if a training set were a large share of the pool, replicates
# would share most of their rows, vary less than independent samples do, and
# the sample size would come out too small.
#
# The pool is split into disjoint test and training parts. The evaluator draws
# each replicate's test set from the test part (through the
# "test_data_function" attribute, see new_evaluator()) and its training set
# from the training part, so the two never share rows. Each draw samples
# without replacement, using the replicate's random-number stream, so results
# are reproducible and the same for any number of cores.
# =============================================================================

#' Data generator from a dataset, via a synthetic population
#'
#' Builds a data generator for [simulate_custom()] from a dataset rather than
#' a simulation model. The dataset is passed once to [synthpop::syn()], which
#' generates a large synthetic population with the same joint distribution, as
#' far as its models capture it. Each simulation replicate then samples its
#' training and test sets from that population. Synthesis runs once, which is
#' slow for a large pool, and sampling is fast.
#'
#' @details
#' The data are prepared as follows before synthesis:
#' \itemize{
#'   \item Outcome columns are renamed `y`, or `time` and `event`, so that
#'     built-in models and metrics can use them. Binary outcomes are coded
#'     0/1: a logical is `TRUE` = 1, and for a two-level factor or character
#'     column the second level (in sorted order for characters) is 1, which
#'     is reported in a message.
#'   \item Rows with missing values are dropped, with a message saying how
#'     many.
#'   \item Character columns become factors, logical predictors become 0/1,
#'     and predictors with a single value are dropped.
#'   \item The outcome columns are synthesised last, so they are modelled
#'     given all the predictors.
#' }
#' After synthesis, with `factors = "indicators"`, each factor predictor
#' (ordered or not) is replaced by 0/1 indicator columns, one per level after
#' the first, so that penalised and tree-based models, which need numeric
#' predictors, can be used. Convert ordered factors with numeric levels to
#' numbers beforehand to keep them as one column.
#'
#' The pool is split into a test part (`test_share` of the rows) and a
#' training part. Test sets are drawn from the test part and training sets
#' from the training part, each without replacement, so a replicate's test and
#' training rows never coincide. In [simulate_custom()], `test_n` must not
#' exceed the test part, and the search does not go beyond the training part.
#'
#' @section How close is the population to the data?:
#' The synthetic population reproduces the data only as well as synthpop's
#' models do. CART synthesis, the default, follows the data closely, so a
#' synthetic population built from a small dataset carries that sample's
#' quirks, and the maximum achievable performance can be optimistic. Check it
#' with [pmsims_max_performance()], and compare the two datasets with
#' [synthpop::compare()] if needed. Many synthetic rows can exactly repeat a
#' row of the data, particularly when all the variables are categorical, so
#' do not share the generator or its output when the data are confidential.
#'
#' @section Time and memory:
#' Synthesis time grows with the pool size and the number of columns, and
#' factor columns are much slower than numeric ones. A million rows of ten
#' numeric columns takes about a minute; with ten factor columns of ten
#' levels each, about five. Use a smaller `pool_size` to try things out, and
#' build the generator once to reuse it across targets, models and metrics.
#'
#' The pool is held in memory, and in the [simulate_custom()] result. A pool
#' of a million rows and ten numeric columns takes about 140 MB, and synthesis
#' briefly needs about 1 GB.
#'
#' @param data A data frame.
#' @param y Name of the outcome column, for a binary or continuous outcome.
#'   Defaults to a column named `"y"`.
#' @param time,event Names of the survival time and event-indicator columns.
#'   Default to columns named `"time"` and `"event"`. The event indicator must
#'   be 0/1 or logical.
#' @param outcome Optional outcome type, `"binary"`, `"continuous"` or
#'   `"survival"`. Inferred when not given: survival with `time` and `event`;
#'   binary for a 0/1, logical or two-level outcome; continuous for other
#'   numeric outcomes.
#' @param pool_size Number of rows in the synthetic population.
#' @param test_share Share of the pool kept for test sets.
#' @param factors `"indicators"` (the default) replaces factor predictors by
#'   0/1 indicator columns after synthesis. `"keep"` leaves them as factors,
#'   which [glm()], [lm()] and [survival::coxph()] (the built-in `"glm"`,
#'   `"lm"` and `"coxph"` models) can use.
#' @param method Synthesis method, passed to [synthpop::syn()]: `"cart"` (the
#'   default) or `"parametric"`, or one method per column.
#' @param seed Seed for the synthesis and the split of the pool. By default,
#'   it is drawn from the session's RNG, so [set.seed()] makes the pool
#'   reproducible.
#' @param progress Logical; report the time taken by synthesis.
#' @param ... Further arguments to [synthpop::syn()], such as `minnumlevels`.
#'
#' @return A data generator: a function of the training sample size, `n`,
#'   returning `n` rows sampled from the training part of the pool. Its
#'   attributes record the outcome type, the pool sizes and how the data were
#'   prepared (`attr(gen, "settings")`), and its `"test_data_function"`
#'   attribute draws test sets.
#' @seealso [simulate_custom()], [pmsims_max_performance()], [pmsims_data()]
#'   for a simulated generator.
#' @examplesIf requireNamespace("synthpop", quietly = TRUE)
#' \donttest{
#' set.seed(1)
#' d <- data.frame(
#'   age = rnorm(500, 50, 10),
#'   group = sample(c("a", "b", "c"), 500, replace = TRUE)
#' )
#' d$status <- rbinom(500, 1, plogis(-2 + 0.04 * d$age + (d$group == "b")))
#' gen <- pmsims_data_from(d, y = "status", pool_size = 1e5)
#' gen
#' head(gen(5))
#' }
#' @export
pmsims_data_from <- function(
  data,
  y = NULL,
  time = NULL,
  event = NULL,
  outcome = NULL,
  pool_size = 1e6,
  test_share = 0.2,
  factors = c("indicators", "keep"),
  method = "cart",
  seed = NULL,
  progress = TRUE,
  ...
) {
  require_optional_packages("synthpop", "pmsims_data_from()")
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  data <- as.data.frame(data)
  factors <- match.arg(factors)
  if (
    !is.numeric(pool_size) ||
      length(pool_size) != 1L ||
      !is.finite(pool_size) ||
      pool_size < 1000
  ) {
    cli::cli_abort("{.arg pool_size} must be a single number of at least 1000.")
  }
  pool_size <- as.integer(round(pool_size))
  if (
    !is.numeric(test_share) ||
      length(test_share) != 1L ||
      !(test_share > 0 && test_share < 1)
  ) {
    cli::cli_abort("{.arg test_share} must be a single number between 0 and 1.")
  }
  if (!is.null(outcome)) {
    outcome <- check_outcome(outcome)
  }

  spec <- data_from_outcome_columns(data, y, time, event, outcome)
  prepared <- prepare_data_for_synthesis(data, spec)
  d <- prepared$data

  if (is.null(seed)) {
    seed <- sample.int(.Machine$integer.max, 1L)
  }
  if (isTRUE(progress)) {
    cli::cli_alert_info(
      "Synthesising a population of {format(pool_size, big.mark = ',')} rows from {format(nrow(d), big.mark = ',')} with synthpop."
    )
  }
  t0 <- Sys.time()
  synthetic <- with_rng_restored(
    synthpop::syn(
      d,
      method = method,
      k = pool_size,
      seed = seed,
      print.flag = FALSE,
      ...
    )
  )$syn
  elapsed <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (isTRUE(progress)) {
    cli::cli_alert_success("Synthesis took {prettyunits_seconds(elapsed)}.")
  }

  pool <- finish_pool(synthetic, spec, factors)
  n_test <- max(1L, as.integer(round(test_share * pool_size)))
  # The split is random, on its own seed, rather than relying on synthpop's
  # rows being in no particular order.
  test_rows <- with_rng_restored({
    set.seed(seed)
    sample.int(pool_size, n_test)
  })
  test_pool <- pool[test_rows, , drop = FALSE]
  train_pool <- pool[-test_rows, , drop = FALSE]
  rownames(test_pool) <- NULL
  rownames(train_pool) <- NULL
  rm(pool, synthetic)

  data_function <- pool_sampler(train_pool, "training")
  outcome_cols <- if (spec$outcome == "survival") c("time", "event") else "y"
  predictors <- setdiff(names(train_pool), outcome_cols)
  attr(data_function, "test_data_function") <- pool_sampler(test_pool, "test")
  attr(data_function, "component") <- "data"
  attr(data_function, "builtin") <- FALSE
  attr(data_function, "source") <- "synthpop"
  attr(data_function, "outcome") <- spec$outcome
  attr(data_function, "pool_size") <- pool_size
  attr(data_function, "train_pool_size") <- nrow(train_pool)
  attr(data_function, "test_pool_size") <- nrow(test_pool)
  attr(data_function, "settings") <- list(
    source_rows = nrow(data),
    rows_used = nrow(d),
    rows_dropped = prepared$rows_dropped,
    columns_dropped = prepared$columns_dropped,
    outcome_columns = spec$columns,
    event_level = spec$event_level,
    predictors = predictors,
    factors = factors,
    method = method,
    seed = seed,
    synthesis_seconds = elapsed
  )
  class(data_function) <- c("pmsims_data", "pmsims_component", "function")
  data_function
}

# A function drawing n rows, without replacement, from `pool`. Defined at the
# top level so the closure holds only the pool.
pool_sampler <- function(pool, part) {
  size <- nrow(pool)
  function(n) {
    n <- as.integer(round(n))
    if (n > size) {
      stop(
        sprintf(
          "Cannot draw %s rows from the %s part of the synthetic pool, which has %s.",
          n,
          part,
          size
        ),
        call. = FALSE
      )
    }
    out <- pool[sample.int(size, n), , drop = FALSE]
    rownames(out) <- NULL
    out
  }
}

prettyunits_seconds <- function(s) {
  if (s < 60) {
    sprintf("%.0f s", max(1, s))
  } else {
    sprintf("%.1f min", s / 60)
  }
}

# The outcome columns and type, with errors for anything ambiguous.
data_from_outcome_columns <- function(data, y, time, event, outcome) {
  cols <- names(data)
  if (is.null(y) && is.null(time) && is.null(event)) {
    if (
      identical(outcome, "survival") ||
        (all(c("time", "event") %in% cols) && !"y" %in% cols)
    ) {
      time <- "time"
      event <- "event"
    } else if ("y" %in% cols) {
      y <- "y"
    } else {
      cli::cli_abort(c(
        "Which column is the outcome?",
        "i" = "Name it with {.arg y}, or with {.arg time} and {.arg event} for a survival outcome."
      ))
    }
  }
  if (!is.null(y) && (!is.null(time) || !is.null(event))) {
    cli::cli_abort(
      "Give either {.arg y} or {.arg time} and {.arg event}, not both."
    )
  }
  if (is.null(y) && (is.null(time) || is.null(event))) {
    cli::cli_abort(
      "A survival outcome needs both {.arg time} and {.arg event}."
    )
  }
  given <- c(y = y, time = time, event = event)
  for (role in names(given)) {
    col <- given[[role]]
    if (!is.character(col) || length(col) != 1L || !col %in% cols) {
      cli::cli_abort(
        "{.arg {role}} must name a column of {.arg data}; there is no column {.val {col}}."
      )
    }
  }
  # Predictors cannot keep a name that the outcome columns will take.
  clash <- setdiff(intersect(c("y", "time", "event"), cols), given)
  if (length(clash)) {
    cli::cli_abort(c(
      "Predictor{?s} {.val {clash}} would clash with the outcome column names pmsims uses.",
      "i" = "Rename predictors called {.val y}, {.val time} or {.val event} before calling {.fn pmsims_data_from}."
    ))
  }

  event_level <- NULL
  if (!is.null(y)) {
    v <- data[[y]]
    two_level <- (is.factor(v) || is.character(v)) &&
      length(unique(v[!is.na(v)])) == 2L
    inferred <- if (is.logical(v) || two_level) {
      "binary"
    } else if (is.numeric(v)) {
      if (all(v[!is.na(v)] %in% c(0, 1))) "binary" else "continuous"
    } else {
      cli::cli_abort(c(
        "Outcome column {.val {y}} must be numeric, logical, or a factor or character column with two values.",
        "x" = "It is {.cls {class(v)}}{if (is.factor(v) || is.character(v)) paste0(' with ', length(unique(v[!is.na(v)])), ' values') else ''}."
      ))
    }
    if (is.null(outcome)) {
      outcome <- inferred
    } else if (outcome == "survival") {
      cli::cli_abort(
        "A survival outcome needs {.arg time} and {.arg event}, not {.arg y}."
      )
    } else if (outcome != inferred) {
      cli::cli_abort(c(
        "Outcome column {.val {y}} does not look {outcome}.",
        "i" = if (outcome == "binary") {
          "A binary outcome must be 0/1, logical, or a factor or character column with two values."
        } else {
          "A continuous outcome must be numeric with more than two values."
        }
      ))
    }
    if (outcome == "binary" && (is.factor(v) || is.character(v))) {
      levs <- if (is.factor(v)) {
        levels(droplevels(v))
      } else {
        sort(unique(v[!is.na(v)]))
      }
      event_level <- levs[[2]]
      cli::cli_alert_info(
        "Coding {.val {y}} = {.val {event_level}} as 1 and {.val {levs[[1]]}} as 0."
      )
    }
  } else {
    if (!is.null(outcome) && outcome != "survival") {
      cli::cli_abort(
        "{.arg time} and {.arg event} give a survival outcome, not {outcome}."
      )
    }
    outcome <- "survival"
    tv <- data[[time]]
    ev <- data[[event]]
    if (!is.numeric(tv) || any(tv[!is.na(tv)] <= 0)) {
      cli::cli_abort(
        "Survival times in {.val {time}} must be positive numbers."
      )
    }
    if (
      !(is.logical(ev) || (is.numeric(ev) && all(ev[!is.na(ev)] %in% c(0, 1))))
    ) {
      cli::cli_abort("Event indicator {.val {event}} must be 0/1 or logical.")
    }
  }
  list(outcome = outcome, columns = given, event_level = event_level)
}

# Rename outcome columns, code types for synthesis, drop incomplete rows and
# constant predictors, and put the outcome columns last.
prepare_data_for_synthesis <- function(data, spec) {
  given <- spec$columns
  names(data)[match(given, names(data))] <- names(given)
  outcome_cols <- names(given)

  if (!is.null(spec$event_level)) {
    data$y <- as.integer(as.character(data$y) == spec$event_level)
  }
  # Binary columns are synthesised as factors, so CART classifies them.
  for (col in intersect(c("y", "event"), outcome_cols)) {
    if (spec$outcome == "continuous" && col == "y") {
      next
    }
    data[[col]] <- factor(as.integer(data[[col]]), levels = c(0L, 1L))
  }

  predictors <- setdiff(names(data), outcome_cols)
  if (!length(predictors)) {
    cli::cli_abort("{.arg data} has no predictor columns besides the outcome.")
  }
  for (col in predictors) {
    v <- data[[col]]
    if (is.character(v)) {
      data[[col]] <- factor(v)
    } else if (is.logical(v)) {
      data[[col]] <- as.integer(v)
    } else if (!(is.numeric(v) || is.factor(v))) {
      cli::cli_abort(c(
        "Predictor {.val {col}} has class {.cls {class(v)}}.",
        "i" = "Predictors must be numeric, logical, character or factor columns; convert or drop it."
      ))
    }
  }

  complete <- stats::complete.cases(data)
  rows_dropped <- sum(!complete)
  if (rows_dropped) {
    cli::cli_alert_info(
      "Dropping {rows_dropped} row{?s} with missing values ({sprintf('%.1f', 100 * rows_dropped / nrow(data))}%), leaving {sum(complete)}."
    )
    data <- data[complete, , drop = FALSE]
  }
  if (nrow(data) < 20L) {
    cli::cli_abort(
      "Only {nrow(data)} complete row{?s}; synthesis needs at least 20."
    )
  }
  for (col in predictors) {
    if (is.factor(data[[col]])) {
      data[[col]] <- droplevels(data[[col]])
    }
  }
  constant <- predictors[vapply(
    predictors,
    function(col) length(unique(data[[col]])) < 2L,
    logical(1)
  )]
  if (length(constant)) {
    cli::cli_alert_info(
      "Dropping predictor{?s} {.val {constant}}, which take{?s/} a single value."
    )
    predictors <- setdiff(predictors, constant)
    if (!length(predictors)) {
      cli::cli_abort("No predictors vary in the complete rows of {.arg data}.")
    }
  }
  for (col in outcome_cols) {
    if (length(unique(data[[col]])) < 2L) {
      cli::cli_abort("The outcome column {.val {col}} takes a single value.")
    }
  }
  synthesis_order <- c(predictors, rev(sort(outcome_cols)))
  rownames(data) <- NULL
  list(
    data = data[, synthesis_order, drop = FALSE],
    rows_dropped = rows_dropped,
    columns_dropped = constant
  )
}

# Turn synthpop's output into the data frame the components expect: outcome
# columns first and numeric, then the predictors, with factors as indicators
# when asked.
finish_pool <- function(synthetic, spec, factors) {
  outcome_cols <- if (spec$outcome == "survival") c("time", "event") else "y"
  for (col in intersect(c("y", "event"), outcome_cols)) {
    if (is.factor(synthetic[[col]])) {
      synthetic[[col]] <- as.integer(as.character(synthetic[[col]]))
    }
  }
  predictors <- synthetic[,
    setdiff(names(synthetic), outcome_cols),
    drop = FALSE
  ]
  is_factor <- vapply(predictors, is.factor, logical(1))
  if (factors == "indicators" && any(is_factor)) {
    # Each factor's indicator columns go where the factor was.
    pieces <- lapply(names(predictors), function(col) {
      v <- predictors[[col]]
      if (!is.factor(v)) {
        return(predictors[, col, drop = FALSE])
      }
      levs <- levels(v)[-1]
      ind <- lapply(levs, function(l) as.integer(v == l))
      names(ind) <- paste0(col, levs)
      ind <- as.data.frame(ind, optional = TRUE)
      # A level the synthetic data never use gives a column of zeros.
      ind[, colSums(ind) > 0, drop = FALSE]
    })
    predictors <- do.call(cbind, pieces)
    names(predictors) <- make.names(names(predictors), unique = TRUE)
  }
  out <- cbind(synthetic[, outcome_cols, drop = FALSE], predictors)
  rownames(out) <- NULL
  out
}

#' Maximum achievable performance
#'
#' Estimates the performance a model reaches with a very large training set:
#' the ceiling that `target_performance` in [simulate_custom()] must lie below
#' (or the floor it must lie above, for a metric where smaller is better, such
#' as the Brier score).
#' It fits the model to `reps` training sets of `n` rows and scores each on a
#' test set of `test_n` rows. The components are given as in
#' [simulate_custom()], including names of built-in models and metrics.
#'
#' @inheritParams simulate_custom
#' @param n Training sample size. For a generator from [pmsims_data_from()],
#'   at most the training part of its pool.
#' @param reps Number of training sets.
#' @param test_n Size of each test set.
#'
#' @return A list of class `pmsims_max_performance` with the mean (`estimate`)
#'   and standard deviation (`sd`) of the replicate values, the values
#'   themselves, and `n`, `reps`, `test_n`, `metric`, `higher_is_better` and
#'   `failed` (the number of replicates that failed to fit or score).
#' @seealso [simulate_custom()], [pmsims_data_from()]
#' @examples
#' \donttest{
#' gen <- pmsims_data(
#'   "binary",
#'   signal_parameters = 5,
#'   outcome_prevalence = 0.3,
#'   maximum_achievable_cstatistic = 0.8
#' )
#' pmsims_max_performance(gen, "glm", "auc", n = 20000, reps = 3)
#' }
#' @export
pmsims_max_performance <- function(
  data_function,
  model_function,
  metric_function,
  n = 1e5,
  reps = 5,
  test_n = 30000,
  outcome = NULL
) {
  components <- resolve_components(
    data_function = data_function,
    model_function = model_function,
    metric_function = metric_function,
    outcome = outcome
  )
  data_function <- components$data_function
  model_function <- components$model_function
  metric_function <- components$metric_function
  for (arg in c("n", "reps", "test_n")) {
    v <- get(arg)
    if (!is.numeric(v) || length(v) != 1L || !is.finite(v) || v < 1) {
      cli::cli_abort("{.arg {arg}} must be a single positive number.")
    }
  }
  n <- as.integer(round(n))
  test_n <- as.integer(round(test_n))
  reps <- as.integer(round(reps))
  train_size <- attr(data_function, "train_pool_size", exact = TRUE)
  if (!is.null(train_size) && n > train_size) {
    cli::cli_alert_info(
      "Using n = {format(train_size, big.mark = ',')}, the training part of the synthetic pool."
    )
    n <- train_size
  }
  check_pool_test_n(data_function, test_n)
  test_data_function <- attr(
    data_function,
    "test_data_function",
    exact = TRUE
  ) %||%
    data_function
  model <- attr(model_function, "model", exact = TRUE)
  values <- vapply(
    seq_len(reps),
    function(r) {
      value <- tryCatch(
        suppressWarnings({
          test_data <- test_data_function(test_n)
          fit <- model_function(data_function(n))
          metric_function(test_data, fit, model)
        }),
        error = function(e) NA_real_
      )
      if (is.numeric(value) && length(value) == 1L && is.finite(value)) {
        as.numeric(value)
      } else {
        NA_real_
      }
    },
    numeric(1)
  )
  failed <- sum(is.na(values))
  if (failed == reps) {
    cli::cli_abort(
      "Every replicate failed to fit or score; check the components with a small {.arg n} first."
    )
  }
  structure(
    list(
      estimate = mean(values, na.rm = TRUE),
      sd = if (reps - failed > 1L) {
        stats::sd(values, na.rm = TRUE)
      } else {
        NA_real_
      },
      values = values,
      n = n,
      reps = reps,
      test_n = test_n,
      metric = attr(metric_function, "metric", exact = TRUE),
      higher_is_better = metric_higher_is_better(metric_function),
      outcome = components$outcome,
      failed = failed
    ),
    class = "pmsims_max_performance"
  )
}

#' @export
print.pmsims_max_performance <- function(x, digits = 3, ...) {
  label <- pmsims_metric_label(x$metric, x$outcome) %||%
    x$metric %||%
    "performance"
  cat(sprintf(
    "%s achievable %s: %s%s\n",
    if (isFALSE(x$higher_is_better)) "Best" else "Maximum",
    label,
    format(round(x$estimate, digits), nsmall = digits),
    if (is.finite(x$sd)) {
      sprintf(" (SD %s)", format(signif(x$sd, 2)))
    } else {
      ""
    }
  ))
  cat(sprintf(
    "  %d training set%s of %s rows, test sets of %s rows%s\n",
    x$reps,
    if (x$reps == 1L) "" else "s",
    format(x$n, big.mark = ","),
    format(x$test_n, big.mark = ","),
    if (x$failed) sprintf("; %d failed", x$failed) else ""
  ))
  invisible(x)
}

# --- Limits a synthetic pool puts on simulate_custom() ----------------------

check_pool_test_n <- function(data_function, test_n) {
  test_size <- attr(data_function, "test_pool_size", exact = TRUE)
  if (!is.null(test_size) && test_n > test_size) {
    cli::cli_abort(c(
      "{.arg test_n} ({format(test_n, big.mark = ',')}) is larger than the test part of the synthetic pool ({format(test_size, big.mark = ',')} rows).",
      "i" = "Lower {.arg test_n}, or raise {.arg pool_size} or {.arg test_share} in {.fn pmsims_data_from}."
    ))
  }
  invisible(TRUE)
}

# Check test_n and any user bounds against the pool, and cap max_n at the
# training part. Returns max_n.
apply_pool_limits <- function(
  data_function,
  test_n,
  max_n,
  max_sample_size,
  user_max_n
) {
  train_size <- attr(data_function, "train_pool_size", exact = TRUE)
  if (is.null(train_size)) {
    return(max_n)
  }
  check_pool_test_n(data_function, test_n)
  if (!is.null(max_sample_size) && max_sample_size > train_size) {
    cli::cli_abort(c(
      "{.arg max_sample_size} ({format(max_sample_size, big.mark = ',')}) is larger than the training part of the synthetic pool ({format(train_size, big.mark = ',')} rows).",
      "i" = "Lower it, or raise {.arg pool_size} in {.fn pmsims_data_from}."
    ))
  }
  if (max_n > train_size) {
    if (user_max_n) {
      cli::cli_alert_info(
        "Searching up to {format(train_size, big.mark = ',')}, the training part of the synthetic pool, rather than {.arg max_n}."
      )
    }
    max_n <- train_size
  }
  max_n
}

# Warn when the sample size is a large share of the training pool: training
# sets then overlap a lot, vary less than independent samples, and the sample
# size can come out too small.
warn_pool_share <- function(result, data_function, share = 0.1) {
  train_size <- attr(data_function, "train_pool_size", exact = TRUE)
  n <- suppressWarnings(as.numeric(result$min_n))
  if (
    is.null(train_size) ||
      length(n) != 1L ||
      !is.finite(n) ||
      n <= share * train_size
  ) {
    return(invisible(FALSE))
  }
  cli::cli_warn(c(
    "The sample size, {format(n, big.mark = ',')}, is {round(100 * n / train_size)}% of the training part of the synthetic pool.",
    "i" = "Training sets that share many rows vary less than independent samples, so the sample size may be too small. Rebuild the generator with a larger {.arg pool_size}."
  ))
  invisible(TRUE)
}
