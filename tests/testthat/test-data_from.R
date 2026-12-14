# pmsims_data_from(): a dataset in place of a data generator.

small_binary_data <- function(n = 300) {
  x1 <- rnorm(n)
  x2 <- rnorm(n)
  grp <- sample(c("a", "b", "c"), n, replace = TRUE)
  status <- ifelse(
    rbinom(n, 1, plogis(-0.5 + x1 + 0.5 * x2 + (grp == "b"))) == 1,
    "dead",
    "alive"
  )
  data.frame(status = status, x1 = x1, x2 = x2, grp = grp)
}

test_that("an evaluator draws test sets from a test_data_function attribute", {
  gen <- function(n) data.frame(y = rbinom(n, 1, 0.5), x = rnorm(n), part = 0)
  attr(gen, "test_data_function") <- function(n) {
    data.frame(y = rbinom(n, 1, 0.5), x = rnorm(n), part = 1)
  }
  seen <- new.env()
  model <- function(d) {
    seen$train <- unique(d$part)
    stats::glm(y ~ x, data = d, family = binomial)
  }
  metric <- function(test, fit, model) {
    seen$test <- unique(test$part)
    0.5
  }
  ev <- new_evaluator(gen, model, metric, test_n = 50, value_on_error = 0.5)
  ev$batch(40, 1)
  expect_equal(seen$train, 0)
  expect_equal(seen$test, 1)
})

test_that("pmsims_data_from() codes, renames and encodes the data", {
  skip_if_not_installed("synthpop")
  set.seed(1)
  d <- small_binary_data()
  expect_message(
    gen <- pmsims_data_from(
      d,
      y = "status",
      pool_size = 5000,
      progress = FALSE
    ),
    "Coding .*dead.* as 1"
  )
  expect_s3_class(gen, "pmsims_component")
  expect_equal(attr(gen, "outcome"), "binary")
  expect_equal(attr(gen, "train_pool_size"), 4000)
  expect_equal(attr(gen, "test_pool_size"), 1000)

  x <- gen(50)
  expect_equal(nrow(x), 50)
  expect_equal(names(x), c("y", "x1", "x2", "grpb", "grpc"))
  expect_true(all(vapply(x, is.numeric, logical(1))))
  expect_true(all(x$y %in% c(0, 1)))
  expect_equal(names(attr(gen, "test_data_function")(5)), names(x))

  # Synthetic prevalence near the data's.
  expect_equal(mean(gen(4000)$y), mean(d$status == "dead"), tolerance = 0.1)

  expect_output(print(gen), "synthetic population of 5,000 rows")
  expect_error(gen(4001), "Cannot draw 4001 rows from the training part")
  expect_error(
    attr(gen, "test_data_function")(1001),
    "test part of the synthetic pool"
  )
})

test_that("training and test parts of the pool do not share rows", {
  skip_if_not_installed("synthpop")
  # A stand-in for synthpop::syn() whose rows carry unique ids, so that the
  # split of the pool can be checked row by row.
  local_mocked_bindings(
    syn = function(data, k, ...) {
      list(syn = data.frame(x = seq_len(k), y = rnorm(k)))
    },
    .package = "synthpop"
  )
  set.seed(2)
  d <- data.frame(y = rnorm(200), x = rnorm(200))
  gen <- pmsims_data_from(d, pool_size = 2000, progress = FALSE)
  train <- gen(attr(gen, "train_pool_size"))
  test <- attr(gen, "test_data_function")(attr(gen, "test_pool_size"))
  expect_equal(attr(gen, "outcome"), "continuous")
  expect_length(intersect(train$x, test$x), 0)
  expect_setequal(c(train$x, test$x), 1:2000)
  # Within a draw, rows are sampled without replacement.
  expect_false(anyDuplicated(gen(1000)$x) > 0)
})

test_that("factors can be kept, and lasso then rejects them", {
  skip_if_not_installed("synthpop")
  set.seed(3)
  d <- small_binary_data()
  gen <- suppressMessages(pmsims_data_from(
    d,
    y = "status",
    pool_size = 3000,
    factors = "keep",
    progress = FALSE
  ))
  expect_true(is.factor(gen(10)$grp))
  expect_error(
    suppressMessages(simulate_custom(
      gen,
      "lasso",
      "auc",
      target_performance = 0.7,
      n_reps_total = 20,
      test_n = 500,
      progress = FALSE
    )),
    "numeric"
  )
})

test_that("missing rows and constant predictors are dropped with messages", {
  skip_if_not_installed("synthpop")
  set.seed(4)
  d <- data.frame(y = rbinom(100, 1, 0.4), x = rnorm(100), k = 1)
  d$x[1:5] <- NA
  expect_message(
    expect_message(
      gen <- pmsims_data_from(d, pool_size = 1000, progress = FALSE),
      "Dropping 5 rows with missing values"
    ),
    "Dropping predictor .*k"
  )
  s <- attr(gen, "settings")
  expect_equal(s$rows_dropped, 5)
  expect_equal(s$columns_dropped, "k")
  expect_equal(s$rows_used, 95)
  expect_equal(names(gen(3)), c("y", "x"))
})

test_that("survival data are renamed to time and event", {
  skip_if_not_installed("synthpop")
  set.seed(5)
  n <- 300
  x <- rnorm(n)
  t <- rexp(n, exp(0.7 * x))
  cens <- rexp(n, 0.5)
  d <- data.frame(
    futime = pmin(t, cens),
    died = t <= cens,
    x = x,
    x2 = rnorm(n)
  )
  gen <- pmsims_data_from(
    d,
    time = "futime",
    event = "died",
    pool_size = 3000,
    progress = FALSE
  )
  expect_equal(attr(gen, "outcome"), "survival")
  s <- gen(20)
  expect_equal(names(s), c("time", "event", "x", "x2"))
  expect_true(all(s$event %in% c(0, 1)))
  expect_true(all(s$time > 0))
})

test_that("pmsims_data_from() reports unusable inputs", {
  skip_if_not_installed("synthpop")
  d <- data.frame(out = rbinom(50, 1, 0.5), x = rnorm(50))
  expect_error(
    pmsims_data_from(d, progress = FALSE),
    "Which column is the outcome"
  )
  expect_error(pmsims_data_from(d, y = "nope"), "no column")
  expect_error(pmsims_data_from(as.matrix(d), y = "out"), "data frame")
  expect_error(pmsims_data_from(d, y = "out", pool_size = 10), "pool_size")
  expect_error(pmsims_data_from(d, y = "out", test_share = 1), "test_share")
  expect_error(
    pmsims_data_from(d, y = "out", outcome = "continuous"),
    "does not look continuous"
  )
  expect_error(
    pmsims_data_from(data.frame(out = d$out, y = d$x), y = "out"),
    "clash"
  )
  expect_error(
    pmsims_data_from(
      data.frame(y = sample(letters[1:3], 50, TRUE), x = rnorm(50))
    ),
    "two values"
  )
  expect_error(
    pmsims_data_from(d, time = "x"),
    "needs both"
  )
})

test_that("the pool is reproducible with set.seed()", {
  skip_if_not_installed("synthpop")
  d <- data.frame(y = rbinom(100, 1, 0.4), x = rnorm(100))
  set.seed(6)
  g1 <- pmsims_data_from(d, pool_size = 1000, progress = FALSE)
  set.seed(6)
  g2 <- pmsims_data_from(d, pool_size = 1000, progress = FALSE)
  set.seed(7)
  a <- g1(100)
  set.seed(7)
  b <- g2(100)
  expect_identical(a, b)
})

test_that("simulate_custom() runs on a dataset and respects the pool", {
  skip_if_not_installed("synthpop")
  set.seed(8)
  n <- 400
  x <- matrix(rnorm(n * 3), n)
  d <- data.frame(y = rbinom(n, 1, plogis(drop(x %*% c(1, 0.5, 0.25)))), x)
  # The data frame shorthand builds the pool with the defaults, so it is
  # tested on a small pool through pmsims_data_from() directly.
  gen <- pmsims_data_from(d, pool_size = 30000, progress = FALSE)
  ceiling <- pmsims_max_performance(
    gen,
    "glm",
    "auc",
    n = 10000,
    reps = 2,
    test_n = 3000
  )
  expect_s3_class(ceiling, "pmsims_max_performance")
  expect_gt(ceiling$estimate, 0.6)
  expect_output(print(ceiling), "Maximum achievable C-statistic")
  brier <- pmsims_max_performance(
    gen,
    "glm",
    "brier_score",
    n = 5000,
    reps = 1,
    test_n = 3000
  )
  expect_output(print(brier), "Best achievable Brier score")

  res <- simulate_custom(
    gen,
    "glm",
    "auc",
    target_performance = ceiling$estimate - 0.03,
    mean_or_assurance = "mean",
    n_reps_total = 200,
    test_n = 3000,
    progress = FALSE,
    verify_reps = 10
  )
  expect_s3_class(res, "pmsims")
  expect_true(is.numeric(res$min_n))
  expect_lte(res$min_n, attr(gen, "train_pool_size"))
  expect_equal(res$components[["data"]], "dataset")
  expect_equal(res$outcome, "binary")

  expect_error(
    simulate_custom(
      gen,
      "glm",
      "auc",
      target_performance = 0.7,
      test_n = 10000
    ),
    "larger than the test part"
  )
  expect_error(
    simulate_custom(
      gen,
      "glm",
      "auc",
      target_performance = 0.7,
      test_n = 3000,
      min_sample_size = 100,
      max_sample_size = 50000
    ),
    "larger than the training part"
  )
})

test_that("a data frame passed to simulate_custom() is synthesised", {
  skip_if_not_installed("synthpop")
  d <- data.frame(y = rbinom(50, 1, 0.5), x = rnorm(50))
  # Stop the run straight after synthesis by asking for an impossible test
  # size: the shorthand path is what is under test.
  local_mocked_bindings(
    pmsims_data_from = function(data, outcome = NULL, ...) {
      stop("pmsims_data_from called with ", nrow(data), " rows")
    }
  )
  expect_message(
    expect_error(
      simulate_custom(d, "glm", "auc", target_performance = 0.7),
      "called with 50 rows"
    ),
    "Building a synthetic population"
  )
})

test_that("a sample size near the size of the pool warns", {
  gen <- function(n) data.frame(y = 1)
  attr(gen, "train_pool_size") <- 1000
  expect_warning(warn_pool_share(list(min_n = 200), gen), "20% of the training")
  expect_no_warning(warn_pool_share(list(min_n = 50), gen))
  expect_no_warning(warn_pool_share(list(min_n = "not found"), gen))
})
