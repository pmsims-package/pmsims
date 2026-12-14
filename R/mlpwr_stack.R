# Pieces of the mlpwr engine that need mlpwr >= 1.2.0.9001 or act around
# mlpwr::find.design(): the smooth noise model, the stage-1 start data and
# the closing check. See run_mlpwr_search() for how they fit together.

# mlpwr >= 1.2.0.9001 calls a noise_fun with attr(, "all_designs") = TRUE once
# per surrogate fit with all designs. Older versions ignore the attribute and
# call it once per design, which would give wrong variances without an error,
# so the smooth noise model is used only when this returns TRUE.
mlpwr_has_all_designs_hook <- function() {
  utils::packageVersion("mlpwr") >= "1.2.0.9001"
}

# Evaluate expr with a fixed seed, leaving the caller's RNG state untouched.
with_local_seed <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had) {
    old <- get(".Random.seed", envir = globalenv())
  }
  on.exit(
    if (had) {
      assign(".Random.seed", old, envir = globalenv())
    } else {
      rm(".Random.seed", envir = globalenv())
    }
  )
  set.seed(seed)
  expr
}

#' Smooth noise model for the mlpwr search
#'
#' The noise variance of each design's criterion, from one model of the
#' replicate SD across all designs (the idea of the curve engine's weights):
#'
#' - per design i, failed replicates (equal to `value_on_error`) are dropped;
#'   k_i is the number left and s_i their SD;
#' - s_hat(n) comes from the k-weighted regression of log s_i on log n_i over
#'   all designs with s_i > 0 (the median s_i with fewer than 3 such designs
#'   or a single distinct n);
#' - mean: variance_i = s_hat(n_i)^2 / k_i;
#' - assurance (type-8 20th percentile): variance_i = f^2 s_hat(n_i)^2 / k_i,
#'   with f the median over designs with k_i >= 20 of the bootstrap SE of the
#'   quantile divided by s_i / sqrt(k_i) (f = 1.4 with fewer than 3 such
#'   designs). The bootstraps use a seed derived from (n, k), leave the global
#'   RNG untouched and are cached per (n, k) within a search.
#'
#' A single per-design bootstrap variance can be small by chance; mlpwr's GP
#' then interpolates that point, its lengthscale collapses and the search
#' under-sizes. The smooth model removes that undue weight.
#'
#' @param mean_or_assurance "mean" or "assurance".
#' @param value_on_error The engine's fallback value for failed replicates.
#' @param probs,qtype Quantile level and estimator for assurance.
#' @param B Bootstrap resamples for the quantile factor.
#' @return A function of mlpwr's simulation data (a list of
#'   `list(x = design, y = values)`) returning one variance per design, with
#'   `attr(, "all_designs") = TRUE`.
#' @keywords internal
#' @noRd
smooth_noise <- function(
  mean_or_assurance = c("mean", "assurance"),
  value_on_error = NULL,
  probs = 0.2,
  qtype = 8L,
  B = 200L
) {
  mean_or_assurance <- match.arg(mean_or_assurance)
  crit <- if (mean_or_assurance == "mean") {
    function(v) mean(v, na.rm = TRUE)
  } else {
    function(v) as.numeric(stats::quantile(v, probs, type = qtype, na.rm = TRUE))
  }
  boot_cache <- new.env(hash = TRUE)
  boot_sd <- function(n, y) {
    key <- paste(format(n, scientific = FALSE), length(y))
    hit <- boot_cache[[key]]
    if (is.null(hit)) {
      # Reduced modulo the integer range so that designs above n = 271,000 do
      # not overflow set.seed(); identical seeds below that.
      seed <- (1e5 + round(n) * 7919 + length(y)) %% .Machine$integer.max
      hit <- with_local_seed(
        seed,
        stats::sd(replicate(B, crit(sample(y, length(y), replace = TRUE))))
      )
      boot_cache[[key]] <- hit
    }
    hit
  }
  noise_fun <- function(dat) {
    n <- vapply(dat, function(e) as.numeric(e$x[1]), 1)
    ys <- lapply(dat, function(e) {
      y <- e$y
      if (!is.null(value_on_error) && is.finite(value_on_error)) {
        y[y != value_on_error]
      } else {
        y
      }
    })
    k <- pmax(lengths(ys), 1)
    s <- vapply(
      ys,
      function(y) if (length(y) > 1) stats::sd(y) else NA_real_,
      1
    )
    use <- is.finite(s) & s > 0
    sh <- if (sum(use) >= 3 && length(unique(n[use])) >= 2) {
      co <- stats::coef(stats::lm(log(s[use]) ~ log(n[use]), weights = k[use]))
      exp(co[1] + co[2] * log(n))
    } else {
      rep(stats::median(s[use]), length(n))
    }
    sh[!is.finite(sh) | sh <= 0] <- 1e-4
    f <- 1
    if (mean_or_assurance == "assurance") {
      ok <- which(use & k >= 20)
      f <- 1.4
      if (length(ok) >= 3) {
        r <- vapply(ok, function(i) boot_sd(n[i], ys[[i]]) / (s[i] / sqrt(k[i])), 1)
        r <- r[is.finite(r) & r > 0]
        if (length(r) >= 3) f <- stats::median(r)
      }
    }
    unname((f * sh)^2 / k)
  }
  attr(noise_fun, "all_designs") <- TRUE
  noise_fun
}

#' Start data for the mlpwr search from the stage-1 replicates
#'
#' Places the initial designs exactly as mlpwr would over `start_range`
#' (lower and upper end plus Halton points). A design that stage 1 already
#' simulated gets stage 1's replicate values; the others are simulated with
#' `setsize` new search replicates. The data go to `find.design(dat = )` with
#' the evaluation budget reduced by the replicates they hold, so the search
#' uses the same total number of replicates and simulates fewer new ones.
#'
#' @param args Arguments for [mlpwr::find.design()].
#' @param track The stage-1 trace (`calculate_adaptive_bounds()$track`).
#' @param start_range Range for the initial designs.
#' @return `args` with `dat` and `evaluations` set.
#' @keywords internal
#' @noRd
mlpwr_stage1_start_data <- function(args, track, start_range) {
  initpoints <- utils::getFromNamespace("initpoints", "mlpwr")
  addval <- utils::getFromNamespace("addval", "mlpwr")
  n_init <- args$n.startsets %||% 4
  pts <- initpoints(
    boundaries = list(n = start_range),
    n.points = n_init,
    integer = TRUE
  )
  track_n <- vapply(track, `[[`, numeric(1), "n")
  dat <- list()
  for (i in seq_len(nrow(pts))) {
    j <- which(abs(track_n - pts[i, 1]) < 0.5)
    y <- if (length(j)) track[[j[1]]]$raw else NULL
    if (length(y)) {
      y <- as.numeric(y)
      attributes(y) <- NULL
      dat[[length(dat) + 1L]] <- list(x = pts[i, ], y = y)
    } else {
      dat <- addval(
        simfun = args$simfun,
        dat = dat,
        points = pts[i, , drop = FALSE],
        each = args$setsize
      )
    }
  }
  used <- sum(vapply(dat, function(e) length(e$y), 1))
  args$dat <- dat
  args$evaluations <- args$evaluations - used
  args
}

# Reps-weighted position of mlpwr's pick among the designs the search chose
# (the initial designs left out). With fewer than 3 such designs there is no
# cluster to compare with.
mlpwr_off_cluster <- function(ds, n_init = 4L, lo_m = 0.8, hi_m = 1.2) {
  d <- ds$dat
  n <- vapply(d, function(e) as.numeric(e$x[1]), 1)
  k <- vapply(d, function(e) length(e$y), 1)
  s <- seq_along(n) > n_init
  if (sum(s) < 3) {
    return(list(off = FALSE, wmed = NA_real_))
  }
  o <- order(n[s])
  cw <- cumsum(k[s][o]) / sum(k[s])
  q <- function(p) n[s][o][which(cw >= p)[1]]
  p <- as.numeric(ds$final$design[1, 1])
  list(
    off = is.finite(p) && (p < lo_m * q(0.1) || p > hi_m * q(0.9)),
    wmed = q(0.5)
  )
}

#' Closing check of mlpwr's final pick
#'
#' The final GP refit sometimes degenerates and moves the pick away from
#' every design the search sampled, often to the lower bound, with no budget
#' left to test it. If the pick lies below 0.8 x the 10th or above 1.2 x the
#' 90th reps-weighted percentile of the sampled designs, the search continues
#' at the pick for up to `max_batches` batches of `setsize`; if the pick is
#' still off the cluster, the reps-weighted median design is returned. A pick
#' on the cluster is returned unchanged.
#' @keywords internal
#' @noRd
mlpwr_closing_check <- function(ds, setsize, n_init = 4L, max_batches = 3L) {
  chk <- mlpwr_off_cluster(ds, n_init)
  fired <- chk$off
  b <- 0L
  while (chk$off && b < max_batches) {
    b <- b + 1L
    ds <- mlpwr::find.design(continue = ds, evaluations = setsize, silent = TRUE)
    chk <- mlpwr_off_cluster(ds, n_init)
  }
  if (chk$off) {
    ds$final$design[1, 1] <- chk$wmed
  }
  attr(ds, "closing_check") <- list(
    fired = fired,
    batches = b,
    fallback = chk$off
  )
  ds
}
