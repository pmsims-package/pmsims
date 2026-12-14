# =============================================================================
# Point summaries, learning-curve fits and out-of-reach stopping rules
#
# Shared by the learning-curve engine (calculate_curve()) and the adaptive
# first stage of the other engines (calculate_adaptive_bounds()), so that both
# decide in the same way when a target is out of reach.
#
# curve_search_rules(ctx) returns an environment holding the functions below.
# They read the state of the search from `ctx` (looked up when called, so they
# always see the current state):
#   store        list(y, failed): replicate values and failure flags, by n
#                (names as format(n, scientific = FALSE))
#   sorted_y()   store sorted by n: list(n, y, failed)
#   used, n_reps_total, add(n, reps)   replicates spent, budget, top-up
#   evaluator    for the keyed bootstrap streams
#   crit_fit, mean_or_assurance, target, a_max, metric_function
#   hi_limit, hi_name, first_n, reps_precise, boot_reps
# =============================================================================

curve_search_rules <- function(ctx) {
  rules <- new.env(parent = ctx)
  local(
    {
      # Per-point summaries, with standard errors from a smoothed spread model.
      summarise_points <- function() {
        sy <- sorted_y()
        reps <- lengths(sy$y)
        est <- vapply(sy$y, crit_fit, numeric(1))
        fail <- vapply(sy$failed, mean, numeric(1))
        # Spread of the replicates that did not fail: one fallback value (e.g. -1
        # among CSSE values near -0.01) would otherwise inflate it many-fold.
        sd_rep <- mapply(
          function(v, f) {
            v <- v[!f]
            if (length(v) > 1L) stats::sd(v) else NA_real_
          },
          sy$y,
          sy$failed
        )
        # Spread of single replicates against n, smoothed on the log-log scale so
        # that weights do not depend on each point's own noisy estimate.
        use <- is.finite(sd_rep) & sd_rep > 0 & fail < curve_max_failed
        sd_hat <- if (sum(use) >= 3L) {
          co <- stats::coef(stats::lm(
            log(sd_rep[use]) ~ log(sy$n[use]),
            weights = reps[use]
          ))
          exp(co[1] + co[2] * log(sy$n))
        } else {
          rep(stats::median(sd_rep[use], na.rm = TRUE), length(sy$n))
        }
        # No point with a usable spread (e.g. one replicate each): equal weights.
        sd_hat[!is.finite(sd_hat)] <- 1
        # SE of the criterion: inflate x sd / sqrt(reps). For the mean the factor
        # is 1. For the 20th percentile it is about 1.4 for normal values but
        # about 1.5 times that for skewed metrics such as CSSE, so it is
        # estimated from the data: the median, over points with enough
        # replicates, of the bootstrap SE of the point's 20th percentile divided
        # by sd / sqrt(reps).
        inflate <- if (identical(mean_or_assurance, "mean")) {
          1
        } else {
          quantile_se_factor(sy, use, sd_rep, reps)
        }
        se_hat <- inflate * pmax(sd_hat, 1e-8) / sqrt(reps)
        out <- data.frame(
          n = sy$n,
          reps = reps,
          est = unname(est),
          se = unname(se_hat),
          fail = unname(fail),
          usable = unname(fail < curve_max_failed)
        )
        attr(out, "se_factor") <- inflate
        out
      }

      ratio_cache <- new.env(parent = emptyenv())
      quantile_se_factor <- function(sy, use, sd_rep, reps) {
        ok <- which(use & reps >= 20L)
        if (length(ok) < 3L) {
          return(1.4)
        }
        ratios <- vapply(
          ok,
          function(i) {
            key <- paste(format(sy$n[i], scientific = FALSE), reps[i])
            hit <- ratio_cache[[key]]
            if (is.null(hit)) {
              v <- sy$y[[i]][!sy$failed[[i]]]
              boot <- with_stream(
                evaluator$streams,
                "bootstrap",
                sy$n[i],
                reps[i],
                {
                  stats::sd(replicate(
                    200L,
                    crit_fit(sample(v, length(v), replace = TRUE))
                  ))
                }
              )
              hit <- boot / (sd_rep[i] / sqrt(length(v)))
              ratio_cache[[key]] <- hit
            }
            hit
          },
          numeric(1)
        )
        ratios <- ratios[is.finite(ratios) & ratios > 0]
        if (length(ratios) < 3L) 1.4 else stats::median(ratios)
      }

      # Weights by distance from the predicted crossing: Gaussian on log n with an
      # SD of log(3), so a point 3x away keeps about 60% of its weight.
      kernel <- function(n, near) {
        if (is.null(near) || !is.finite(near) || near <= 0) {
          return(rep(1, length(n)))
        }
        exp(-0.5 * (log(n / near) / log(3))^2)
      }
      fit_points <- function(pts, near = NULL) {
        p <- pts[pts$usable, ]
        fit_learning_curve(p$n, p$est, kernel(p$n, near) / p$se^2, a_max = a_max)
      }

      # Bootstrap: resample replicates within each n and refit with the same
      # weights. The stream is keyed by the replicates used so far, offset by 1e6
      # to keep it apart from the bootstrap streams keyed by a sample size
      # (quantile_se_factor() and the verification).
      bootstrap_fit <- function(pts, near, B = boot_reps) {
        sy <- sorted_y()
        with_stream(evaluator$streams, "bootstrap", used + 1e6, 1L, {
          t(vapply(
            seq_len(B),
            function(b) {
              bp <- pts
              bp$est <- vapply(
                sy$y,
                function(v) crit_fit(sample(v, length(v), replace = TRUE)),
                numeric(1)
              )
              f <- fit_points(bp, near)
              if (is.null(f)) {
                c(a = NA_real_, n = NA_real_)
              } else {
                c(a = f$a, n = curve_crossing(f, target))
              }
            },
            numeric(2)
          ))
        })
      }

      # Performance values in messages: on the metric's own scale, except CSSE
      # (used internally for calibration-slope targets of penalised and ML
      # models), which is shown as the distance of the calibration slope from 1.
      is_csse <- identical(attr(metric_function, "metric", exact = TRUE), "csse")
      fmt_perf <- function(v) {
        if (is_csse) {
          sprintf(
            "a calibration slope within %s of 1",
            format(signif(sqrt(max(0, -v)), 3))
          )
        } else {
          format(signif(v, 4))
        }
      }

      stop_status <- function(pts, kind, f, extra = "") {
        top <- which.max(pts$n)
        best <- if (!is.null(f)) f$a else max(pts$est)
        list(
          status = kind,
          message = paste0(
            if (kind == "unreachable") {
              paste(
                "The target looks unreachable: the fitted learning curve levels",
                "off below it."
              )
            } else if (any(pts$est >= target)) {
              paste(
                "Some sample sizes searched met the target, but the fitted",
                "learning curve does not cross it within the sample sizes allowed."
              )
            } else {
              "No sample size searched reached the target."
            },
            sprintf(
              " Performance at n = %s was %s, against a target of %s.",
              format(pts$n[top], big.mark = ",", scientific = FALSE),
              fmt_perf(pts$est[top]),
              fmt_perf(target)
            ),
            extra,
            if (kind == "unreachable") {
              sprintf(
                paste(
                  " The best achievable here is about %s; consider a less strict",
                  "target, or a setting with higher achievable performance."
                ),
                fmt_perf(best)
              )
            } else {
              ""
            }
          ),
          max_achievable_perf = best
        )
      }

      # Stopping rules for the pilot while no sample size has reached the target:
      # - out of reach: clearly below target at the largest n so far, and either
      #   the curve's ceiling is clearly below the target, or 97.5% of bootstrap
      #   refits put the crossing beyond max_n (or never). Reach is judged against
      #   max_n, not against how far the search has got: a search that started far
      #   below the answer is still far from it.
      # - cost guard: once samples get large (beyond 50,000 and 32x the first
      #   sample size), continue only if the curve more likely than not reaches
      #   the target within max_n. Without it, targets just above the ceiling
      #   climbed to max_n (1e6 rows), which for ML models means hours per batch.
      # Returns NULL to continue, or list(status, reason).
      reach_check <- function(pts, f, nxt) {
        decide <- function(pts, f) {
          if (
            sum(pts$usable) < 4L ||
              is.null(f) ||
              !clearly_below_at_top(pts) ||
              !top_is_flat(pts)
          ) {
            return(NULL)
          }
          bf <- bootstrap_fit(pts, NULL, B = 100L)
          a_ub <- stats::quantile(bf[, "a"], 0.975, na.rm = TRUE, names = FALSE)
          if (isTRUE(a_ub < target)) {
            return(list(
              reason = "ceiling_below_target",
              status = stop_status(
                pts,
                "unreachable",
                f,
                sprintf(
                  " (95%% upper bound of the curve's ceiling: %s.)",
                  fmt_perf(a_ub)
                )
              )
            ))
          }
          if (isTRUE(mean(bf[, "n"] > hi_limit, na.rm = TRUE) > 0.975)) {
            return(list(
              reason = "beyond_max_n",
              status = stop_status(
                pts,
                "not_bracketed",
                f,
                sprintf(
                  paste(
                    " The fitted learning curve puts the crossing beyond %s, the",
                    "largest sample size allowed (%s), if at all."
                  ),
                  format(hi_limit, big.mark = ",", scientific = FALSE),
                  hi_name
                )
              )
            ))
          }
          if (
            nxt > max(32 * first_n, 5e4) &&
              isTRUE(stats::median(bf[, "n"], na.rm = TRUE) > hi_limit)
          ) {
            return(list(
              reason = "cost_guard",
              status = stop_status(
                pts,
                "not_bracketed",
                f,
                sprintf(
                  paste(
                    " Most bootstrap refits of the learning curve put the crossing",
                    "beyond %s (%s), or never; the search stopped rather than",
                    "simulate ever larger samples."
                  ),
                  format(hi_limit, big.mark = ",", scientific = FALSE),
                  hi_name
                )
              )
            ))
          }
          NULL
        }
        first <- decide(pts, f)
        if (is.null(first)) {
          return(NULL)
        }
        # A rule would stop the search: confirm it on a more precise estimate at
        # the largest sample size first (only now, so that an ordinary climb does
        # not spend its budget on top-ups).
        confirmed <- confirm_top(pts)
        if (identical(confirmed$reps, pts$reps)) {
          return(first)
        }
        decide(confirmed, fit_points(confirmed))
      }

      # Before any stopping rule fires, make sure the largest sample size has
      # enough replicates: a 20-replicate 20th percentile is noisy enough that a
      # slowly rising curve looks flat (ridge p5: -0.0132 at n = 37,632 from 20
      # replicates, against about -0.0101 from 160 at n = 40,000, where the
      # target of -0.01 is in fact met). Tops the point up to 4 x n_reps_per and
      # returns the refreshed summaries.
      confirm_top <- function(pts) {
        it <- which.max(pts$n)
        if (pts$reps[it] < reps_precise && used < n_reps_total) {
          add(pts$n[it], reps_precise - pts$reps[it])
          pts <- summarise_points()
        }
        pts
      }
      clearly_below_at_top <- function(pts) {
        it <- which.max(pts$n)
        isTRUE(pts$est[it] + 2 * pts$se[it] < target)
      }

      # Is the curve flat at the top? Needed before a fitted ceiling is trusted:
      # with only a few points on a slowly rising curve, the fit chooses a large
      # c, the ceiling collapses onto the largest observed value and its
      # bootstrap upper bound falls below a reachable target. Requires at least
      # five usable points spanning at least 16x in n, and no significant gain
      # over the last doubling. Used by every stopping rule: a rule that
      # extrapolates far beyond a few points (e.g. "beyond max_n" after reaching
      # only n = 1,024) is otherwise easily fooled.
      # The last doubling: the largest usable point and the largest one at no
      # more than about half its n, with the gain between them and whether that
      # gain is within two standard errors (flat). NULL when there are too few
      # points, or too narrow a range, to judge.
      last_doubling <- function(pts) {
        p <- pts[pts$usable, ]
        if (nrow(p) < 5L || max(p$n) / min(p$n) < 16) {
          return(NULL)
        }
        top <- which.max(p$n)
        prev <- which(p$n <= p$n[top] / 1.9)
        if (!length(prev)) {
          return(NULL)
        }
        prev <- prev[which.max(p$n[prev])]
        gain <- p$est[top] - p$est[prev]
        list(
          n = p$n[c(prev, top)],
          est = p$est[c(prev, top)],
          flat = gain < 2 * sqrt(p$se[top]^2 + p$se[prev]^2)
        )
      }
      top_is_flat <- function(pts) isTRUE(last_doubling(pts)$flat)

      # Stop before simulating expensive samples (beyond the cost guard's size)
      # when the curve has stalled within Monte Carlo error of the target: no
      # significant gain over the last doubling at a precisely estimated top
      # point, which is not clearly above the target. Returns NULL to continue.
      stall_check <- function(pts, nxt) {
        if (nxt <= max(32 * first_n, 5e4)) {
          return(NULL)
        }
        pts <- confirm_top(pts)
        top <- which.max(pts$n)
        d <- last_doubling(pts)
        if (!isTRUE(d$flat) || pts$est[top] - 2 * pts$se[top] >= target) {
          return(NULL)
        }
        fmt_n <- function(n) format(round(n), big.mark = ",", scientific = FALSE)
        # The quantity is named once, then given as bare numbers.
        what <- if (is_csse) "the calibration slope's distance from 1" else "it"
        num <- function(v) {
          format(signif(
            if (is_csse) sqrt(max(0, -v)) else v,
            if (is_csse) 3 else 4
          ))
        }
        list(
          reason = "near_ceiling",
          status = stop_status(
            pts,
            "not_bracketed",
            NULL,
            sprintf(
              paste(
                " From n = %s to n = %s, %s went from %s to %s, a change smaller",
                "than its Monte Carlo error. Performance has levelled off close to",
                "the target, near the best this model reaches, so the sample size",
                "is poorly determined, and the search stopped rather than simulate",
                "ever larger samples. Consider a less strict target, or a model or",
                "setting that can perform better."
              ),
              fmt_n(d$n[1]),
              fmt_n(d$n[2]),
              what,
              num(d$est[1]),
              num(d$est[2])
            )
          )
        )
      }
    },
    envir = rules
  )
  rules
}
