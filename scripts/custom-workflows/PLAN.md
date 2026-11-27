# Custom workflows: plan

Branch: `feature/custom-workflows` (from `main` at `9b35b4e`, pmsims 1.1.1).
Related issues: #111 (built-in components in `simulate_custom()`), #99
(metric attribute contract), #123 (closed; adaptive start for custom data).

Three pieces of work:

1. Review and test `simulate_custom()` with user-written components.
2. Let users mix built-in and custom data, model and metric components.
3. Let users supply a dataset instead of a data generator (synthpop).

---

## Where things stand

### How `simulate_custom()` works

- `simulate_custom(data_function, model_function, metric_function, ...)`
  builds one evaluator (`new_evaluator()`, `R/simulation_core.R`). Each
  replicate runs `data_function(test_n)`, `data_function(n)`,
  `model_function(train)` and `metric_function(test, fit, model)`, where
  `model` is `attr(model_function, "model")`.
- The wrappers (`simulate_binary()`, `_continuous()`, `_survival()`) build
  the three components from internal factories and then call
  `simulate_custom()`:
  - `default_data_generators(list(type, args))` takes a generator and sets
    its formals (`update_arguments()`), then tags `attr(, "outcome")`. The
    `args` come from the tuners (`binary_tuning()` etc.), which find
    `beta_signal`, `mu_lp` and so on from the requested C-statistic, R² and
    prevalence.
  - `default_model_generators(outcome, model)` looks up `default_models`
    and tags `attr(, "model")`.
  - `default_metric_generator(metric, data_function)` uses the data
    function's `outcome` attribute to choose a metric and tags
    `attr(, "metric")`.
  - For ML models, a calibration-slope target is searched on the CSSE scale
    (`plan_internal_csse()`, `describe_as_calibration_slope()`), and the
    wrappers add a secondary metric at `min_n` (`metric_2_at_n`).
- None of the factories are exported. Only the four `simulate_*()`
  functions and the S3 methods are.

### What depends on attributes

The engines read component attributes in several places, and nothing tells
users which ones matter (issue #99):

| Attribute | Read by | If it is missing |
|---|---|---|
| `metric_function` `"metric"` | `check_metric_direction()`, `resolve_value_on_error()`, `metric_maximum()` (curve ceiling cap), `compute_start_sample_sizes()`, print labels | Direction is not checked, failures count as 0.5, ceiling uncapped, generic start value, generic labels |
| `metric_function` `"value_on_error"` | `resolve_value_on_error()` | Metric-specific default, else 0.5 |
| `metric_function` `"describe"`, `"csse_direction"` | CSSE path only | — |
| `model_function` `"model"` | `default_max_n()`, passed as the 3rd metric argument, which **every built-in metric needs** for `predict_custom()` dispatch | Built-in metrics fail on every replicate |
| `data_function` `"outcome"` | `default_metric_generator()`, curve diagnostics, print | Outcome is `NULL` in the result and print |
| `data_function` formals (`n_signal_parameters`, `noise_parameters`, `censoring_rate`, `baseline_prob`) | `compute_start_sample_sizes()` | Probes `data_function(20)` and counts columns (fix for #123) |

### History

- `simulate_custom()` began as the shared engine (2023–2025). The wrappers
  were layered on top in Oct 2025 (`69c0714`).
- Most recent work (Sep–Nov 2026) went into the engines: the shared
  evaluator with keyed RNG streams (`0a933d8`), counting failed replicates
  (`0510205`, `e55e771`), the curve engine as the default (`f56fb74`) and
  CRAN preparation. The custom path came along with these changes but was
  rarely run on its own. #123 shows it: the documented
  `function(n) {...}` interface failed outright until the bounds were
  supplied, and nobody noticed because the example was in `\dontrun{}`.
- The `heterogeneous-treatment-effect` branch is the only substantial
  real-world user of `simulate_custom()`, with all three components custom.
  It is useful as a reference workload.
- `vignettes/articles/simulate_custom.Rmd` already uses synthpop. It
  synthesises 5,000 rows from `BreastCancer` and samples with replacement.
  Its data function declares unused `n_signal_parameters`/`noise_parameters`
  formals, a workaround from before #123 was fixed.

### Quick smoke test (`scripts/custom-workflows/smoke-simulate-custom.R`)

Run with 200 reps and test_n = 5,000:

| # | Scenario | Result |
|---|---|---|
| 1 | Help-page example, bounds given | OK, min_n 95 |
| 2 | Same, no bounds (#123 path) | OK, min_n 102 |
| 3 | Metric without `"metric"` attribute | Runs; failures count as 0.5; generic labels |
| 4 | `mlpwr`, `bisection`, `mlpwr-bs` | All run (94 / 70 / 114) |
| 5 | Binary custom, AUC target above ceiling | `not_bracketed`, but the message says the curve does not reach the target, so `unreachable` seems the more accurate status. Check this |
| 6 | Custom glm + built-in `binary_auc_metric` | **All replicates fail**: "argument is of length zero" (no `model` attribute, so `predict_custom()` cannot dispatch) |
| 7 | Same, with `attr(model_fun, "model") <- "glm"` | Works |
| 8 | Brier score (lower is better), no attribute | **Silently wrong**: status `ok`, min_n = 10 |
| 9 | Data function returns a matrix | OK |
| 10 | `cores = 2` | OK, identical to #2 |

Other things found while reading the code:

- `calculate_metrics_perf()` and `pmsims_objective_function()` are no longer
  used by any engine, only by their own tests. `calculate_metrics_perf()`
  also draws its test set with `n`, not `test_n`. Candidates for removal.
- The verbose summary of a custom result shows an empty "Model" row.

---

## Part 1: review and test `simulate_custom()`

Goal: be confident the custom path behaves correctly on its own, and pin
that down with tests before refactoring it in Part 2.

### 1a. Scenario matrix

Write small custom component sets and run each through every engine
(`curve`, `mlpwr`, `bisection`, `mlpwr-bs`). Where an answer is known
analytically or from the wrappers, compare against it.

| Area | Cases |
|---|---|
| Outcomes | continuous (lm), binary (glm), survival (coxph) |
| Data shapes | data.frame, matrix, list (e.g. `list(x=, y=)`), factor predictors, extra id column |
| Metrics | named built-in-like (`auc`, `calibration_slope`, `r2`), unnamed, lower-is-better (with and without attribute), metric returning NA/Inf/length > 1, metric that errors sometimes, `value_on_error` set and invalid |
| Models | always fits, errors at small n, warns at small n, returns NULL |
| Targets | easy, near ceiling, unreachable, already met at smallest n |
| Search | bounds given / not given, `min > max`, only one bound, `max_n` hit |
| Engine options | `cores > 1`, `verify_reps = 0`, `...` forwarding, `live_plot`, `progress` |
| Reproducibility | same seed gives same result; cores = 1 vs 2 |
| Equivalence | rebuild `simulate_binary(model = "glm", metric = "auc")` by hand from internal factories and pass to `simulate_custom()`; same seed should give the same `min_n` |
| Output | `print()`, `summary()`, `plot()` on custom results with and without attributes |

Expected behaviour to check for each: status, warnings and messages, failed
replicate counts in `diagnostics$replicates`, and that the returned object
prints and plots.

### 1b. Fix what the matrix turns up

Likely candidates, already visible:

- **Metric direction** (case 8). Add an explicit direction attribute, e.g.
  `attr(metric, "higher_is_better")`. Either support lower-is-better
  internally by negating (the engines assume higher is better) or keep
  refusing it with a clear message. Also add a cheap sanity check: if
  performance falls with n across the pilot, warn that the metric may be
  oriented the wrong way.
- **Custom model + built-in metric** (case 6). Fixed properly in Part 2.
  Until then, give a clear error instead of "argument is of length zero".
- **Attribute contract** (#99). Write one documented list of the optional
  attributes, what each one changes, and what happens without it. Validate
  types up front.
- Check the `not_bracketed` vs `unreachable` choice in case 5.
- Remove or fix the unused `calculate_metrics_perf()` /
  `pmsims_objective_function()`.

### 1c. Tests

Turn the matrix into `tests/testthat/test-simulate_custom.R` cases with
small budgets. Use `skip_on_cran()` for the slower ones. The existing tests
cover argument forwarding and bisection history, but not behaviour across
the cases above.

---

## Part 2: mix built-in and custom components

Goal (#111): a user can supply any subset of the three components and use
built-ins for the rest. For example:

```r
# Custom model, built-in data and metric
simulate_custom(
  data_function  = pmsims_data("binary", signal_parameters = 10,
                               outcome_prevalence = 0.2,
                               maximum_achievable_cstatistic = 0.8),
  model_function = my_model,
  metric_function = "calibration_slope",
  target_performance = 0.9
)

# Custom metric, built-in data and model
simulate_custom(
  data_function  = pmsims_data("survival", ...),
  model_function = "coxph",
  metric_function = my_metric,
  target_performance = 0.75
)
```

### Design

1. **Exported component constructors.** These make built-ins first-class
   objects users can inspect and test:
   - `pmsims_data(outcome, ...)` runs the same tuning and data-control
     resolution the wrappers do and returns the tuned generator with its
     attributes. Refactor the first half of each wrapper into this function,
     so the wrappers call it and the two cannot drift apart.
   - `pmsims_model(model, outcome)` wraps `default_model_generators()`.
   - `pmsims_metric(metric, outcome)` wraps `default_metric_generator()`
     without needing a data function.
   - Each returns a function with a small S3 class (e.g.
     `pmsims_component`) carrying `outcome`, `model` / `metric` and, for
     data, the tuned parameters. It stays callable, so existing code that
     passes plain functions keeps working.
2. **Character shorthand** in `simulate_custom()`. `model_function = "glm"`
   and `metric_function = "auc"` resolve through the constructors.
   `data_function` stays a function (or, in Part 3, a data frame), because
   a built-in generator needs tuning inputs.
3. **Outcome resolution.** Built-in models and metrics need the outcome
   type. Take it from the first of: an explicit `outcome` argument, the
   `outcome` attribute of any component, or inference from a probe of
   `data_function(50)` (`time`/`event` → survival; `y` in {0, 1} →
   binary; numeric `y` → continuous). Report which source was used. Error
   if components disagree.
4. **Prediction contract (the hard part).** Every built-in metric is
   "predict on test data, then score", and prediction is done by
   `predict_custom(x, y, fit, model, type)`, which dispatches on the model
   *name*. A custom model has no name pmsims knows. Proposal:
   - Split each built-in metric into a predictor step and a scoring step
     (`score_auc(y, p)`, `score_calib_slope(y, lp)`, ...). The scoring
     functions already mostly exist (`rank_auc()`,
     `binary_calibration_slope()`, ...).
   - Let the custom model declare how to predict:
     `attr(model_function, "predict") <- function(fit, newdata, type)`,
     where `type` is `"response"`, `"link"`/`"lp"` or `"survival"` (+ time).
     With no `predict` attribute, fall back to `stats::predict()` with the
     standard `type`, and probe it once before the search so a mismatch
     fails early with a clear message.
   - Document which `type`s each metric needs. AUC needs any monotone score.
     Calibration slope needs the link/lp scale. Survival calibration needs
     survival probabilities at `eval_time`, and the plan should say plainly
     which survival metrics a custom model can realistically support.
   - Export `pmsims_predict(fit, newdata, model, type)` (a cleaned-up
     `predict_custom()`), so custom metrics on built-in models do not have to
     work out how glmnet, ranger or xgboost predict.
5. **Data contract.** Built-in models and metrics expect outcome columns
   `y` or `time`/`event`, with every other column a numeric predictor
   (glmnet and xgboost need a numeric matrix). When custom data meets a
   built-in model or metric, probe once and validate: name the missing
   columns, list non-numeric ones, and suggest the fix.
6. **Wrapper features to carry over** when the parts allow:
   - CSSE routing for ML model + calibration slope (`plan_internal_csse()`)
     when model and metric are both built-in.
   - `c_statistic` and start values from the built-in data generator's
     tuned parameters.
   - `metric_2_at_n` is probably out of scope for custom, but cheap to add
     when data, model and metric are all built-in.
7. **Result object.** Record which components were built-in vs custom,
   plus outcome, model and metric names, so `print()` shows "Model: custom"
   rather than an empty row.

### Order of work

1. Exported constructors + refactor wrappers onto them (no behaviour
   change; existing wrapper tests must pass unchanged).
2. Outcome resolution + data-contract validation.
3. Split metrics into predict/score; prediction contract for custom models.
4. Character shorthand in `simulate_custom()`.
5. Tests for each combination (8 built-in/custom patterns × 3 outcomes,
   small budgets), docs, and a rewritten vignette section.

---

## Part 3: a dataset in place of a data generator

Goal: `simulate_custom(data_function = my_df, ...)` or
`data_function = pmsims_data_from(my_df, outcome = "Class")` builds a
synthetic population with synthpop and samples from it.

### Benchmark (`scripts/custom-workflows/synthpop-benchmark.R`)

`BreastCancer`: 683 rows, 10 columns, CART synthesis.

| Pool size | Time | Pool object | Peak memory |
|---|---|---|---|
| 100,000 | 6 s | 14 MB | ~150 MB |
| 1,000,000 | 64 s | 137 MB | ~830 MB |

- Prevalence is preserved (0.350 real vs 0.351 synthetic). A glm trained on
  synthetic data gets AUC 0.994 on the real data (0.996 in-sample on the
  real data).
- 64% of synthetic rows exactly duplicate a real row. These are integer
  1–10 cytology scores, so this is partly expected. Still, CART synthesis
  from a small dataset largely reproduces the observed patterns. The
  "population" therefore carries the original sample's quirks, and maximum
  achievable performance can be optimistic. This needs to go in the docs.

### Design

1. **Constructor** `pmsims_data_from(data, outcome, time, event,
   pool_size = 1e6, method = "cart", seed = NULL, ...)`. It:
   - validates the data: outcome present, missingness (refuse, or
     `na.omit` with a message), constant columns, factor levels;
   - infers the outcome type (or takes it as an argument) and renames
     outcome columns to `y` / `time`, `event` so built-in models and metrics
     work (Part 2 data contract);
   - one-hot encodes factor predictors (optional) so glmnet and xgboost
     work;
   - calls `synthpop::syn(data, k = pool_size, ...)` once, with synthpop in
     Suggests via `require_optional_packages()`;
   - returns a sampler function with class `pmsims_component`, attributes
     `outcome`, `source = "synthpop"` and `pool_size`, and the number of
     predictors (for start values).
2. **Sampling and train/test separation.** The evaluator calls
   `data_function(test_n)` and `data_function(n)` separately, so a single
   pool would let the train and test sets overlap. Options:
   - (a) Split the pool into disjoint test and train sub-pools, and let the
     evaluator use `attr(data_function, "test_data_function")` when present
     (a small, general extension of the evaluator contract).
   - (b) Sample without replacement within a replicate and accept a small
     overlap across calls.
   Recommend (a). Sample without replacement inside each call. All
   sampling goes through the replicate's RNG stream, so results stay
   reproducible and core-count-invariant.
3. **Limits.** Cap `max_n` at the train sub-pool size, with a message. A
   search that needs more than the pool is not meaningful. Warn if
   `test_n` plus the largest likely `n` is a large fraction of the pool.
4. **`data_function = <data.frame>` shorthand.** `simulate_custom()` calls
   `pmsims_data_from()` with defaults and tells the user it is doing so, and
   how to control it.
5. **Maximum achievable performance helper.**
   `pmsims_max_performance(data_function, model_function, metric_function,
   n = <large>, reps = )` automates what the current vignette does by hand.
   It helps every custom workflow, not just datasets, because
   `target_performance` has to be chosen below this ceiling.
6. **Fidelity report (optional).** Expose `synthpop::compare()` or a short
   real-vs-synthetic summary (marginals, outcome prevalence, a model fitted
   on each), so users can see how close the population is.
7. **Vignette.** Rewrite `simulate_custom.Rmd` around the new interface. Keep
   the BreastCancer example, drop the formals workaround and the
   with-replacement sampling, and add the caveat about synthetic fidelity
   and small source datasets.

### Part 3 decisions (agreed 2026-11-27) and what was built

- Train/test separation: disjoint test and training parts of the pool
  (`test_share = 0.2`). The evaluator uses `attr(data_function,
  "test_data_function")` when present, its only change. `max_n` is capped at
  the training part; `test_n` and `max_sample_size` beyond the pool are
  errors; a warning follows if `min_n` is over 10% of the training part.
- Pool size: 1e6 by default, with a message giving the synthesis time.
  Factor columns are much slower than numeric (28 s for 1e5 rows of
  BreastCancer as factors, against 6 s as numbers).
- Both `pmsims_data_from()` and data-frame shorthand in `simulate_custom()`.
  The outcome column is named with `y =` (or `time =`, `event =`); `outcome`
  stays the outcome *type*, as in `pmsims_data()`.
- Factor predictors become indicator columns after synthesis (synthpop
  models them as factors); `factors = "keep"` leaves them.
- Complete cases, with a message. Constant predictors are dropped.
- The outcome columns are synthesised last, so they are modelled given all
  predictors. No disk caching. `pmsims_max_performance()` added; a fidelity
  report deferred (the docs point to `synthpop::compare()`).
- The article is rewritten: BreastCancer through `pmsims_data_from()`, a
  custom elastic net with a `predict` attribute, the built-in Brier score.
  DescTools is no longer needed.

---

## Decisions needed

1. **API shape for Part 2:** exported constructors (`pmsims_data()`,
   `pmsims_model()`, `pmsims_metric()`) plus character shorthand
   (recommended), or character shorthand only?
2. **Lower-is-better metrics:** support them by negating internally, or keep
   refusing them with a clearer error?
3. **Custom model + built-in metric:** is a `predict` attribute with a
   `stats::predict()` fallback acceptable, or would you prefer a separate
   `predict_function` argument to `simulate_custom()`?
4. **Train/test separation for datasets:** the evaluator extension in
   Part 3 §2(a)?
5. **Naming:** `pmsims_*` prefix for the new exports, or something shorter?

## Suggested sequencing

Part 1 first. Its tests are the safety net for the Part 2 refactor. Part 2
step 1 (constructors + wrapper refactor) next, because Part 3's data
contract depends on it. Then the rest of Part 2 and Part 3 can proceed in
parallel. Aim for one PR per part, or per numbered step for Part 2.

## Open questions (27 November 2026)

Kept here rather than in the note for colleagues.

1. Should the two behaviour changes beyond the interface (start values for
   custom data, and `calibration_in_the_large` for continuous outcomes as an
   absolute value) go in a separate pull request?
2. With a small simulation budget (around 120 replicates), the curve search
   can stop at a small `n` with status `not_bracketed`; with 400 replicates
   the same case gives n = 105. This is engine behaviour that predates this
   branch. No GitHub issue has been opened for it yet.
3. `calculate_metrics_perf()` and `pmsims_objective_function()` are no longer
   used. Remove them?
4. `print()` could also keep the near-ceiling warnings and the verification
   at the chosen sample size, which currently appear only during the run.
5. The site is not built for branches. An upload step in the pull-request job
   of `pkgdown.yaml` would let reviewers download each pull request's site.

