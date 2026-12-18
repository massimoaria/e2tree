# e2tree (development version)

# e2tree 1.3.1

# e2tree 1.3.0

## Breaking changes

* `eValidation()` now computes the fidelity measures on the proximities O and O-hat themselves (`transform = "none"`, the new default), the scale on which the nLoI and the other measures are defined. Up to version 1.2.0 they were computed on the square roots of the two matrices: `transform = "sqrt"` reproduces those values. The change concerns every model, classification included, and also the matrices returned by `proximity()`.
* Regression E2Trees: the E2Tree proximity matrix O-hat now uses the leaf weight `Wt` (normalized-variance index of Aria et al., 2026) instead of the `prob` column, which held a residual sum of squares truncated at one. This is a bug fix and no option restores the previous values; validation measures of regression trees change accordingly (classification trees are unaffected, as they have no `Wt`).
* `eValidation()` output: the shifted permutation "confidence interval" has been removed. The measures table gains `kappa`, bootstrap intervals (`n_boot`), the equivalence test (`delta`), and the rows `sqrt_nLoI` and `Mantel`.
* `loi_perm()`: the shifted permutation interval has been removed as well. `ci` is now a bootstrap percentile interval, computed only when `n_boot > 0`; with the default `n_boot = 0` it is `NA`, and `print()` and `plot()` omit it.
* `localLoI()`: the `obs` column reports the original observation index instead of the position of the row in the matrices (see *Local LoI* below).
* `e2tree()` (regression): when the split with the lowest impurity does not pass the Wilcoxon test, the next candidates, in order of impurity, are tried (at most 10) instead of closing the node. Together with the quantile binning of thresholds described below, this can change the regression trees grown from the same ensemble and dissimilarity matrix, which is itself unchanged. For instance, on the Boston housing data with `impTotal = 0.01, maxDec = 0.001, n = 5, level = 10` the tree goes from 21 to 29 leaves, almost all of it due to the fallback. The thresholds can be restored to all distinct values with `setting = list(..., max_thresholds = Inf)`; the fallback has no switch.

## Reconstruction-fidelity measures (revision of the nLoI paper)

* `eValidation()` gains `transform = c("none", "sqrt")`, which sets the scale of the measures (see *Breaking changes*).
* New measure `sqrt_nLoI`, the square root of the nLoI, which is a metric (the nLoI itself does not satisfy the triangle inequality). The Mantel correlation (Pearson correlation of the off-diagonal entries, on the scale set by `transform`) is now reported in the same table, using the same permutations. `print()` keeps it apart from the `ape::mantel.test()` line of `test = "both"` and `test = "mantel"`, a different statistic (sum of the cross-products of O-hat and 1 - D, two-sided p-value).
* Chance-corrected fidelity `kappa` for every measure; the null mean of the nLoI is computed exactly in closed form.
* Confidence intervals are obtained by an observation-level bootstrap (`n_boot`), and `delta` gives an equivalence test H0: nLoI >= delta.
* `eValidation()` returns `leaves`, the terminal node of each row of its matrices, named by the original observation index, ready for the `leaves` argument of `loi()`, `loi_perm()` and `localLoI()`.
* `loi()` returns `sqrt_nloi`, `null_mean` and `kappa`, and gains `leaves`, so that the in-leaf/out-of-leaf decomposition is correct when some leaves have weight zero. `loi_perm()` gains `n_boot` and `leaves`, and its printout reports the exact null mean and `kappa`.
* Measure computations are shared in a single internal core (`R/fidelity.R`); the permuted off-diagonal vector is extracted once per permutation and reused by all measures. SSIM is about three times faster (identical values) and no longer fails when the window is larger than n. `loi_perm()` computes only the nLoI at each permutation, without the decomposition, so it is faster, with the same values.

## Local LoI aligned with the nLoI paper

* `localLoI()` now defines within- and between-leaf pairs from the actual leaves of the E2Tree, as `loi(leaves = )` does, instead of assuming that two observations share a leaf only if their O-hat is positive. In regression, leaves of weight zero have O-hat equal to zero also between their own members, so the former rule counted those pairs as between-leaf and inflated `loi_out` (by about 24% on a Boston tree with 9 such leaves). The global `nloi` was not affected. The partition is taken from the new `leaves` argument, from `fit`, or, failing both, from the blocks of O-hat; the last option cannot recognise leaves of weight zero and now warns when some observations have no within-leaf neighbour.
* The proximity matrices returned by `eValidation()` are in hierarchical-clustering order, with the original observation indices as row names. `localLoI(fit = )` used to read the node ids in data order, so per-node values were attributed to the wrong observations. It now maps the leaves to the rows through the row names, and `obs` reports the original observation index.
* The nLoI is defined on the proximities themselves, which is now the default scale of the matrices returned by `eValidation()`: `localLoI()` applied to them decomposes the nLoI on that scale without further arguments.

## Panel e2tree: new capabilities

- **`target = "pooled"`** in `panel_e2tree()`: explains a *given* pooled
  ensemble (user-supplied via `pooled_ensemble`, or fitted internally) by
  decomposing the model's full-ensemble predictions into between/within
  components and explaining each; all metrics then quantify fidelity to the
  given model's behaviour, with `vs_outcome` reporting the same metrics
  against the observed outcome.
- **`within = "twoway"`** in `panel_e2tree()`: two-way demeaning. Common
  period effects `tau_t` (period means of the unit-demeaned values, an exact
  row-wise identity also in unbalanced panels) are removed from the within
  representation and reported in `time_means`; the reconstruction becomes
  `between + tau_t + within` and `predict()` consumes the stored period means.
- **`na.action = "unit.available"`**: unit means computed per variable on all
  available observations (less biased in unbalanced panels with missingness);
  fitting still uses complete rows.
- **`min_periods`** + singleton diagnostics: units observed fewer than
  `min_periods` times are excluded and reported; single-observation units
  (whose within rows are identically zero) are counted and flagged.
- The returned object now includes the explanandum's **ICC**, the honest
  **`r2_panel`** (`1 - SSE/SST`) as headline metric and
  **`outcome_var_recovered`** (squared correlation; `fidelity_panel` is kept
  as a deprecated alias), `.row`/time columns in `predictions` for
  re-alignment after complete-casing, and slimmer components by default
  (`keep_D = FALSE`, `keep_data = FALSE`).
- **`dis_args`** pass-through to `createDisMatrix()` (e.g. `parallel`,
  `chunk_size`); engine arguments managed internally (`ntree`, `num.trees`,
  `importance`, `formula`, `data`) are rejected from `...` with a clear error.

## Fidelity semantics and performance

- **`get_ensemble_predictions(..., oob = FALSE)`**: full-ensemble predictions
  are now the default for fidelity computations; the stored out-of-bag
  predictions of bagging backends remain available with `oob = TRUE` (used
  internally by `e2tree()` for the historical node-level MSE). A length check
  catches silent misalignment between predictions and data.
- **Quantile binning of split thresholds**: numeric predictors with more
  unique values than `max_thresholds` (default 256, configurable per call via
  the e2tree `setting`) contribute at most `max_thresholds` quantile-based
  candidate splits, bounding the split matrix at `O(n * max_thresholds)` per
  feature instead of `O(n^2)` on continuous data (LightGBM-style histogram
  binning).
- `predict.e2tree()` (regression) now attaches node-level `sd` via the
  terminal-node id returned by the traversal, fixing wrong `sd` values when
  two leaves share the same prediction; `ePredTree()` results gain a `node`
  column.
- `Wtest()` respects its `p.value` argument (was hard-coded to 0.05).
- `createDisMatrix()` documentation now states the dense-output memory limits
  honestly.

## Panel (longitudinal) data

- **`panel_e2tree()`**: explains a tree ensemble fitted to **panel**
  (unit × time) data by decomposing the *feature representation* à la Mundlak
  (1978) into a **between** (unit-mean, one row per unit) and a **within**
  (unit-demeaned deviation) component, and growing a separate `e2tree` surrogate
  for each. The panel reconstruction is additive,
  `ŷ_it = between(mean of unit i) + within(deviation of i,t)`. On panel data with
  high intraclass correlation a single pooled e2tree conflates the two sources
  and the within signal is crowded out; decomposing the input and explaining
  each part separately separates them (on a known-roles synthetic panel the
  between tree recovers the unit driver, the within tree the time-varying driver,
  and the decomposed panel fidelity exceeds the pooled surrogate's). Routed
  through the adapter layer (`createDisMatrix()`, `e2tree()`, `vimp()`,
  `get_ensemble_predictions()`), so it inherits the supported ensemble backends;
  `engine` fits the per-representation ensembles internally (`ranger` default).
  Returns an `e2panel` object with `print`, `summary` (fidelity + decomposed
  between/within importance), `plot` (both surrogates), and `predict` methods.
  Stays interpretive: per-component quality is fidelity to the ensemble, and the
  panel figure is the share of *observed* outcome variance recovered by the
  decomposition (a descriptive diagnostic, not a predictive claim). Regression
  outcomes with numeric predictors; classification of the within deviation is an
  open direction.
- **`panel_health`** dataset: a simulated country × year panel (30 countries,
  2004–2019) of life-expectancy determinants, with interpretable between
  (`gdp_pc`, `health_exp`) and within (`immunization`, `undernourish`) drivers
  and high ICC (≈ 0.96). Used by the `panel_e2tree()` examples and the
  *"Panel e2tree"* vignette. Generated by `data-raw/panel_health.R`.

## Local explainability layer

e2tree is **interpretive, not predictive**: it reconstructs the grouping
geometry a trained ensemble induces (via the proximity matrix `D`) and its
quality is measured as *fidelity* to that ensemble, never as predictive
accuracy. This release adds a per-node / per-observation layer that brings the
same lens down to the local scale. All functions are backend-agnostic
(verified on randomForest, ranger, xgboost and gbm).

- **`localLoI()`**: disaggregates the global Level of Information
  (`loi()` / nLoI) into per-node and per-observation fidelity, so one can see
  *where* the reconstruction is reliable. `mean(obs$loi)` reproduces `nLoI`
  exactly.
- **`eContribution()`**: per-instance Saabas-style attribution of the
  reconstructed value, exactly additive (per class for classification), framed
  as a decomposition of the reconstruction rather than of a prediction.
- **`eNeighbors()`**: case-based explanation returning the nearest training
  cases by the ensemble's own leaf co-occurrence proximity, plus leaf
  prototypes. Ships with `plot.e2neighbors()`.
- **`eHeterogeneity()`**: descriptive per-region outcome dispersion (entropy /
  prediction set for classification; central band / sd for regression).
- **`nodeStats()`**: full profile of any node, terminal or internal — metadata
  and decision rule, per-predictor node-vs-rest statistics (Cohen's d for
  numeric, Cramér's V for categorical) and the response distribution, with
  `print` (profile card) and `plot` (node-vs-global distributions) methods.
- **`plotNodeComparison()`**: side-by-side comparison of two nodes on the
  predictors that separate them most.

## Advanced local explanation

Three functions extend the local layer beyond point-estimate description, while
staying interpretive (fidelity to the ensemble, never predictive accuracy):

- **`eCounterfactual()`**: proximity-native contrastive explanation. Reports the
  smallest feature change that would move an instance into a different E2Tree
  region, and -- crucially -- **verifies that change against the ensemble's own
  grouping geometry** (leaf co-occurrence proximity): `validated` is `TRUE` only
  when the forest actually regroups the counterfactual nearer the target region.
  This distinguishes it from surrogate-only counterfactuals, which can flip the
  approximating tree without convincing the ensemble. Handles classification
  (different reconstructed class) and regression (opposite side of the global
  median); ships with `print` and `plot` methods.
- **`eStability()`**: confidence and stability of a local explanation via
  bootstrap over the ensemble's trees. Resampling the trees turns each local
  quantity into a distribution, yielding a per-instance explanation `confidence`,
  a `neighbor_stability` score (top-k retention of `eNeighbors`), and an interval
  on the reconstructed grouping outcome. Fills the usual XAI gap of point
  estimates with no uncertainty.
- **`explain()`**: a single per-instance entry point that composes the whole
  local layer -- routing, additive attribution, ensemble neighbours, region
  fidelity (`localLoI`), outcome dispersion (`eHeterogeneity`), and, on request,
  the counterfactual and stability above -- into one coherent narrative object
  with `print` and `plot` methods.

## Robustness fixes

- **LightGBM feature-name sanitisation**: LightGBM rewrites any character
  outside `[A-Za-z0-9_]` in feature names to `_` when a Booster is trained
  (e.g. a one-hot column `"less than 23 years"` becomes
  `"less_than_23_years"`). The names stored in the model then no longer matched
  the original columns of `data`, so `extract_terminal_nodes()` and
  `get_ensemble_predictions()` failed for any LightGBM model whose predictors
  contained spaces or special characters. The adapter now resolves the model's
  feature names against `data` (exact match first, sanitised match as a
  fallback), reorders and renames the design matrix to what the Booster
  expects, and raises a clear error if a feature cannot be matched or if two
  columns become ambiguous after sanitising.

# e2tree 1.2.0

## Robustness fixes (2026-05)

- **CatBoost multi-class leaf extraction**: for multi-class
  objectives (`MultiClass`, `MultiClassOneVsAll`)
  `catboost.predict(..., prediction_type = "RawFormulaVal", ntree_start,
  ntree_end)` returns an `n_obs x n_classes` matrix rather than a
  scalar vector, which broke the leaf-proxy assignment with
  `Error in leaf_mat[, t] <- as.integer(factor(round(raw, digits = 10L))) :
  number of items to replace is not a multiple of replacement length`.
  The CatBoost adapter now collapses the per-tree raw-score matrix into a
  single key per observation (concatenation of the rounded class scores)
  before discretising into a leaf proxy. The single-output regression
  case is unchanged.
- **CatBoost loss-function parsing**: in some catboost releases the
  `loss_function` returned by `catboost.get_model_params()` is a
  list (e.g. `list(type = "MultiClass", border = 0.5)`) instead of a
  bare character scalar. The previous detection code piped this
  list directly into `startsWith()` and failed with
  `Error: non-character object(s)`. The new
  `.catboost_extract_loss()` canonicalises any of the documented
  shapes (plain character, list-with-`type`, list-with-`name`, list
  whose first element holds the name) to a length-one character
  string before classification/regression dispatch and falls back to
  `attr(ensemble, "params")` when `catboost.get_model_params()` does
  not expose the loss.
- **CatBoost 1.2.x compatibility**: starting from `catboost` 1.2 the
  R objects returned by `catboost.train()` carry the class
  `catboost.Model` instead of the previous `catboost.CatBoost`.
  All three S3 generics in the adapter layer (`get_ensemble_type`,
  `extract_terminal_nodes`, `get_ensemble_predictions`) now register
  methods for both class names, sharing a single internal worker, so
  models trained with either version are accepted out of the box.
  `ensemble_backend()` and `.SUPPORTED_BACKENDS` recognise both class
  names. `createDisMatrix()` now sets the `e2tree_label` attribute on
  CatBoost ensembles automatically when the user passes `label`,
  eliminating the previously required manual
  `attr(ensemble, "e2tree_label") <- ...` step.
- **`moda()` accepts non-factor responses**: classification ensembles
  trained on integer 0/1 responses (typical of `gbm` with the
  `bernoulli` distribution) no longer trigger
  `Error in res[1] <- as.character(levels(x)[res[1]]) : replacement
  has length zero`. The internal `moda()` helper now coerces the
  modal value to character independently of whether the response is
  a factor, an integer, a character or a numeric vector. Affected
  call sites: `eStoppingRules()`, `e2tree()`, `vimp()`.
- **Vignette `models.Rmd` corrected**: the regression examples now
  pass the response column through `data` together with
  `label = "<response_name>"`, as required by `createDisMatrix()` for
  regression backends; the `gbm` regression example sets
  `n.minobsinnode = 2` and `bag.fraction = 0.8` so it does not fail
  the `gbm` internal sample-size check on the small `mtcars` training
  set; the `lightgbm` regression example uses `num_leaves = 8` and
  `min_data_in_leaf = 2`, which prevents the small-sample degenerate
  case caught by `validate_terminal_nodes()`. The classification
  example based on the binary `is_setosa` indicator now passes a
  factor copy of the response to `e2tree()` while leaving the
  numeric copy to `gbm`.

## Multi-backend hardening (2026-04)

- **Adapter contract validation**: `createDisMatrix()` now calls
  `validate_terminal_nodes()` immediately after `extract_terminal_nodes()`.
  Malformed adapter output (wrong row count, non-numeric leaf columns, or
  the all-same-leaf degenerate case that previously made GBM silently
  produce an all-zero `D`) is now rejected with an informative error.
- **Backend tagging**: dissimilarity matrices returned by `createDisMatrix()`
  carry a new `ensemble_backend` attribute identifying the backend used.
  `e2tree()` and `as.rpart()` warn when the supplied ensemble does not match
  this tag, catching the common "stale `D` reused with a different model"
  mistake.
- **xgboost 3.x compatibility**: models built via the high-level
  `xgboost::xgboost()` wrapper (which adds an `xgboost` class on top of
  `xgb.Booster`) are now handled correctly; previously the wrapper's
  `predict.xgboost` method rejected `xgb.DMatrix` input and broke leaf
  extraction.
- **Chunked dissimilarity path wired in**: when `chunk_size < n_obs` the
  function now actually uses `compute_dissimilarity_chunked()` (previously
  the parameter was accepted but ignored). Optional `use_disk = TRUE`
  persists the result via `saveRDS()`.
- **C++ type checks**: `compute_cooccurrences_cpp()`,
  `compute_cooccurrences_sparse_cpp()` and `compute_all_cooccurrences_cpp()`
  now validate that `Tree*` and `resp` columns are integer/double, raising
  a clear error rather than silently coercing factors/characters to zeros.
- **Adapter de-duplication**: the three S3 generics share a single
  `.unsupported_backend()` helper and a single supported-classes list;
  the xgboost adapters share a `.xgb_dmatrix()` builder.
- **Documentation**: `?createDisMatrix` now contains an "Interpretation
  note (RF vs boosting)" section explaining why the dissimilarity scale
  differs systematically between bagging and boosting backends.
- **Tests**: new `tests/testthat/test-multi-backend.R` exercises the D
  invariants (square, zero diagonal, symmetric, non-degenerate, correctly
  tagged) for each available backend, and covers the validator and the
  default-method failure paths.

## S3 class system overhaul

- `e2tree` class now properly listed as first in the class vector (`c("e2tree", "list")`).
- New S3 methods for `e2tree`: `predict()`, `fitted()`, `residuals()`.
- `predict.e2tree()` replaces `ePredTree()` as the standard prediction interface.
  For regression, returns a data frame with `fit` and `sd` (node-level standard deviation).
  For classification, returns a data frame with `fit`, `accuracy`, and `score`.
- `fitted.e2tree()` returns fitted values for training data.
- `residuals.e2tree()` returns residuals for regression E2Trees.
- `methods(class = "e2tree")` now shows: `as.rpart`, `e2splits`, `fitted`, `nodes`, `plot`, `predict`, `print`, `residuals`, `summary`.
- `methods(class = "eValidation")` now shows: `measures`, `plot`, `print`, `proximity`, `summary`.

## Accessor functions (new)

- `nodes()`: Extract tree node data frame from an `e2tree` object, with optional `terminal` filter.
- `e2splits()`: Extract split and categorical split information.
- `measures()`: Extract validation measures from an `eValidation` object.
- `proximity()`: Extract proximity matrices (ensemble, e2tree, or both) from an `eValidation` object.

## Coercion methods (new)

- `as.rpart()`: Generic and method for converting `e2tree` to `rpart` format.
- `as.party()`: Method for converting `e2tree` to `partykit`'s `constparty` format (registered conditionally when partykit is installed). Produces proper bar plots in terminal nodes for classification trees.
- `rpart2Tree()` retained for backward compatibility with a deprecation note.

## Validation framework improvements

- `eValidation()` gains a `test` argument: `"mantel"` (Mantel test only), `"measures"` (divergence/similarity measures only), or `"both"` (default). This allows choosing between association testing and agreement testing.
- `print.eValidation()`, `summary.eValidation()`, and `plot.eValidation()` updated to handle all three test modes gracefully.

## Variable importance improvements

- `vimp()`: Auto-detects classification/regression from the `e2tree` object; `type` argument now optional.
- Fixed incorrect y-axis label ("Variance" instead of "Variable") in variable importance plots.
- Regression variable importance bars now sorted by importance (previously unsorted).
- Consistent column naming (`Variable`, `MeanImpurityDecrease`) across classification and regression.
- Internal logic refactored into `.vimp_classification()` and `.vimp_regression()`.

## Documentation

- All man page titles standardized to Title Case.
- `\dontrun{}` replaced with `\donttest{}` in all examples; interactive-only examples wrapped in `if (interactive())`.
- Examples updated to use accessor functions and `predict()` instead of direct `$` access.
- New vignette `e2tree-introduction` covering classification, regression, validation (Mantel test, divergence measures, LoI decomposition), and comparison with partykit/stablelearner.
- `ePredTree()` documentation updated with deprecation note pointing to `predict.e2tree()`.

## Package infrastructure

- Added `partykit`, `knitr`, `rmarkdown` to Suggests.
- Added `VignetteBuilder: knitr` to DESCRIPTION.
- `e2tree` object now stores `fitted.values`, `y`, and `data` for S3 method support.
- Conditional `.onLoad` hook for registering `as.party.e2tree` when partykit is loaded.

# e2tree 1.0.0

## New functions

- `goi()`: Goodness of Interpretability (GoI) index measuring how well the E2Tree-estimated proximity matrix reconstructs the original ensemble proximity matrix.
- `goi_perm()`: Permutation test for the GoI index to assess statistical significance.
- `goi_analysis()`: Combined GoI analysis returning both the observed statistic and permutation results.
- `plot.goi_perm()`: Plot method for `goi_perm` objects displaying the permutation distribution.
- `plot_e2tree_vis()`: Interactive E2Tree visualization using `visNetwork` with draggable nodes, zoom/pan, and multiple layout options.
- `plot_e2tree_click()`: Interactive E2Tree plot in the R graphics device with click-to-inspect node details.
- `save_e2tree_html()`: Save an interactive `visNetwork` tree plot as a standalone HTML file.
- `print_e2tree_summary()`: Print a formatted summary of an e2tree object.

## Performance improvements

- `createDisMatrix`: C++ backend (`CoOccurrences.cpp`) with OpenMP thread-level parallelism replaces the R-level `foreach`/`doParallel` loop; co-occurrence normalization also moved to C++.
- `e2tree`: vectorized `Wt` computation using `vapply`; simplified internal `get_classes` helper.
- `ePredTree`: split rules are now pre-parsed once (`parse_all_splits` + `apply_split_rule`), eliminating repeated `regex`/`eval(parse())` calls during prediction.
- `vimp`: three `group_by` operations consolidated into one; `eval`/`parse` removed.
- `split`: `ordSplit` and `catSplit` vectorized with `outer()`.
- `eImpurity`: single-step integer matrix conversion.

## Bug fixes

- Fixed Rcpp type conversion (`NumericVector` + `static_cast<int>`) for ranger compatibility (ranger returns double columns for tree node assignments).
- Fixed `ePredTree` returning character instead of double for regression trees.
- Fixed bare `filter()` call in `proximity_longer.R` causing namespace conflict with `dplyr`.
- Added missing `NAMESPACE` imports for `graphics`, `grDevices`, and `utils`.

## Internal changes

- New `aaa_utils.R` with shared internal helpers: `e2_variance()`, `get_ensemble_type()`, `check_package()`.
- Refactored `eValidation`, `eImpurity`, and `eStoppingRules` for consistency and performance.

# e2tree 0.2.0

- Added support for 'ranger' models
- Several improvements in e2tree plots

# e2tree 0.1.2

# e2tree 0.1.1

# e2tree 0.0.0.9000

* Added a `NEWS.md` file to track changes to the package.
