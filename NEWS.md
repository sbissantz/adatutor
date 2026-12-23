# adatutor 2.0.0

adatutor 2.0.0 is a rewrite that accompanies the revised tutorial. None of the
functions of 1.0.0 remain, so code written for 1.0.0 will not run unchanged.

## Breaking changes

* Each function of 1.0.0 is replaced or removed:
  * `trainAda()` becomes `adaboost()`, which boosts a fitted tree: fit it
    with `rpart::rpart(..., model = TRUE)`, adding `method = "class"` for a
    0/1 outcome, and pass it as `h`. `T` is now `n_iter`, and tree settings
    such as `maxdepth` go to `rpart()`. The fit has class `adaboost` and
    stores each round's model weight as `alpha`, not `a`.
  * `testAda(fit, data)` becomes `predict(fit, newdata)`. Without `newdata`,
    it scores the training data kept on the fit.
  * In both, `input_checks` is now `check_inputs`. `predict()` silently
    ignores an old `input_checks`.
  * `random_split(set, prop)` becomes `partition(data, prop)`, and
    `stratified_split(set, group, id, prop)` becomes
    `partition(data, prop, strata = group)`.

  For example, with `train` and `test` from `altmext_splits` and a formula
  `f` such as `replicate ~ power.o + n.o`:

  ```r
  h <- rpart::rpart(f, data = train, maxdepth = 1, model = TRUE)
  fit <- adaboost(h, n_iter = 100, eta = 1)
  score <- predict(fit, newdata = test, type = "margin")
  assess(test$replicate, score)
  ```

* By default, `testAda()` returned class labels, -1 or 1. An AUC computed
  from class labels equals the balanced accuracy, the mean of sensitivity
  and specificity, not the area under the ROC curve. For ranking metrics,
  use `predict(fit, newdata, type = "margin")`. `predict()` still returns
  class labels by default.

* `adaboost()` takes the tree controls and splitting rule from `h`,
  including `cp`, and sets only `xval` and `maxsurrogate` to 0. `rpart()`
  defaults to `cp = 0.01`.

* The data set `altmejd` is replaced by `altmext`. The rows for ML1, ML3,
  RPP and EERP are unchanged. The 21 SSRP rows now come from the project's
  own results (`ssrp1026`), so their values differ and three outcomes
  change. `rbind(altmejd723, ssrp723)` gives the rows of `altmejd`, with
  `replicate` coded 0/1.

## New features

* `assess()` computes 17 values from true labels and scores: the confusion
  counts, eight metrics at a threshold (from sensitivity to the Matthews
  correlation coefficient), the AUROC, the AUPRC, and the precision at k.
  `confusion()`, `auroc()`, `auprc()` and `patk()` compute parts of it.

* `logo_cv()` runs leave-one-group-out cross-validation for fits from
  `adaboost()`, `rpart::rpart()`, `glm()` (logistic),
  `randomForest::randomForest()` and `xgboost::xgboost()` (3.0.0 or later).
  `holdout` holds out only the groups it names, such as a final test
  project. Results have `print()`, `summary()`, `as.data.frame()` and
  `plot()` methods.

* `tune_logo_cv()` cross-validates a grid of settings for fits from
  `adaboost()`, `rpart::rpart()`, `randomForest::randomForest()` and
  `xgboost::xgboost()`. `nested = TRUE`, for `adaboost()` and `xgboost()`
  fits, keeps each held-out group out of the choice of setting, ranked by
  `metric` and `sort_by`. `cores` runs the fits in parallel, with the same
  results on any number of cores.

* `bootstrap()` gives percentile intervals for every metric of `assess()`.
  For a `logo_cv()` result, it bootstraps each held-out group, and `plot()`
  draws the intervals as bands.

* `gauge()` measures the relative importance of each predictor in an
  `adaboost()` fit. It lists every predictor, with 0 for one that no tree
  splits on, and credits primary splits only, not surrogate splits. `plot()`
  draws the result as a lollipop chart.

* `partition()` can split into more than two sets in one call, such as
  `prop = c(0.7, 0.15, 0.15)`.

* `tutplot_boundary()`, `tutplot_cstump()`, `tutplot_gini()`,
  `tutplot_importance()`, `tutplot_logocv()`, `tutplot_logoscheme()`,
  `tutplot_modelweight()`, `tutplot_updatefactor()` and
  `tutplot_weightupdate()` draw the figures of the revised tutorial, using
  the settings in `tutplot_opts`. With `xlim` and `ylim`,
  `tutplot_boundary()` zooms in or draws a test set on the axes of the
  training set, and leaves out the points outside the limits.
  `tutplot_boundaries()` draws the boundary of one fit over two or more data
  sets, such as the training and the test set, in panels side by side that
  share the axes and one key. In both, `xticks` and `yticks` place the
  ticks. With `ylim`, `tutplot_logocv()` draws the estimates with and
  without bootstrap bands on one scale. With `mark_mean = TRUE`, it also
  draws the mean of the estimates as a lighter dashed line. With
  `nested = TRUE`, `tutplot_logoscheme()` draws the scheme of nested
  cross-validation, with the inner folds as small boxes. With `last`, both
  functions draw one project last, in yellow.
  `viridis_tree()` colors an rpart tree for `rpart.plot::rpart.plot()`.

* `tutplot_gridscheme()` draws the scheme of a grid search with
  leave-one-group-out cross-validation, one small scheme per setting.

* `tutplot_benchmark()` draws the estimates of the five `benchmark` models on
  HOLZ with bootstrap bands, at the size and on the scale of
  `tutplot_logocv()`. It resamples the HOLZ scores that `benchmark` now
  keeps in `attr(benchmark, "scores")`, so no model is refitted.

* The figures print at the size they are drawn. `tutplot_opts` holds the
  manuscript's column width, 3.345 inches, and text width, 6.94 inches, so
  axis titles and the text in a tree's nodes print at 9 pt and all other
  text at 8 pt, within the 8 to 14 pt that APA Style asks for. Subscripts
  keep their usual smaller size.
  `tutplot_cstump()` spreads the tree across the column instead of
  shrinking it to the middle, and is 1.6 inches tall.

## New data

* `altmext` holds 202 study effects from seven replication projects, those
  of `altmejd` plus Many Labs 2 and Holzmeister et al. (2025).
  `altmext_splits` is a stratified 70/15/15 split of it. `ssrp1026`,
  `holz1026` and `mltwo1026` hold the rows it adds or replaces.

* `hypergrid` holds 1,320 AdaBoost settings scored by leave-one-group-out
  cross-validation on six projects of `altmext`; `summary()` ranks them.
  `nested` holds the nested cross-validation of that grid on all seven.

* `benchmark` holds the metrics of five models, from logistic regression to
  XGBoost, scored on six projects and on HOLZ, the project kept back. As for
  `hypergrid`, `summary()` gives each model's mean, SD, mean minus SD,
  minimum and maximum across the six projects and ranks the models by them.
  HOLZ comes last and takes no part in either.

## Minor improvements and fixes

* `adaboost()` checks that `n_iter` is a whole number of 1 or more and that
  `eta` is a single finite number above 0, unless `check_inputs = FALSE`.
  It stops for a tree it cannot refit as fitted, such as one fitted with
  `weights`.

* `summary()` of a `logo_cv()` result, of `hypergrid` or of `benchmark`
  treats values that agree to 12 decimal places as tied, so floating-point
  noise does not decide the ranking. Ties keep their order in the grid or
  table.

* `confusion()` and `assess()` warn when the scores look like probabilities
  but `threshold` is 0, the cutoff for margins: probabilities need 0.5.

* Progress reports now go to the standard error stream and no longer pause
  between steps.

* adatutor imports PRROC instead of AUC and rsample. randomForest and
  xgboost (3.0.0 or later) are suggested, needed only for those models.

* The vignette "A Short Overview" is now "A Guided Tour Through the
  Package". A new vignette, "Code Along Script For The Tutorial", holds the
  code of the revised tutorial.
