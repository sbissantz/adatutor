#' Five models benchmarked by leave-one-group-out cross-validation and on HOLZ
#'
#' The metrics of five models trained on the four predictors of [altmext].
#' Each model is scored by leave-one-group-out cross-validation on the six
#' projects other than HOLZ (`pid == "holz"` in [altmext]), then trained on
#' those six and scored on HOLZ. `summary()` summarizes one metric across the
#' six projects and ranks the models.
#'
#' @format A list of class `benchmark` with 17 data frames, one per metric of
#'   [assess()], from `tp` to `patk`. Each has one row per model and these
#'   columns:
#' * `model`: The model: `"logit"`, a logistic regression from
#'   [stats::glm()]; `"tree"`, a classification tree from [rpart::rpart()];
#'   `"rf"`, a random forest from [randomForest::randomForest()];
#'   `"adaboost"`, an ensemble from [adaboost()]; or `"xgboost"`, gradient
#'   boosting from `xgboost::xgboost()`.
#' * `eerp`, `ml1`, `ml2`, `ml3`, `rpp`, `ssrp`: The metric on that project,
#'   held out and scored by the model trained on the other five. `NA` marks
#'   an undefined metric, such as `patk_5` on ML3 (see [patk()]).
#' * `holz`: The metric on HOLZ, scored by the model trained on the six other
#'   projects.
#'
#' AdaBoost is scored on its margin and the other models on the predicted
#' probability of success. The metrics that need a threshold cut the margin
#' at 0 and probabilities at 0.5.
#'
#' `attr(benchmark, "projects")` gives each project's `n` and `base_rate`.
#' `attr(benchmark, "settings")` gives each model's hyperparameters as text,
#' with the columns `model`, `hyperparameter` and `value`.
#' `attr(benchmark, "scores")` gives each model's scores on HOLZ, one row per
#' study effect, with the columns `model`, `actual` (the observed outcome, a
#' factor with the levels `"failure"` and `"success"`) and `score`. AdaBoost's
#' scores are margins and the other four models' are predicted probabilities,
#' so raw scores are not comparable across models. They give back the `holz`
#' column of every table, so [bootstrap()] and [tutplot_benchmark()] need no
#' refit.
#'
#' @param object The benchmark, `benchmark`, or another list of class
#'   `benchmark`.
#' @param metric The metric whose table to summarize, one of the names of
#'   `object`.
#' @param sort_by The columns of the summary to sort by, or `NULL` to keep the
#'   order of the table. Rows go highest first on every column, and later
#'   columns break ties in earlier ones. Values that agree to 12 decimal
#'   places tie. Rows that tie on all of them keep the order of the table. A
#'   row with `NA` in a column goes last among the rows that tie on the
#'   earlier columns. `"holz"` is an error: HOLZ is the final test and takes
#'   no part in sorting.
#' @param ... Must be empty; any argument is an error.
#'
#' @return `summary()` returns a data frame with one row per model, sorted by
#'   `sort_by`, and the models as row names. Its columns are the six project
#'   columns of the table of `metric`; their `mean`, `sd`, `lower`,
#'   \eqn{\mathrm{mean} - \mathrm{sd}}{mean - sd}, `min` and `max`; and last
#'   `holz`. HOLZ is the final test, so it takes no part in the five
#'   statistics. A statistic is `NA` if a project is `NA`.
#'
#' @family datasets
#'
#' @examples
#' data(benchmark)
#'
#' # the AUROC of each model, project by project, HOLZ last
#' print(benchmark$auroc, digits = 2)
#' attr(benchmark, "settings")
#'
#' # on the six tuning projects: the mean, the SD, the mean minus the SD, the
#' # worst and the best project; HOLZ last, outside the statistics
#' round(summary(benchmark, metric = "auroc", sort_by = "lower"), 2)
#'
#' # the best worst project, ties broken by lower
#' round(summary(benchmark, sort_by = c("min", "lower")), 2)
#'
#' @name benchmark
#' @docType data
#'
# @name, not a trailing "benchmark": the string form looks the object up,
# which fails until the .rda exists
NULL

#' @rdname benchmark
#' @export
summary.benchmark <- function(
  object,
  metric = "auroc",
  sort_by = "lower",
  ...
) {
  # an argument of summary() for a hypergrid, such as n, would otherwise be
  # ignored
  if (...length() > 0L) {
    labels <- ...names() %||% rep("", ...length())
    labels <- ifelse(
      nzchar(labels),
      paste0("`", labels, "`"),
      "an unnamed value"
    )
    stop(
      "Unused argument(s): ",
      paste(labels, collapse = ", "),
      ". summary() for a benchmark takes `metric` and `sort_by`.",
      call. = FALSE
    )
  }
  metrics <- names(object)
  if (length(metric) != 1L || !metric %in% metrics) {
    stop(
      "`metric` must be a single name among the metrics of the benchmark: ",
      paste(metrics, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  if (is.character(sort_by) && "holz" %in% sort_by) {
    stop(
      "`sort_by` cannot use `holz`: HOLZ is the final test and takes no part ",
      "in sorting.",
      call. = FALSE
    )
  }

  # a factor would pick the table by its code
  table <- object[[as.character(metric)]]
  check_columns(table, c("model", "holz"), argument = paste0("object$", metric))
  models <- as.character(table$model)
  # every column but the model and HOLZ is a tuning project
  scores <- as.matrix(table[setdiff(names(table), c("model", "holz"))])
  # no na.rm: a project without an estimate makes all five NA, as in hypergrid
  out <- data.frame(
    scores,
    mean = rowMeans(scores),
    sd = apply(scores, 1L, stats::sd),
    min = apply(scores, 1L, min),
    max = apply(scores, 1L, max),
    row.names = models,
    check.names = FALSE
  )
  out <- add_lower(out)
  if (!is.null(sort_by)) {
    out <- sort_summary(out, sort_by)
  }
  # after sorting, so sort_summary() never offers it as a key
  out$holz <- table$holz[match(rownames(out), models)]
  out
}
