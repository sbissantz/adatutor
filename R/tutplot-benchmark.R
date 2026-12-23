#' @rdname tutplot
#' @name tutplot
#' @export
# @name too: this file collates before tutplot.R, and the first block to
# reach a help page names it
tutplot_benchmark <- function(
  x,
  bootstrap = TRUE,
  n_resample = 1000,
  metric = "auroc",
  bands = c(0.50, 0.80, 0.95),
  models = NULL,
  ylab = label_metric(metric),
  ylim = c(0, 1),
  mark_mean = FALSE,
  file = NULL,
  # the size of tutplot_logocv(), so both print at one scale in a column
  width = tutplot_opts$col[["width"]],
  height = tutplot_opts$col[["height"]],
  pointsize = tutplot_opts$pointsize
) {
  # every check before the bootstrap, so a bad argument costs no resampling
  scores <- read_holz_scores(x, metric)
  models <- choose_models(models, x[[metric]]$model, scores$model)
  check_bands(bands)
  check_flag(bootstrap)
  check_limits(ylim)
  check_flag(mark_mean)
  estimates <- estimate_holz(x, scores, models, metric)
  reference <- find_reference(metric, "auto", estimates$base_rate)
  # an estimate or reference line outside `ylim` stops before the bootstrap;
  # the bands are checked once they exist
  fit_scale(c(estimates$estimate, reference$values), ylim)
  # forced here, so a label that fails to evaluate opens no device
  force(ylab)

  ci <- if (bootstrap) resample_holz(scores, models, n_resample, metric)

  # before pdf() writes a file or par() opens a device
  figure <- prepare_benchmark(
    estimates,
    ci,
    reference,
    metric,
    bands,
    ylab,
    ylim
  )

  if (!is.null(file)) {
    grDevices::pdf(file, width = width, height = height, pointsize = pointsize)
    on.exit(grDevices::dev.off(), add = TRUE)
  }

  # no keys above the panel, so no room reserved for them
  old_par <- set_figure_par(reserve_legend = FALSE)
  # run before the dev.off() above, so par() is restored on the right device
  on.exit(graphics::par(old_par), add = TRUE, after = FALSE)

  # plasma, not viridis: the models stay apart from the projects, which
  # viridis colors in the other figures. By position, darkest on the left
  colors <- viridisLite::plasma(length(models), end = tutplot_opts$viridis_end)
  facts <- draw_logo_cv(
    figure,
    main = NULL,
    label_project = label_models,
    italic_n = TRUE,
    mark_mean = mark_mean,
    colors = colors,
    padj = 0.5,
    # diamonds and flat bar ends set the models apart from the projects; at
    # these sizes, area and halo are about those of a project's dot
    marker = 18,
    marker_size = 1.7,
    halo_size = 2.3,
    line_end = "butt"
  )
  invisible(facts)
}

# the three ensembles first, then the two single models
benchmark_labels <- c(
  adaboost = "AdaBoost",
  # short, so it stands clear of AdaBoost at 8 pt
  xgb = "XGB",
  # short forms the figure caption spells out, each on one line
  rf = "RF",
  cart = "CART",
  logit = "Logit"
)

#' Label the benchmark models for the x-axis
#' @noRd
label_models <- function(models) {
  labels <- benchmark_labels[models]
  # a model without a label keeps its name
  labels[is.na(labels)] <- models[is.na(labels)]
  unname(labels)
}

#' Read the HOLZ scores of the benchmark data, checking `x` and `metric`
#'
#' @return The data frame in `attr(x, "scores")`.
#' @noRd
read_holz_scores <- function(x, metric) {
  if (!is.list(x) || is.data.frame(x)) {
    stop(
      "`x` must be the `benchmark` data: a list of tables, one per metric.",
      call. = FALSE
    )
  }
  if (!is.character(metric) || length(metric) != 1L || is.na(metric)) {
    stop("`metric` must be one name, such as \"auroc\".", call. = FALSE)
  }
  if (!metric %in% names(x)) {
    stop("no estimates for metric `", metric, "` in `x`.", call. = FALSE)
  }
  check_columns(
    x[[metric]],
    c("model", "holz"),
    argument = paste0("x$", metric)
  )
  scores <- attr(x, "scores")
  if (is.null(scores)) {
    stop(
      "`x` holds no HOLZ scores. Rebuild the benchmark data with ",
      "data-raw/benchmark.R, which stores them in `attr(benchmark, \"scores\")`.",
      call. = FALSE
    )
  }
  if (!is.data.frame(scores)) {
    stop("`attr(x, \"scores\")` must be a data frame.", call. = FALSE)
  }
  check_columns(
    scores,
    c("model", "actual", "score"),
    argument = "attr(x, \"scores\")"
  )
  scores
}

#' Choose the models to draw, in drawing order
#'
#' @param tabled,scored The models in the metric table and in the scores.
#' @noRd
choose_models <- function(models, tabled, scored) {
  available <- intersect(tabled, scored)
  if (is.null(models)) {
    models <- intersect(names(benchmark_labels), available)
    if (!length(models)) {
      stop(
        "`x` holds none of the models ",
        paste(names(benchmark_labels), collapse = ", "),
        ". Name the models to draw in `models`.",
        call. = FALSE
      )
    }
    return(models)
  }
  if (!is.character(models) || !length(models) || anyNA(models)) {
    stop(
      "`models` must name the models to draw, such as \"adaboost\".",
      call. = FALSE
    )
  }
  if (anyDuplicated(models)) {
    stop("`models` names a model twice.", call. = FALSE)
  }
  unknown <- setdiff(models, available)
  if (length(unknown)) {
    stop(
      "`models` names a model without a table row and HOLZ scores in `x`: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  models
}

#' Score each model on HOLZ and check the score against the metric table
#'
#' @return One row per model: `model`, `n`, `base_rate` and `estimate`.
#' @noRd
estimate_holz <- function(x, scores, models, metric) {
  rows <- lapply(models, function(model) {
    held_out <- scores[scores$model == model, , drop = FALSE]
    actual <- as_binary(held_out$actual)
    metrics <- assess(
      actual,
      held_out$score,
      threshold = choose_threshold(model)
    )
    data.frame(
      model = model,
      n = length(actual),
      base_rate = mean(actual == 1L),
      estimate = unname(metrics[[metric]])
    )
  })
  estimates <- do.call(rbind, rows)

  # the scores must give back the table, or the bands would sit around
  # numbers the table does not hold
  metric_table <- x[[metric]]
  tabled <- metric_table$holz[match(models, metric_table$model)]
  matches <- mapply(
    \(a, b) isTRUE(all.equal(a, b)),
    estimates$estimate,
    tabled
  )
  if (!all(matches)) {
    stop(
      "the HOLZ scores in `x` do not give back the `holz` column of `x$",
      metric,
      "` for: ",
      paste(models[!matches], collapse = ", "),
      ". Rebuild the benchmark data with data-raw/benchmark.R.",
      call. = FALSE
    )
  }
  estimates
}

#' Bootstrap each model's HOLZ scores within each class
#'
#' @return One result of bootstrap() per model, named by model.
#' @noRd
resample_holz <- function(scores, models, n_resample, metric) {
  ci <- lapply(models, function(model) {
    held_out <- scores[scores$model == model, , drop = FALSE]
    withCallingHandlers(
      # the method, not the generic: the argument `bootstrap` of
      # tutplot_benchmark() shadows its name. Stratified, as the tutorial
      # bootstraps HOLZ, so no resample is rejected
      bootstrap.default(
        held_out$actual,
        held_out$score,
        n_resample = n_resample,
        stratified = TRUE,
        threshold = choose_threshold(model)
      ),
      warning = function(w) {
        # its note on stratifying comes once, below, and only for a metric
        # it concerns
        if (!startsWith(conditionMessage(w), "stratified = TRUE")) {
          warning("Model ", model, ": ", conditionMessage(w), call. = FALSE)
        }
        invokeRestart("muffleWarning")
      }
    )
  })
  # these four are read within each class, so a fixed class balance does not
  # narrow their bands; bootstrap() names only auroc and bacc
  if (!metric %in% c("auroc", "bacc", "sens", "spec")) {
    warning(
      "`",
      metric,
      "` depends on the class balance, which the stratified bootstrap ",
      "holds fixed, so its bands are too narrow.",
      call. = FALSE
    )
  }
  stats::setNames(ci, models)
}

#' Prepare the benchmark figure for draw_logo_cv()
#'
#' @return The pieces draw_logo_cv() takes, with the models in place of the
#'   projects, and in `facts`, what tutplot_benchmark() returns.
#' @noRd
prepare_benchmark <- function(
  estimates,
  ci,
  reference,
  metric,
  bands,
  ylab,
  ylim
) {
  levels <- sort(bands)
  intervals <- compute_bands(ci, estimates$model, metric, levels)
  scale <- fit_scale(
    c(estimates$estimate, unlist(intervals$bands), reference$values),
    ylim
  )

  read_widest <- function(band, bound) {
    if (is.null(band)) NA_real_ else band[bound, length(levels)]
  }
  facts <- data.frame(
    model = estimates$model,
    n = estimates$n,
    estimate = estimates$estimate,
    lower = vapply(intervals$bands, read_widest, numeric(1), bound = 1L),
    upper = vapply(intervals$bands, read_widest, numeric(1), bound = 2L),
    row.names = NULL
  )

  list(
    # draw_logo_cv() reads the positions from `project`
    estimates = data.frame(
      project = estimates$model,
      n = estimates$n,
      estimate = estimates$estimate
    ),
    levels = levels,
    bands = intervals$bands,
    reference = reference,
    ylim = scale$ylim,
    tick_range = scale$tick_range,
    label_height = scale$label_height,
    ylab = ylab,
    bounds = find_bounds(metric),
    key_bands = FALSE,
    key_reference = FALSE,
    facts = facts
  )
}
