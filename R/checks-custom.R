#' Check inputs
#' @noRd
NULL
# each check stops with what is wrong and how to fix it

#' Stop unless `x` is a data frame
#' @noRd
check_df <- function(x) {
  if (!is.data.frame(x)) {
    argument <- deparse1(substitute(x))
    stop(
      "`",
      argument,
      "` is not a data frame. ",
      "Check that `",
      argument,
      "` is valid.",
      call. = FALSE
    )
  }
}

#' Stop unless `x` is a list of two or more data frames
#' @noRd
check_df_list <- function(x) {
  argument <- deparse1(substitute(x))
  # a data frame is a list too, so it is tested first
  if (is.data.frame(x) || !is.list(x) || length(x) < 2L) {
    stop(
      "`",
      argument,
      "` must be a list of two or more data frames, one per panel. ",
      "For one data frame, use tutplot_boundary().",
      call. = FALSE
    )
  }
  for (i in seq_along(x)) {
    if (!is.data.frame(x[[i]])) {
      stop(
        "`",
        argument,
        "[[",
        i,
        "]]` is not a data frame. Make each element of `",
        argument,
        "` a data frame.",
        call. = FALSE
      )
    }
  }
}

#' Stop unless `data` has all of `columns`
#' @param argument The name of `data` for the message.
#' @noRd
check_columns <- function(
  data,
  columns,
  argument = deparse1(substitute(data))
) {
  missing_columns <- setdiff(columns, names(data))
  if (length(missing_columns)) {
    stop(
      "column(s) not found in `",
      argument,
      "`: ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }
}

#' Stop unless `x` is `NULL` or two finite numbers in increasing order
#' @noRd
check_limits <- function(x) {
  if (is.null(x)) {
    return(invisible(NULL))
  }
  argument <- deparse1(substitute(x))
  # each test runs only on what the one before let through
  valid <- is.numeric(x) && length(x) == 2L && all(is.finite(x)) && x[1] < x[2]
  if (!valid) {
    stop(
      "`",
      argument,
      "` must be two finite numbers in increasing order.",
      call. = FALSE
    )
  }
  # plot() and image() pad the limits, so a span near the largest double
  # overflows there, after pdf() has opened its file; one span either side
  # covers both pads
  if (!all(is.finite(x + c(-1, 1) * diff(x)))) {
    stop("`", argument, "` is too wide to plot.", call. = FALSE)
  }
}

#' Stop unless `x` is `NULL` or finite numbers
#' @noRd
check_ticks <- function(x) {
  if (is.null(x)) {
    return(invisible(NULL))
  }
  if (!is.numeric(x) || !all(is.finite(x))) {
    stop(
      "`",
      deparse1(substitute(x)),
      "` must be finite numbers, or `NULL` for the default ticks.",
      call. = FALSE
    )
  }
}

#' Stop unless a plot's grid has at least 2 points per axis
#' @noRd
check_resolution <- function(resolution) {
  if (resolution < 2L) {
    stop("`resolution` must be at least 2.", call. = FALSE)
  }
}

#' Stop unless `eta` is one number above 0; note when it is above 1
#' @noRd
check_eta <- function(x) {
  argument <- deparse1(substitute(x))
  if (!is.numeric(x)) {
    stop(
      "`",
      argument,
      "` is not a numeric value. ",
      "Check that `",
      argument,
      "` is valid.",
      call. = FALSE
    )
  }
  # length first, so the other tests see one value; 0 gives every tree a
  # weight of 0, and a negative rate votes against each tree
  if (length(x) != 1L || !is.finite(x) || x <= 0) {
    stop("`eta` must be one number above 0.", call. = FALSE)
  }
  if (x > 1) {
    message("The value of `eta` is greater than 1. Think about overfitting.")
  }
}

#' Stop when `x` is empty
#' @noRd
check_length <- function(x) {
  if (length(x) == 0) {
    argument <- deparse1(substitute(x))
    stop(
      "`",
      argument,
      "` has no elements. ",
      "Check that `",
      argument,
      "` is valid.",
      call. = FALSE
    )
  }
}

#' Stop unless `x` is a list
#' @noRd
check_list <- function(x) {
  if (!is.list(x)) {
    argument <- deparse1(substitute(x))
    stop(
      "`",
      argument,
      "` is not a list. ",
      "Check that `",
      argument,
      "` is valid.",
      call. = FALSE
    )
  }
}

#' Stop unless `x` is numeric
#' @noRd
check_numeric <- function(x) {
  if (!is.numeric(x)) {
    argument <- deparse1(substitute(x))
    stop(
      "`",
      argument,
      "` is not a numeric value. ",
      "Check that `",
      argument,
      "` is valid.",
      call. = FALSE
    )
  }
}

#' Detect how much of `newdata` was also used for training
#' @return `"all"`, `"some"`, `"none"`, or `NA` when it cannot tell.
#' @noRd
detect_overlap <- function(
  train_name,
  newdata_name,
  trainset = NULL,
  newdata = NULL
) {
  # compare rows when the fit kept its frame (catches renames and subsets),
  # else the deparsed name (all or nothing); NA means unknown, not no overlap
  if (!is.null(trainset) && !is.null(newdata)) {
    shared_columns <- intersect(names(trainset), names(newdata))
    if (length(shared_columns)) {
      new_rows <- do.call(paste, c(newdata[shared_columns], sep = "\r"))
      train_rows <- do.call(paste, c(trainset[shared_columns], sep = "\r"))
      hits <- sum(new_rows %in% train_rows)
      return(structure(
        if (hits == 0L) {
          "none"
        } else if (hits == length(new_rows)) {
          "all"
        } else {
          "some"
        },
        hits = hits,
        n = length(new_rows)
      ))
    }
  }
  if (!is.null(newdata_name) && identical(train_name, newdata_name)) {
    return("all")
  }
  NA_character_
}

#' Report retrodictions when the scored data were used for training
#' @noRd
check_train <- function(
  overlap,
  newdata_name,
  verbose = FALSE,
  defaulted = FALSE
) {
  # report only "all": `altmext` has duplicated rows, so a test row can match
  # training by chance; "all" still catches renames and subsets
  if (is.na(overlap) || overlap != "all") {
    return(invisible(NULL))
  }

  reason <- if (defaulted) {
    "  No `newdata` specified. The model scored its training data."
  } else {
    # predict() always has a name here: check_df() refuses `newdata = NULL`
    what <- paste0("`", deparse1(newdata_name), "`")
    paste0("  ", what, " was also used for training.")
  }

  # the conclusion carries the `!`; two lines, since a terminal-wrapped line
  # gets skimmed
  conclusion <- "! Outputs are retrodictions, not predictions."

  # a message, not a warning: retrodicting on purpose is normal
  if (verbose) {
    # gray reason, plain conclusion; unstyled, RStudio would paint the
    # reason red
    color_message(reason, color_code = ansi_gray, newline = TRUE)
    message(conclusion)
  } else {
    message(paste(c(reason, conclusion), collapse = "\n"))
  }
}

#' Stop unless every proportion is between 0 and 1; warn on a single 0 or 1
#' @noRd
check_prop <- function(x) {
  # vectorized: partition() passes one proportion per set
  if (any(x < 0 | x > 1)) {
    stop(
      "Specified proportion `",
      deparse1(x),
      "` is not between 0 and 1.",
      call. = FALSE
    )
  }
  # single proportion only: with several, a zero is a deliberate empty set
  if (length(x) == 1L && (x == 0 | x == 1)) {
    warning(
      "Specified proportion `",
      deparse1(x),
      "` is not practical. Use a value greater than 0 and less than 1.",
      call. = FALSE
    )
  }
}

#' Stop unless `cm` names the four counts
#' @noRd
check_confusion <- function(cm) {
  # names, not class, so a hand-built named vector passes
  needed <- c("tp", "tn", "fp", "fn")
  if (is.null(names(cm)) || !all(needed %in% names(cm))) {
    stop(
      "`cm` must be the output of confusion(): a vector with tp, tn, fp, fn.",
      call. = FALSE
    )
  }
}

#' Stop unless `fit` looks like an adaboost() ensemble
#' @noRd
check_ada_fit <- function(fit) {
  if (!is.list(fit) || length(fit) == 0L) {
    stop(
      "`fit` is not a fitted ensemble. Pass the list returned by adaboost().",
      call. = FALSE
    )
  }
  ok <- vapply(
    fit,
    \(element) {
      is.list(element) && !is.null(element$h) && !is.null(element$alpha)
    },
    logical(1)
  )
  if (!all(ok)) {
    stop(
      "`fit` element ",
      which(!ok)[1L],
      " has no `h` and `alpha`. Pass the list returned by adaboost().",
      call. = FALSE
    )
  }
}

#' Stop unless a fit's own `n_iter` is a whole number of 1 or more
#' @noRd
check_fit_n_iter <- function(n_iter) {
  # the grid checks name a column the caller wrote; a bad value here comes
  # from adaboost(check_inputs = FALSE) or xgboost(nrounds = 0)
  if (!is.numeric(n_iter) || !all(is.finite(n_iter)) || any(n_iter < 1)) {
    stop(
      "The fit's `n_iter` is not a number of 1 or more. ",
      "Refit it with a whole number of 1 or more rounds.",
      call. = FALSE
    )
  }
  if (any(n_iter != round(n_iter))) {
    stop(
      "The fit's `n_iter` is not a whole number, and boosting runs whole ",
      "rounds only. Refit it with a whole number of rounds.",
      call. = FALSE
    )
  }
}

#' Stop unless an adaboost() fit's own `eta` is one number above 0
#' @noRd
check_fit_eta <- function(eta) {
  # the grid checks name a column the caller wrote; a bad value here comes
  # from adaboost(check_inputs = FALSE)
  if (!is.numeric(eta) || length(eta) != 1L || !is.finite(eta) || eta <= 0) {
    stop(
      "The fit's `eta` is not one number above 0. ",
      "Refit it with a learning rate above 0.",
      call. = FALSE
    )
  }
}

#' Stop unless `x` is a classification tree
#' @param fn The name of the caller, for the message.
#' @noRd
check_tree_fit <- function(x, fn) {
  if (!identical(x$method, "class")) {
    stop(
      "`x` must be a classification tree, fitted with `method = \"class\"`: ",
      fn,
      " scores its predicted probabilities.",
      call. = FALSE
    )
  }
}

#' Stop unless `x` is a classification forest that can be refit
#' @param fn The name of the caller, for the message.
#' @noRd
check_forest_fit <- function(x, fn) {
  if (!requireNamespace("randomForest", quietly = TRUE)) {
    # nocov start: runs only where randomForest is not installed
    stop(
      "A random forest needs the randomForest package. ",
      "Install it with install.packages(\"randomForest\").",
      call. = FALSE
    )
    # nocov end
  }
  if (!identical(x$type, "classification")) {
    stop(
      "`x` must be a classification forest, fitted on a factor outcome: ",
      fn,
      " scores its predicted probabilities.",
      call. = FALSE
    )
  }
  if (is.null(x$terms)) {
    stop(
      "`x` must be fitted with a formula, as in ",
      "randomForest(replicate ~ ., data = d): ",
      fn,
      " refits its call on each fold's rows.",
      call. = FALSE
    )
  }
}

#' Stop unless `x` is an XGBoost fit that can be refit from its parameters
#' @param fn The name of the caller, for the message.
#' @noRd
check_xgb_fit <- function(x, fn) {
  if (!requireNamespace("xgboost", quietly = TRUE)) {
    # nocov start: runs only where xgboost is not installed
    stop(
      "An XGBoost fit needs the xgboost package. ",
      "Install it with install.packages(\"xgboost\").",
      call. = FALSE
    )
    # nocov end
  }
  if (!identical(attr(x, "params")$objective, "binary:logistic")) {
    stop(
      "`x` must be fitted with the objective \"binary:logistic\", which ",
      "xgboost() chooses for a factor outcome with two levels: ",
      fn,
      " scores its predicted probabilities.",
      call. = FALSE
    )
  }
  if (is.null(xgboost::getinfo(x, "feature_name"))) {
    stop(
      "`x` has no feature names. Fit it on a data frame, as in ",
      "xgboost(x = d[, predictors], y = d$replicate): ",
      fn,
      " finds the predictors in `data` by those names.",
      call. = FALSE
    )
  }
  # arguments outside the stored parameters, which a refit would drop
  lost <- intersect(
    names(attr(x, "call")),
    c(
      "weights",
      "base_margin",
      "eval_set",
      "early_stopping_rounds",
      "feature_weights"
    )
  )
  if (length(lost)) {
    stop(
      "`x` was fitted with ",
      paste0("`", lost, "`", collapse = ", "),
      ", which its stored parameters do not keep: ",
      fn,
      " refits from those parameters on each fold's rows. ",
      "Fit the model without them.",
      call. = FALSE
    )
  }
}

#' Stop unless `data` holds the outcome and predictors of the XGBoost fit `x`
#' @noRd
check_xgb_data <- function(x, data, outcome) {
  if (missing(outcome)) {
    stop(
      "`outcome` is missing. An XGBoost fit keeps no formula, so name the ",
      "outcome column of `data`, as in `outcome = \"replicate\"`.",
      call. = FALSE
    )
  }
  if (!is.character(outcome) || length(outcome) != 1L || is.na(outcome)) {
    stop("`outcome` must be a single column name.", call. = FALSE)
  }
  if (!outcome %in% names(data)) {
    stop(
      "`outcome` column `",
      outcome,
      "` not found in `data`.",
      call. = FALSE
    )
  }
  levels <- attr(x, "metadata")$y_levels
  if (
    !is.factor(data[[outcome]]) || !identical(levels(data[[outcome]]), levels)
  ) {
    stop(
      "`outcome` column `",
      outcome,
      "` must be a factor with the levels the fit was trained on, ",
      paste0("\"", levels, "\"", collapse = " and "),
      ", in that order.",
      call. = FALSE
    )
  }
  absent <- setdiff(xgboost::getinfo(x, "feature_name"), names(data))
  if (length(absent)) {
    stop(
      "`data` lacks the fit's predictor column(s): ",
      paste(absent, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
}

#' Stop when `x` is an XGBoost fit that is not from xgboost()
#' @noRd
check_not_booster <- function(x) {
  # xgb.train() returns this class alone; xgboost() adds "xgboost" in front
  if (inherits(x, "xgb.Booster")) {
    stop(
      "`x` is an xgb.Booster, as xgb.train() returns. Fit the model with ",
      "xgboost::xgboost(x = <data frame>, y = <factor>) instead, from ",
      "xgboost 3.0 or later.",
      call. = FALSE
    )
  }
}

#' Stop when a method gets arguments it does not take
#' @noRd
check_dots_empty <- function(...) {
  # else a setting passed here is dropped silently for the fit's own
  if (...length() == 0L) {
    return(invisible(NULL))
  }
  labels <- ...names() %||% rep("", ...length())
  labels <- ifelse(nzchar(labels), paste0("`", labels, "`"), "an unnamed value")
  stop(
    "Unused argument(s): ",
    paste(labels, collapse = ", "),
    ". A fit's settings belong to the fit: refit the model with other ",
    "settings, or put settings to compare in the `grid` of tune_logo_cv().",
    call. = FALSE
  )
}
