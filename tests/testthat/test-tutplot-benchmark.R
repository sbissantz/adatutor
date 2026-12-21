# The figure resamples the HOLZ scores in attr(benchmark, "scores"). Until
# data-raw/benchmark.R is rerun, the shipped data hold none; the tests then
# run on made-up scores, with the `holz` column of each table recomputed from
# them, so the figure's own check still holds. The last test checks the
# shipped data and skips while they hold no scores.
benchmark_with_scores <- function() {
  x <- benchmark
  if (!is.null(attr(x, "scores"))) {
    return(x)
  }
  holz <- altmext[altmext$pid == "holz", ]
  success <- as.numeric(holz$replicate == "success")
  models <- x$auroc$model
  # a fixed ranking per model and no random numbers: the outcome plus a wave
  # that differs by model
  scores <- do.call(
    rbind,
    lapply(seq_along(models), function(i) {
      signal <- 1.5 * (success - 0.5) + sin(seq_along(success) * i)
      data.frame(
        model = models[i],
        actual = holz$replicate,
        # AdaBoost scores on the margin, the others on a probability
        score = if (models[i] == "adaboost") signal else stats::plogis(signal)
      )
    })
  )
  attr(x, "scores") <- scores
  for (metric in names(x)) {
    x[[metric]]$holz <- vapply(
      models,
      function(model) {
        held_out <- scores[scores$model == model, ]
        metrics <- assess(
          held_out$actual,
          held_out$score,
          threshold = choose_threshold(model)
        )
        unname(metrics[[metric]])
      },
      numeric(1)
    )
  }
  x
}

# the x-axis: one axis() call draws the ticks, then one call per label, so
# axis() leaves none out; plot() also records one without positions
read_x_axis <- function(calls) {
  x_axis <- Filter(
    \(call) identical(call[[2]], 1) && !is.null(call[[3]]),
    find_calls(calls, "C_axis")
  )
  ticks <- x_axis[[1]]
  labeled <- x_axis[-1]
  list(
    ticks = ticks[[3]],
    tick_labels = ticks[[4]],
    at = vapply(labeled, \(call) as.numeric(call[[3]]), numeric(1)),
    labels = vapply(labeled, \(call) call[[4]], character(1)),
    # C_axis takes `tick` 4th and `padj` 15th after the side
    tick = unique(vapply(labeled, \(call) call[[5]], logical(1))),
    padj = unique(vapply(labeled, \(call) call[[16]], numeric(1)))
  )
}

# the colors of the estimates: the last points() call, after the white halo
read_dot_colors <- function(calls) {
  dots <- find_calls(calls, "C_plotXY")
  dots[[length(dots)]][[6]]
}

decided <- c("adaboost", "xgboost", "tree", "rf", "logit")

test_that("tutplot_benchmark() draws the five models, boosting first", {
  x <- benchmark_with_scores()
  set.seed(1)
  drawn <- record_calls(tutplot_benchmark(x, n_resample = 200))
  facts <- drawn$value

  expect_named(facts, c("model", "n", "estimate", "lower", "upper"))
  expect_identical(facts$model, decided)
  expect_identical(facts$n, rep(26L, 5))
  expect_equal(facts$estimate, x$auroc$holz[match(decided, x$auroc$model)])
  expect_true(all(
    facts$lower <= facts$estimate & facts$estimate <= facts$upper
  ))

  # names of two lines, centered on their ticks, each in its own call
  x_axis <- read_x_axis(drawn$calls)
  expect_equal(x_axis$ticks, 1:5)
  expect_false(x_axis$tick_labels)
  expect_equal(x_axis$at, 1:5)
  expect_identical(
    x_axis$labels,
    c("AdaBoost", "XGBoost", "Tree", "Random\nforest", "Logistic\nregression")
  )
  expect_false(x_axis$tick)
  expect_identical(x_axis$padj, 0.5)
  # plasma, not the viridis of the projects
  expect_identical(
    read_dot_colors(drawn$calls),
    viridisLite::plasma(5, end = tutplot_opts$viridis_end)
  )
  # the chance line at 0.5, one dashed segment per model
  dashed <- Filter(
    \(call) identical(call$lty, 2),
    find_calls(drawn$calls, "C_segments")
  )
  expect_length(dashed, 1L)
  expect_equal(dashed[[1]][[3]], rep(0.5, 5))
  # the size of HOLZ above each model, as the project figures show theirs
  n_labels <- vapply(
    find_calls(drawn$calls, "C_text")[[1]][[3]],
    deparse1,
    character(1)
  )
  expect_length(n_labels, 5L)
  expect_match(n_labels, "italic(n)", fixed = TRUE)
  expect_match(n_labels, "26", fixed = TRUE)
})

test_that("`models` picks and orders the models", {
  x <- benchmark_with_scores()
  set.seed(1)
  drawn <- record_calls(
    tutplot_benchmark(x, n_resample = 50, models = c("logit", "adaboost"))
  )
  expect_identical(drawn$value$model, c("logit", "adaboost"))
  expect_equal(
    drawn$value$estimate,
    x$auroc$holz[match(c("logit", "adaboost"), x$auroc$model)]
  )
  expect_identical(
    read_x_axis(drawn$calls)$labels,
    c("Logistic\nregression", "AdaBoost")
  )
  expect_identical(
    read_dot_colors(drawn$calls),
    viridisLite::plasma(2, end = tutplot_opts$viridis_end)
  )
})

test_that("tutplot_benchmark(bootstrap = FALSE) draws no bands and resamples nothing", {
  x <- benchmark_with_scores()
  set.seed(1)
  before <- .Random.seed
  expect_no_warning(
    drawn <- record_calls(tutplot_benchmark(x, bootstrap = FALSE))
  )
  expect_identical(.Random.seed, before)
  expect_true(all(is.na(drawn$value$lower) & is.na(drawn$value$upper)))
  # the chance line is the only segment
  expect_length(find_calls(drawn$calls, "C_segments"), 1L)
})

test_that("tutplot_benchmark() bootstraps each model within each class", {
  x <- benchmark_with_scores()
  resample <- bootstrap.default
  seen <- list()
  local_mocked_bindings(
    bootstrap.default = function(x, score, ...) {
      seen[[length(seen) + 1L]] <<- list(...)
      resample(x, score, ...)
    }
  )
  set.seed(1)
  record_calls(tutplot_benchmark(x, n_resample = 7))

  expect_length(seen, 5L)
  for (args in seen) {
    expect_identical(args$n_resample, 7)
    expect_true(args$stratified)
  }
  # the margin is cut at 0, a probability at 0.5
  expect_identical(
    vapply(seen, `[[`, numeric(1), "threshold"),
    c(0, 0.5, 0.5, 0.5, 0.5)
  )
})

test_that("the stratified bootstrap warns only for a metric it narrows", {
  x <- benchmark_with_scores()
  set.seed(1)
  # read within each class: a fixed class balance does not narrow them
  for (metric in c("auroc", "bacc", "sens", "spec")) {
    expect_no_warning(
      record_calls(tutplot_benchmark(x, metric = metric, n_resample = 50))
    )
  }

  texts <- character(0)
  withCallingHandlers(
    record_calls(tutplot_benchmark(x, metric = "auprc", n_resample = 50)),
    warning = function(w) {
      texts <<- c(texts, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  # once for the figure, not once per model
  expect_length(texts, 1L)
  expect_match(texts, "`auprc` depends on the class balance", fixed = TRUE)
  expect_match(texts, "too narrow", fixed = TRUE)
})

test_that("tutplot_benchmark() shares its scale with the project figures", {
  df_noholz <- drop_holz()
  res <- rpart::rpart(
    replicate ~ power.o + effect_size.o + n.o + p_value.o,
    data = df_noholz,
    method = "class",
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = 5, eta = 1, verbose = FALSE) |>
    logo_cv(data = df_noholz, group = "pid", verbose = FALSE)
  # the panel's limits, the height of the n labels and the y-axis ticks
  read_scale <- function(expr) {
    calls <- record_calls(expr)$calls
    ticks <- Filter(
      \(call) identical(call[[2]], 2) && !is.null(call[[3]]),
      find_calls(calls, "C_axis")
    )
    list(
      limits = find_calls(calls, "C_plot_window")[[1]][[3]],
      label_height = unique(find_calls(calls, "C_text")[[1]][[2]]$y),
      ticks = ticks[[1]][[3]]
    )
  }

  projects <- read_scale(
    tutplot_logocv(res, bootstrap = FALSE, ylim = c(0, 1))
  )
  set.seed(1)
  models <- read_scale(
    tutplot_benchmark(benchmark_with_scores(), n_resample = 50)
  )
  expect_identical(models, projects)

  # without `ylim`, the rule of prepare_logo_cv()
  for (ylim in list(NULL, c(0, 1))) {
    figure <- prepare_logo_cv(
      res,
      metric = "auroc",
      levels = 0.95,
      baseline = "auto",
      ylab = "AUROC",
      add_keys = FALSE,
      ylim = ylim
    )
    values <- c(figure$estimates$estimate, figure$reference$values)
    scale <- fit_scale(values, ylim)
    expect_identical(scale$ylim, figure$ylim, label = deparse1(ylim))
    expect_identical(scale$tick_range, figure$tick_range)
    expect_identical(scale$label_height, figure$label_height)
  }
})

test_that("tutplot_benchmark() checks its arguments before it resamples", {
  x <- benchmark_with_scores()
  resampled <- FALSE
  local_mocked_bindings(
    bootstrap.default = function(...) {
      resampled <<- TRUE
      stop("resampled")
    }
  )
  no_scores <- x
  attr(no_scores, "scores") <- NULL
  expect_error(tutplot_benchmark(no_scores), "`x` holds no HOLZ scores")
  expect_error(
    tutplot_benchmark(no_scores),
    "data-raw/benchmark.R",
    fixed = TRUE
  )
  expect_error(
    tutplot_benchmark(x, models = c("adaboost", "gbm")),
    "`models` names a model .*: gbm"
  )
  expect_error(
    tutplot_benchmark(x, metric = "aurco"),
    "no estimates for metric `aurco`"
  )
  expect_error(tutplot_benchmark(x$auroc), "list of tables")

  # the scores must give back the table
  changed <- x
  changed$auroc$holz[changed$auroc$model == "tree"] <- 0.1
  expect_error(
    tutplot_benchmark(changed),
    "do not give back the `holz` column of `x\\$auroc` for: tree"
  )
  expect_false(resampled)
})

test_that("tutplot_benchmark() checks its arguments before it opens a device", {
  x <- benchmark_with_scores()
  no_scores <- x
  attr(no_scores, "scores") <- NULL
  # no device of our own: it would hide one the call opens
  grDevices::graphics.off()
  # R's default device would write Rplots.pdf to the working directory
  wd <- file.path(tempdir(), "tutplot-benchmark")
  dir.create(wd, showWarnings = FALSE)
  old <- setwd(wd)
  on.exit(
    {
      grDevices::graphics.off()
      setwd(old)
      unlink(wd, recursive = TRUE)
    },
    add = TRUE
  )

  bad <- list(
    "no scores" = list(x = no_scores),
    "an unknown metric" = list(metric = "not_a_metric"),
    "a missing metric" = list(metric = NA),
    "two metrics" = list(metric = c("auroc", "acc")),
    "an unknown model" = list(models = "gbm"),
    "a model named twice" = list(models = c("logit", "logit")),
    "bands in a list" = list(bands = list(0.5)),
    "a band above 1" = list(bands = 1.5),
    "no bands" = list(bands = numeric(0)),
    "a bootstrap flag that is not TRUE or FALSE" = list(bootstrap = NA),
    "a label that does not exist" = list(ylab = quote(label_not_defined)),
    "limits the wrong way round" = list(ylim = c(1, 0)),
    # the chance line at 0.5 lies below them
    "limits that leave out a value" = list(ylim = c(0.6, 1))
  )
  for (case in names(bad)) {
    for (file in list(NULL, "figure.pdf")) {
      label <- paste(case, if (is.null(file)) "and no file" else "and a file")
      args <- list(x = x, n_resample = 20, file = file)
      args[names(bad[[case]])] <- bad[[case]]
      set.seed(1)
      expect_error(
        do.call(tutplot_benchmark, args),
        label = paste("tutplot_benchmark() with", label)
      )
      expect_null(
        grDevices::dev.list(),
        label = paste("the devices after", label)
      )
      grDevices::graphics.off()
      expect_identical(
        list.files(wd),
        character(0),
        label = paste("the files after", label)
      )
      unlink(list.files(wd, full.names = TRUE))
    }
  }
})

test_that("tutplot_benchmark() writes a file and leaves par() and the devices as they were", {
  x <- benchmark_with_scores()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  keys <- c("mar", "mgp", "tcl", "cex.axis")
  before <- graphics::par(keys)
  tutplot_benchmark(x, bootstrap = FALSE)
  expect_identical(graphics::par(keys), before)

  devices <- grDevices::dev.list()
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)
  set.seed(1)
  tutplot_benchmark(x, n_resample = 50, file = f)
  expect_identical(grDevices::dev.list(), devices)
  expect_identical(graphics::par(keys), before)
  expect_gt(file.size(f), 0)

  # no keys above the panel, as in tutplot_logocv()
  expect_match(
    paste(deparse(body(tutplot_benchmark)), collapse = " "),
    "set_figure_par(reserve_legend = FALSE)",
    fixed = TRUE
  )
})

test_that("every model name prints, apart and on the page, at column size", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  # the default size is a column, as for tutplot_logocv()
  expect_identical(
    c(
      eval(formals(tutplot_benchmark)$width),
      eval(formals(tutplot_benchmark)$height)
    ),
    unname(tutplot_opts$col)
  )
  x <- benchmark_with_scores()
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)
  tutplot_benchmark(x, bootstrap = FALSE, file = f)

  # each word with its box, in points from the top left of the page
  html <- system2("pdftotext", c("-bbox", f, "-"), stdout = TRUE)
  html <- paste(html, collapse = "\n")
  read_number <- function(name, tag) {
    pattern <- paste0(".*", name, "=\"([0-9.]+)\".*")
    as.numeric(sub(pattern, "\\1", tag))
  }
  page <- regmatches(html, regexpr("<page [^>]*>", html))
  # pdf() rounds the page down to whole points
  expect_lt(
    abs(read_number("width", page) - 72 * tutplot_opts$col[["width"]]),
    1
  )
  tags <- regmatches(html, gregexpr("<word [^>]*>[^<]*</word>", html))[[1]]
  words <- data.frame(
    word = sub(".*>([^<]*)</word>", "\\1", tags),
    left = read_number("xMin", tags),
    right = read_number("xMax", tags),
    top = read_number("yMin", tags),
    bottom = read_number("yMax", tags)
  )
  names_drawn <- c(
    "AdaBoost",
    "XGBoost",
    "Tree",
    "Random",
    "forest",
    "Logistic",
    "regression"
  )
  # axis() would leave out a name that comes close to its neighbor
  expect_identical(
    sort(intersect(words$word, names_drawn)),
    sort(names_drawn)
  )
  drawn <- words[words$word %in% names_drawn, ]
  # inside the page
  expect_true(all(drawn$left > 0 & drawn$right < read_number("width", page)))
  expect_true(all(drawn$top > 0 & drawn$bottom < read_number("height", page)))
  # no two names overlap: two boxes that share a height leave a gap
  for (i in seq_len(nrow(drawn) - 1L)) {
    for (j in seq(i + 1L, nrow(drawn))) {
      level <- drawn$top[i] < drawn$bottom[j] && drawn$top[j] < drawn$bottom[i]
      apart <- drawn$right[i] < drawn$left[j] || drawn$right[j] < drawn$left[i]
      expect_true(
        !level || apart,
        label = paste(drawn$word[i], "and", drawn$word[j], "apart")
      )
    }
  }
})

test_that("the shipped benchmark data hold each model's HOLZ scores", {
  skip_if(
    is.null(attr(benchmark, "scores")),
    "the shipped benchmark data hold no HOLZ scores yet: rerun data-raw/benchmark.R"
  )
  scores <- attr(benchmark, "scores")
  holz <- altmext[altmext$pid == "holz", ]
  expect_named(scores, c("model", "actual", "score"))
  expect_identical(unique(scores$model), benchmark$auroc$model)
  expect_identical(levels(scores$actual), c("failure", "success"))
  for (model in unique(scores$model)) {
    held_out <- scores[scores$model == model, ]
    expect_identical(
      table(held_out$actual),
      table(holz$replicate),
      label = model
    )
    # every table's HOLZ cell, from the scores alone
    metrics <- assess(
      held_out$actual,
      held_out$score,
      threshold = choose_threshold(model)
    )
    for (metric in names(benchmark)) {
      expect_equal(
        unname(metrics[[metric]]),
        benchmark[[metric]]$holz[benchmark[[metric]]$model == model],
        label = paste(model, metric)
      )
    }
  }
  # and the figure draws from the shipped data as they are
  expect_identical(benchmark_with_scores(), benchmark)
  facts <- record_calls(tutplot_benchmark(benchmark, bootstrap = FALSE))$value
  expect_equal(
    facts$estimate,
    benchmark$auroc$holz[match(decided, benchmark$auroc$model)]
  )
})

test_that("tutplot_benchmark() draws a plain list as the classed benchmark", {
  x <- benchmark_with_scores()
  plain <- unclass(x)
  expect_false(inherits(plain, "benchmark"))
  set.seed(1)
  classed <- record_calls(tutplot_benchmark(x, n_resample = 50))
  set.seed(1)
  expect_identical(
    record_calls(tutplot_benchmark(plain, n_resample = 50)),
    classed
  )
})
