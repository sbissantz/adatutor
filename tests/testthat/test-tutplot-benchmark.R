# The figure resamples the HOLZ scores that data-raw/benchmark.R stores in
# attr(benchmark, "scores"); the tests draw from the shipped data.

# the x-axis calls with positions; plot() also records one without
find_x_axis <- function(calls) {
  Filter(
    \(call) identical(call[[2]], 1) && !is.null(call[[3]]),
    find_calls(calls, "C_axis")
  )
}

# the names on the x-axis: one axis() call draws them, without a line or ticks
read_x_axis <- function(calls) {
  x_axis <- find_x_axis(calls)[[1]]
  # C_axis takes `tick` 4th and `padj` 15th after the side
  list(
    at = as.numeric(x_axis[[3]]),
    labels = x_axis[[4]],
    tick = x_axis[[5]],
    padj = x_axis[[16]]
  )
}

# the colors of the estimates
read_dot_colors <- function(calls) read_dots(calls)$col

# the symbol, size and color of each points() call, the halo first
read_markers <- function(calls) {
  # plot(NULL) records one without points
  drawn <- Filter(
    \(call) length(call[[2]]$x) > 0L,
    find_calls(calls, "C_plotXY")
  )
  # C_plotXY takes the points 1st, `pch` 3rd, `col` 5th and `cex` 7th
  lapply(
    drawn,
    \(call) list(pch = call[[4]], cex = call[[8]], col = call[[6]])
  )
}

# the line ends of the bands, one per band
read_band_ends <- function(calls) {
  bars <- read_bars(calls)
  bars$lend[bars$band]
}

# CIE lightness, 0 for black and 100 for white
read_lightness <- function(colors) {
  rgb <- t(grDevices::col2rgb(colors)) / 255
  grDevices::convertColor(rgb, from = "sRGB", to = "Lab")[, "L"]
}

decided <- c("adaboost", "xgb", "rf", "cart", "logit")

test_that("tutplot_benchmark() draws the five models, the ensembles first", {
  x <- benchmark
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

  # the short names in one call, each below the stem of its T
  expect_length(find_x_axis(drawn$calls), 1L)
  x_axis <- read_x_axis(drawn$calls)
  expect_equal(x_axis$at, 1:5)
  expect_identical(
    x_axis$labels,
    c("AdaBoost", "XGB", "RF", "CART", "Logit")
  )
  expect_false(x_axis$tick)
  expect_equal(read_category_axis(drawn$calls, side = 1)$at, 1:5)
  expect_identical(x_axis$padj, 0.5)
  # the names at the size of the y-axis numbers: no axis() call sets its own
  sized <- vapply(
    find_calls(drawn$calls, "C_axis"),
    \(call) "cex.axis" %in% names(call),
    logical(1)
  )
  expect_false(any(sized))
  # plasma, not the viridis of the projects, by position: AdaBoost darkest,
  # the forest third and the tree fourth
  colors <- read_dot_colors(drawn$calls)
  expect_identical(
    colors,
    viridisLite::plasma(5, end = tutplot_opts$viridis_end)
  )
  expect_false(is.unsorted(read_lightness(colors), strictly = TRUE))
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

test_that("tutplot_benchmark() draws diamonds and flat bar ends", {
  set.seed(1)
  calls <- record_calls(tutplot_benchmark(benchmark, n_resample = 50))$calls
  colors <- viridisLite::plasma(5, end = tutplot_opts$viridis_end)
  # the white halo under the colored diamond
  expect_identical(
    read_markers(calls),
    list(
      list(pch = 18, cex = 2.3, col = "white"),
      list(pch = 18, cex = 1.7, col = colors)
    )
  )
  # three bands for each of the five models
  expect_identical(read_band_ends(calls), rep("butt", 15))
  # flat ends do not grow with the width, so each outline reaches past them,
  # everywhere by the same small length
  bars <- read_bars(calls)
  bands <- bars[bars$band, ]
  outlines <- bars[bars$col %in% darken(colors), ]
  expect_identical(outlines$x, bands$x)
  reach <- c(bands$lower - outlines$lower, outlines$upper - bands$upper)
  expect_gt(reach[1], 0)
  expect_equal(reach, rep(reach[1], 30))
})

test_that("an outline passes a flat bar end by half its extra width", {
  set.seed(1)
  # the margins and the size of the figure, so the scale read after the call is
  # the one it drew with
  drawn <- record_calls(
    {
      set_figure_par(reserve_legend = FALSE)
      tutplot_benchmark(benchmark, n_resample = 50)
      # one line width, in units of the y-axis
      graphics::yinch(1 / 96)
    },
    width = tutplot_opts$col[["width"]],
    height = tutplot_opts$col[["height"]],
    pointsize = tutplot_opts$pointsize
  )
  bars <- read_bars(drawn$calls)
  bands <- bars[bars$band, ]
  colors <- viridisLite::plasma(5, end = tutplot_opts$viridis_end)
  outlines <- bars[bars$col %in% darken(colors), ]
  # 0.6 line widths wider, so 0.3 on each side, and 0.3 past each end
  expect_equal(outlines$lwd - bands$lwd, rep(0.6, 15))
  expect_equal(bands$lower - outlines$lower, rep(0.3 * drawn$value, 15))
  expect_equal(outlines$upper - bands$upper, rep(0.3 * drawn$value, 15))
})

test_that("a flat bar end lies on the limit of its interval", {
  # the bootstrap of the figure, from the same seed
  set.seed(1)
  ci <- resample_holz(
    attr(benchmark, "scores"),
    decided,
    n_resample = 50,
    metric = "auroc"
  )
  intervals <- compute_bands(ci, decided, "auroc", c(0.50, 0.80, 0.95))
  limits <- unname(do.call(cbind, intervals$bands))

  set.seed(1)
  drawn <- record_calls(tutplot_benchmark(benchmark, n_resample = 50))
  bands <- read_bands(drawn)
  expect_identical(bands$lower, limits[1, ])
  expect_identical(bands$upper, limits[2, ])
  # and nothing reaches past it
  expect_identical(bands$bottom, limits[1, ])
  expect_identical(bands$top, limits[2, ])
})

test_that("the diamonds scale with the widest band, with or without a bar", {
  for (widest in c(9, 7.5, 5)) {
    local_mocked_bindings(widest_band = widest)
    for (bootstrap in c(TRUE, FALSE)) {
      label <- paste("widest band:", widest, "and bootstrap =", bootstrap)
      set.seed(1)
      calls <- record_calls(
        tutplot_benchmark(benchmark, bootstrap = bootstrap, n_resample = 50)
      )$calls
      # the halo, then the diamond at its full size: what suits a band of 9, in
      # proportion
      markers <- read_markers(calls)
      expect_equal(markers[[1]]$cex, 2.3 * widest / 9, label = label)
      expect_equal(markers[[2]]$cex, 1.7 * widest / 9, label = label)
      if (bootstrap) {
        # the widths of the project figures
        bars <- read_bars(calls)
        expect_equal(
          bars$lwd[bars$band],
          rep(seq(widest, 2.2, length.out = 3), 5),
          label = label
        )
      }
    }
  }
})

test_that("tutplot_benchmark(bootstrap = FALSE) outlines its diamonds", {
  calls <- record_calls(tutplot_benchmark(benchmark, bootstrap = FALSE))$calls
  colors <- viridisLite::plasma(5, end = tutplot_opts$viridis_end)
  # after the halo, each diamond in its darkened color, as large as on a bar,
  # and a smaller one in its own color. At this text size a dot shrinks by a
  # twelfth; a diamond's sides lie closer to its center than its corners
  expect_equal(
    read_markers(calls),
    list(
      list(pch = 18, cex = 2.3, col = "white"),
      list(pch = 18, cex = 1.7, col = darken(colors)),
      list(pch = 18, cex = 1.7 - sqrt(2) / 12, col = colors)
    )
  )
})

test_that("the project figures keep round dots and round bar ends", {
  res <- logocv_res()
  set.seed(1)
  # small projects reject resamples; the warning is not the point here
  boot <- suppressWarnings(bootstrap(res, n_resample = 50))
  projects <- sort(res$projects$project)
  colors <- unname(color_projects(projects)[projects])

  figures <- list(
    "tutplot_logocv()" = \() tutplot_logocv(boot),
    "plot()" = \() plot(boot)
  )
  for (name in names(figures)) {
    calls <- record_calls(figures[[name]]())$calls
    expect_identical(
      read_markers(calls),
      list(
        list(pch = 19, cex = 1.6, col = "white"),
        list(pch = 19, cex = 1.15, col = colors)
      ),
      label = paste("the markers of", name)
    )
    expect_identical(
      read_band_ends(calls),
      rep("round", 3 * length(projects)),
      label = paste("the band ends of", name)
    )
  }
})

test_that("tutplot_benchmark() draws no mean unless asked", {
  for (bootstrap in c(FALSE, TRUE)) {
    label <- paste("bootstrap =", bootstrap)
    set.seed(1)
    plain <- record_calls(
      tutplot_benchmark(benchmark, bootstrap = bootstrap, n_resample = 50)
    )
    set.seed(1)
    unmarked <- record_calls(
      tutplot_benchmark(
        benchmark,
        bootstrap = bootstrap,
        n_resample = 50,
        mark_mean = FALSE
      )
    )
    expect_identical(unmarked, plain, label = label)
    # the reference line at 0.5 is the only dashed line
    dashed <- find_dashed(plain$calls)
    expect_length(dashed, 1L)
    expect_equal(dashed[[1]][[3]], rep(0.5, 5), label = label)
  }
})

test_that("tutplot_benchmark(mark_mean = TRUE) draws the mean under the diamonds", {
  tabled <- benchmark$auroc$holz[match(decided, benchmark$auroc$model)]
  for (bootstrap in c(FALSE, TRUE)) {
    for (ylim in list(NULL, c(0, 1))) {
      label <- paste0("bootstrap = ", bootstrap, ", ylim = ", deparse1(ylim))
      set.seed(1)
      plain <- record_calls(
        tutplot_benchmark(
          benchmark,
          bootstrap = bootstrap,
          n_resample = 50,
          ylim = ylim
        )
      )
      set.seed(1)
      marked <- record_calls(
        tutplot_benchmark(
          benchmark,
          bootstrap = bootstrap,
          n_resample = 50,
          ylim = ylim,
          mark_mean = TRUE
        )
      )
      # the line changes no value the figure returns
      expect_identical(marked$value, plain$value, label = label)

      # one call more, right after the reference line and so before the
      # bands and diamonds, which lie on top of it
      dashed <- which(vapply(
        marked$calls,
        \(call) identical(call$lty, 2),
        logical(1)
      ))
      expect_length(dashed, 2L)
      expect_identical(dashed[2], dashed[1] + 1L, label = label)
      expect_identical(marked$calls[-dashed[2]], plain$calls, label = label)

      # one segment per model at the unweighted mean of the five estimates,
      # as in tutplot_logocv()
      mean_line <- marked$calls[[dashed[2]]]
      expect_identical(mean_line[[1]]$name, "C_segments", label = label)
      expect_equal(mean_line[[2]], 1:5 - 0.42)
      expect_equal(mean_line[[3]], mean(tabled))
      expect_equal(mean_line[[4]], 1:5 + 0.42)
      expect_equal(mean_line[[5]], mean(tabled))
      expect_identical(mean_line$col, "gray75")
      expect_identical(mean_line$lwd, 1.2)
    }
  }

  # the mean of the models drawn, not of all five
  drawn <- record_calls(
    tutplot_benchmark(
      benchmark,
      bootstrap = FALSE,
      models = c("adaboost", "logit"),
      mark_mean = TRUE
    )
  )
  expect_equal(find_dashed(drawn$calls)[[2]][[3]], mean(tabled[c(1, 5)]))
})

test_that("`models` picks and orders the models", {
  x <- benchmark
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
    c("Logit", "AdaBoost")
  )
  expect_identical(
    read_dot_colors(drawn$calls),
    viridisLite::plasma(2, end = tutplot_opts$viridis_end)
  )

  # the colors go by position, not by model: reversed, logit is darkest
  drawn <- record_calls(
    tutplot_benchmark(x, bootstrap = FALSE, models = rev(decided))
  )
  expect_identical(drawn$value$model, rev(decided))
  expect_identical(
    read_x_axis(drawn$calls)$labels,
    c("Logit", "CART", "RF", "XGB", "AdaBoost")
  )
  expect_identical(
    read_dot_colors(drawn$calls),
    viridisLite::plasma(5, end = tutplot_opts$viridis_end)
  )
})

test_that("tutplot_benchmark(bootstrap = FALSE) draws no bands and resamples nothing", {
  x <- benchmark
  set.seed(1)
  before <- .Random.seed
  expect_no_warning(
    drawn <- record_calls(tutplot_benchmark(x, bootstrap = FALSE))
  )
  expect_identical(.Random.seed, before)
  expect_true(all(is.na(drawn$value$lower) & is.na(drawn$value$upper)))
  # the chance line is the only segment beside the x-axis
  expect_length(find_dashed(drawn$calls), 1L)
  expect_null(read_bars(drawn$calls))
})

test_that("tutplot_benchmark() bootstraps each model within each class", {
  x <- benchmark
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
  x <- benchmark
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
  res <- logocv_res()

  projects <- read_scale(
    tutplot_logocv(res, bootstrap = FALSE, ylim = c(0, 1))
  )
  set.seed(1)
  models <- read_scale(
    tutplot_benchmark(benchmark, n_resample = 50)
  )
  expect_identical(models, projects)
})

test_that("tutplot_benchmark() has ticks only where the metric can go", {
  # limits past both ends of each metric
  read_ticks <- function(metric, ylim) {
    read_scale(
      tutplot_benchmark(
        benchmark,
        metric = metric,
        bootstrap = FALSE,
        ylim = ylim
      )
    )$ticks
  }
  expect_equal(range(read_ticks("auroc", c(-0.5, 1.5))), c(0, 1))
  expect_equal(range(read_ticks("mcc", c(-1.5, 1.5))), c(-1, 1))
  # a count has no upper bound
  expect_equal(read_ticks("tp", c(-10, 40)), c(0, 10, 20, 30, 40))
})

test_that("tutplot_benchmark() checks its arguments before it resamples", {
  x <- benchmark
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
  for (mark_mean in list(1, 0, NA, "yes", c(TRUE, FALSE), NULL)) {
    expect_error(
      tutplot_benchmark(x, mark_mean = mark_mean),
      "`mark_mean` must be `TRUE` or `FALSE`.",
      fixed = TRUE,
      label = deparse1(mark_mean)
    )
  }

  # the scores must give back the table
  changed <- x
  changed$auroc$holz[changed$auroc$model == "cart"] <- 0.1
  expect_error(
    tutplot_benchmark(changed),
    "do not give back the `holz` column of `x\\$auroc` for: cart"
  )
  expect_false(resampled)
})

test_that("tutplot_benchmark() checks its arguments before it opens a device", {
  x <- benchmark
  no_scores <- x
  attr(no_scores, "scores") <- NULL
  # no device of our own: it would hide one the call opens
  grDevices::graphics.off()
  wd <- local_empty_dir()
  on.exit(grDevices::graphics.off(), add = TRUE, after = FALSE)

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
    "a mean flag that is not TRUE or FALSE" = list(mark_mean = NA),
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
  x <- benchmark
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  keys <- c("mar", "mgp", "tcl", "cex.axis", "bty", "las")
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
  x <- benchmark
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
  names_drawn <- c("AdaBoost", "XGB", "RF", "CART", "Logit")
  # one axis() call draws them all; it would leave out a name that comes
  # within the width of an "m" of its neighbor
  expect_identical(
    sort(intersect(words$word, names_drawn)),
    sort(names_drawn)
  )
  drawn <- words[words$word %in% names_drawn, ]
  # left to right in the default order
  centers <- (drawn$left + drawn$right) / 2
  expect_false(
    is.unsorted(centers[match(names_drawn, drawn$word)], strictly = TRUE)
  )
  # inside the page
  expect_true(all(drawn$left > 0 & drawn$right < read_number("width", page)))
  expect_true(all(drawn$top > 0 & drawn$bottom < read_number("height", page)))
  # pdf() prints 0.9 of 9 pt at 8 pt, the size of the "26" of the n row; a
  # word's box is as tall as its size, in one font
  numbers <- words[words$word == "26", ]
  expect_length(unique(numbers$bottom - numbers$top), 1L)
  expect_equal(
    drawn$bottom - drawn$top,
    rep(numbers$bottom[1] - numbers$top[1], nrow(drawn)),
    tolerance = 1e-3
  )
  # no two names overlap: two boxes that share a height leave a gap
  gaps <- numeric(0)
  for (i in seq_len(nrow(drawn) - 1L)) {
    for (j in seq(i + 1L, nrow(drawn))) {
      level <- drawn$top[i] < drawn$bottom[j] && drawn$top[j] < drawn$bottom[i]
      apart <- drawn$right[i] < drawn$left[j] || drawn$right[j] < drawn$left[i]
      expect_true(
        !level || apart,
        label = paste(drawn$word[i], "and", drawn$word[j], "apart")
      )
      if (level) {
        gaps <- c(
          gaps,
          max(drawn$left[j] - drawn$right[i], drawn$left[i] - drawn$right[j])
        )
      }
    }
  }
  # the closest two, AdaBoost and XGB, stand 11.8 pt apart; "XGBoost" in
  # place of "XGB" stood 4.2 pt from AdaBoost
  expect_gt(min(gaps), 7)
})

test_that("the shipped benchmark data hold each model's HOLZ scores", {
  scores <- attr(benchmark, "scores")
  # data-raw/benchmark.R stores them; without them the figure cannot draw
  expect_s3_class(scores, "data.frame")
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
  facts <- record_calls(tutplot_benchmark(benchmark, bootstrap = FALSE))$value
  expect_equal(
    facts$estimate,
    benchmark$auroc$holz[match(decided, benchmark$auroc$model)]
  )
})

test_that("tutplot_benchmark() draws a plain list as the classed benchmark", {
  x <- benchmark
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
