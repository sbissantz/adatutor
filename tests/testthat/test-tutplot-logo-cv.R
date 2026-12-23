# The figure of draw_logo_cv(), with one marker and one bar per project, as
# tutplot_logocv() and plot() of a logo_cv() result draw it. The file has both
# names, so `filter = "tutplot"` and `filter = "logo-cv"` run it.

test_that("tutplot_logocv(bootstrap = FALSE) draws estimates without resampling", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  res <- logocv_res()

  set.seed(1)
  before <- .Random.seed
  facts <- tutplot_logocv(res, bootstrap = FALSE)
  expect_identical(.Random.seed, before)

  expect_equal(
    facts$estimate,
    unname(res$estimates[1, facts$project, "auroc"])
  )
  expect_true(all(is.na(facts$lower) & is.na(facts$upper)))
})

test_that("tutplot_logocv(bootstrap = TRUE) brackets every estimate", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  set.seed(1)
  facts <- suppressWarnings(tutplot_logocv(logocv_res(), n_resample = 100))
  expect_true(all(
    facts$lower <= facts$estimate & facts$estimate <= facts$upper
  ))
  # the share the caption states; no flag, since nothing is starred any more
  expect_type(facts$rejected, "double")
  expect_false("flagged" %in% names(facts))
})

test_that("tutplot_logocv() reuses attached intervals instead of resampling", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  set.seed(1)
  boot <- suppressWarnings(bootstrap(logocv_res(), n_resample = 100))

  before <- .Random.seed
  facts <- tutplot_logocv(boot)
  expect_identical(.Random.seed, before)

  ssrp <- attr(boot$ci$ssrp, "draws")[, "auroc"]
  expect_equal(
    facts$upper[facts$project == "ssrp"],
    unname(stats::quantile(ssrp, 0.975, na.rm = TRUE))
  )
})

test_that("tutplot_logocv() restores par() and writes a file", {
  res <- logocv_res()
  grDevices::pdf(NULL)
  keys <- c("mar", "mgp", "tcl", "cex.axis", "bty", "las")
  before <- graphics::par(keys)
  tutplot_logocv(res, bootstrap = FALSE)
  expect_identical(graphics::par(keys), before)
  plot(res)
  expect_identical(graphics::par(keys), before)
  grDevices::dev.off()

  f <- tempfile(fileext = ".pdf")
  tutplot_logocv(res, bootstrap = FALSE, file = f)
  expect_gt(file.size(f), 0)
  expect_error(tutplot_logocv(list()), "result of logo_cv")
})

test_that("tutplot_logocv() checks its arguments before it opens a device", {
  set.seed(1)
  # intervals, so the bands are used
  boot <- suppressWarnings(bootstrap(logocv_res(), n_resample = 20))
  # no device of our own: it would hide one the call opens. One open here
  # leaked from an earlier test
  expect_null(grDevices::dev.list(), label = "the devices open at the start")
  grDevices::graphics.off()
  wd <- local_empty_dir()
  # close a device the call opened, so a failure leaves none behind
  on.exit(grDevices::graphics.off(), add = TRUE, after = FALSE)

  # each of these once stopped only after pdf() or par() had opened a device
  bad <- list(
    "an unknown metric" = list(metric = "not_a_metric"),
    "a missing metric" = list(metric = NA),
    "two metrics" = list(metric = c("auroc", "acc")),
    "bands in a list" = list(bands = list(0.5)),
    "a band above 1" = list(bands = 1.5),
    "no bands" = list(bands = numeric(0)),
    # do.call() puts the name into the call, so the lookup fails when the
    # label is first used, as a typo in a script would
    "a label that does not exist" = list(ylab = quote(label_not_defined)),
    "limits the wrong way round" = list(ylim = c(1, 0)),
    # the chance line at 0.5 lies below them
    "limits that leave out a value" = list(ylim = c(0.6, 1)),
    "a bootstrap flag that is not TRUE or FALSE" = list(bootstrap = NA),
    "a mean flag that is not TRUE or FALSE" = list(mark_mean = NA),
    "a last project that is not in the result" = list(last = "holz")
  )
  for (case in names(bad)) {
    for (file in list(NULL, "figure.pdf")) {
      label <- paste(case, if (is.null(file)) "and no file" else "and a file")
      # two metrics warn on their way to the error
      expect_error(
        suppressWarnings(do.call(
          tutplot_logocv,
          c(list(boot), bad[[case]], list(file = file))
        )),
        label = paste("tutplot_logocv() with", label)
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
  expect_error(
    tutplot_logocv(boot, metric = "not_a_metric", file = "figure.pdf"),
    "no estimates"
  )
})

test_that("tutplot_logocv() checks `bands` and `bootstrap` before it resamples", {
  res <- logocv_res()
  resampled <- FALSE
  local_mocked_bindings(
    bootstrap.logo_cv = function(x, ...) {
      resampled <<- TRUE
      x
    }
  )

  # `bands` even when no band is drawn, so a bad value never passes unseen
  for (bands in list(1.5, 0, c(0.5, NA), "0.95", numeric(0), NULL)) {
    for (bootstrap in c(TRUE, FALSE)) {
      expect_error(
        tutplot_logocv(res, bands = bands, bootstrap = bootstrap),
        "`bands` must be levels between 0 and 1, such as 0.95.",
        fixed = TRUE,
        label = paste(deparse1(bands), "and bootstrap =", bootstrap)
      )
    }
  }
  for (bootstrap in list(1, 0, NA, "yes", c(TRUE, FALSE), NULL)) {
    expect_error(
      tutplot_logocv(res, bootstrap = bootstrap),
      "`bootstrap` must be `TRUE` or `FALSE`.",
      fixed = TRUE,
      label = deparse1(bootstrap)
    )
  }
  expect_false(resampled)
})

test_that("tutplot_logocv() rejects an unknown metric before it resamples", {
  res <- logocv_res()
  expect_null(res$ci)
  # a stand-in that records the call and passes the result on unchanged, so
  # the call still reaches the metric check when it resamples first
  resampled <- FALSE
  local_mocked_bindings(
    bootstrap.logo_cv = function(x, ...) {
      resampled <<- TRUE
      x
    }
  )

  expect_error(
    tutplot_logocv(res, metric = "aurco"),
    "no estimates for metric `aurco`"
  )
  expect_false(resampled)
})

test_that("tutplot_logocv() checks `ylim` before it resamples", {
  res <- logocv_res()
  resampled <- FALSE
  local_mocked_bindings(
    bootstrap.logo_cv = function(x, ...) {
      resampled <<- TRUE
      x
    }
  )

  for (ylim in list(c(1, 0), 1, c(0, NA), c("0", "1"))) {
    expect_error(
      tutplot_logocv(res, ylim = ylim),
      "`ylim` must be two finite numbers in increasing order",
      label = deparse1(ylim)
    )
  }
  expect_false(resampled)
  # the chance line at 0.5 lies below the limits
  expect_error(
    tutplot_logocv(res, bootstrap = FALSE, ylim = c(0.6, 1)),
    "`ylim` must include every value the figure draws"
  )
})

test_that("tutplot_logocv(ylim) puts estimates and bands on one scale", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(logocv_res(), n_resample = 50))

  dots <- read_scale(tutplot_logocv(boot, bootstrap = FALSE, ylim = c(0, 1)))
  bands <- read_scale(tutplot_logocv(boot, ylim = c(0, 1)))
  expect_identical(dots, bands)
  expect_equal(dots$limits, c(-0.04, 1.2))
  expect_equal(dots$label_height, 1.12)
  # no tick in the row of n labels
  expect_equal(dots$ticks, seq(0, 1, 0.2))

  # without `ylim`, each figure fits its own values
  expect_false(identical(
    read_scale(tutplot_logocv(boot, bootstrap = FALSE)),
    read_scale(tutplot_logocv(boot))
  ))
})

test_that("fit_scale() leaves room for the row of sizes above the values", {
  # 14 percent of the range below, twice that above, the sizes in between
  fitted <- fit_scale(c(0.5, NA, 1), ylim = NULL)
  expect_equal(fitted$ylim, c(0.43, 1.14))
  expect_equal(fitted$tick_range, fitted$ylim)
  expect_equal(fitted$label_height, 1.105)
  # equal values still get a panel with a height
  expect_equal(fit_scale(c(0.5, 0.5), ylim = NULL)$ylim, c(0.493, 0.514))
  expect_error(fit_scale(c(0, Inf), ylim = NULL), "need finite 'ylim' values")

  asked <- fit_scale(c(0.5, NA, 1), ylim = c(0, 1))
  expect_equal(asked$ylim, c(-0.04, 1.2))
  expect_equal(asked$tick_range, c(0, 1))
  expect_equal(asked$label_height, 1.12)
  expect_error(
    fit_scale(c(0.5, NA, 1), ylim = c(0.6, 1)),
    "`ylim` must include every value the figure draws, from 0.5 to 1.",
    fixed = TRUE
  )
})

test_that("the y-axis has ticks only where the metric can go", {
  res <- logocv_res()
  set_metric <- function(metric, values) {
    res$estimates[1, , metric] <- values
    res
  }
  projects <- list(
    plot = \(res, metric) plot(res, metric = metric),
    tutplot_logocv = \(res, metric) {
      tutplot_logocv(res, metric = metric, bootstrap = FALSE)
    }
  )

  for (name in names(projects)) {
    read_ticks <- function(metric, values) {
      read_scale(projects[[name]](set_metric(metric, values), metric))$ticks
    }
    # a correlation goes below 0, but not below -1 or above 1
    mcc <- read_ticks("mcc", c(-1, -0.5, 0, 0.5, 0.8, 1))
    expect_equal(range(mcc), c(-1, 1), label = name)
    # a count goes above 1, but not below 0
    for (metric in c("tp", "tn", "fp", "fn")) {
      counts <- read_ticks(metric, c(0, 4, 10, 15, 20, 38))
      expect_equal(counts, c(0, 10, 20, 30, 40), label = paste(name, metric))
    }
    # a rate stays within 0 and 1
    rate <- read_ticks("sens", c(0, 0.2, 0.4, 0.6, 0.8, 1))
    expect_equal(range(rate), c(0, 1), label = name)
  }
})

test_that("tutplot_logocv() draws no mean unless asked", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(logocv_res(), n_resample = 50))
  n_projects <- nrow(boot$projects)

  for (bootstrap in c(FALSE, TRUE)) {
    plain <- record_calls(tutplot_logocv(boot, bootstrap = bootstrap))$calls
    unmarked <- record_calls(
      tutplot_logocv(boot, bootstrap = bootstrap, mark_mean = FALSE)
    )$calls
    expect_identical(unmarked, plain, label = paste("bootstrap =", bootstrap))
    # the reference line at 0.5 is the only dashed line
    dashed <- find_dashed(plain)
    expect_length(dashed, 1L)
    expect_equal(dashed[[1]][[3]], rep(0.5, n_projects))
  }
  # plot() draws through the same code, and no mean either
  expect_length(find_dashed(record_calls(plot(boot))$calls), 1L)
})

test_that("tutplot_logocv(mark_mean = TRUE) draws the mean under the dots", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(logocv_res(), n_resample = 50))
  n_projects <- nrow(boot$projects)

  for (bootstrap in c(FALSE, TRUE)) {
    for (ylim in list(NULL, c(0, 1))) {
      label <- paste0("bootstrap = ", bootstrap, ", ylim = ", deparse1(ylim))
      plain <- record_calls(
        tutplot_logocv(boot, bootstrap = bootstrap, ylim = ylim)
      )
      marked <- record_calls(
        tutplot_logocv(
          boot,
          bootstrap = bootstrap,
          ylim = ylim,
          mark_mean = TRUE
        )
      )
      expect_identical(marked$value, plain$value, label = label)

      # one call more, right after the reference line and so before the
      # bands and dots, which lie on top of it
      dashed <- which(vapply(
        marked$calls,
        \(call) identical(call$lty, 2),
        logical(1)
      ))
      expect_length(dashed, 2L)
      expect_identical(dashed[2], dashed[1] + 1L, label = label)
      expect_identical(marked$calls[-dashed[2]], plain$calls, label = label)

      # one segment per project, like the reference line, thinner and lighter
      mean_line <- marked$calls[[dashed[2]]]
      mean_estimate <- mean(plain$value$estimate)
      expect_identical(mean_line[[1]]$name, "C_segments", label = label)
      expect_equal(mean_line[[2]], seq_len(n_projects) - 0.42)
      expect_equal(mean_line[[3]], mean_estimate)
      expect_equal(mean_line[[4]], seq_len(n_projects) + 0.42)
      expect_equal(mean_line[[5]], mean_estimate)
      expect_identical(mean_line$col, "gray75")
      expect_identical(mean_line$lty, 2)
      expect_identical(mean_line$lwd, 1.2)

      # on the panel, with `ylim` or without
      limits <- find_calls(marked$calls, "C_plot_window")[[1]][[3]]
      expect_true(
        limits[1] < mean_estimate && mean_estimate < limits[2],
        label = label
      )
    }
  }
})

test_that("the mean leaves out missing estimates and needs one", {
  res <- logocv_res()
  # a project scored on one class has no AUROC
  res$estimates[1, "ml1", "auroc"] <- NA
  drawn <- record_calls(
    tutplot_logocv(res, bootstrap = FALSE, mark_mean = TRUE)
  )
  dashed <- find_dashed(drawn$calls)
  expect_length(dashed, 2L)
  expect_equal(dashed[[2]][[3]], mean(drawn$value$estimate, na.rm = TRUE))

  # no estimate, no mean: the reference line alone
  res$estimates[1, , "auroc"] <- NA
  drawn <- record_calls(
    tutplot_logocv(res, bootstrap = FALSE, mark_mean = TRUE)
  )
  expect_length(find_dashed(drawn$calls), 1L)
})

test_that("the mean is drawn for a metric without a reference line", {
  drawn <- record_calls(
    tutplot_logocv(
      logocv_res(),
      bootstrap = FALSE,
      metric = "sens",
      mark_mean = TRUE
    )
  )
  dashed <- find_dashed(drawn$calls)
  expect_length(dashed, 1L)
  expect_equal(dashed[[1]][[3]], mean(drawn$value$estimate, na.rm = TRUE))
})

test_that("tutplot_logocv() checks `mark_mean` before it resamples", {
  res <- logocv_res()
  resampled <- FALSE
  local_mocked_bindings(
    bootstrap.logo_cv = function(x, ...) {
      resampled <<- TRUE
      x
    }
  )

  for (mark_mean in list(1, 0, NA, "yes", c(TRUE, FALSE), NULL)) {
    expect_error(
      tutplot_logocv(res, mark_mean = mark_mean),
      "`mark_mean` must be `TRUE` or `FALSE`.",
      fixed = TRUE,
      label = deparse1(mark_mean)
    )
  }
  expect_false(resampled)
})

test_that("each bar gets a thin outline in its darkened color", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(nested, n_resample = 50))
  # ML1's bars have no length: every resample is sorted without error. ML2
  # gets no intervals at all
  boot$ci$ml2 <- NULL
  projects <- boot$projects$project
  colors <- color_projects(projects)

  for (draw in list(tutplot_logocv, plot)) {
    bars <- read_bars(record_calls(draw(boot))$calls)
    # neither has an outline
    expect_identical(bars$band[bars$x == match("ml1", projects)], rep(TRUE, 3))
    expect_false(match("ml2", projects) %in% bars$x)

    for (project in setdiff(projects, c("ml1", "ml2"))) {
      bar <- bars[bars$x == match(project, projects), ]
      # all three bands a little wider and darker, all three in white, and
      # then the bands: no line between them, and none around the dot
      expect_identical(bar$band, rep(c(FALSE, FALSE, TRUE), each = 3))
      expect_identical(
        bar$col[!bar$band],
        rep(c(darken(colors[[project]]), "white"), each = 3)
      )
      band <- bar[bar$band, ]
      expect_equal(bar$lwd, c(band$lwd + 0.6, band$lwd, band$lwd))
      # round ends grow with the width, so all three start and stop together
      expect_identical(bar$lend, rep("round", 9))
      expect_identical(bar$lower, rep(band$lower, 3))
      expect_identical(bar$upper, rep(band$upper, 3))
    }
  }
  # 72 percent of each color channel; an opacity is dropped
  expect_identical(darken(c("#FDE725FF", "#440154")), c("#B6A61A", "#30003C"))
})

test_that("a marker without a bar gets an outline at its own size", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(nested, n_resample = 50))
  # ML1's bars have no length, and ML2 gets no intervals at all
  boot$ci$ml2 <- NULL
  projects <- boot$projects$project
  colors <- unname(color_projects(projects))
  bare <- projects %in% c("ml1", "ml2")

  for (draw in list(tutplot_logocv, plot)) {
    marks <- read_marks(record_calls(draw(boot))$calls)
    # after the halos, the markers on bars as they are; the other two in their
    # darkened color, just as large, and a twelfth smaller in their own
    expect_identical(
      marks$col,
      c(rep("white", 7), colors[!bare], darken(colors[bare]), colors[bare])
    )
    expect_equal(marks$cex, rep(c(1.6, 1.15, 1.15 - 1 / 12), c(7, 7, 2)))
    expect_identical(marks$x[13:16], rep(which(bare), 2) + 0)
  }
  # without intervals, every marker
  for (draw in list(\(x) tutplot_logocv(x, bootstrap = FALSE), plot)) {
    marks <- read_marks(record_calls(draw(nested))$calls)
    expect_identical(marks$col, c(rep("white", 7), darken(colors), colors))
  }
})

test_that("the tip of a round bar end lies on the limit of its interval", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(nested, n_resample = 100))
  levels <- c(0.50, 0.80, 0.95)
  figures <- list(
    "tutplot_logocv()" = \() tutplot_logocv(boot),
    "tutplot_logocv(ylim)" = \() tutplot_logocv(boot, ylim = c(0, 1)),
    "plot()" = \() plot(boot)
  )

  for (name in names(figures)) {
    # the size of the paper, where the bands are shortest for their width
    drawn <- record_calls(
      figures[[name]](),
      width = tutplot_opts$col[["width"]],
      height = tutplot_opts$col[["height"]],
      pointsize = tutplot_opts$pointsize
    )
    bands <- read_bands(drawn)
    expect_identical(unique(bands$lend), "round")
    # ML1's bars have no length, so there is only its dot to see
    for (project in setdiff(boot$projects$project, "ml1")) {
      band <- bands[bands$x == match(project, boot$projects$project), ]
      draws <- attr(boot$ci[[project]], "draws")[, "auroc"]
      label <- paste("the limits of", project, "in", name)
      expect_equal(
        band$bottom,
        unname(stats::quantile(draws, (1 - levels) / 2)),
        label = label
      )
      expect_equal(
        band$top,
        unname(stats::quantile(draws, (1 + levels) / 2)),
        label = label
      )
      # the lines themselves stop inside the interval
      expect_true(all(band$bottom < band$lower & band$upper < band$top))
    }
  }
})

test_that("a round band shorter than its width is a dot at its middle", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(nested, n_resample = 100))
  # evenly spread draws: at the size of the paper, the 50 percent band is
  # shorter than it is wide, and the other two are longer
  draws <- seq(0.66, 0.72, length.out = nrow(attr(boot$ci$rpp, "draws")))
  attr(boot$ci$rpp, "draws")[, "auroc"] <- draws
  figure <- prepare_logo_cv(
    boot,
    metric = "auroc",
    levels = c(0.50, 0.80, 0.95),
    baseline = "auto",
    ylab = "AUROC",
    add_keys = FALSE,
    ylim = c(0, 1)
  )
  rpp <- match("rpp", figure$estimates$project)
  limits <- unname(figure$bands[[rpp]])
  expect_equal(limits[, 1], c(0.675, 0.705))

  record_bar <- function(line_end) {
    drawn <- record_calls(
      {
        set_figure_par(reserve_legend = FALSE)
        draw_logo_cv(figure, line_end = line_end)
      },
      width = tutplot_opts$col[["width"]],
      height = tutplot_opts$col[["height"]],
      pointsize = tutplot_opts$pointsize
    )
    bars <- read_bars(drawn$calls)
    bands <- read_bands(drawn)
    list(
      lines = bars[bars$x == rpp, ],
      bands = bands[bands$x == rpp, ],
      lengths = bands$lwd[bands$x == rpp] * measure_lwd(drawn)
    )
  }

  round <- record_bar("round")
  expect_identical(
    limits[2, ] - limits[1, ] < round$lengths,
    c(TRUE, FALSE, FALSE)
  )
  # a line of no length, which round ends turn into a dot as wide as the band
  expect_equal(round$bands$lower, c(0.69, round$bands$lower[2:3]))
  expect_identical(round$bands$upper[1], round$bands$lower[1])
  expect_equal(round$bands$top[1] - round$bands$bottom[1], round$lengths[1])
  # the other two bands reach their limits as before
  expect_equal(round$bands$bottom[2:3], limits[1, 2:3])
  expect_equal(round$bands$top[2:3], limits[2, 2:3])
  # and the outline follows the bands
  expect_identical(round$lines$lower, rep(round$bands$lower, 3))
  expect_identical(round$lines$upper, rep(round$bands$upper, 3))

  # flat ends draw a band of any length as it is
  flat <- record_bar("butt")
  expect_identical(flat$bands$lower, limits[1, ])
  expect_identical(flat$bands$upper, limits[2, ])
})

test_that("the dots scale with the widest band, with or without a bar", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(nested, n_resample = 50))
  # ML1's bars have no length, and ML2 gets no intervals at all
  boot$ci$ml2 <- NULL

  for (widest in c(9, 7.5, 5)) {
    local_mocked_bindings(widest_band = widest)
    # what suits a band of 9, in proportion
    size <- 1.15 * widest / 9
    halo <- 1.6 * widest / 9
    figures <- list(
      "tutplot_logocv()" = \() tutplot_logocv(boot),
      "tutplot_logocv(bootstrap = FALSE)" = \() {
        tutplot_logocv(boot, bootstrap = FALSE)
      },
      "plot()" = \() plot(boot)
    )
    for (name in names(figures)) {
      label <- paste(name, "with a widest band of", widest)
      calls <- record_calls(figures[[name]]())$calls
      marks <- read_marks(calls)
      white <- marks$col == "white"
      expect_equal(marks$cex[white], rep(halo, 7), label = label)
      # the first mark on a halo has the size of the dot; a smaller one inside
      # it leaves the outline of a dot without a bar
      dots <- marks[!white, ]
      dots <- dots[!duplicated(dots$x), ]
      expect_equal(dots$cex, rep(size, 7), label = label)

      bars <- read_bars(calls)
      if (name == "tutplot_logocv(bootstrap = FALSE)") {
        expect_null(bars)
      } else {
        # six projects with bands, evenly spaced in width
        expect_equal(
          bars$lwd[bars$band],
          rep(seq(widest, 2.2, length.out = 3), 6),
          label = label
        )
      }
    }
  }
})

test_that("tutplot_logocv(last) moves one project to the far right", {
  set.seed(1)
  boot <- suppressWarnings(bootstrap(nested, n_resample = 50))
  plain <- record_calls(tutplot_logocv(boot))
  moved <- record_calls(tutplot_logocv(boot, last = "holz"))

  # the others stay in alphabetical order, and each keeps its own values
  projects <- c("eerp", "ml1", "ml2", "ml3", "rpp", "ssrp", "holz")
  expect_identical(plain$value$project, sort(projects))
  expect_identical(moved$value$project, projects)
  rows <- match(projects, plain$value$project)
  expect_identical(moved$value, `rownames<-`(plain$value[rows, ], NULL))

  # the drawing follows: the names, the sizes, the dots and the widest bands
  x_axis <- Filter(
    \(call) identical(call[[2]], 1) && !is.null(call[[3]]),
    find_calls(moved$calls, "C_axis")
  )
  expect_identical(x_axis[[1]][[4]], toupper(projects))
  n_labels <- vapply(
    find_calls(moved$calls, "C_text")[[1]][[3]],
    deparse1,
    character(1)
  )
  expect_identical(as.integer(gsub("[^0-9]", "", n_labels)), moved$value$n)
  dots <- read_dots(moved$calls)
  expect_identical(dots$y, moved$value$estimate)
  # three bands per project, the longest last
  bands <- read_bands(moved)[c(FALSE, FALSE, TRUE), ]
  long <- moved$value$project != "ml1"
  expect_equal(bands$bottom[long], moved$value$lower[long])
  expect_equal(bands$top[long], moved$value$upper[long])
  # ML1's have no length, so their lines stay at the limits
  expect_identical(bands$lower[!long], moved$value$lower[!long])
  expect_identical(bands$upper[!long], moved$value$upper[!long])

  # each band has the color of its dot
  expect_identical(substr(bands$col, 1, 7), substr(dots$col, 1, 7))
})

test_that("tutplot_logocv(last) leaves the other projects their colors", {
  # the colors of the dots, by project
  read_colors <- function(...) {
    drawn <- record_calls(tutplot_logocv(..., bootstrap = FALSE))
    # the last points() call, after the white halo
    dots <- find_calls(drawn$calls, "C_plotXY")
    stats::setNames(dots[[length(dots)]][[6]], drawn$value$project)
  }

  # six projects as in the figures without HOLZ, and HOLZ in the yellow at the
  # end of the scale, past `viridis_end`
  six <- read_colors(logocv_res())
  expect_identical(
    read_colors(nested, last = "holz"),
    c(six, holz = "#FDE725FF")
  )

  # the same for the first project, and for the one that is last anyway
  projects <- nested$projects$project
  for (last in c("eerp", "ssrp")) {
    others <- color_projects(setdiff(projects, last))
    expect_identical(
      read_colors(nested, last = last),
      c(others, stats::setNames("#FDE725FF", last)),
      label = last
    )
  }

  # without `last`, all seven by name
  expect_identical(read_colors(nested), color_projects(projects))
})

test_that("tutplot_logocv() checks `last` before it resamples", {
  res <- logocv_res()
  resampled <- FALSE
  local_mocked_bindings(
    bootstrap.logo_cv = function(x, ...) {
      resampled <<- TRUE
      x
    }
  )

  # HOLZ is not in this result, and names match by case, as in the data
  for (last in list("holz", "SSRP", NA, c("eerp", "rpp"), character(0))) {
    expect_error(
      tutplot_logocv(res, last = last),
      "or one project of `res`: eerp, ml1, ml2, ml3, rpp, ssrp.",
      fixed = TRUE,
      label = deparse1(last)
    )
  }
  expect_false(resampled)
})

test_that("tutplot_logocv() and plot() draw on the caller's device", {
  res <- logocv_res()
  grDevices::pdf(NULL)
  mine <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(mine), add = TRUE)
  devices <- grDevices::dev.list()
  grDevices::dev.control("enable")

  tutplot_logocv(res, bootstrap = FALSE)
  expect_identical(grDevices::dev.cur(), mine)
  expect_gt(length(grDevices::recordPlot()[[1]]), 0L)
  plot(res)
  expect_identical(grDevices::dev.cur(), mine)
  expect_identical(grDevices::dev.list(), devices)
})

test_that("tutplot_logocv() draws no keys, capitals and an italic n", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  res <- logocv_res()
  set.seed(1)
  boot <- suppressWarnings(bootstrap(res, n_resample = 50))
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)

  facts <- tutplot_logocv(boot, file = f)
  drawn <- read_pdf_text(f)

  # the caption carries both keys
  expect_no_match(drawn, "Dashed line", fixed = TRUE, useBytes = TRUE)
  expect_no_match(drawn, "Bootstrap intervals", fixed = TRUE, useBytes = TRUE)
  # project names in capitals, the metric by its readable name
  for (project in toupper(res$projects$project)) {
    expect_match(drawn, project, fixed = TRUE, useBytes = TRUE)
  }
  expect_no_match(drawn, "eerp", fixed = TRUE, useBytes = TRUE)
  expect_match(drawn, "AUROC", fixed = TRUE, useBytes = TRUE)
  # the facts keep the names in the data
  expect_setequal(facts$project, res$projects$project)

  # the n above each project is the figure's only italic text, with the plain
  # " = " and its spaces
  expect_match(
    drawn,
    paste("n =", res$projects$n[1]),
    fixed = TRUE,
    useBytes = TRUE
  )
  skip_if_not(nzchar(Sys.which("pdffonts")), "pdffonts not available")
  expect_true(any(grepl("Oblique", read_pdf_fonts(f), useBytes = TRUE)))
  expect_false(any(grepl("Symbol", read_pdf_fonts(f), useBytes = TRUE)))
  plain <- tempfile(fileext = ".pdf")
  on.exit(unlink(plain), add = TRUE)
  grDevices::pdf(plain)
  plot(boot)
  grDevices::dev.off()
  expect_false(any(grepl("Oblique", read_pdf_fonts(plain), useBytes = TRUE)))
})

test_that("tutplot_logocv() labels all seven projects at column width", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)

  # at the default size, HOLZ stands less than the width of an "m" from EERP,
  # or from SSRP when drawn last, where axis() would by default leave it out
  for (last in list(NULL, "holz")) {
    tutplot_logocv(nested, bootstrap = FALSE, last = last, file = f)
    drawn <- read_pdf_text(f)
    for (project in toupper(nested$projects$project)) {
      expect_match(drawn, project, fixed = TRUE, useBytes = TRUE)
    }
  }
})

test_that("Figure 1 and the estimates figure give a project one color", {
  # the script's six projects
  data(altmext)
  six <- altmext[altmext$pid != "holz", ]
  fit <- rpart::rpart(
    replicate ~ power.o + effect_size.o + n.o + p_value.o,
    data = six,
    method = "class",
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = 5, eta = 1, verbose = FALSE)
  res <- logo_cv(fit, data = six, group = "pid", verbose = FALSE)
  paper <- c("ml1", "rpp", "ml3", "eerp", "ssrp", "ml2")

  drawn <- record_calls(tutplot_logocv(res, bootstrap = FALSE))
  estimate_colors <- read_dots(drawn$calls)$col
  names(estimate_colors) <- drawn$value$project
  # plot() draws through the same code, so it agrees
  expect_identical(
    read_dots(record_calls(plot(res))$calls)$col,
    unname(estimate_colors)
  )

  read_scheme <- function(group, levels) {
    drawn <- record_calls(tutplot_logoscheme(group, levels = levels))
    fills <- vapply(
      find_calls(drawn$calls, "C_polygon"),
      \(call) call[[4]],
      character(1)
    )
    # past the first column's boxes, full strength: each column's test box,
    # then its performance box
    fills <- fills[-seq_along(levels)]
    full <- fills[endsWith(fills, "FF")]
    expect_identical(full[c(TRUE, FALSE)], full[c(FALSE, TRUE)])
    stats::setNames(full[c(TRUE, FALSE)], tolower(levels))
  }
  # the paper's row order, so colors dealt out by row would fail
  expect_identical(read_scheme(altmext$pid, paper), estimate_colors[paper])
  # capitals in the scheme change nothing
  expect_identical(
    read_scheme(toupper(altmext$pid), toupper(paper)),
    estimate_colors[paper]
  )
})

test_that("label_metric() names every metric assess() returns", {
  # each gets a readable name, not its code
  for (metric in list_metrics()) {
    expect_false(identical(label_metric(metric), metric), info = metric)
  }
  # and so does any budget assess() is given
  at_k <- names(assess(c(1, 0, 1, 0), c(2, -1, 1, -2), k = c(1, 10)))
  for (metric in grep("^patk", at_k, value = TRUE)) {
    expect_false(identical(label_metric(metric), metric), info = metric)
  }
  expect_identical(label_metric("auroc"), "AUROC")
  expect_identical(label_metric("bacc"), "Balanced Accuracy")
  expect_identical(label_metric("patk_10"), "Precision at 10")
  # a name it does not know is shown as typed
  expect_identical(label_metric("my_metric"), "my_metric")
  # it is the axis label's default
  expect_identical(
    eval(formals(tutplot_logocv)$ylab, list(metric = "mcc")),
    "MCC"
  )
})
