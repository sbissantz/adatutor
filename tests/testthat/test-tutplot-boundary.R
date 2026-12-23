feat <- c("power.o", "n.o")

fit_ada <- function(T = 20) {
  data(altmext)
  rpart::rpart(
    replicate ~ .,
    data = altmext[, c("replicate", feat)],
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = T, eta = 1, verbose = FALSE, check_inputs = FALSE)
}
fit_stump <- function() {
  data(altmext)
  rpart::rpart(
    replicate ~ .,
    data = altmext[, c("replicate", feat)],
    method = "class",
    control = rpart::rpart.control(maxdepth = 1)
  )
}
quietly <- function(expr) {
  png(tempfile(fileext = ".png"))
  on.exit(dev.off(), add = TRUE)
  force(expr)
}

test_that("tutplot_boundary() returns the grid it drew, invisibly", {
  data(altmext)
  quietly({
    out <- withVisible(tutplot_boundary(fit_ada(), altmext, resolution = 30))
  })
  expect_false(out$visible)
  g <- out$value
  expect_named(
    g,
    c("x1", "x2", "z", "features", "n_misclassified", "n_points")
  )
  expect_length(g$x1, 30L)
  expect_length(g$x2, 30L)
  expect_equal(dim(g$z), c(30L, 30L))
  expect_equal(g$features, feat)
})

test_that("the score reproduces the class labels predict() would give", {
  # score_grid() must not change which side of the boundary a point is on
  data(altmext)
  fit <- fit_ada(50)
  g <- expand.grid(
    power.o = seq(0.2, 1, length.out = 40),
    n.o = seq(10, 400, length.out = 40)
  )
  labs <- predict(fit, g, verbose = FALSE, check_inputs = FALSE)
  expect_equal(sign(score_grid(fit, g)), labs)
})

test_that("it works for a single rpart tree as well as an ensemble", {
  data(altmext)
  quietly({
    a <- tutplot_boundary(fit_ada(), altmext, resolution = 25)
    s <- tutplot_boundary(fit_stump(), altmext, resolution = 25)
  })
  expect_equal(a$features, feat)
  expect_equal(s$features, feat)
  # a depth-1 stump splits on one variable, so its boundary is a straight line:
  # every column of the score matrix is identical, or every row is
  const_cols <- all(apply(s$z, 1, function(r) length(unique(r)) == 1))
  const_rows <- all(apply(s$z, 2, function(r) length(unique(r)) == 1))
  expect_true(const_cols || const_rows)
})

test_that("features are inferred only when the choice is unambiguous", {
  data(altmext)
  # two predictors -> inferred
  quietly(g <- tutplot_boundary(fit_ada(), altmext, resolution = 20))
  expect_equal(g$features, feat)

  # four predictors -> refuses to guess, and says what is available. Ten
  # rounds, so the two features drawn below carry enough of the vote to show
  # a boundary: after five, the ensemble assigns one class over the window
  wide <- rpart::rpart(
    replicate ~ .,
    data = altmext[, c(
      "replicate",
      "power.o",
      "effect_size.o",
      "n.o",
      "p_value.o"
    )],
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = 10, eta = 1, verbose = FALSE, check_inputs = FALSE)
  expect_error(
    quietly(tutplot_boundary(wide, altmext)),
    "must name two columns"
  )
  expect_error(quietly(tutplot_boundary(wide, altmext)), "effect_size.o")

  # naming them explicitly works, and the others are held fixed
  quietly(
    g2 <- tutplot_boundary(wide, altmext, features = feat, resolution = 20)
  )
  expect_equal(g2$features, feat)
})

test_that("tutplot_boundary() rejects malformed input", {
  data(altmext)
  expect_error(
    quietly(tutplot_boundary(fit_ada(), altmext, features = "power.o")),
    "exactly two"
  )
  expect_error(
    quietly(tutplot_boundary(
      fit_ada(),
      altmext,
      features = c("power.o", "nope")
    )),
    "not found"
  )
  expect_error(
    quietly(tutplot_boundary(fit_ada(), altmext, resolution = 1)),
    "at least 2"
  )
  expect_error(
    tutplot_boundary("not a model", altmext),
    "rpart object or the output"
  )
  # an empty list once failed on fit[[1]] before this message could appear
  expect_error(
    tutplot_boundary(list(), altmext),
    "rpart object or the output"
  )
  # a tree stripped of its terms has no names to read
  bare <- fit_stump()
  bare$terms <- NULL
  expect_error(
    tutplot_boundary(bare, altmext),
    "`fit` carries no model terms to read feature names from.",
    fixed = TRUE
  )
})

test_that("a rejected argument leaves no device open and no file", {
  data(altmext)
  fit <- fit_stump()
  # no device of our own: it would hide one the call leaves open. One open
  # here leaked from an earlier test
  expect_null(grDevices::dev.list(), label = "the devices open at the start")
  grDevices::graphics.off()
  f <- tempfile(fileext = ".pdf")
  on.exit(
    {
      # close a device the call opened, so a failure leaves none behind
      grDevices::graphics.off()
      unlink(f)
    },
    add = TRUE
  )
  # each of these once stopped only after pdf() had written the file
  expect_clean <- function(case) {
    expect_null(grDevices::dev.list(), label = paste("the devices after", case))
    expect_false(file.exists(f), label = paste("a file after", case))
    grDevices::graphics.off()
    unlink(f)
  }

  expect_error(
    tutplot_boundary(fit, altmext, resolution = 1, file = f),
    "`resolution` must be at least 2"
  )
  expect_clean("a resolution of 1")

  expect_error(
    tutplot_boundary("not a model", altmext, file = f),
    "`fit` must be an rpart object or the output of adaboost()",
    fixed = TRUE
  )
  expect_clean("a fit that is no model")

  expect_error(
    tutplot_boundary(fit, altmext, features = "power.o", file = f),
    "`features` must name exactly two columns"
  )
  expect_clean("one feature")

  expect_error(
    tutplot_boundary(fit, altmext, ylim = c(750, 0), file = f),
    "`ylim` must be two finite numbers in increasing order.",
    fixed = TRUE
  )
  expect_clean("limits in decreasing order")

  expect_error(
    tutplot_boundary(fit, as.list(altmext), file = f),
    "`data` is not a data frame"
  )
  expect_clean("data that is no data frame")

  three <- altmext
  three$replicate <- factor(rep_len(c("yes", "no", "maybe"), nrow(three)))
  expect_error(
    tutplot_boundary(fit, three, file = f),
    "`actual` must have exactly two levels.",
    fixed = TRUE
  )
  expect_clean("an outcome of three classes")

  words <- altmext
  words$replicate <- rep_len(c("yes", "no"), nrow(words))
  expect_error(
    tutplot_boundary(fit, words, file = f),
    "`actual` must be a two-level factor, 0/1, -1/1, or logical.",
    fixed = TRUE
  )
  expect_clean("an outcome of words")
})

test_that("a one-class window warns instead of drawing nothing", {
  # A root-only tree assigns the same class everywhere, so there is no boundary.
  # The hand-written code drew a boundary-less plot in silence: its contour ran
  # on a single-level factor and simply produced no line.
  data(altmext)
  sub <- altmext[, c("replicate", feat)]
  # the root predicts failure, the first level, so the flat score is negative;
  # reversed levels make it positive. R 4.6.2's contour() warns on a flat
  # surface only when it is positive, R-devel's on either sign
  flipped <- transform(
    sub,
    replicate = factor(replicate, levels = rev(levels(replicate)))
  )
  for (studies in list(sub, flipped)) {
    flat <- rpart::rpart(
      replicate ~ .,
      data = studies,
      method = "class",
      control = rpart::rpart.control(cp = 1)
    )
    expect_equal(nrow(flat$frame), 1L)
    for (shade in c("margin", "class")) {
      warnings <- character()
      withCallingHandlers(
        quietly(
          g <- tutplot_boundary(flat, studies, resolution = 20, shade = shade)
        ),
        warning = function(w) {
          warnings <<- c(warnings, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
      # the package's own warning and no other, such as contour()'s
      expect_length(warnings, 1L)
      expect_match(warnings, "one class over the whole plotting window")
      # the region fill is still drawn, so the plot is not simply empty
      expect_equal(length(unique(as.vector(g$z))), 1L)
    }
  }
})

test_that("class shading tints a one-class window in that class's color", {
  # image() draws a constant matrix in its first color unless told the range,
  # so a window of the positive class was tinted like the negative one
  separable <- fit_separable()
  data <- separable$data
  models <- list(
    tree = rpart::rpart(
      replicate ~ power.o + n.o,
      data = data,
      method = "class",
      maxdepth = 1,
      model = TRUE
    ),
    ensemble = separable$fit
  )
  # both models assign each window one class: success needs high power, and
  # for the ensemble a large sample too
  windows <- list(
    failure = data[data$power.o < 0.5 & data$n.o < 200, ],
    success = data[data$power.o > 0.7 & data$n.o > 250, ]
  )
  palette <- c("navy", "gold")
  opacity <- 0.5
  tints <- stats::setNames(
    grDevices::adjustcolor(palette, alpha.f = opacity),
    names(windows)
  )

  read_fill <- function(fit, window) {
    expect_warning(
      drawn <- record_calls(tutplot_boundary(
        fit,
        window,
        shade = "class",
        resolution = 10,
        palette = palette,
        opacity = opacity
      )),
      "one class over the whole plotting window"
    )
    raster <- find_calls(drawn$calls, "C_raster")
    expect_length(raster, 1L)
    unique(as.vector(raster[[1]][[2]]))
  }
  for (model in names(models)) {
    for (side in names(windows)) {
      expect_identical(
        read_fill(models[[model]], windows[[side]]),
        tints[[side]],
        label = paste("the fill of the", model, "on a window of", side)
      )
    }
  }
})

test_that("a custom palette is honored", {
  data(altmext)
  quietly(
    g <- tutplot_boundary(
      fit_ada(),
      altmext,
      resolution = 20,
      palette = c("red", "blue"),
      opacity = 0.5
    )
  )
  expect_equal(dim(g$z), c(20L, 20L))
})

test_that("shade = 'margin' varies the fill while class shading does not", {
  data(altmext)
  fit <- fit_ada(50)
  quietly({
    a <- tutplot_boundary(fit, altmext, resolution = 40, shade = "class")
    b <- tutplot_boundary(fit, altmext, resolution = 40, shade = "margin")
  })
  # both describe the same surface; only the drawing differs
  expect_equal(a$z, b$z)
  # a stump has too few distinct scores for margin shading to say anything
  quietly(
    s <- tutplot_boundary(
      fit_stump(),
      altmext,
      resolution = 40,
      shade = "margin"
    )
  )
  expect_lte(length(unique(as.vector(s$z))), 2L)
})

test_that("the title sits in the top margin under either shade", {
  # one name once held both the top margin and the color-scale reach, so under
  # the default shade a stump's title landed inside the panel, at line -1
  data(altmext)
  read_title_line <- function(shade) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    grDevices::dev.control("enable")
    tutplot_boundary(
      fit_stump(),
      altmext,
      resolution = 20,
      shade = shade,
      main = "A title"
    )
    titles <- Filter(
      function(item) {
        identical(item[[2]][[1]]$name, "C_mtext") &&
          identical(item[[2]][[2]], "A title")
      },
      grDevices::recordPlot()[[1]]
    )
    titles[[1]][[2]][[4]]
  }
  expect_equal(read_title_line("margin"), read_title_line("class"))
  expect_gt(read_title_line("margin"), 0)
})

test_that("region labels come from the outcome's own levels", {
  data(altmext)
  expect_equal(
    read_class_labels(altmext, "replicate"),
    levels(altmext$replicate)
  )
  # a 0/1 outcome has no levels to borrow
  d <- altmext
  d$replicate <- as.integer(d$replicate) - 1L
  expect_equal(read_class_labels(d, "replicate"), c("0", "1"))
  expect_null(read_class_labels(altmext, "not_a_column"))
})

test_that("the marker ring is chosen from the fill's luminance", {
  # a pale marker with a white ring has no edge at all: viridis's yellow end
  # vanished against the panel until the ring followed the fill
  v <- viridisLite::viridis(2)
  expect_equal(choose_ink(v), c("white", "grey15"))

  # and it is a rule, not a special case for yellow
  expect_equal(choose_ink("#000000"), "white")
  expect_equal(choose_ink("#FFFFFF"), "grey15")
  expect_length(choose_ink(c("#440154", "#FDE725", "#21918C")), 3L)
})

test_that("a tree's color scale is anchored, a boosted margin's is not", {
  # A probability offset cannot leave [-0.5, 0.5], so the same score must draw
  # the same color in every tree. A margin has no such bound.
  data(altmext)
  sub <- altmext[, c("power.o", "n.o", "replicate")]
  stump <- rpart::rpart(
    replicate ~ .,
    data = sub,
    method = "class",
    control = rpart::rpart.control(maxdepth = 1)
  )
  deep <- rpart::rpart(
    replicate ~ .,
    data = sub,
    method = "class",
    control = rpart::rpart.control(maxdepth = 4, minsplit = 5, cp = 1e-3)
  )

  # anchored: independent of the scores actually present
  expect_equal(find_reach(stump, c(-0.2, 0.25)), 0.5)
  expect_equal(find_reach(deep, c(-0.5, 0.5)), 0.5)
  expect_equal(find_reach(stump, c(-0.01, 0.01)), 0.5)

  # not anchored: follows the observed range
  fit <- rpart::rpart(
    replicate ~ .,
    data = sub,
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = 5, eta = 1, verbose = FALSE, check_inputs = FALSE)
  expect_equal(find_reach(fit, c(-3, 2.2)), 3)
})

test_that("margin shading survives a leaf that is entirely one class", {
  # a pure leaf puts the score exactly on the outer break, which would fall
  # outside the bins unless it is nudged inside
  data(altmext)
  sub <- altmext[, c("power.o", "n.o", "replicate")]
  deep <- rpart::rpart(
    replicate ~ .,
    data = sub,
    method = "class",
    control = rpart::rpart.control(
      maxdepth = 4,
      minsplit = 5,
      minbucket = 2,
      cp = 1e-3
    )
  )

  png(tempfile(fileext = ".png"))
  on.exit(dev.off(), add = TRUE)
  g <- tutplot_boundary(deep, data = sub, shade = "margin")
  # the pure leaf is really there, so the guard is doing work
  expect_true(any(abs(abs(g$z) - 0.5) < 1e-12))
})

test_that("the stump reads as two moderate tones, not two extremes", {
  # the point of anchoring: .29 / .79 must not be painted like .02 / .98
  data(altmext)
  sub <- altmext[, c("power.o", "n.o", "replicate")]
  stump <- rpart::rpart(
    replicate ~ .,
    data = sub,
    method = "class",
    control = rpart::rpart.control(maxdepth = 1)
  )
  png(tempfile(fileext = ".png"))
  on.exit(dev.off(), add = TRUE)
  g <- tutplot_boundary(stump, data = sub, shade = "margin")

  top <- find_reach(stump, g$z)
  # both regions sit well inside the ramp rather than on its ends
  expect_true(all(abs(range(g$z)) / top < 0.75))
  expect_length(unique(as.vector(g$z)), 2L)
})

# ---- misclassified points --------------------------------------------------

# Figure 3's stump: the script's `cstump`, on the training set it was grown on
fit_paper_stump <- function() {
  rpart::rpart(
    replicate ~ power.o + n.o,
    data = altmext_splits$train,
    method = "class",
    model = TRUE,
    parms = list(split = "gini"),
    maxdepth = 1
  )
}

test_that("tutplot_boundary() counts the stump's misclassified points", {
  train <- altmext_splits$train
  fit <- fit_paper_stump()
  quietly(g <- tutplot_boundary(fit, train, resolution = 20))

  # 39 of the 141 training points, for the caption
  expect_identical(g$n_misclassified, 39L)
  expect_identical(g$n_points, 141L)
  # and what predict() says, so the count is not read off the drawing alone
  predicted <- predict(fit, newdata = train, type = "class")
  expect_identical(g$n_misclassified, sum(predicted != train$replicate))
})

test_that("a perfect ensemble has no misclassified point", {
  perfect <- fit_separable()
  quietly(g <- tutplot_boundary(perfect$fit, perfect$data, resolution = 20))

  expect_identical(g$n_misclassified, 0L)
  expect_identical(g$n_points, 60L)
  predicted <- predict(
    perfect$fit,
    perfect$data,
    verbose = FALSE,
    check_inputs = FALSE
  )
  expect_true(all(
    predicted == ifelse(perfect$data$replicate == "success", 1, -1)
  ))
})

test_that("the counts do not depend on drawing the points", {
  train <- altmext_splits$train
  quietly({
    hidden <- tutplot_boundary(
      fit_paper_stump(),
      train,
      resolution = 20,
      show_points = FALSE
    )
    # without the outcome there is nothing to count
    blind <- tutplot_boundary(
      fit_paper_stump(),
      train[, c("power.o", "n.o")],
      resolution = 20
    )
  })
  expect_identical(hidden$n_misclassified, 39L)
  expect_identical(hidden$n_points, 141L)
  expect_identical(blind$n_misclassified, NA_integer_)
  expect_identical(blind$n_points, NA_integer_)
})

test_that("an outcome that is not two classes stops only when drawn", {
  train <- altmext_splits$train
  fit <- fit_paper_stump()
  words <- transform(train, replicate = as.character(replicate))
  three <- transform(
    train,
    replicate = factor(rep_len(c("a", "b", "c"), nrow(train)))
  )

  for (bad in list(words, three)) {
    expect_null(find_misclassified(fit, bad, "replicate"))
    # without points the figure still draws, as it did before the count
    quietly(
      g <- tutplot_boundary(fit, bad, resolution = 20, show_points = FALSE)
    )
    expect_identical(g$n_misclassified, NA_integer_)
    expect_identical(g$n_points, NA_integer_)
  }
  # with points, the error is the one it always was
  expect_error(
    quietly(tutplot_boundary(fit, words, resolution = 20)),
    "two-level factor, 0/1, -1/1, or logical"
  )
  expect_error(
    quietly(tutplot_boundary(fit, three, resolution = 20)),
    "exactly two levels"
  )
})

test_that("find_misclassified() reads the sign of the surface's own score", {
  train <- altmext_splits$train
  fit <- fit_paper_stump()
  wrong <- find_misclassified(fit, train, "replicate")

  expect_type(wrong, "logical")
  expect_length(wrong, nrow(train))
  # a positive score is the second class, as in the shading
  positive <- score_grid(fit, train) > 0
  expect_identical(wrong, unname(positive != (train$replicate == "success")))
})

test_that("style_points() makes a misclassified point paler and smaller", {
  palette <- viridisLite::viridis(2)
  look <- style_points(c(0L, 1L, 0L, 1L), c(FALSE, FALSE, TRUE, TRUE), palette)

  # correct: the full class color and its contrasting ring
  expect_identical(look$fill[1:2], palette)
  expect_identical(look$ring[1:2], choose_ink(palette))
  # misclassified: 45 percent paler fill, a fainter ring, a smaller dot
  expect_identical(
    look$fill[3:4],
    grDevices::adjustcolor(palette, alpha.f = 0.55)
  )
  expect_identical(
    look$ring[3:4],
    grDevices::adjustcolor(choose_ink(palette), alpha.f = 0.8)
  )
  expect_identical(look$cex, c(1.2, 1.2, 1.05, 1.05))
  expect_identical(look$lwd, c(0.5, 0.5, 0.25, 0.25))
})

test_that("misclassified points are drawn pale, then the correct ones on top", {
  train <- altmext_splits$train
  fit <- fit_paper_stump()
  wrong <- find_misclassified(fit, train, "replicate")
  out <- record_calls(tutplot_boundary(fit, train, resolution = 20))

  # the one points() call that draws the data
  drawn <- Filter(
    \(call) length(call[[2]]$x) == nrow(train),
    find_calls(out$calls, "C_plotXY")
  )
  expect_length(drawn, 1L)
  drawn <- drawn[[1]]

  first <- seq_len(sum(wrong))
  expect_identical(drawn[[2]]$x[first], train$power.o[wrong])
  expect_identical(drawn[[2]]$x[-first], train$power.o[!wrong])
  look <- style_points(
    as_binary(train$replicate),
    wrong,
    viridisLite::viridis(2)
  )
  # col, bg, cex and lwd, in drawing order
  expect_identical(drawn[[6]], look$ring[order(!wrong)])
  expect_identical(drawn[[7]], look$fill[order(!wrong)])
  expect_identical(drawn[[8]], look$cex[order(!wrong)])
  expect_identical(drawn[[9]], look$lwd[order(!wrong)])
})

test_that("the boundary line is drawn at width 1", {
  out <- record_calls(
    tutplot_boundary(fit_paper_stump(), altmext_splits$train, resolution = 20)
  )
  contour <- find_calls(out$calls, "C_contour")
  expect_length(contour, 1L)
  # lwd is the last argument contour() hands to the graphics engine
  expect_identical(utils::tail(contour[[1]], 1)[[1]], 1.0)
})

# ---- the strip above the panel ---------------------------------------------

# the text() calls that drew exactly `label`
find_texts <- function(calls, label) {
  Filter(\(call) identical(call[[3]], label), find_calls(calls, "C_text"))
}

# Figure 3 on a pdf device of `size` at `pointsize`, with the calls it drew and
# the value it returned. The panel's geometry is read inside style_points(),
# while the figure's own margins hold: on.exit() restores them before the call
# returns
read_strip <- function(
  size = tutplot_opts$full,
  ...,
  pointsize = tutplot_opts$pointsize
) {
  real_style <- style_points
  frame <- NULL
  local_mocked_bindings(
    style_points = function(class, misclassified, palette) {
      frame <<- list(
        usr = graphics::par("usr"),
        pin = graphics::par("pin"),
        mar = graphics::par("mar"),
        # inches per margin line
        line = graphics::par("mai")[3] / graphics::par("mar")[3],
        page_top = graphics::grconvertY(1, "ndc", "user")
      )
      real_style(class, misclassified, palette)
    }
  )
  out <- record_calls(
    tutplot_boundary(
      fit_paper_stump(),
      altmext_splits$train,
      resolution = 20,
      ...
    ),
    width = size[["width"]],
    height = size[["height"]],
    pointsize = pointsize
  )
  if (is.null(frame)) {
    stop("style_points() was not called, so the panel was not read.")
  }
  list(calls = out$calls, frame = frame, value = out$value)
}

# the color bar's raster: the panel's shading is a raster too, but the bar's
# lies above the panel
find_bar <- function(strip) {
  Filter(
    \(call) call[[4]] > strip$frame$usr[4],
    find_calls(strip$calls, "C_raster")
  )
}

# the strip's parts in inches above the panel's top edge, NULL where absent
locate_strip <- function(strip) {
  usr <- strip$frame$usr
  to_inches <- function(y) {
    (y - usr[4]) / (usr[4] - usr[3]) * strip$frame$pin[2]
  }
  find_y <- function(label) {
    found <- find_texts(strip$calls, label)
    if (length(found)) to_inches(found[[1]][[2]]$y)
  }
  bar <- find_bar(strip)
  subtitle <- Filter(
    \(call) identical(call[[2]], "A subtitle"),
    find_calls(strip$calls, "C_mtext")
  )
  list(
    bar = if (length(bar)) to_inches(c(bar[[1]][[4]], bar[[1]][[6]])),
    label = find_y("Boundary"),
    # the color bar's end labels
    ends = c(find_y("Failure"), find_y("Success")),
    # one row: both labels share a y
    legend = find_y(c("Success", "Failure"))[1],
    page_top = to_inches(strip$frame$page_top),
    subtitle = if (length(subtitle)) subtitle[[1]][[4]] * strip$frame$line,
    line = strip$frame$line
  )
}

# the strip's highest ink in inches above the panel: half a line above a row
# covers a label's ink and a legend dot's
find_highest <- function(parts) {
  max(c(parts$bar, c(parts$ends, parts$legend) + parts$line / 2))
}

# the height of `label` in inches at read_strip()'s default pointsize
measure_height <- function(label, cex) {
  grDevices::pdf(NULL, pointsize = tutplot_opts$pointsize)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::strheight(label, units = "inches", cex = cex)
}
# the width of `label` in inches at `pointsize`
measure_width <- function(label, cex, pointsize = tutplot_opts$pointsize) {
  grDevices::pdf(NULL, pointsize = pointsize)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::strwidth(label, units = "inches", cex = cex)
}

# the manuscript's full width, and a tall square device
devices <- list(full = tutplot_opts$full, square = c(width = 7, height = 7))

test_that("no key is drawn, and no point above the panel but the legend's", {
  for (shade in c("margin", "class")) {
    strip <- read_strip(shade = shade)
    drawn <- unlist(lapply(
      c(find_calls(strip$calls, "C_text"), find_calls(strip$calls, "C_mtext")),
      \(call) if (identical(call[[1]]$name, "C_text")) call[[3]] else call[[2]]
    ))
    expect_false(any(c("Correct", "Misclassified") %in% drawn))

    top <- strip$frame$usr[4]
    above <- Filter(
      \(call) any(call[[2]]$y > top),
      find_calls(strip$calls, "C_plotXY")
    )
    if (shade == "margin") {
      expect_length(above, 0L)
    } else {
      # the class legend's two dots, on its row
      expect_length(above, 1L)
      legend <- find_texts(strip$calls, c("Success", "Failure"))[[1]]
      expect_identical(above[[1]][[2]]$y, legend[[2]]$y)
    }
  }
})

test_that("under class shading the legend is all the strip holds", {
  strip <- read_strip(shade = "class")
  usr <- strip$frame$usr
  rises <- function(...) any(c(...) > usr[4])

  texts <- Filter(\(call) rises(call[[2]]$y), find_calls(strip$calls, "C_text"))
  expect_length(texts, 1L)
  expect_identical(texts[[1]][[3]], c("Success", "Failure"))
  dots <- Filter(
    \(call) rises(call[[2]]$y),
    find_calls(strip$calls, "C_plotXY")
  )
  expect_length(dots, 1L)
  expect_length(dots[[1]][[2]]$y, 2L)
  # no bar, outline or mark
  expect_length(find_bar(strip), 0L)
  outlines <- Filter(
    \(call) rises(call[[3]], call[[5]]),
    find_calls(strip$calls, "C_rect")
  )
  expect_length(outlines, 0L)
  expect_length(find_calls(strip$calls, "C_segments"), 0L)
  # on its row
  expect_equal(
    locate_strip(strip)$legend,
    strip_layout$legend * strip$frame$line
  )
})

test_that("each shading draws its own key, outside the panel unless asked", {
  # how many color bars, and class legends above and inside the panel
  count_keys <- function(...) {
    strip <- read_strip(...)
    legend <- find_texts(strip$calls, c("Success", "Failure"))
    outside <- vapply(
      legend,
      \(call) all(call[[2]]$y > strip$frame$usr[4]),
      logical(1)
    )
    c(
      bar = length(find_bar(strip)),
      above = sum(outside),
      inside = sum(!outside)
    )
  }
  bar <- c(bar = 1L, above = 0L, inside = 0L)
  above <- c(bar = 0L, above = 1L, inside = 0L)
  inside <- c(bar = 0L, above = 0L, inside = 1L)
  none <- c(bar = 0L, above = 0L, inside = 0L)

  # the ramp's ends are the classes, so a legend beside the bar would repeat it
  expect_identical(count_keys(), bar)
  expect_identical(count_keys(add_colorbar = FALSE), none)
  expect_identical(count_keys(legend_pos = NULL), none)
  expect_identical(count_keys(shade = "class"), above)
  expect_identical(count_keys(shade = "class", add_colorbar = FALSE), above)
  expect_identical(
    count_keys(shade = "class", legend_pos = "bottomleft"),
    inside
  )
  expect_identical(count_keys(shade = "class", legend_pos = NULL), none)
})

test_that("the class legend shows each class as its correct points look", {
  look <- style_points(c(1L, 0L), c(FALSE, FALSE), viridisLite::viridis(2))
  for (legend_pos in c("top", "bottomleft")) {
    strip <- read_strip(shade = "class", legend_pos = legend_pos)
    dots <- Filter(
      \(call) length(call[[2]]$x) == 2L,
      find_calls(strip$calls, "C_plotXY")
    )
    expect_length(dots, 1L)
    # col, bg, cex and lwd
    expect_identical(dots[[1]][[6]], look$ring)
    expect_identical(dots[[1]][[7]], look$fill)
    expect_identical(dots[[1]][[8]], look$cex)
    expect_identical(dots[[1]][[9]], look$lwd)
  }
})

test_that("the shading is opaque enough to read, or as asked", {
  # the last two digits of a color are its opacity
  read_opacity <- function(...) {
    strip <- read_strip(...)
    panel <- Filter(
      \(call) call[[4]] < strip$frame$usr[4],
      find_calls(strip$calls, "C_raster")
    )
    expect_length(panel, 1L)
    unique(substr(as.vector(panel[[1]][[2]]), 8, 9))
  }
  to_hex <- \(opacity) substr(grDevices::adjustcolor(1, opacity), 8, 9)

  # a flat tint only hints; a ramp has to be read, so it needs weight
  expect_identical(read_opacity(), to_hex(0.65))
  expect_identical(read_opacity(shade = "class"), to_hex(0.18))
  for (shade in c("margin", "class")) {
    expect_identical(read_opacity(shade = shade, opacity = 0.4), to_hex(0.4))
  }
})

test_that("the axes and the key are black, with the common tick", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  fit <- fit_paper_stump()
  figures <- list(
    margin = \() tutplot_boundary(fit, sets[[1]], resolution = 20),
    class = \() {
      tutplot_boundary(fit, sets[[1]], resolution = 20, shade = "class")
    },
    inside = \() {
      tutplot_boundary(
        fit,
        sets[[1]],
        resolution = 20,
        shade = "class",
        legend_pos = "topleft"
      )
    },
    panels = \() tutplot_boundaries(fit, sets, resolution = 20),
    class_panels = \() {
      tutplot_boundaries(fit, sets, resolution = 20, shade = "class")
    }
  )
  # NULL and NA stand for the default color, black
  is_black <- function(color) {
    is.null(color) || is.na(color) || identical(color, "black")
  }
  for (name in names(figures)) {
    calls <- record_calls(figures[[name]]())$calls
    # the axis titles, and the key's words
    titles <- find_calls(calls, "C_mtext")
    words <- find_calls(calls, "C_text")
    expect_length(titles, 2L)
    expect_gt(length(words), 0L)
    # C_mtext takes `col` 9th, C_text 8th
    colors <- c(lapply(titles, `[[`, 10), lapply(words, `[[`, 9))
    expect_true(all(vapply(colors, is_black, logical(1))), label = name)

    axes <- find_calls(calls, "C_axis")
    expect_length(axes, if (endsWith(name, "panels")) 3L else 2L)
    for (axis in axes) {
      expect_identical(axis$tcl, tutplot_opts$tcl)
      expect_identical(axis$mgp, tutplot_opts$mgp)
      # the line, the ticks and the numbers; a line of `NA` was no line
      expect_null(c(axis[[13]], axis[[14]], axis$col.axis), label = name)
    }
  }
})

test_that("titles are off unless asked for", {
  read_titles <- function(...) {
    titles <- find_calls(read_strip(...)$calls, "C_mtext")
    vapply(titles, \(call) as.character(call[[2]]), character(1))
  }
  # the axis titles
  expect_identical(read_titles(), feat)
  expect_identical(read_titles(main = "A title"), c(feat, "A title"))
  expect_identical(read_titles(subtitle = "A subtitle"), c(feat, "A subtitle"))
})

test_that("the bar's end labels fall back to 0 and 1 without class names", {
  d <- altmext_splits$train
  d$replicate <- as.integer(d$replicate) - 1L
  fit <- rpart::rpart(
    replicate ~ power.o + n.o,
    data = d,
    # a 0/1 outcome makes rpart infer a regression, which adaboost() refuses
    method = "class",
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = 10, eta = 1, verbose = FALSE, check_inputs = FALSE)
  out <- record_calls(tutplot_boundary(fit, d, resolution = 20))
  ends <- c(find_texts(out$calls, "0"), find_texts(out$calls, "1"))
  expect_length(ends, 2L)
  # class 0 on the left
  expect_lt(ends[[1]][[2]]$x, ends[[2]][[2]]$x)
})

test_that("at full size the bar spans 0.36 of the panel, centered on it", {
  strip <- read_strip()
  usr <- strip$frame$usr
  bar <- find_bar(strip)
  expect_length(bar, 1L)
  bar <- bar[[1]]
  expect_equal((bar[[5]] - bar[[3]]) / (usr[2] - usr[1]), 0.36)
  expect_equal((bar[[3]] + bar[[5]]) / 2, (usr[1] + usr[2]) / 2)
})

test_that("the end labels stay inside the panel on any device", {
  cases <- list(
    narrow = list(size = c(width = 3, height = 3), pointsize = 9),
    large_text = list(size = tutplot_opts$full, pointsize = 12),
    # so narrow at large text that the bar gives way
    cramped = list(size = c(width = 2.6, height = 3), pointsize = 12)
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    strip <- read_strip(case$size, pointsize = case$pointsize)
    usr <- strip$frame$usr
    pin <- strip$frame$pin
    # inches from the panel's left edge
    to_inches <- function(x) (x - usr[1]) / (usr[2] - usr[1]) * pin[1]
    low <- find_texts(strip$calls, "Failure")[[1]]
    high <- find_texts(strip$calls, "Success")[[1]]
    # "Failure" ends at its x, "Success" starts at its x
    low_start <- to_inches(low[[2]]$x) -
      measure_width("Failure", low[[8]], case$pointsize)
    high_end <- to_inches(high[[2]]$x) +
      measure_width("Success", high[[8]], case$pointsize)
    expect_gte(low_start, -1e-9, label = paste("\"Failure\" on", name))
    expect_lte(high_end, pin[1] + 1e-9, label = paste("\"Success\" on", name))

    bar <- find_bar(strip)[[1]]
    expect_equal(
      (bar[[3]] + bar[[5]]) / 2,
      (usr[1] + usr[2]) / 2,
      label = paste("the bar's middle on", name)
    )
    share <- (bar[[5]] - bar[[3]]) / (usr[2] - usr[1])
    if (name == "cramped") {
      expect_lt(share, 0.36)
      # the wider label reaches the panel's edge, and no further
      expect_equal(high_end, pin[1])
    } else {
      expect_equal(share, 0.36, label = paste("the bar's share on", name))
    }
  }
})

test_that("the strip keeps its layout in inches on a device of any size", {
  # in lines
  layouts <- list(
    margin = strip_layout[c("bar", "label")],
    class = strip_layout["legend"]
  )
  for (shade in names(layouts)) {
    strips <- lapply(devices, \(size) {
      locate_strip(read_strip(size, shade = shade))
    })
    for (part in names(layouts[[shade]])) {
      expect_length(strips$square[[part]], length(layouts[[shade]][[part]]))
      expect_equal(
        strips$square[[part]],
        strips$full[[part]],
        tolerance = 1e-9,
        label = paste("the", part, "under", shade, "shading on a 7 x 7 device")
      )
      # a line is 1.2 times the 9 pt text size: 0.15 inches
      expect_equal(strips$full[[part]], layouts[[shade]][[part]] * 0.15)
    }
  }
})

test_that("the strip lies inside the page on a device of any size", {
  for (size in devices) {
    for (shade in c("margin", "class")) {
      strip <- locate_strip(read_strip(size, shade = shade))
      expect_lt(find_highest(strip), strip$page_top)
      expect_gt(min(c(strip$bar, strip$label, strip$legend)), 0)
    }
  }
})

test_that("\"Boundary\" sits under the bar, clear of it and of the panel", {
  strip <- read_strip()
  label <- find_texts(strip$calls, "Boundary")
  expect_length(label, 1L)
  parts <- locate_strip(strip)
  # a capital's height either side of the center covers the ink, the
  # descender of the "y" included
  reach <- measure_height("Boundary", cex = label[[1]][[8]])

  # below the bar's bottom edge and above the panel's top edge
  expect_lt(parts$label + reach, parts$bar[1])
  expect_gt(parts$label - reach, 0)
  # centered under the tick
  tick <- find_calls(strip$calls, "C_segments")[[1]]
  expect_identical(label[[1]][[2]]$x, tick[[2]])
})

test_that("the mark spans the bar's height and no more", {
  strip <- read_strip()
  bar <- find_bar(strip)[[1]]
  tick <- find_calls(strip$calls, "C_segments")
  expect_length(tick, 1L)
  tick <- tick[[1]]
  # y0 and y1 are the bar's bottom and top edges
  expect_identical(c(tick[[3]], tick[[5]]), c(bar[[4]], bar[[6]]))
  # flat ends, so the line's width does not carry it past either edge
  expect_identical(tick$lend, "butt")
  # at the bar's middle, a score of zero
  expect_identical(tick[[2]], (bar[[3]] + bar[[5]]) / 2)
})

test_that("the color bar is one image in the panel's 64 colors", {
  strip <- read_strip()
  above <- find_bar(strip)
  expect_length(above, 1L)
  image <- above[[1]][[2]]
  expect_identical(dim(image), c(1L, 64L))
  # the same colors and opacity as the panel's shading
  expect_identical(
    as.vector(image),
    grDevices::adjustcolor(viridisLite::viridis(64L), alpha.f = 0.65)
  )
  # after the angle: no smoothing, so the bins stay as crisp as the panel's
  expect_false(above[[1]][[8]], label = "interpolation of the bar")
  # one rectangle per rect() call: the outline, and no strip of bins
  rect_sizes <- vapply(
    find_calls(strip$calls, "C_rect"),
    \(call) length(call[[2]]),
    integer(1)
  )
  expect_true(all(rect_sizes == 1L))
})

test_that("the subtitle sits above the strip, and in place without it", {
  for (size in devices) {
    for (shade in c("margin", "class")) {
      strip <- locate_strip(read_strip(
        size,
        shade = shade,
        main = "A title",
        subtitle = "A subtitle"
      ))
      # mtext() sets the baseline above its line, and a descender reaches
      # less far down, so the line bounds the subtitle's ink from below
      expect_gt(strip$subtitle, find_highest(strip))
    }
  }

  # with no strip, the subtitle keeps the line it had before the strip
  bare <- record_calls(
    tutplot_boundary(
      fit_paper_stump(),
      altmext_splits$train,
      resolution = 20,
      legend_pos = NULL,
      subtitle = "A subtitle"
    )
  )
  subtitle <- Filter(
    \(call) identical(call[[2]], "A subtitle"),
    find_calls(bare$calls, "C_mtext")
  )[[1]]
  expect_identical(subtitle[[4]], 0.5)
})

test_that("the strip's three labels share one cex, 8 pt at pointsize 9", {
  out <- read_strip()
  labels <- list("Failure", "Success", "Boundary")
  cex <- vapply(
    labels,
    \(label) find_texts(out$calls, label)[[1]][[8]],
    numeric(1)
  )
  expect_length(unique(cex), 1L)
  # the pdf device rounds a text size to whole points
  expect_identical(round(cex[[1]] * tutplot_opts$pointsize), 8)
})

test_that("a panel too narrow for the bar and its end labels gets no bar", {
  # draw_colorbar()'s half-width in inches on a panel `pin` inches wide: what
  # is left between the end labels, at most 0.18 of the panel
  label_width <- max(measure_width(
    c("Failure", "Success"),
    cex = tutplot_opts$cex_note
  ))
  find_half <- function(pin) {
    min(0.18 * pin, pin / 2 - 0.015 * pin - label_width)
  }
  normal <- read_strip()
  # the threshold lies near 1.83 inches of device width at pointsize 9
  narrow <- expect_silent(read_strip(c(width = 1.6, height = 3)))
  # the case is real: the end labels leave the bar no width
  expect_lte(find_half(narrow$frame$pin[1]), 0)

  # no bar, outline, mark or label; under margin shading and with no title,
  # the strip makes the only rect(), segments() and text() calls
  expect_length(find_bar(narrow), 0L)
  strip_counts <- c(C_rect = 1L, C_segments = 1L, C_text = 3L)
  for (part in names(strip_counts)) {
    expect_length(find_calls(normal$calls, part), strip_counts[[part]])
    expect_length(find_calls(narrow$calls, part), 0L)
  }

  # all else is drawn with the same arguments as on a full-size device, and
  # the same values come back
  strip_parts <- c("C_raster", names(strip_counts))
  drop_strip <- function(calls) {
    Filter(\(call) !(call[[1]]$name %in% strip_parts), calls)
  }
  expect_identical(drop_strip(narrow$calls), drop_strip(normal$calls))
  # the panel's shading is the one raster left
  panel <- Filter(
    \(call) call[[4]] <= normal$frame$usr[4],
    find_calls(normal$calls, "C_raster")
  )
  expect_length(panel, 1L)
  expect_identical(find_calls(narrow$calls, "C_raster"), panel)
  expect_identical(narrow$value, normal$value)

  # just above the threshold the bar is drawn, as wide as the rule allows
  wide <- read_strip(c(width = 1.85, height = 3))
  usr <- wide$frame$usr
  pin <- wide$frame$pin[1]
  expect_gt(find_half(pin), 0)
  bar <- find_bar(wide)
  expect_length(bar, 1L)
  share <- (bar[[1]][[5]] - bar[[1]][[3]]) / (usr[2] - usr[1])
  expect_gt(share, 0)
  expect_equal(share * pin, 2 * find_half(pin))
})

test_that("the top margin holds a strip only when one is drawn", {
  # in lines, the margins are c(4.4, 4.8, top, 1.4) + 0.1; the top is 1 line,
  # plus 1.9 for a strip, 1.2 for a subtitle and 1.4 for a title. A line is
  # 0.15 inches at pointsize 9
  size <- tutplot_opts$full
  expect_frame <- function(strip, top, label) {
    expect_equal(strip$frame$mar, c(4.5, 4.9, top + 0.1, 1.5), label = label)
    expect_equal(
      strip$frame$pin,
      c(
        size[["width"]] - (4.9 + 1.5) * 0.15,
        size[["height"]] - (4.5 + top + 0.1) * 0.15
      ),
      label = label
    )
  }
  read_subtitle_line <- function(strip) {
    found <- Filter(
      \(call) identical(call[[2]], "A subtitle"),
      find_calls(strip$calls, "C_mtext")
    )
    if (length(found)) found[[1]][[4]]
  }
  titles <- list(
    none = list(),
    both = list(main = "A title", subtitle = "A subtitle")
  )
  for (name in names(titles)) {
    read <- function(...) do.call(read_strip, c(list(...), titles[[name]]))
    top <- if (name == "both") 1.0 + 1.2 + 1.4 else 1.0
    bare <- read(legend_pos = NULL)
    expect_frame(bare, top, paste("no legend with titles:", name))

    # nothing above the panel: the margin and the subtitle as with no legend
    no_strip <- list(
      inside = read(shade = "class", legend_pos = "bottomright"),
      no_bar = read(add_colorbar = FALSE)
    )
    for (case in names(no_strip)) {
      strip <- no_strip[[case]]
      label <- paste(case, "with titles:", name)
      expect_identical(strip$frame$mar, bare$frame$mar, label = label)
      expect_identical(strip$frame$pin, bare$frame$pin, label = label)
      expect_frame(strip, top, label)
      expect_identical(
        read_subtitle_line(strip),
        read_subtitle_line(bare),
        label = label
      )
      if (name == "both") {
        expect_identical(read_subtitle_line(strip), 0.5, label = label)
      }
    }
    # the inside legend is still drawn, inside the panel
    legend <- find_texts(no_strip$inside$calls, c("Success", "Failure"))
    expect_length(legend, 1L)
    expect_true(all(legend[[1]][[2]]$y < no_strip$inside$frame$usr[4]))

    # a strip above the panel: the margin and the panel as they were
    strips <- list(
      bar = read(),
      bar_inside_keyword = read(legend_pos = "bottomright"),
      legend = read(shade = "class")
    )
    for (case in names(strips)) {
      strip <- strips[[case]]
      label <- paste(case, "with titles:", name)
      expect_frame(strip, top + 1.9, label)
      if (name == "both") {
        expect_identical(
          read_subtitle_line(strip),
          strip_layout$subtitle,
          label = label
        )
      }
    }
  }

  # with no outcome there is no legend, so no strip either; the title's line
  # is the top margin less 1.5 lines
  read_title_line <- function(legend_pos) {
    out <- record_calls(tutplot_boundary(
      fit_paper_stump(),
      altmext_splits$train[, feat],
      resolution = 20,
      shade = "class",
      legend_pos = legend_pos,
      main = "A title"
    ))
    found <- Filter(
      \(call) identical(call[[2]], "A title"),
      find_calls(out$calls, "C_mtext")
    )
    found[[1]][[4]]
  }
  expect_identical(read_title_line("top"), read_title_line(NULL))
  expect_equal(read_title_line("top"), 1.0 + 1.4 - 1.5)
})

# ---- axis limits -----------------------------------------------------------

# an ensemble grown on the training set, like the script's `ada_two`
fit_paper_ensemble <- function() {
  fit_paper_stump() |>
    adaboost(n_iter = 20, eta = 1, verbose = FALSE, check_inputs = FALSE)
}

# the data points: the one points() call with more than the legend's two
find_points <- function(calls) {
  Filter(\(call) length(call[[2]]$x) > 2L, find_calls(calls, "C_plotXY"))
}

# the figure's calls and value, and the plot window it drew in
read_window <- function(...) {
  out <- record_calls({
    value <- tutplot_boundary(...)
    list(value = value, usr = graphics::par("usr"))
  })
  list(calls = out$calls, value = out$value$value, usr = out$value$usr)
}

test_that("without limits the figure is drawn over the range of the data", {
  train <- altmext_splits$train
  fit <- fit_paper_ensemble()
  default <- read_window(fit, train, resolution = 20)
  explicit <- read_window(
    fit,
    train,
    resolution = 20,
    xlim = range(train$power.o),
    ylim = range(train$n.o)
  )
  expect_identical(explicit, default)
  # the grid of the figure before it took limits
  expect_identical(
    default$value$x1,
    seq(min(train$power.o), max(train$power.o), length.out = 20)
  )
  expect_identical(
    default$value$x2,
    seq(min(train$n.o), max(train$n.o), length.out = 20)
  )
  expect_length(find_points(default$calls)[[1]][[2]]$x, nrow(train))
})

test_that("limits wider than the data are filled by the shading", {
  train <- altmext_splits$train
  xlim <- c(0, 1.2)
  ylim <- c(-100, 3000)
  drawn <- read_window(
    fit_paper_ensemble(),
    train,
    resolution = 20,
    xlim = xlim,
    ylim = ylim
  )
  g <- drawn$value
  expect_identical(range(g$x1), xlim)
  expect_identical(range(g$x2), ylim)
  expect_equal(dim(g$z), c(20L, 20L))

  # the window is the limits, padded by plot()'s usual 4 percent on each side
  expect_equal(drawn$usr, c(xlim + c(-1, 1) * 0.048, ylim + c(-1, 1) * 124))
  # the shading is the first raster; image() centers its cells on the grid, so
  # it reaches half a cell past each limit
  shading <- find_calls(drawn$calls, "C_raster")[[1]]
  half <- c(diff(xlim), diff(ylim)) / 19 / 2
  expect_equal(
    c(shading[[3]], shading[[5]]),
    xlim + c(-1, 1) * half[1]
  )
  expect_equal(
    c(shading[[4]], shading[[6]]),
    ylim + c(-1, 1) * half[2]
  )
  # the boundary runs from the bottom limit to the top one
  lines <- grDevices::contourLines(g$x1, g$x2, g$z, levels = 0)
  expect_equal(range(unlist(lapply(lines, `[[`, "y"))), ylim)
  # every point lies inside, so every point is drawn
  expect_length(find_points(drawn$calls)[[1]][[2]]$x, nrow(train))
})

test_that("limits narrower than the data keep the resolution and the counts", {
  train <- altmext_splits$train
  ylim <- c(0, 700)
  drawn <- read_window(
    fit_paper_stump(),
    train,
    resolution = 20,
    ylim = ylim
  )
  g <- drawn$value
  expect_identical(g$x2, seq(0, 700, length.out = 20))
  expect_identical(range(g$x1), range(train$power.o))

  # the five studies above 700 are left out, the one at 704 too, although it
  # lies inside the plot window, in the band that pads the limits
  above <- train$n.o > 700
  expect_identical(sort(train$n.o[above]), c(704L, 735L, 1209L, 2612L, 2646L))
  expect_lt(704, drawn$usr[4])
  points <- find_points(drawn$calls)
  expect_length(points, 1L)
  expect_setequal(points[[1]][[2]]$y, train$n.o[!above])
  expect_length(points[[1]][[2]]$y, sum(!above))

  # the counts still cover every row, for a caption on the whole set
  expect_identical(g$n_misclassified, 39L)
  expect_identical(g$n_points, 141L)
})

test_that("points left out take their style with them", {
  # fill, ring and size must be subset with the coordinates, or a point left
  # out would pass its look on to the next one drawn
  train <- altmext_splits$train
  fit <- fit_paper_stump()
  out <- record_calls(tutplot_boundary(
    fit,
    train,
    resolution = 20,
    ylim = c(0, 150)
  ))
  points <- find_points(out$calls)
  expect_length(points, 1L)
  points <- points[[1]]

  wrong <- find_misclassified(fit, train, "replicate")
  inside <- train$n.o <= 150
  # 102 points are left, 27 of them misclassified
  expect_identical(sum(inside), 102L)
  expect_identical(sum(wrong & inside), 27L)
  # misclassified first, then the correct ones, each without those left out
  kept <- order(!wrong)
  kept <- kept[inside[kept]]
  look <- style_points(
    as_binary(train$replicate),
    wrong,
    viridisLite::viridis(2)
  )
  expect_identical(points[[2]]$x, train$power.o[kept])
  # points() stores the integer sample sizes as doubles
  expect_identical(points[[2]]$y, as.double(train$n.o[kept]))
  # col, bg, cex and lwd, in drawing order
  expect_identical(points[[6]], look$ring[kept])
  expect_identical(points[[7]], look$fill[kept])
  expect_identical(points[[8]], look$cex[kept])
  expect_identical(points[[9]], look$lwd[kept])
  # the 27 pale points come first
  expect_identical(points[[8]], rep(c(1.05, 1.2), c(27L, 75L)))
})

test_that("limits must be two increasing finite numbers that can be plotted", {
  fit <- fit_paper_stump()
  train <- altmext_splits$train
  invalid <- list(
    "words" = c("0", "1"),
    "one number" = 1,
    "three numbers" = c(0, 1, 2),
    "an infinite one" = c(0, Inf),
    "a missing one" = c(NA, 1),
    "decreasing" = c(1, 0),
    "equal" = c(1, 1)
  )
  for (case in names(invalid)) {
    expect_error(
      tutplot_boundary(fit, train, xlim = invalid[[case]]),
      "`xlim` must be two finite numbers in increasing order.",
      fixed = TRUE,
      label = paste("an `xlim` of", case)
    )
    expect_error(
      tutplot_boundary(fit, train, ylim = invalid[[case]]),
      "`ylim` must be two finite numbers in increasing order.",
      fixed = TRUE,
      label = paste("a `ylim` of", case)
    )
  }

  # finite, but plot() and image() would pad them past the largest double
  too_wide <- list(
    "an infinite span" = c(-1e308, 1e308),
    "a span that overflows when padded" = c(0, 1.75e308)
  )
  for (case in names(too_wide)) {
    expect_error(
      tutplot_boundary(fit, train, xlim = too_wide[[case]]),
      "`xlim` is too wide to plot.",
      fixed = TRUE,
      label = paste("an `xlim` of", case)
    )
    expect_error(
      tutplot_boundary(fit, train, ylim = too_wide[[case]]),
      "`ylim` is too wide to plot.",
      fixed = TRUE,
      label = paste("a `ylim` of", case)
    )
  }
})

test_that("a test set on the training set's limits marks its own errors", {
  train <- altmext_splits$train
  test <- altmext_splits$test
  fit <- fit_paper_ensemble()
  draw <- function(data) {
    record_calls(tutplot_boundary(
      fit,
      data,
      resolution = 20,
      xlim = range(train$power.o),
      ylim = c(0, 750)
    ))
  }
  trained <- draw(train)
  tested <- draw(test)

  # a fit of exactly the two plotted predictors gives the same surface on the
  # same limits, so the panels compare; with more predictors, the others would
  # be held at each set's own median
  expect_identical(tested$value$x1, trained$value$x1)
  expect_identical(tested$value$x2, trained$value$x2)
  expect_identical(tested$value$z, trained$value$z)

  # the count is the ensemble's error on the test set
  predicted <- predict(fit, test, verbose = FALSE, check_inputs = FALSE)
  observed <- ifelse(test$replicate == "success", 1, -1)
  expect_identical(tested$value$n_misclassified, sum(predicted != observed))
  expect_identical(tested$value$n_points, nrow(test))
  expect_gt(tested$value$n_misclassified, 0L)

  # and those points are drawn pale, first
  wrong <- find_misclassified(fit, test, "replicate")
  look <- style_points(
    as_binary(test$replicate),
    wrong,
    viridisLite::viridis(2)
  )
  points <- find_points(tested$calls)
  expect_length(points, 1L)
  expect_identical(points[[1]][[2]]$x, test$power.o[order(!wrong)])
  expect_identical(points[[1]][[7]], look$fill[order(!wrong)])
})

test_that("two panels side by side on shared limits each get their strip", {
  train <- altmext_splits$train
  fit <- fit_paper_stump()
  draw <- function(data) {
    tutplot_boundary(
      fit,
      data,
      resolution = 20,
      xlim = range(train$power.o),
      ylim = c(0, 750)
    )
  }
  out <- record_calls({
    graphics::par(mfrow = c(1, 2))
    draw(train)
    draw(altmext_splits$test)
    list(mfrow = graphics::par("mfrow"), mfg = graphics::par("mfg"))
  })
  # the layout survives both calls, and the second filled the second panel
  expect_equal(out$value$mfrow, c(1, 2))
  expect_equal(out$value$mfg, c(1, 2, 1, 2))
  expect_length(find_calls(out$calls, "C_plot_new"), 2L)
  # per panel, the shading and then its color bar: the four rasters
  rasters <- find_calls(out$calls, "C_raster")
  expect_length(rasters, 4L)
  expect_length(find_texts(out$calls, "Boundary"), 2L)
  # the same shading in both panels: one fit of two predictors, one grid
  expect_identical(rasters[[3]], rasters[[1]])
})
# ---- several data sets in one figure ---------------------------------------

# the figure of tutplot_boundaries() on a pdf device of its default size, with
# the calls it drew and the value it returned
read_boundaries <- function(..., size = c(width = 6.94, height = 3.66)) {
  record_calls(
    tutplot_boundaries(...),
    width = size[["width"]],
    height = size[["height"]],
    pointsize = tutplot_opts$pointsize
  )
}

# the plot region current, in inches from the figure's lower-left corner,
# when each panel is shaded, each axis drawn and each axis title placed. The
# figure is drawn `times` times on one device, after `setup()` such as a
# layout
read_regions <- function(
  ...,
  size = c(width = 6.94, height = 3.66),
  setup = \() NULL,
  times = 1
) {
  real_surface <- draw_surface
  real_axes <- draw_axes
  real_title <- draw_axis_title
  panels <- list()
  axes <- list()
  titles <- list()
  find_region <- function() {
    figure <- graphics::par("fin")
    list(
      inches = graphics::par("plt") * figure[c(1, 1, 2, 2)],
      usr = graphics::par("usr")
    )
  }
  local_mocked_bindings(
    draw_surface = function(...) {
      panels[[length(panels) + 1L]] <<- find_region()
      real_surface(...)
    },
    draw_axes = function(sides, ...) {
      axes[[length(axes) + 1L]] <<- c(find_region(), list(sides = sides))
      real_axes(sides, ...)
    },
    draw_axis_title = function(text, side) {
      titles[[length(titles) + 1L]] <<- c(
        find_region(),
        list(text = text, side = side)
      )
      real_title(text, side)
    }
  )
  values <- record_calls(
    {
      setup()
      lapply(seq_len(times), \(i) tutplot_boundaries(...))
    },
    width = size[["width"]],
    height = size[["height"]],
    pointsize = tutplot_opts$pointsize
  )$value
  list(
    panels = panels,
    axes = axes,
    titles = titles,
    value = values[[times]]
  )
}

# the title drawn on `side`, from read_regions()
find_title <- function(regions, side) {
  Filter(\(title) title$side == side, regions$titles)
}

# a training set split in two, so the pooled range is neither set's own
split_by_power <- function() {
  train <- altmext_splits$train
  weak <- train$power.o < 0.8
  list(weak = train[weak, ], strong = train[!weak, ])
}

# the data sets without their outcome
drop_outcome <- function(sets) lapply(sets, \(set) set[, feat])

# the points() calls that draw at least one point: plot(NULL) records one
# that draws none
find_drawn_points <- function(calls) {
  Filter(\(call) length(call[[2]]$x) > 0L, find_calls(calls, "C_plotXY"))
}

test_that("tutplot_boundaries() rejects malformed input before a file", {
  train <- altmext_splits$train
  test <- altmext_splits$test
  fit <- fit_paper_stump()
  f <- tempfile(fileext = ".pdf")
  grDevices::graphics.off()
  on.exit(
    {
      grDevices::graphics.off()
      unlink(f)
    },
    add = TRUE
  )
  expect_rejected <- function(..., message) {
    expect_error(
      tutplot_boundaries(..., file = f),
      message,
      fixed = TRUE
    )
    expect_null(grDevices::dev.list(), label = paste("devices after", message))
    expect_false(file.exists(f), label = paste("a file after", message))
    grDevices::graphics.off()
    unlink(f)
  }

  # one data frame is a list too, of more than two columns
  one_set <- "`data` must be a list of two or more data frames, one per panel."
  expect_rejected(fit, train, message = one_set)
  expect_rejected(fit, list(train), message = one_set)
  expect_rejected(fit, "train", message = one_set)
  expect_rejected(
    fit,
    list(train, as.list(test)),
    message = "`data[[2]]` is not a data frame."
  )
  expect_rejected(
    fit,
    list(train, test[, c("power.o", "replicate")]),
    message = "column(s) not found in `data[[2]]`: n.o"
  )
  expect_rejected(
    "not a model",
    list(train, test),
    message = "`fit` must be an rpart object or the output of adaboost()."
  )
  expect_rejected(
    fit,
    list(train, test),
    resolution = 1,
    message = "`resolution` must be at least 2."
  )
  expect_rejected(
    fit,
    list(train, test),
    ylim = c(750, 0),
    message = "`ylim` must be two finite numbers in increasing order."
  )
  for (ticks in list("a", c(0, NA), c(0, Inf))) {
    expect_rejected(
      fit,
      list(train, test),
      yticks = ticks,
      message = "`yticks` must be finite numbers, or `NULL` for the default"
    )
  }

  # a title through `...` would sit on every panel, over the key
  expect_rejected(
    fit,
    list(train, test),
    main = "A title",
    message = "`main` would title every panel and cover the key."
  )
  expect_rejected(
    fit,
    list(train, test),
    sub = "A subtitle",
    message = "`sub` would title every panel and cover the key."
  )

  # a fit of more predictors than the two plotted
  wide <- rpart::rpart(
    replicate ~ power.o + n.o + effect_size.o,
    data = train,
    method = "class",
    maxdepth = 2
  )
  expect_rejected(
    wide,
    list(train, test),
    features = c("power.o", "n.o"),
    message = "`fit` must have exactly the two plotted predictors"
  )
  expect_rejected(
    fit,
    list(train, test),
    features = c("power.o", "effect_size.o"),
    message = "`features` must name the fit's two predictors, power.o and n.o."
  )
  expect_rejected(
    fit,
    list(train, test),
    features = "power.o",
    message = "`features` must name the fit's two predictors"
  )

  # no value to take a limit from
  expect_rejected(
    fit,
    list(train[0, ], test[0, ]),
    message = paste(
      "`xlim` cannot be set from the data: no data set has a finite value",
      "of power.o. Give `xlim`."
    )
  )
  expect_rejected(
    fit,
    list(train[0, ], test[0, ]),
    xlim = c(0, 1),
    message = "`ylim` cannot be set from the data"
  )

  # one key for all panels cannot name two codings of the outcome
  coded <- transform(test, replicate = as.integer(replicate) - 1L)
  expect_rejected(
    fit,
    list(train, coded),
    message = "The data sets code the outcome differently."
  )
  three <- transform(
    test,
    replicate = factor(rep_len(c("a", "b", "c"), nrow(test)))
  )
  expect_rejected(
    fit,
    list(train, three),
    show_points = FALSE,
    message = "The data sets code the outcome differently."
  )
  # an outcome that cannot be drawn stops in any panel, as in
  # tutplot_boundary()
  words <- transform(test, replicate = as.character(replicate))
  expect_rejected(
    fit,
    list(train, words),
    message = "`actual` must be a two-level factor, 0/1, -1/1, or logical."
  )
})

test_that("the panels share one window, by default the range of all sets", {
  sets <- split_by_power()
  train <- altmext_splits$train
  drawn <- read_boundaries(fit_paper_stump(), sets, resolution = 20)
  g <- drawn$value
  # each limit pooled on its own: neither set spans either range alone
  expect_identical(
    g$x1,
    seq(min(train$power.o), max(train$power.o), length.out = 20)
  )
  expect_identical(g$x2, seq(min(train$n.o), max(train$n.o), length.out = 20))
  for (set in sets) {
    expect_false(identical(range(set$power.o), range(train$power.o)))
    expect_false(identical(range(set$n.o), range(train$n.o)))
  }
  # both panels draw in that window, and the region over them in its own
  windows <- find_calls(drawn$calls, "C_plot_window")
  expect_length(windows, 3L)
  for (window in windows[1:2]) {
    expect_identical(window[[2]], range(g$x1))
    expect_identical(window[[3]], range(g$x2))
  }
  # every point lies inside, so every point is drawn, set by set
  drawn_n <- vapply(
    find_points(drawn$calls),
    \(call) length(call[[2]]$x),
    integer(1)
  )
  expect_identical(drawn_n, vapply(sets, nrow, integer(1), USE.NAMES = FALSE))

  # a missing value is no limit: it is left out of the pooled range
  holed <- sets
  holed$weak$n.o[1] <- NA
  holed$strong$power.o[1] <- NA
  pooled <- read_boundaries(fit_paper_stump(), holed, resolution = 20)$value
  rows <- do.call(rbind, holed)
  expect_equal(range(pooled$x1), range(rows$power.o, na.rm = TRUE))
  expect_equal(range(pooled$x2), range(rows$n.o, na.rm = TRUE))
})

test_that("every panel shows the surface tutplot_boundary() draws", {
  train <- altmext_splits$train
  test <- altmext_splits$test
  fit <- fit_paper_ensemble()
  limits <- list(xlim = range(train$power.o), ylim = c(0, 750))
  for (shade in c("margin", "class")) {
    label <- paste("under", shade, "shading")
    drawn <- do.call(
      read_boundaries,
      c(list(fit, list(train, test), resolution = 20, shade = shade), limits)
    )
    single <- record_calls(do.call(
      tutplot_boundary,
      c(list(fit, test, resolution = 20, shade = shade), limits)
    ))
    expect_identical(drawn$value$z, single$value$z, label = label)
    expect_identical(drawn$value$x1, single$value$x1, label = label)
    expect_identical(drawn$value$x2, single$value$x2, label = label)
    expect_identical(drawn$value$features, c("power.o", "n.o"), label = label)

    # the shading of each panel is the call tutplot_boundary() makes, in the
    # same colors and opacity; under margin shading a third raster is the bar
    rasters <- find_calls(drawn$calls, "C_raster")
    expect_length(rasters, if (shade == "margin") 3L else 2L)
    expect_identical(rasters[[2]], rasters[[1]], label = label)
    expect_identical(
      rasters[[1]],
      find_calls(single$calls, "C_raster")[[1]],
      label = label
    )
    contours <- find_calls(drawn$calls, "C_contour")
    expect_length(contours, 2L)
    expect_identical(contours[[2]], contours[[1]], label = label)
    expect_identical(
      contours[[1]],
      find_calls(single$calls, "C_contour")[[1]],
      label = label
    )
  }
})

test_that("features given in the other order swap the axes", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  fit <- fit_paper_stump()
  window <- list(power.o = c(0.2, 1), n.o = c(0, 750))
  default <- read_boundaries(
    fit,
    sets,
    resolution = 20,
    xlim = window$power.o,
    ylim = window$n.o
  )
  swapped <- read_boundaries(
    fit,
    sets,
    resolution = 20,
    features = c("n.o", "power.o"),
    xlim = window$n.o,
    ylim = window$power.o
  )
  expect_identical(default$value$features, c("power.o", "n.o"))
  expect_identical(swapped$value$features, c("n.o", "power.o"))
  # the same scores on the same points, with the axes swapped
  expect_identical(swapped$value$x1, default$value$x2)
  expect_identical(swapped$value$x2, default$value$x1)
  expect_equal(swapped$value$z, t(default$value$z))
  # the points follow the axes
  points <- find_points(swapped$calls)[[1]]
  inside <- !find_outside(
    sets[[1]]$power.o,
    sets[[1]]$n.o,
    window$power.o,
    window$n.o
  )
  expect_setequal(points[[2]]$x, as.double(sets[[1]]$n.o[inside]))
  expect_setequal(points[[2]]$y, sets[[1]]$power.o[inside])
  # the default labels are the features: the y label, then the x label
  read_labels <- function(drawn) {
    vapply(find_calls(drawn$calls, "C_mtext"), \(call) call[[2]], character(1))
  }
  expect_identical(read_labels(default), c("n.o", "power.o"))
  expect_identical(read_labels(swapped), c("power.o", "n.o"))
})

test_that("each panel counts the points of its own data set", {
  train <- altmext_splits$train
  test <- altmext_splits$test
  fit <- fit_paper_ensemble()
  drawn <- read_boundaries(
    fit,
    list(train = train, test = test),
    resolution = 20,
    ylim = c(0, 750)
  )$value
  quietly({
    alone <- lapply(list(train = train, test = test), \(set) {
      tutplot_boundary(fit, set, resolution = 20, ylim = c(0, 750))
    })
  })
  expected_wrong <- vapply(alone, `[[`, integer(1), "n_misclassified")
  expect_identical(drawn$n_misclassified, expected_wrong)
  expect_identical(drawn$n_points, c(train = 141L, test = 31L))
  # and what predict() says about the test set
  predicted <- predict(fit, test, verbose = FALSE, check_inputs = FALSE)
  observed <- ifelse(test$replicate == "success", 1, -1)
  expect_identical(drawn$n_misclassified[["test"]], sum(predicted != observed))

  # an unnamed list gives unnamed counts
  unnamed <- read_boundaries(fit, list(train, test), resolution = 20)$value
  expect_identical(unnamed$n_points, c(141L, 31L))
})

test_that("a data set without an outcome has no points and no count", {
  train <- altmext_splits$train
  test <- altmext_splits$test
  fit <- fit_paper_ensemble()
  quietly(wrong <- tutplot_boundary(fit, train, resolution = 20))
  # the set without an outcome first: the key still names the classes of
  # the set that has them, under either shade
  for (shade in c("margin", "class")) {
    bare <- read_boundaries(
      fit,
      list(test[, feat], train),
      resolution = 20,
      shade = shade
    )
    label <- paste("under", shade, "shading")
    expect_identical(
      bare$value$n_misclassified,
      c(NA, wrong$n_misclassified),
      label = label
    )
    expect_identical(bare$value$n_points, c(NA, 141L), label = label)
    points <- find_points(bare$calls)
    expect_length(points, 1L)
    expect_length(points[[1]][[2]]$x, nrow(train))
    names <- if (shade == "margin") {
      c(find_texts(bare$calls, "Failure"), find_texts(bare$calls, "Success"))
    } else {
      find_texts(bare$calls, c("Success", "Failure"))
    }
    expect_length(names, if (shade == "margin") 2L else 1L)
  }

  # no outcome anywhere: no class names to show. Margin shading keeps its bar
  # and names the ends as tutplot_boundary() does; class shading has no
  # legend and no strip for it
  none <- drop_outcome(list(train, test))
  margin <- read_boundaries(fit, none, resolution = 20)
  expect_length(find_texts(margin$calls, "Negative"), 1L)
  expect_length(find_texts(margin$calls, "Positive"), 1L)
  class <- read_regions(fit, none, resolution = 20, shade = "class")
  expect_identical(class$value$n_points, c(NA_integer_, NA_integer_))
  expect_equal(class$panels[[1]]$inches[4], 3.66 - 1.0 * 0.15)
  drawn <- read_boundaries(fit, none, resolution = 20, shade = "class")
  expect_length(find_calls(drawn$calls, "C_text"), 0L)
  expect_length(find_drawn_points(drawn$calls), 0L)
})

test_that("show_points = FALSE draws no point but still counts", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  fit <- fit_paper_stump()
  many <- read_boundaries(fit, sets, resolution = 20, show_points = FALSE)
  expect_length(find_drawn_points(many$calls), 0L)
  expect_identical(many$value$n_points, c(141L, 31L))
  expect_identical(many$value$n_misclassified, c(39L, 7L))
  one <- record_calls(
    tutplot_boundary(fit, sets[[1]], resolution = 20, show_points = FALSE)
  )
  expect_length(find_drawn_points(one$calls), 0L)
  expect_identical(one$value$n_points, 141L)
})

test_that("points outside the limits are left out of each panel", {
  train <- altmext_splits$train
  test <- altmext_splits$test
  fit <- fit_paper_ensemble()
  drawn <- read_boundaries(
    fit,
    list(train, test),
    resolution = 20,
    xlim = range(train$power.o),
    ylim = c(0, 750)
  )
  points <- find_points(drawn$calls)
  expect_length(points, 2L)
  palette <- viridisLite::viridis(2)
  for (i in 1:2) {
    set <- list(train, test)[[i]]
    wrong <- find_misclassified(fit, set, "replicate")
    inside <- set$n.o <= 750
    # misclassified first, then the correct ones, each without those left out
    kept <- order(!wrong)
    kept <- kept[inside[kept]]
    look <- style_points(as_binary(set$replicate), wrong, palette)
    expect_identical(points[[i]][[2]]$x, set$power.o[kept])
    expect_identical(points[[i]][[2]]$y, as.double(set$n.o[kept]))
    expect_identical(points[[i]][[7]], look$fill[kept])
    expect_identical(points[[i]][[8]], look$cex[kept])
  }
  # the three studies above 750 are left out of the training panel only
  expect_length(points[[1]][[2]]$x, 141L - 3L)
  expect_length(points[[2]][[2]]$x, 31L)
  # the counts still cover every row
  expect_identical(drawn$value$n_points, c(141L, 31L))
})

test_that("only the first panel carries the y-axis and its label", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  read <- read_regions(
    fit_paper_stump(),
    sets,
    resolution = 20,
    xlab = "Power",
    ylab = "Sample Size"
  )
  panels <- lapply(read$panels, `[[`, "inches")
  # x and y in the first panel, x alone in the second
  expect_identical(lapply(read$axes, `[[`, "sides"), list(c(1, 2), 1))
  expect_identical(read$axes[[1]]$inches, panels[[1]])
  expect_identical(read$axes[[2]]$inches, panels[[2]])
  # the y label once, in the first panel; the x label once, in the region
  # over all panels
  y_title <- find_title(read, 2)
  expect_length(y_title, 1L)
  expect_identical(y_title[[1]]$text, "Sample Size")
  expect_identical(y_title[[1]]$inches, panels[[1]])
  x_title <- find_title(read, 1)
  expect_length(x_title, 1L)
  expect_identical(x_title[[1]]$text, "Power")
  expect_equal(
    x_title[[1]]$inches,
    c(panels[[1]][1], panels[[2]][2], panels[[1]][3:4])
  )
})

test_that("the axis titles sit on the lines of tutplot_boundary()", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  fit <- fit_paper_stump()
  read_lines <- function(calls) {
    titles <- find_calls(calls, "C_mtext")
    stats::setNames(
      vapply(titles, \(call) call[[4]], numeric(1)),
      vapply(titles, \(call) call[[2]], character(1))
    )
  }
  expected <- c("Power" = 2.7, "Sample Size" = 3.5)
  labels <- list(xlab = "Power", ylab = "Sample Size")
  many <- do.call(read_boundaries, c(list(fit, sets, resolution = 20), labels))
  one <- record_calls(do.call(
    tutplot_boundary,
    c(list(fit, sets[[1]], resolution = 20), labels)
  ))
  expect_identical(read_lines(many$calls)[names(expected)], expected)
  expect_identical(read_lines(one$calls)[names(expected)], expected)
})

test_that("ticks go where they are asked for, inside the limits", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  fit <- fit_paper_stump()
  read_ticks <- function(calls) {
    lapply(find_calls(calls, "C_axis"), \(call) list(call[[2]], call[[3]]))
  }
  window <- list(xlim = c(0.2, 1), ylim = c(0, 750))
  ticks <- list(xticks = c(0, 0.2, 0.6, 1), yticks = seq(0, 1000, 250))
  inside <- list(c(0.2, 0.6, 1), seq(0, 750, 250))

  many <- do.call(
    read_boundaries,
    c(list(fit, sets, resolution = 20), window, ticks)
  )
  expect_identical(
    read_ticks(many$calls),
    list(list(1, inside[[1]]), list(2, inside[[2]]), list(1, inside[[1]]))
  )
  one <- record_calls(do.call(
    tutplot_boundary,
    c(list(fit, sets[[1]], resolution = 20), window, ticks)
  ))
  expect_identical(
    read_ticks(one$calls),
    list(list(1, inside[[1]]), list(2, inside[[2]]))
  )

  # NULL leaves them to axis(); ticks all outside leave the axis bare
  bare <- do.call(
    read_boundaries,
    c(list(fit, sets, resolution = 20, yticks = 1000), window)
  )
  expect_identical(
    read_ticks(bare$calls),
    list(list(1, NULL), list(2, numeric(0)), list(1, NULL))
  )

  # the same check as tutplot_boundaries(), before any device
  grDevices::graphics.off()
  for (bad in list("a", c(0, NA), c(0, Inf))) {
    expect_error(
      tutplot_boundary(fit, sets[[1]], xticks = bad),
      "`xticks` must be finite numbers, or `NULL` for the default ticks.",
      fixed = TRUE
    )
  }
  expect_null(grDevices::dev.list())
})

test_that("panels are equal and side by side, under tutplot_boundary()'s strip", {
  sets <- c(split_by_power(), list(test = altmext_splits$test))
  # a margin line is 0.15 inches at pointsize 9
  line <- 0.15
  size <- c(width = 6.94, height = 3.66)
  for (n in 2:3) {
    read <- read_regions(fit_paper_stump(), sets[seq_len(n)], resolution = 20)
    panels <- lapply(read$panels, `[[`, "inches")
    expect_length(panels, n)
    expect_length(read$value$n_points, n)
    widths <- vapply(panels, \(region) region[2] - region[1], numeric(1))
    expect_equal(widths, rep(widths[1], n))
    lefts <- vapply(panels, `[`, numeric(1), 1)
    rights <- vapply(panels, `[`, numeric(1), 2)
    # 4.9 lines at the left, as in tutplot_boundary(), and 0.3 between panels
    expect_equal(lefts[1], 4.9 * line)
    expect_equal(lefts[-1] - rights[-n], rep(0.3 * line, n - 1))
    expect_equal(rights[n], size[["width"]] - 1.0 * line)
    # 4 lines below; above, one line and the strip of 1.9, as in
    # tutplot_boundary()
    for (region in panels) {
      expect_equal(region[3:4], c(4.0, size[["height"]] / line - 2.9) * line)
    }
    # all panels on one window
    usr <- lapply(read$panels, `[[`, "usr")
    expect_identical(usr, rep(usr[1], n))
    # the region over all panels spans them exactly
    expect_equal(
      find_title(read, 1)[[1]]$inches,
      c(lefts[1], rights[n], panels[[1]][3], panels[[1]][4])
    )
  }

  # the class legend gets the strip too; without a key, the top is one line
  class <- read_regions(
    fit_paper_stump(),
    sets[1:2],
    resolution = 20,
    shade = "class"
  )
  expect_equal(class$panels[[1]]$inches[4], size[["height"]] - 2.9 * line)
  bare <- read_regions(
    fit_paper_stump(),
    sets[1:2],
    resolution = 20,
    add_colorbar = FALSE
  )
  expect_equal(bare$panels[[1]]$inches[4], size[["height"]] - 1.0 * line)
  # arguments for plot() reach every panel
  tight <- read_regions(
    fit_paper_stump(),
    sets[1:2],
    resolution = 20,
    xaxs = "i"
  )
  for (panel in tight$panels) {
    expect_equal(panel$usr[1:2], range(altmext_splits$train$power.o))
  }
})

test_that("in a layout of unequal cells, each figure fits its own cell", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  line <- 0.15
  cases <- list(
    widths = list(
      size = c(width = 10, height = 3.66),
      setup = \() graphics::layout(matrix(1:2, 1), widths = c(2, 1)),
      cells = list(c(20 / 3, 3.66), c(10 / 3, 3.66))
    ),
    heights = list(
      size = c(width = 6.94, height = 7.32),
      setup = \() graphics::layout(matrix(1:2, 2), heights = c(2, 1)),
      cells = list(c(6.94, 7.32 * 2 / 3), c(6.94, 7.32 / 3))
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    read <- read_regions(
      fit_paper_stump(),
      sets,
      resolution = 20,
      size = case$size,
      setup = case$setup,
      times = 2
    )
    expect_length(read$panels, 4L)
    for (call in 1:2) {
      cell <- case$cells[[call]]
      first <- read$panels[[2 * call - 1]]$inches
      last <- read$panels[[2 * call]]$inches
      label <- paste("figure", call, "in a layout of unequal", name)
      # the margins in inches are the same in every cell
      expect_equal(first[1], 4.9 * line, label = label)
      expect_equal(last[2], cell[1] - 1.0 * line, label = label)
      expect_equal(first[3], 4.0 * line, label = label)
      expect_equal(first[4], cell[2] - 2.9 * line, label = label)
    }
  }
})

test_that("a figure too small for its panels stops cleanly", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  fit <- fit_paper_stump()
  too_small <- "The figure is too small for 2 panels. Make it wider or taller."

  # on the current device: the clear message, and its margins as they were,
  # although the device is too small for any plot
  local({
    grDevices::pdf(NULL, width = 6.94, height = 0.6, pointsize = 9)
    on.exit(grDevices::dev.off(), add = TRUE)
    before <- graphics::par("mar")
    expect_error(
      tutplot_boundaries(fit, sets, resolution = 20),
      too_small,
      fixed = TRUE
    )
    expect_identical(graphics::par("mar"), before)
  })

  # to a file: no file left behind, and no device left open
  grDevices::graphics.off()
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)
  # 0.93 inches of margins and gap leave a 0.9-inch figure no panel width
  cases <- list(short = c(6.94, 0.6), narrow = c(0.9, 3.66))
  for (name in names(cases)) {
    expect_error(
      tutplot_boundaries(
        fit,
        sets,
        resolution = 20,
        file = f,
        width = cases[[name]][1],
        height = cases[[name]][2]
      ),
      too_small,
      fixed = TRUE
    )
    expect_false(file.exists(f), label = paste("a file of a", name, "figure"))
    expect_null(grDevices::dev.list())
  }
})

test_that("one key sits centered above all panels", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  fit <- fit_paper_ensemble()
  margin <- read_boundaries(fit, sets, resolution = 20)
  # one bar, and it is the last raster, drawn in the region over all panels
  expect_length(find_texts(margin$calls, "Boundary"), 1L)
  rasters <- find_calls(margin$calls, "C_raster")
  bar <- rasters[[3]]
  # that region's window is 0 to 1, padded by 4 percent on each side
  expect_equal((bar[[3]] + bar[[5]]) / 2, 0.5)
  expect_equal((bar[[5]] - bar[[3]]) / 1.08, 0.36)
  expect_length(find_texts(margin$calls, c("Success", "Failure")), 0L)

  # under class shading, the class legend instead, centered as well
  class <- read_boundaries(fit, sets, resolution = 20, shade = "class")
  expect_length(find_calls(class$calls, "C_raster"), 2L)
  expect_length(find_texts(class$calls, "Boundary"), 0L)
  legend <- find_texts(class$calls, c("Success", "Failure"))
  expect_length(legend, 1L)

  # the key is placed in lines read off mai / mar, so the margins the device
  # had must not move it: a top margin of 0 left it nowhere
  draw_on_zero_top <- function(...) {
    record_calls(
      {
        graphics::par(mar = c(4, 4, 0, 1))
        tutplot_boundaries(fit, sets, resolution = 20, ...)
      },
      width = 6.94,
      height = 3.66,
      pointsize = tutplot_opts$pointsize
    )$calls
  }
  expect_identical(find_calls(draw_on_zero_top(), "C_raster")[[3]], bar)
  expect_identical(
    find_texts(draw_on_zero_top(shade = "class"), c("Success", "Failure")),
    legend
  )

  # without the bar, no key at all
  bare <- read_boundaries(fit, sets, resolution = 20, add_colorbar = FALSE)
  expect_length(find_calls(bare$calls, "C_raster"), 2L)
  expect_length(find_calls(bare$calls, "C_text"), 0L)
})

test_that("file = writes one PDF page and leaves no device open", {
  grDevices::graphics.off()
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)
  value <- tutplot_boundaries(
    fit_paper_stump(),
    list(altmext_splits$train, altmext_splits$test),
    resolution = 20,
    file = f
  )
  expect_null(grDevices::dev.list())
  expect_true(file.exists(f))
  pdf_text <- readLines(f, warn = FALSE, skipNul = TRUE)
  pages <- grepl("/Type /Page\\b(?!s)", pdf_text, perl = TRUE, useBytes = TRUE)
  expect_identical(sum(pages), 1L)
  # the default size: the text width, 3.66 inches high, in whole points
  size <- grepl(
    "/MediaBox [0 0 499 263]",
    pdf_text,
    fixed = TRUE,
    useBytes = TRUE
  )
  expect_true(any(size))
  expect_identical(value$n_points, c(141L, 31L))
})

test_that("tutplot_boundaries() restores the graphical parameters", {
  sets <- list(altmext_splits$train, altmext_splits$test)
  # the plot region of a plain plot() in a new layout, after `draw` ran on a
  # device with margins of its own
  place_next <- function(draw) {
    grDevices::pdf(NULL, width = 6.94, height = 3.66)
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::par(mar = c(3, 3, 2, 1))
    graphics::plot(1:3)
    before <- graphics::par(c("mar", "plt", "mfrow", "xpd", "cex", "new"))
    draw()
    after <- graphics::par(c("mar", "plt", "mfrow", "xpd", "cex", "new"))
    expect_identical(after, before)
    # a region left set by plt would keep its fraction in the smaller cell
    graphics::par(mfrow = c(1, 2))
    graphics::plot(1:3)
    graphics::par("plt")
  }
  expect_identical(
    place_next(\() {
      tutplot_boundaries(fit_paper_stump(), sets, resolution = 20)
    }),
    place_next(\() NULL)
  )

  # in a layout, the figure fills one cell and the next call the next
  grDevices::pdf(NULL, width = 6.94, height = 7.32)
  on.exit(grDevices::dev.off(), add = TRUE)
  graphics::par(mfrow = c(2, 1))
  tutplot_boundaries(fit_paper_stump(), sets, resolution = 20)
  expect_equal(graphics::par("mfg"), c(1, 1, 2, 1))
  tutplot_boundaries(fit_paper_stump(), sets, resolution = 20)
  expect_equal(graphics::par("mfg"), c(2, 1, 2, 1))
  expect_equal(graphics::par("mfrow"), c(2, 1))
})
