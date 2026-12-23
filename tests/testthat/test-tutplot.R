# Most calls here draw. A call without `file` draws on the current device; with
# none open, R would open its default one and leave an `Rplots.pdf` behind in
# tests/testthat/. So before such a call a test opens a device of its own,
# usually a null device, and closes it afterward. The test of `file` opens
# none, so that a device a figure leaves open shows.
stump <- function(formula = replicate ~ power.o + n.o, weights = NULL) {
  args <- list(
    formula = formula,
    data = altmext_splits$train,
    method = "class",
    maxdepth = 1,
    maxsurrogate = 0,
    parms = list(split = "gini")
  )
  # only when asked: rpart() evaluates `weights` in the caller, so a NULL
  # passed through finds stats::weights instead
  if (!is.null(weights)) {
    args$weights <- weights
  }
  do.call(rpart::rpart, args)
}

# an ensemble on all four predictors, for the importance chart
boosted_stumps <- function(n_iter = 20) {
  rpart::rpart(
    replicate ~ power.o + n.o + effect_size.o + p_value.o,
    data = altmext_splits$train,
    method = "class",
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = n_iter, eta = 1, verbose = FALSE)
}

# record a figure on a device of the manuscript's column size, where the
# named ticks and their fallback are decided
record_column <- function(expr) {
  record_calls(
    expr,
    width = tutplot_opts$col[["width"]],
    height = tutplot_opts$col[["height"]],
    pointsize = tutplot_opts$pointsize
  )
}

# the y-axis calls that carry positions: plot() also records one without
# them, which `yaxt = "n"` suppresses
find_y_axes <- function(calls) {
  Filter(
    \(call) identical(call[[2]], 2) && !is.null(call[[3]]),
    find_calls(calls, "C_axis")
  )
}

test_that("tutplot_cstump() returns the numbers Figure 2's caption states", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # the caption: power.o at 0.927, leaves of 89 and 52, about 63% and 37%
  facts <- tutplot_cstump(stump())

  expect_identical(facts$variable, "power.o")
  expect_equal(round(facts$cutpoint, 4), 0.927)
  expect_equal(unname(facts$leaves), c(89, 52))
  expect_equal(round(100 * facts$leaves / sum(facts$leaves)), c(63, 37))
})

test_that("the weighted stump is drawn by passing its fit, not its weights", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # fig:cstumpwght is the same function given the weighted fit and extra = 100;
  # the weights and the two predictors are those of Listing 16
  set.seed(112)
  d_raw <- stats::runif(nrow(altmext_splits$train))
  d <- d_raw / sum(d_raw)
  fit <- stump(weights = d)

  facts <- tutplot_cstump(fit, extra = 100)

  # reweighting moves the cut from 0.927 to 0.9206; the caption's 59.85 /
  # 40.15 are weighted shares, not row counts, which is why they differ from
  # the leaves' 86 / 55
  expect_identical(facts$variable, "power.o")
  expect_equal(round(facts$cutpoint, 4), 0.9206)
  expect_equal(unname(facts$leaves), c(86, 55))
  lo <- altmext_splits$train$power.o < facts$cutpoint
  expect_equal(round(100 * c(sum(d[lo]), sum(d[!lo])), 2), c(59.85, 40.15))
})

test_that("file = NULL draws on the current device and writes nothing", {
  wd <- local_empty_dir()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  tutplot_cstump(stump())

  expect_identical(list.files(wd), character(0))
})

# every figure function, drawn the cheapest way; `file` is NULL or a path
list_figures <- function() {
  stump <- stump()
  sets <- list(altmext_splits$train, altmext_splits$test)
  projects <- drop_holz()$pid
  importance <- gauge(boosted_stumps(n_iter = 5))
  list(
    tutplot_cstump = \(file) tutplot_cstump(stump, file = file),
    tutplot_gini = \(file) tutplot_gini(file = file),
    tutplot_updatefactor = \(file) tutplot_updatefactor(file = file),
    tutplot_modelweight = \(file) tutplot_modelweight(file = file),
    tutplot_weightupdate = \(file) tutplot_weightupdate(file = file),
    tutplot_importance = \(file) tutplot_importance(importance, file = file),
    tutplot_logoscheme = \(file) tutplot_logoscheme(projects, file = file),
    tutplot_gridscheme = \(file) tutplot_gridscheme(projects, file = file),
    tutplot_logocv = \(file) {
      tutplot_logocv(nested, bootstrap = FALSE, file = file)
    },
    tutplot_benchmark = \(file) {
      tutplot_benchmark(benchmark, bootstrap = FALSE, file = file)
    },
    tutplot_boundary = \(file) {
      tutplot_boundary(stump, sets[[1]], resolution = 20, file = file)
    },
    tutplot_boundaries = \(file) {
      tutplot_boundaries(stump, sets, resolution = 20, file = file)
    }
  )
}

# the figure functions the package exports, so the tests below miss none
list_exported_figures <- function() {
  package <- asNamespace("adatutor")
  exported <- grep("^tutplot_", getNamespaceExports(package), value = TRUE)
  # not `tutplot_opts`, a list of settings
  names(Filter(is.function, mget(exported, envir = package)))
}

test_that("every figure leaves par() and the devices as it found them", {
  figures <- list_figures()
  expect_setequal(names(figures), list_exported_figures())
  # no device of our own when `file` is set, on purpose: par() restored after
  # the PDF closed would land on it, and the stray device would not show. One
  # open here leaked from an earlier test; close it, so the checks below can
  # still see a stray device
  expect_null(grDevices::dev.list(), label = "the devices open at the start")
  grDevices::graphics.off()

  for (name in names(figures)) {
    # on the caller's device, with settings that are nobody's defaults
    grDevices::pdf(NULL)
    graphics::par(
      mar = c(4, 4, 3, 1),
      mgp = c(2, 0.7, 0),
      tcl = -0.4,
      cex.axis = 0.7,
      lwd = 1.5
    )
    before <- graphics::par(no.readonly = TRUE)
    figures[[name]](NULL)
    after <- graphics::par(no.readonly = TRUE)
    grDevices::graphics.off()
    # all but the scale of the panel just drawn
    kept <- setdiff(names(before), c("usr", "xaxp", "yaxp"))
    expect_identical(
      after[kept],
      before[kept],
      label = paste0("par() after ", name, "()")
    )

    # into a file
    path <- tempfile(fileext = ".pdf")
    figures[[name]](path)
    expect_null(
      grDevices::dev.list(),
      label = paste0("the devices after ", name, "()")
    )
    # close a stray device, so it cannot hide the next one
    grDevices::graphics.off()
    expect_gt(file.size(path), 0, label = paste0("the PDF of ", name, "()"))
    unlink(path)
  }
})

test_that("a figure that refuses its input opens no device and no file", {
  # the first thing each function checks, so a device opened earlier shows
  refused <- list(
    tutplot_cstump = list("no tree"),
    tutplot_gini = list(x_seq = "no proportion"),
    tutplot_updatefactor = list(alpha = "no weight"),
    tutplot_modelweight = list(eta = "no rate"),
    tutplot_weightupdate = list("no data"),
    tutplot_importance = list("no gauge"),
    tutplot_logoscheme = list(character()),
    tutplot_gridscheme = list(character()),
    tutplot_logocv = list("no result"),
    tutplot_benchmark = list("no benchmark"),
    tutplot_boundary = list("no model", altmext),
    tutplot_boundaries = list("no model", list(altmext, altmext))
  )
  expect_setequal(names(refused), list_exported_figures())
  expect_null(grDevices::dev.list(), label = "the devices open at the start")
  grDevices::graphics.off()

  for (name in names(refused)) {
    path <- tempfile(fileext = ".pdf")
    expect_error(
      do.call(name, c(refused[[name]], list(file = path))),
      label = paste0(name, "()")
    )
    expect_null(
      grDevices::dev.list(),
      label = paste0("the devices after ", name, "()")
    )
    grDevices::graphics.off()
    expect_false(file.exists(path), label = paste0("a file after ", name, "()"))
    unlink(path)
  }
})

test_that("`extra` reaches rpart.plot()", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")

  f102 <- tempfile(fileext = ".pdf")
  f100 <- tempfile(fileext = ".pdf")
  on.exit(unlink(c(f102, f100)), add = TRUE)

  tutplot_cstump(stump(), file = f102, extra = 102)
  tutplot_cstump(stump(), file = f100, extra = 100)

  # 102 prints the counts behind each node, 100 prints percentages only
  expect_match(read_pdf_text(f102), "62 / 89", fixed = TRUE)
  expect_no_match(read_pdf_text(f100), "62 / 89", fixed = TRUE)
})

test_that("tutplot_cstump() refuses something that is not an rpart fit", {
  expect_error(tutplot_cstump(altmext_splits$train), "rpart object")
})

test_that("tutplot_cstump() draws labels and title-case classes", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  f <- tempfile(fileext = ".pdf")
  g <- tempfile(fileext = ".pdf")
  on.exit(unlink(c(f, g)), add = TRUE)

  fit <- stump()
  facts <- tutplot_cstump(
    fit,
    labels = c(power.o = "Power", n.o = "Sample Size"),
    file = f
  )
  drawn <- read_pdf_text(f)
  expect_match(drawn, "Power <", fixed = TRUE, useBytes = TRUE)
  expect_no_match(drawn, "power.o", fixed = TRUE, useBytes = TRUE)
  expect_match(drawn, "Failure", fixed = TRUE, useBytes = TRUE)
  expect_match(drawn, "Success", fixed = TRUE, useBytes = TRUE)
  expect_no_match(drawn, "failure", fixed = TRUE, useBytes = TRUE)

  # the facts describe the fit as given, not the drawn copy
  expect_identical(facts$fit, fit)
  expect_identical(facts$variable, "power.o")
  expect_equal(round(facts$cutpoint, 4), 0.927)
  expect_equal(unname(facts$leaves), c(89, 52))

  # without labels the names stay as typed; the classes are title case anyway
  tutplot_cstump(fit, file = g)
  plain <- read_pdf_text(g)
  expect_match(plain, "power.o <", fixed = TRUE, useBytes = TRUE)
  expect_match(plain, "Failure", fixed = TRUE, useBytes = TRUE)
  expect_no_match(plain, "failure", fixed = TRUE, useBytes = TRUE)
})

test_that("a label keeps the rounded cutpoint of a whole-number split", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  f <- tempfile(fileext = ".pdf")
  g <- tempfile(fileext = ".pdf")
  on.exit(unlink(c(f, g)), add = TRUE)

  # n.o is a count, so rpart.plot() rounds its cutpoint; renaming the variable
  # inside the fit would hide it from the data and print 131.5 instead
  fit <- stump(replicate ~ n.o)
  tutplot_cstump(fit, file = f)
  tutplot_cstump(fit, labels = c(n.o = "Sample Size"), file = g)
  read_cutpoint <- function(path) {
    sub(".*< ([0-9.]+).*", "\\1", read_pdf_text(path), useBytes = TRUE)
  }

  expect_match(read_pdf_text(g), "Sample Size <", fixed = TRUE, useBytes = TRUE)
  expect_identical(read_cutpoint(g), read_cutpoint(f))
  expect_no_match(read_cutpoint(f), ".", fixed = TRUE)
})

test_that("a label replaces the variable's name in the split drawn", {
  # read off the display list, so this runs where pdftotext is missing
  read_split <- function(labels) {
    drawn <- record_calls(tutplot_cstump(
      stump(replicate ~ n.o),
      labels = labels
    ))
    find_calls(drawn$calls, "C_text")[[1]][[3]][1]
  }
  plain <- read_split(NULL)
  expect_match(plain, "^n\\.o < [0-9]+$")
  expect_identical(
    read_split(c(n.o = "Sample Size")),
    sub("n.o", "Sample Size", plain, fixed = TRUE)
  )
})

test_that("tutplot_cstump() refuses labels it cannot draw", {
  expect_error(
    tutplot_cstump(stump(), labels = list(power.o = quote(italic(P)))),
    "plain text only"
  )
  expect_error(
    tutplot_cstump(stump(), labels = c(p_value.o = "p Value")),
    "not in `fit`: p_value.o"
  )
  expect_error(tutplot_cstump(stump(), labels = "Power"), "must be named")
})

test_that("tutplot_cstump() tags its branches Yes and No, upright", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  skip_if_not(nzchar(Sys.which("pdffonts")), "pdffonts not available")
  paths <- c(tempfile(fileext = ".pdf"), tempfile(fileext = ".pdf"))
  on.exit(unlink(paths), add = TRUE)

  # the node labels both printed stumps use
  tutplot_cstump(stump(), extra = 102, file = paths[1])
  tutplot_cstump(stump(), extra = 100, file = paths[2])
  for (path in paths) {
    drawn <- read_pdf_text(path)
    expect_match(drawn, "\\bYes\\b", perl = TRUE, useBytes = TRUE)
    expect_match(drawn, "\\bNo\\b", perl = TRUE, useBytes = TRUE)
    expect_no_match(drawn, "\\b(yes|no)\\b", perl = TRUE, useBytes = TRUE)
    # rpart.plot() sets the tags in italic unless told otherwise
    expect_false(any(grepl("Oblique", read_pdf_fonts(path), useBytes = TRUE)))
  }
})

test_that("tutplot_gini() returns the curve Figure 4's caption describes", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  gini <- tutplot_gini()

  # "highest when the classes are equally represented ... proportion 0.5"
  expect_equal(gini$peak, 0.5)
  expect_equal(max(gini$y), 0.5)
  # "zero if there are only instances of one type"
  expect_equal(gini$y[gini$x == 1], 0)
  # and symmetric about the peak, which is what makes it read as a hill
  expect_equal(gini$y[gini$x == 0.2], gini$y[gini$x == 0.8])
})

test_that("tutplot_gini() takes no data and leaves par() as it found it", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  keys <- c("mar", "mgp", "tcl", "cex.axis", "bty", "las")
  before <- graphics::par(keys)
  tutplot_gini()
  expect_identical(graphics::par(keys), before)

  # every argument has a default, so the figure needs nothing from the caller
  expect_true(all(nzchar(sapply(formals(tutplot_gini), deparse))))
})

test_that("tutplot_gini() honors `x_seq`", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  coarse <- tutplot_gini(x_seq = seq(0, 1, by = 0.25))

  expect_identical(coarse$x, seq(0, 1, by = 0.25))
  # the closed form still holds at the ends and the peak
  expect_equal(coarse$y[coarse$x == 0], 0)
  expect_equal(coarse$y[coarse$x == 1], 0)
  expect_equal(coarse$peak, 0.5)
  # and the default is untouched by having asked for something else
  expect_identical(tutplot_gini()$x, seq(0.01, 1, by = 0.01))
})

test_that("tutplot_gini() rejects an x_seq that is not a proportion", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_error(tutplot_gini(x_seq = c(0.5, 1.5)), "between 0 and 1")
  expect_error(tutplot_gini(x_seq = c(-0.1, 0.5)), "between 0 and 1")
  expect_error(tutplot_gini(x_seq = "half"))
})

test_that("tutplot_gini() honors `lwd`, for the curve only", {
  thin <- record_calls(tutplot_gini(lwd = 1))$calls
  thick <- record_calls(tutplot_gini(lwd = 6))$calls

  changed <- which(!mapply(identical, thin, thick))
  expect_length(changed, 1L)
  curve <- list(thin[[changed]], thick[[changed]])
  expect_identical(curve[[1]][[1]]$name, "C_plotXY")
  expect_identical(curve[[1]][[3]], "l")
  # C_plotXY takes `lwd` 8th
  expect_identical(c(curve[[1]][[9]], curve[[2]][[9]]), c(1, 6))
  expect_identical(curve[[1]][-9], curve[[2]][-9])
})

test_that("tutplot_updatefactor() evaluates both points from the curve's own alpha", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  uf <- tutplot_updatefactor()

  # the defect this replaced drew the left points at fixed heights, whatever
  # the curve's alpha -- markers that missed their own curves. The pins are
  # the default curves at 0.7, 0.499 and 0.3
  expect_equal(uf$wrong, exp(uf$alpha))
  expect_equal(round(uf$wrong, 4), c(2.0138, 1.6471, 1.3499))
  expect_equal(uf$correct, exp(-uf$alpha))
})

test_that("tutplot_updatefactor() shows what its caption claims", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  uf <- tutplot_updatefactor()

  # "classified correctly ... the weight is reduced in the next iteration"
  expect_true(all(uf$correct < 1))
  # "in the case of a misclassification ... the weight increases"
  expect_true(all(uf$wrong > 1))
})

test_that("tutplot_updatefactor() generalizes past three curves", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  four <- tutplot_updatefactor(
    alpha = c(0.8, 0.6, 0.4, 0.2),
    ylim = c(0.2, 2.6)
  )

  expect_length(four$alpha, 4)
  expect_length(four$wrong, 4)
  # pch is recycled rather than erroring on the shorter default
  expect_equal(four$wrong, exp(c(0.8, 0.6, 0.4, 0.2)))
})

test_that("tutplot_updatefactor() validates alpha and writes nothing by default", {
  wd <- local_empty_dir()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_error(tutplot_updatefactor(alpha = "big"))
  tutplot_updatefactor()
  expect_identical(list.files(wd), character(0))
})

test_that("Figure 7 draws one point shape, told apart by color alone", {
  expect_identical(eval(formals(tutplot_updatefactor)$pch), 20)

  out <- record_column(tutplot_updatefactor())
  # the end points: two per curve, at chi = 1 and chi = -1, drawn first as
  # their ring and then as their fill
  ends <- Filter(
    \(call) identical(call[[3]], "p") && identical(call[[2]]$x, c(1, -1)),
    find_calls(out$calls, "C_plotXY")
  )
  expect_length(ends, 6)
  expect_identical(vapply(ends, \(call) call[[4]], numeric(1)), rep(20, 6))
  fills <- vapply(ends[c(FALSE, TRUE)], \(call) call[[6]], character(1))
  expect_false(anyDuplicated(fills) > 0)
})

test_that("Figure 7 rings its end points and keys at an unchanged size", {
  colors <- viridisLite::viridis(3, end = tutplot_opts$viridis_end)
  out <- record_column(tutplot_updatefactor())
  marks <- read_marks(out$calls)
  ends <- marks[abs(marks$x) == 1, ]
  keys <- marks[abs(marks$x) != 1, ]

  # the ring in the darkened color, at the full size, then the fill. At this
  # text size symbol 20 has a radius of 1.35 pt at a `cex` of 1, so a ring of
  # 0.3 line widths, 0.225 pt, takes a sixth
  expect_identical(ends$col, rep(c(rbind(darken(colors), colors)), each = 2))
  expect_equal(ends$cex, rep(rep(c(2, 2 - 1 / 6), each = 2), 3))
  expect_identical(keys$col, c(darken(colors), colors))
  expect_equal(keys$cex, rep(c(0.9, 0.9 - 1 / 6), each = 3))

  # each key's dot sits in the middle of its line, which keeps the curve's color
  lines <- find_calls(out$calls, "C_segments")[[1]]
  expect_equal(keys$x, rep((lines[[2]] + lines[[4]]) / 2, 2))
  expect_equal(keys$y, rep(lines[[3]], 2))
  expect_identical(lines$col, colors)
})

test_that("Figure 7 draws its key dots above the panel, uncut", {
  out <- record_column(tutplot_updatefactor())
  keys <- Filter(
    \(call) identical(call[[3]], "p") && length(call[[2]]$x) == 3L,
    find_calls(out$calls, "C_plotXY")
  )
  # the ring and the fill of the three keys lie in the top margin, where a
  # call without `xpd = NA` draws nothing
  expect_length(keys, 2L)
  top <- find_calls(out$calls, "C_plot_window")[[1]][[3]][2]
  for (call in keys) {
    expect_true(all(call[[2]]$y > top))
    expect_identical(call$xpd, NA)
  }
})

test_that("Figure 7 rings solid symbols only", {
  colors <- viridisLite::viridis(3, end = tutplot_opts$viridis_end)
  # open, crossed, hollow, and a letter: once each, in the curve's color
  for (pch in list(1, 4, 21, "a")) {
    marks <- read_marks(record_column(tutplot_updatefactor(pch = pch))$calls)
    expect_identical(marks$col, c(rep(colors, each = 2), colors))
    expect_identical(marks$cex, rep(c(2, 0.9), c(6, 3)))
  }
  # side by side: a square, a circle, and a triangle
  marks <- read_marks(
    record_column(tutplot_updatefactor(pch = c(15, 1, 17)))$calls
  )
  rings <- marks[marks$col %in% darken(colors), ]
  expect_setequal(rings$pch, c(15, 17))
  expect_identical(sum(marks$pch == 1), 3L)
})

test_that("draw_outlined_points() draws a ring of one width", {
  read_cex <- function(pch, panel_cex = 1) {
    drawn <- record_calls({
      graphics::plot.new()
      graphics::par(cex = panel_cex)
      draw_outlined_points(0.5, 0.5, pch = pch, cex = 2, colors = "#FDE725")
    })
    read_marks(drawn$calls)$cex
  }
  # at R's default text size symbol 19 has a radius of 2.7 pt at a `cex` of 1,
  # so 0.3 line widths, 0.225 pt, take a twelfth. A shape with its sides closer
  # to the center needs more: the triangle, the diamond, and the small symbol 20
  shrinkage <- c(1, 1, 1 / 0.78, sqrt(2), 1, 3 / 2) / 12
  for (i in seq_along(shrinkage)) {
    expect_equal(read_cex(14 + i), c(2, 2 - shrinkage[i]))
  }
  # in a panel with symbols half as large, the ring keeps its width
  expect_equal(read_cex(19, panel_cex = 0.5), c(2, 2 - 2 / 12))
})

test_that("Figure 7's legend names the tutorial's curves without numbers", {
  out <- record_column(tutplot_updatefactor())
  words <- expression("Larger" ~ alpha[t], alpha[1], "Smaller" ~ alpha[t])

  expect_identical(out$value$legend, words)
  # and the legend draws them
  texts <- lapply(find_calls(out$calls, "C_text"), \(call) call[[3]])
  expect_identical(texts, list(words))

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  # the tutorial's call, its numbers typed out, and its first stump's weight
  # unrounded: compared at the three digits the default keeps
  alp1 <- run_round_one(altmext_splits$train)$alpha
  expect_identical(
    tutplot_updatefactor(alpha = c(0.7, 0.499, 0.3))$legend,
    words
  )
  expect_identical(
    tutplot_updatefactor(alpha = c(0.7, alp1, 0.3))$legend,
    words
  )
})

test_that("Figure 7's legend shows the numbers for any other alpha", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  others <- list(
    # not the first stump's weight, at three digits
    c(0.8, 0.5, 0.2),
    c(0.7, 0.498, 0.3),
    # not decreasing
    c(0.3, 0.499, 0.7),
    c(0.7, 0.499, 0.499),
    # not three
    c(0.7, 0.499),
    c(0.8, 0.7, 0.499, 0.3)
  )
  for (alp in others) {
    legend <- tutplot_updatefactor(alpha = alp, ylim = c(0.2, 2.6))$legend
    expect_identical(
      vapply(legend, deparse1, character(1)),
      paste0("alpha[t] * \" = \" * \"", vapply(alp, format, ""), "\"")
    )
  }
})

test_that("Figure 7's legend spaces its keys evenly, centered on the panel", {
  # the label widths, the panel's scale and its middle, read while the legend
  # draws
  real_legend <- draw_legend
  seen <- NULL
  local_mocked_bindings(
    draw_legend = function(labels, cex = 1, ...) {
      seen <<- list(
        widths = graphics::strwidth(labels, units = "user", cex = cex),
        pt = 72 * graphics::par("pin")[1] / diff(graphics::par("usr")[1:2]),
        middle = mean(graphics::par("usr")[1:2])
      )
      real_legend(labels, cex = cex, ...)
    }
  )
  out <- record_column(tutplot_updatefactor())

  # one segments() call draws the three keys, one text() call the labels,
  # left aligned
  keys <- find_calls(out$calls, "C_segments")
  expect_length(keys, 1)
  key_lft <- keys[[1]][[2]]
  key_rgt <- keys[[1]][[4]]
  label_lft <- find_calls(out$calls, "C_text")[[1]][[2]]$x
  label_rgt <- label_lft + seen$widths
  own_label <- (label_lft - key_rgt) * seen$pt
  label_before <- (key_lft[-1] - label_rgt[-3]) * seen$pt

  expect_true(all(own_label > 0))
  expect_equal(label_before, own_label[-1])
  # what it draws, from the first key's left end to the last label's right
  # end, is centered on the panel, to a hundredth of a point
  drawn_middle <- (min(key_lft) + max(label_rgt)) / 2
  expect_lt(abs(drawn_middle - seen$middle) * seen$pt, 0.01)
})

test_that("Figure 7 names its six factors and 1 on the y-axis, with no grid", {
  out <- record_column(tutplot_updatefactor())
  uf <- out$value

  expect_equal(uf$ticks$at, sort(c(uf$correct, uf$wrong, 1)))
  expect_identical(
    uf$ticks$labels,
    c("0.50", "0.61", "0.74", "1", "1.35", "1.65", "2.01")
  )
  y_axes <- find_y_axes(out$calls)
  expect_length(y_axes, 1)
  expect_identical(y_axes[[1]][[3]], uf$ticks$at)
  expect_identical(y_axes[[1]][[4]], uf$ticks$labels)
  expect_identical(y_axes[[1]]$las, 1)

  # the only line across the panel is the dashed one at 1: no grid. abline()
  # records `a`, `b`, `h`, `v` in that order
  ablines <- find_calls(out$calls, "C_abline")
  expect_length(ablines, 1)
  expect_identical(ablines[[1]][[4]], 1)
  expect_null(ablines[[1]][[5]])
  # no line from a point to its tick: the only segments are the legend's
  # keys, above the panel
  ylim <- eval(formals(tutplot_updatefactor)$ylim)
  segments <- find_calls(out$calls, "C_segments")
  expect_gt(length(segments), 0)
  for (call in segments) {
    expect_true(all(c(call[[3]], call[[5]]) > ylim[2]))
  }
})

test_that("Figure 7's tick labels are the size of Figure 3's", {
  # the y-axis call that sets its own label size; the boundary figure's has
  # no positions, so find_y_axes() would miss it
  axis_cex <- function(out) {
    sized <- Filter(
      \(call) identical(call[[2]], 2) && !is.null(call$cex.axis),
      find_calls(out$calls, "C_axis")
    )
    sized[[1]]$cex.axis
  }
  factor_cex <- axis_cex(record_column(tutplot_updatefactor()))
  boundary <- record_calls(
    tutplot_boundary(stump(), data = altmext_splits$train, resolution = 20),
    width = tutplot_opts$full[["width"]],
    height = tutplot_opts$full[["height"]],
    pointsize = tutplot_opts$pointsize
  )
  boundary_cex <- axis_cex(boundary)

  # both figures print at the same pointsize, so cex compares their points
  expect_identical(
    eval(formals(tutplot_updatefactor)$pointsize),
    eval(formals(tutplot_boundary)$pointsize)
  )
  expect_identical(factor_cex, tutplot_opts$cex_axis)
  expect_identical(boundary_cex, tutplot_opts$cex_axis)
})

test_that("Figure 7 falls back to ordinary ticks, still without a grid", {
  # the dashed line at 1 is the only abline() call; a grid would be another
  expect_fallback <- function(out) {
    expect_null(out$value$ticks)
    expect_length(find_y_axes(out$calls), 0)
    ablines <- find_calls(out$calls, "C_abline")
    expect_length(ablines, 1)
    expect_identical(ablines[[1]][[4]], 1)
    expect_null(ablines[[1]][[5]])
  }

  # more than three curves
  expect_fallback(record_column(tutplot_updatefactor(
    alpha = c(0.8, 0.6, 0.4, 0.2),
    ylim = c(0.2, 2.6)
  )))
  # labels that would collide: 0.50 and 0.50
  expect_fallback(record_column(tutplot_updatefactor(
    alpha = c(0.7, 0.69, 0.3)
  )))

  # the two rules are separate: numbers in the legend, names on the axis.
  # The top factor, 2.23, lies past `ylim` but on the panel, so it is named
  other <- record_column(tutplot_updatefactor(alpha = c(0.8, 0.5, 0.2)))
  expect_identical(
    other$value$ticks$labels,
    c("0.45", "0.61", "0.82", "1", "1.22", "1.65", "2.23")
  )
})

test_that("tutplot_modelweight() shows what its caption claims", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  imp <- tutplot_modelweight()
  finite <- is.finite(imp$weight[, 1])

  # "the better a stump performs, the larger its weight"
  for (i in seq_along(imp$eta)) {
    col <- imp$weight[finite, i]
    expect_false(is.unsorted(col))
  }
  # chance performance earns no weight at all
  expect_equal(imp$weight[imp$performance == 0.5, ], rep(0, 3))
  # "the learning rate scales the weight": at any fixed performance the
  # weight is proportional to it
  at <- which(round(imp$performance, 3) == 0.9)
  expect_equal(
    imp$weight[at, ] / imp$weight[at, 1],
    imp$eta / imp$eta[1]
  )
})

test_that("tutplot_modelweight() sizes its panel from every curve", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # the default range is unchanged: descending eta means curve 1 is the widest
  imp <- tutplot_modelweight()
  expect_equal(round(max(imp$weight[is.finite(imp$weight)]), 3), 2.647)

  # ascending eta used to clip, because R sized the panel from curve 1 alone
  up <- tutplot_modelweight(eta = c(0.1, 1))
  usr <- graphics::par("usr")
  tallest <- max(up$weight[is.finite(up$weight)])
  expect_gte(usr[4], tallest)
})

test_that("tutplot_modelweight() validates eta and writes nothing by default", {
  wd <- local_empty_dir()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_error(tutplot_modelweight(eta = "fast"))
  tutplot_modelweight()
  expect_identical(list.files(wd), character(0))
})

test_that("tutplot_weightupdate() derives the misclassified set from the weights", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  w <- tutplot_weightupdate()

  # the algebra, checked rather than trusted: recompute the round the long way
  # the reviewer metrics only -- on the full frame `eid` identifies every row,
  # so the learner would be perfect and nothing would ever be reweighted
  voinms <- c("power.o", "effect_size.o", "n.o", "p_value.o", "replicate")
  trn <- altmext_splits$train[, voinms]
  y <- trn$replicate
  d1 <- rep(1, nrow(trn)) / nrow(trn)
  h1 <- rpart::rpart(
    replicate ~ .,
    data = trn,
    method = "class",
    maxdepth = 1,
    maxsurrogate = 0,
    weights = d1
  )
  y_rtr <- predict(h1, newdata = trn, type = "class")

  # the figure marks no misclassified point; they are the dots that moved up
  grew <- which((w$d2 > w$d1)[seq_len(w$n)])
  expect_identical(grew, which((y_rtr != y)[seq_len(w$n)]))
  # what the caption states: 9 of the first 25 were misclassified
  expect_length(grew, 9)
})

test_that("tutplot_weightupdate() shows the mechanism its caption describes", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  w <- tutplot_weightupdate()
  missed <- w$d2 > w$d1

  # a missed point gets more important, a hit gets less
  expect_true(all(w$d2[missed] > w$d1[missed]))
  expect_true(all(w$d2[!missed] < w$d1[!missed]))
  # and both are still distributions
  expect_equal(sum(w$d1), 1)
  expect_equal(sum(w$d2), 1)
})

test_that("tutplot_weightupdate() takes its own weights and honors n", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  ten <- tutplot_weightupdate(n = 10)
  expect_identical(ten$n, 10)
  # one class and one color per point drawn, not per row
  expect_length(ten$class, 10)
  expect_length(ten$fill, 10)

  # weights supplied directly, no model in sight; one per row of `data`
  rws <- altmext_splits$train[1:10, ]
  d1 <- rep(0.1, 10)
  d2 <- c(rep(0.05, 8), 0.3, 0.3)
  own <- tutplot_weightupdate(data = rws, d1 = d1, d2 = d2, n = 10)
  expect_identical(own$d1, d1)
  expect_identical(own$d2, d2)
  expect_identical(which(own$d2 > own$d1), c(9L, 10L))

  expect_error(
    tutplot_weightupdate(data = rws, d1 = rep(0.1, 10), d2 = rep(0.1, 9)),
    "same length"
  )
})

test_that("run_round_one() reproduces the tutorial's D1 and D2", {
  trn <- altmext_splits$train
  r <- run_round_one(trn)

  expect_equal(r$d1, rep(1, nrow(trn)) / nrow(trn))
  expect_equal(sum(r$d2), 1)
  # alpha is positive, which is what makes a missed point grow
  expect_gt(r$alpha, 0)
})

test_that("tutplot_modelweight() marks the reader's own learner exactly", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # the tutorial's own numbers, Listings 21-22 recomputed independently
  voinms <- c("power.o", "effect_size.o", "n.o", "p_value.o", "replicate")
  trn <- altmext_splits$train[, voinms]
  y <- trn$replicate
  d1 <- rep(1, nrow(trn)) / nrow(trn)
  h1 <- rpart::rpart(
    replicate ~ .,
    data = trn,
    method = "class",
    maxdepth = 1,
    weights = d1
  )
  y_rtr <- predict(h1, newdata = trn, type = "class")
  perf <- sum(d1 * (y_rtr == y))
  alp1 <- 1 / 2 * log(perf / (1 - perf)) * 1

  marked <- tutplot_modelweight(marked_perf = perf)

  expect_equal(marked$alpha, alp1)
  # the caption's model weight, and four decimals as a regression check
  expect_equal(round(marked$alpha, 3), 0.499)
  expect_equal(round(marked$alpha, 4), 0.4986)
})

test_that("the mark sits on the curve it belongs to", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # for a marked_eta that is one of the drawn curves, the marked weight must
  # equal that curve's value there -- it cannot float off its own line
  for (e in c(1, 0.5, 0.1)) {
    m <- tutplot_modelweight(marked_perf = 0.8, marked_eta = e)
    expect_equal(m$alpha, 1 / 2 * log(0.8 / 0.2) * e)
  }
  # and it moves when the learner does
  a <- tutplot_modelweight(marked_perf = 0.6)$alpha
  b <- tutplot_modelweight(marked_perf = 0.9)$alpha
  expect_lt(a, b)
})

test_that("no mark leaves the figure exactly as it was", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # NA asks for no mark; NULL, the default, marks the tutorial's stump
  plain <- tutplot_modelweight(marked_perf = NA)
  marked <- tutplot_modelweight(marked_perf = 0.75)

  expect_null(plain$alpha)
  expect_identical(plain$weight, marked$weight)
  expect_identical(plain$performance, marked$performance)
})

test_that("tutplot_modelweight() refuses a mark it could not draw", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # worse than chance: the weight is negative and off the panel
  expect_error(tutplot_modelweight(marked_perf = 0.3), "must be one value")
  # perfect: the weight is infinite
  expect_error(tutplot_modelweight(marked_perf = 1), "must be one value")
  expect_error(
    tutplot_modelweight(marked_perf = c(0.6, 0.8)),
    "must be one value"
  )
  expect_error(tutplot_modelweight(marked_perf = "good"))
})

test_that("the tutorial's eta merge cannot duplicate or drop a curve", {
  # the expression the `figure-6` chunk runs, tested as such. A bare
  # `c(eta, 0.5, 0.1)` draws 0.5 twice for `eta = 0.5` and loses the unshrunk
  # curve for any rate that is not one of the three
  merge <- function(eta) sort(unique(c(eta, 1, 0.5, 0.1)), decreasing = TRUE)

  for (e in c(1, 0.5, 0.1, 0.75, 2)) {
    etas <- merge(e)
    expect_false(anyDuplicated(etas) > 0)
    # the reference curve survives, and so does the reader's own rate
    expect_true(1 %in% etas)
    expect_true(e %in% etas)
    # descending, so the palette runs with the rate
    expect_identical(etas, sort(etas, decreasing = TRUE))
  }

  # a rate already among the three folds in; anything else adds a fourth
  expect_identical(merge(1), c(1, 0.5, 0.1))
  expect_identical(merge(0.5), c(1, 0.5, 0.1))
  expect_identical(merge(0.75), c(1, 0.75, 0.5, 0.1))
})

test_that("a duplicated eta draws the same curve twice, silently", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # pins what the unmerged call used to do: no error, no warning, two identical
  # columns and a doubled legend entry. A guard inside the function would be a
  # deliberate change, and this is what would catch it
  dup <- expect_silent(tutplot_modelweight(eta = c(0.5, 0.5, 0.1)))
  expect_identical(dup$weight[, 1], dup$weight[, 2])
})

test_that("Figure 6 draws solid curves, told apart by color alone", {
  # the curves lines() draws, type "l"; the legend keys are segments
  draw_curves <- function(...) {
    out <- record_column(tutplot_modelweight(...))
    Filter(\(call) identical(call[[3]], "l"), find_calls(out$calls, "C_plotXY"))
  }
  read_lty <- function(curves) vapply(curves, \(call) call[[5]], numeric(1))
  read_col <- function(curves) vapply(curves, \(call) call[[6]], character(1))

  # one solid line type, recycled over however many curves `eta` gives
  expect_identical(eval(formals(tutplot_modelweight)$lty), 1)
  curves <- draw_curves()
  expect_length(curves, 3)
  expect_identical(read_lty(curves), c(1, 1, 1))
  expect_false(anyDuplicated(read_col(curves)) > 0)
  expect_identical(
    read_lty(draw_curves(eta = c(1, 0.75, 0.5, 0.1))),
    c(1, 1, 1, 1)
  )

  # the argument stays, so a caller can still vary the line type
  expect_identical(read_lty(draw_curves(lty = c(1, 2, 4))), c(1, 2, 4))
})

test_that("the spliced call marks the reader's own alpha", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # `perf` and `eta` as Listings 21 and 22 leave them
  perf <- 0.82
  eta <- 0.75
  etas <- sort(unique(c(eta, 1, 0.5, 0.1)), decreasing = TRUE)

  imp <- tutplot_modelweight(eta = etas, marked_perf = perf, marked_eta = eta)
  expect_equal(imp$alpha, 1 / 2 * log(perf / (1 - perf)) * eta)
  # the marked rate is one of the drawn curves, so the crosshair sits on a line
  expect_true(eta %in% imp$eta)
})

test_that("tutplot_weightupdate() reads the class from `data`, not a chi", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # the class colors the dots, so no argument says which points were missed
  expect_false("chi" %in% names(formals(tutplot_weightupdate)))
  # no message to match: R translates its own "unused argument"
  expect_error(tutplot_weightupdate(chi = rep(1, 141)))

  # the class comes from the `replicate` column, as a two-class outcome
  trn <- altmext_splits$train
  expect_error(
    tutplot_weightupdate(data = trn[, names(trn) != "replicate"]),
    "`replicate` column"
  )
  three <- trn
  three$replicate <- factor(rep(c("a", "b", "c"), length.out = nrow(trn)))
  expect_error(tutplot_weightupdate(data = three), "two levels")
})

test_that("d1 and d2 need one value per row of `data`, in row order", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  rws <- altmext_splits$train[1:10, ]

  # ten weights for the 141 rows of the default data: whose class is whose?
  expect_error(
    tutplot_weightupdate(d1 = rep(0.1, 10), d2 = rep(0.1, 10)),
    "one value per row of `data`"
  )
  expect_error(
    tutplot_weightupdate(data = rws, d1 = rep(0.1, 11), d2 = rep(0.1, 11)),
    "one value per row of `data`"
  )
  # a missing one is computed from `data`: 141 weights against the 10 given
  expect_error(
    tutplot_weightupdate(d1 = rep(0.1, 10)),
    "same length"
  )

  # row order: the class of row i colors the dots of weight i
  reordered <- rws[10:1, ]
  flipped <- tutplot_weightupdate(
    data = reordered,
    d1 = rep(0.1, 10),
    d2 = rep(0.1, 10),
    n = 10
  )
  expect_identical(flipped$class, as_binary(reordered$replicate))
})

test_that("both dots of a point take its observed class, as in Figure 3", {
  out <- record_column(tutplot_weightupdate())
  w <- out$value
  palette <- viridisLite::viridis(2)
  observed <- as_binary(altmext_splits$train$replicate)[1:25]

  expect_identical(w$class, observed)
  # failure purple, success yellow, as tutplot_boundary() fills them; full
  # color, so a misclassified point is not drawn paler
  expect_identical(w$fill, palette[observed + 1])
  expect_identical(w$ring, darken(w$fill))
  expect_identical(
    w$fill,
    style_points(observed, rep(FALSE, 25), palette)$fill
  )

  # the two points() calls, d1 and d2, draw these fills and rings
  dots <- Filter(
    \(call) identical(call[[4]], 21) && length(call[[2]]$x) == 25,
    find_calls(out$calls, "C_plotXY")
  )
  expect_length(dots, 2)
  for (call in dots) {
    expect_identical(call[[7]], w$fill)
    expect_identical(call[[6]], w$ring)
  }
  expect_identical(dots[[1]][[2]]$y, w$d1[1:25])
  expect_identical(dots[[2]][[2]]$y, w$d2[1:25])
  # and no horizontal reference line
  expect_length(find_calls(out$calls, "C_abline"), 0)
})

test_that("Figure 8's legend names the classes as the boundary legend does", {
  out <- record_column(tutplot_weightupdate())
  w <- out$value

  # the boundary figure's rule: the levels in title case, the second first
  expect_identical(w$legend, c("Success", "Failure"))
  expect_identical(
    w$legend,
    rev(tools::toTitleCase(levels(altmext_splits$train$replicate)))
  )
  # the only text drawn: no key for D1 and D2
  texts <- lapply(find_calls(out$calls, "C_text"), \(call) call[[3]])
  expect_identical(texts, list(c("Success", "Failure")))
  # each key in its class's fill, so the labels cannot swap colors
  palette <- viridisLite::viridis(2)
  keys <- Filter(
    \(call) length(call[[2]]$x) == 2 && all(call[[4]] == 21),
    find_calls(out$calls, "C_plotXY")
  )
  expect_length(keys, 1)
  expect_identical(keys[[1]][[7]], rev(palette))
})

test_that("Figure 8 rings each dot thinly in its own darkened color", {
  out <- record_column(tutplot_weightupdate())
  w <- out$value
  # both classes are among the points drawn
  expect_setequal(w$class, c(0L, 1L))

  # not the white ring Figure 3 gives purple dots: it vanishes on the white
  # panel, and the dot looks smaller than its weight
  rings <- ifelse(w$class == 1L, "#B6A61A", "#30003C")
  dots <- Filter(
    \(call) identical(call[[4]], 21) && length(call[[2]]$x) == 25,
    find_calls(out$calls, "C_plotXY")
  )
  expect_length(dots, 2)
  # C_plotXY takes `col` 5th and `lwd` 8th
  for (call in dots) {
    expect_identical(call[[6]], rings)
    expect_identical(call[[9]], 0.3)
  }
  # and the legend keys, so a key matches the dots it names
  keys <- Filter(
    \(call) length(call[[2]]$x) == 2 && all(call[[4]] == 21),
    find_calls(out$calls, "C_plotXY")
  )
  expect_length(keys, 1)
  expect_identical(keys[[1]][[6]], c("#B6A61A", "#30003C"))
  expect_identical(keys[[1]][[9]], c(0.3, 0.3))
})

test_that("Figure 8 sizes each bubble by area and by `scaling`", {
  read_sizes <- function(...) {
    out <- record_column(tutplot_weightupdate(...))
    dots <- Filter(
      \(call) identical(call[[4]], 21) && length(call[[2]]$x) == 25,
      find_calls(out$calls, "C_plotXY")
    )
    list(value = out$value, d1 = dots[[1]][[8]], d2 = dots[[2]][[8]])
  }
  sizes <- read_sizes()
  weights <- sizes$value
  # a point at its starting weight draws at `scaling`; one with four times the
  # weight would draw at twice the diameter, so at four times the area
  expect_equal(sizes$d1, rep(1.5, 25))
  expect_equal(sizes$d2, 1.5 * sqrt(weights$d2 / weights$d1)[1:25])
  expect_equal(read_sizes(scaling = 3)$d2, 2 * sizes$d2)
})

test_that("the boundary figure keeps its white ring on purple dots", {
  trn <- altmext_splits$train
  palette <- viridisLite::viridis(2)
  fit <- stump()
  out <- record_calls(tutplot_boundary(fit, data = trn, resolution = 20))
  drawn <- Filter(
    \(call) length(call[[2]]$x) == nrow(trn),
    find_calls(out$calls, "C_plotXY")
  )
  expect_length(drawn, 1)
  drawn <- drawn[[1]]

  # in drawing order, misclassified first; their rings are paler, so only the
  # correctly classified points carry the plain ring
  wrong <- find_misclassified(fit, trn, "replicate")
  in_order <- order(!wrong)
  cls <- as_binary(trn$replicate)[in_order]
  purple <- !wrong[in_order] & cls == 0L
  yellow <- !wrong[in_order] & cls == 1L
  # on the colored regions a white ring shows, so Figure 3 keeps it
  expect_identical(unique(drawn[[7]][purple]), palette[1])
  expect_identical(unique(drawn[[6]][purple]), "white")
  expect_identical(unique(drawn[[6]][yellow]), "grey15")
})

test_that("Figure 8 names zero and each weight drawn on its y-axis", {
  out <- record_column(tutplot_weightupdate())
  w <- out$value

  # after round one: the initial 1/141 and the two weights it becomes
  expect_identical(
    w$ticks$at,
    c(0, sort(unique(c(w$d1[1:25], w$d2[1:25]))))
  )
  expect_identical(w$ticks$labels, c("0", "0.0049", "0.0071", "0.0132"))
  y_axes <- find_y_axes(out$calls)
  expect_length(y_axes, 1)
  expect_identical(y_axes[[1]][[3]], w$ticks$at)
  expect_identical(y_axes[[1]][[4]], w$ticks$labels)
  # horizontal, so strheight() measures what can collide
  expect_identical(y_axes[[1]]$las, 1)

  # the top stays at the largest weight plus 15 percent
  window <- find_calls(out$calls, "C_plot_window")
  expect_equal(window[[1]][[3]], c(0, max(c(w$d1, w$d2)) * 1.15))
})

test_that("Figure 8 keeps a caller's ylim, naming only the ticks inside it", {
  out <- record_column(tutplot_weightupdate(ylim = c(0, 0.01)))
  w <- out$value

  window <- find_calls(out$calls, "C_plot_window")
  expect_identical(window[[1]][[3]], c(0, 0.01))
  expect_identical(w$ticks$labels, c("0", "0.0049", "0.0071"))
})

test_that("Figure 8 falls back past four weights or on a collision", {
  rws <- altmext_splits$train[1:10, ]
  d1 <- rep(0.1, 10)
  draw <- function(d2) record_column(tutplot_weightupdate(rws, d1, d2, n = 10))

  # four distinct weights are named
  four <- draw(c(0.02, 0.04, rep(0.1, 6), 0.22, 0.22))
  expect_identical(
    four$value$ticks$labels,
    c("0", "0.02", "0.04", "0.10", "0.22")
  )

  # five are not: plot() draws its own axis, and no y-axis has positions
  five <- draw(c(0.02, 0.04, 0.06, rep(0.1, 5), 0.22, 0.22))
  expect_null(five$value$ticks)
  expect_length(find_y_axes(five$calls), 0)

  # two weights too close for their labels: ordinary ticks as well
  close <- draw(c(0.1005, rep(0.1, 9)))
  expect_null(close$value$ticks)
  expect_length(find_y_axes(close$calls), 0)
})

test_that("has_collision() flags ticks closer than one label height", {
  # one label height apart, the labels touch but do not overlap
  expect_false(has_collision(c(0, 1, 2), 1))
  expect_true(has_collision(c(0, 0.99, 2), 1))
  # in any order
  expect_true(has_collision(c(2, 0, 0.5), 1))
  # a single tick has nothing to collide with
  expect_false(has_collision(0.5, 1))
  expect_false(has_collision(numeric(0), 1))
})

test_that("plan_named_ticks() keeps the ticks inside ylim and makes room", {
  grDevices::pdf(
    NULL,
    width = tutplot_opts$col[["width"]],
    height = tutplot_opts$col[["height"]],
    pointsize = tutplot_opts$pointsize
  )
  on.exit(grDevices::dev.off(), add = TRUE)
  old_par <- set_figure_par(reserve_legend = TRUE)
  on.exit(graphics::par(old_par), add = TRUE, after = FALSE)

  plan <- plan_named_ticks(
    at = c(3, 0, 1, 2),
    labels = c("3.00", "0", "1.00", "2.00"),
    ylim = c(0, 2.5),
    cex = 0.85
  )
  # sorted, and the tick above the panel dropped
  expect_identical(plan$at, c(0, 1, 2))
  expect_identical(plan$labels, c("0", "1.00", "2.00"))
  # horizontal labels are wider than tall, so the margin grows
  expect_gt(plan$shift, 0)

  # a tick past `ylim` but on the panel, which plot() widens by 4 percent
  edge <- plan_named_ticks(c(0, 2.55), c("0", "2.55"), c(0, 2.5), 0.85)
  expect_identical(edge$at, c(0, 2.55))

  # nothing on the panel, or two labels on top of each other: no names
  expect_null(plan_named_ticks(c(5, 6), c("5", "6"), c(0, 2.5), 0.85))
  expect_null(plan_named_ticks(
    c(1, 1.001),
    c("1.000", "1.001"),
    c(0, 2.5),
    0.85
  ))
})
test_that("run_round_one() hands back a real chi, so nothing is derived", {
  r <- run_round_one(altmext_splits$train)

  voinms <- c("power.o", "effect_size.o", "n.o", "p_value.o", "replicate")
  trn <- altmext_splits$train[, voinms]
  h1 <- rpart::rpart(
    replicate ~ .,
    data = trn,
    method = "class",
    maxdepth = 1,
    maxsurrogate = 0,
    weights = r$d1
  )
  y_rtr <- predict(h1, newdata = trn, type = "class")

  expect_identical(r$chi == -1, unname(y_rtr != trn$replicate))
  expect_true(all(r$chi %in% c(-1, 1)))
})

test_that("tutplot_weightupdate() numbers every tick, for any number of points", {
  read_x_ticks <- function(n) {
    calls <- record_calls(tutplot_weightupdate(n = n))$calls
    # side 1 with tick positions: plot() also records its own x axis, without
    # positions, which `xaxt = "n"` suppresses
    x_axes <- Filter(
      \(call) identical(call[[2]], 1) && !is.null(call[[3]]),
      find_calls(calls, "C_axis")
    )
    # one axis with its own numbers: no second one with bare ticks
    expect_length(x_axes, 1L)
    expect_true(x_axes[[1]][[4]])
    x_axes[[1]][[3]]
  }
  # fewer than five points once stopped after the device was open
  for (n in 1:4) {
    expect_equal(read_x_ticks(n), 1)
  }
  expect_equal(read_x_ticks(5), c(1, 5))
  expect_equal(read_x_ticks(11), c(1, 5, 10))
  expect_equal(read_x_ticks(25), c(1, seq(5, 25, 5)))
})

test_that("each tick at column size prints its number, once", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  # axis() leaves out a number that comes too close to the one before
  read_numbers <- function(draw) {
    path <- tempfile(fileext = ".pdf")
    on.exit(unlink(path), add = TRUE)
    draw(path)
    words <- strsplit(read_pdf_text(path), "[[:space:]]+", useBytes = TRUE)
    sort(grep("^[0-9.]+$", words[[1]], value = TRUE, useBytes = TRUE))
  }
  tenths <- sprintf("%.1f", 0:10 / 10)
  expect_identical(
    read_numbers(\(file) tutplot_gini(file = file)),
    sort(c(tenths, tenths[1:6]))
  )
  expect_identical(
    read_numbers(\(file) tutplot_weightupdate(file = file)),
    sort(c(1, 5, 10, 15, 20, 25, "0", "0.0049", "0.0071", "0.0132"))
  )
  # three points: the first is numbered, and the others have no tick
  expect_identical(
    read_numbers(\(file) tutplot_weightupdate(n = 3, file = file)),
    sort(c("1", "0", "0.0049", "0.0071", "0.0132"))
  )
})

test_that("the mark follows marked_eta, whatever the reader sets", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  voinms <- c("power.o", "effect_size.o", "n.o", "p_value.o", "replicate")
  trn <- altmext_splits$train[, voinms]
  y <- trn$replicate
  d1 <- rep(1, nrow(trn)) / nrow(trn)
  h1 <- rpart::rpart(
    replicate ~ .,
    data = trn,
    method = "class",
    maxdepth = 1,
    weights = d1
  )
  y_rtr <- predict(h1, newdata = trn, type = "class")
  perf <- sum(d1 * (y_rtr == y))
  eps <- 1 - perf

  # 0.75 is deliberately not one of the drawn curves: the mark still belongs to
  # it, it simply sits between two of them
  for (e in c(1, 0.5, 0.1, 0.75)) {
    m <- tutplot_modelweight(marked_perf = perf, marked_eta = e)
    expect_equal(m$alpha, 1 / 2 * log(perf / eps) * e)
  }

  # the regression this fixes: omitting marked_eta pins the mark to eta[1], so a
  # reader who changes eta in Listing 22 would see a crosshair that lies
  pinned <- tutplot_modelweight(marked_perf = perf)$alpha
  expect_equal(pinned, 1 / 2 * log(perf / eps) * 1)
  expect_false(isTRUE(all.equal(
    pinned,
    1 / 2 * log(perf / eps) * 0.5
  )))
})

# ---- the bare calls draw the tutorial's Figures 6 to 8 ----------------------

# Listings 17 to 23 and Figure 7's `alp_int`, as the tutorial script runs
# them on the shipped training set
reproduce_round_one <- function() {
  trn <- altmext_splits$train
  x_nms <- c("power.o", "effect_size.o", "n.o", "p_value.o")
  y_nm <- "replicate"
  voi_nms <- c(x_nms, y_nm)
  y_trn <- trn[, y_nm]
  m <- nrow(trn)
  D1 <- rep(1, m) / m
  h1 <- rpart::rpart(
    replicate ~ .,
    data = trn[, voi_nms],
    method = "class",
    maxdepth = 1,
    parms = list(split = "gini"),
    weights = D1
  )
  y_rtr <- predict(h1, newdata = trn[, x_nms], type = "class")
  perf <- sum(D1 * (y_rtr == y_trn))
  eps <- 1 - perf
  eta <- 1
  alp1 <- 0.5 * log(perf / eps) * eta
  chi1 <- (y_rtr == y_trn) * 1 + (y_rtr != y_trn) * -1
  D2_raw <- D1 * exp(-alp1 * chi1)
  Z1 <- sum(D2_raw)
  D2 <- D2_raw / Z1
  alp_int <- c(0.7, round(alp1, 3), 0.3)
  list(
    D1 = D1,
    D2 = D2,
    chi1 = chi1,
    perf = perf,
    alpha1 = alp1,
    alpha_int = alp_int
  )
}

test_that("the figure defaults resolve to the tutorial's round one", {
  script <- reproduce_round_one()
  defaults <- resolve_figure_defaults()

  expect_identical(defaults$alpha, script$alpha_int)
  expect_identical(defaults$marked_perf, script$perf)
  # what the captions state: performance 0.730, model weight 0.499, and 9 of
  # the first 25 misclassified
  expect_equal(round(script$perf, 3), 0.730)
  expect_equal(round(script$alpha1, 3), 0.499)
  expect_identical(sum(script$chi1[1:25] == -1), 9L)
})

test_that("run_round_one() is the tutorial's round one, to the last bit", {
  script <- reproduce_round_one()
  r <- run_round_one(altmext_splits$train)

  expect_identical(r$d1, script$D1)
  expect_identical(r$d2, script$D2)
  expect_identical(r$chi, script$chi1)
  expect_identical(r$alpha, script$alpha1)
  expect_identical(r$perf, script$perf)
})

test_that("each bare call draws what the tutorial's call draws", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  script <- reproduce_round_one()

  # Figure 6: the dot is the first stump
  bare <- tutplot_modelweight()
  expect_identical(
    bare,
    tutplot_modelweight(eta = c(1, 0.5, 0.1), marked_perf = script$perf)
  )
  expect_identical(bare$alpha, script$alpha1)
  # Figure 7
  expect_identical(
    tutplot_updatefactor(),
    tutplot_updatefactor(alpha = script$alpha_int)
  )
  # Figure 8: the tutorial's call passes the weights only
  expect_identical(
    tutplot_weightupdate(),
    tutplot_weightupdate(d1 = script$D1, d2 = script$D2)
  )
})

test_that("the figure defaults need the package loaded, not attached", {
  # evaluated where the search path is out of reach, as in a session that
  # loaded the package without attaching it
  base_only <- new.env(parent = baseenv())
  expect_identical(
    eval(formals(tutplot_weightupdate)$data, base_only),
    altmext_splits$train
  )
  resolve <- resolve_figure_defaults
  environment(resolve) <- list2env(
    list(run_round_one = run_round_one),
    parent = baseenv()
  )
  expect_identical(resolve(), resolve_figure_defaults())
})

test_that("the default mark gives way to `from`, an asked-for one does not", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  perf <- resolve_figure_defaults()$marked_perf

  # a panel that starts above the tutorial's stump drops the default mark
  above <- perf + 0.05
  expect_null(expect_silent(tutplot_modelweight(from = above))$alpha)
  # but the same mark, asked for, is refused rather than hidden
  expect_error(
    tutplot_modelweight(from = above, marked_perf = perf),
    "must be one value"
  )
  # a numeric NA asks for no mark as well
  expect_null(tutplot_modelweight(marked_perf = NA_real_)$alpha)
})

test_that("tutplot_opts holds the numbers its documentation states", {
  expect_equal(unname(tutplot_opts$col), c(3.345, 2.8))
  expect_equal(unname(tutplot_opts$full), c(6.94, 4.94))
  expect_identical(tutplot_opts$pointsize, 9)
  # the smallest text: the pdf device rounds a text size to whole points
  small <- c(tutplot_opts$cex_axis, tutplot_opts$cex_note)
  expect_identical(round(small * tutplot_opts$pointsize), c(8, 8))
  expect_identical(tutplot_opts$viridis_end, 0.85)
  # the margins differ in the third element only: room for a legend on top
  expect_identical(
    tutplot_opts$mar_plain[-3],
    tutplot_opts$mar_legend[-3]
  )
  expect_identical(tutplot_opts$mar_plain[3], 1.9)
  expect_identical(tutplot_opts$mar_legend[3], 3.0)
})

test_that("tutplot_opts is a reference, not a switch", {
  skip_if_not(nzchar(Sys.which("pdfinfo")), "pdfinfo not available")
  f <- tempfile(fileext = ".pdf")
  g <- tempfile(fileext = ".pdf")
  on.exit(unlink(c(f, g)), add = TRUE)

  # the surprising half of the design, so assert it rather than only say it:
  # R resolves a default inside the package, not in the caller's environment
  tutplot_gini(file = f)
  tutplot_opts <- list(
    col = c(width = 99, height = 99),
    pointsize = 99,
    mar_plain = c(1, 1, 1, 1),
    mgp = c(1, 1, 0),
    tcl = -0.25,
    cex_axis = 1,
    viridis_end = 0.5
  )
  tutplot_gini(file = g)

  # the shadowed copy changed nothing
  expect_identical(read_page_size(g), read_page_size(f))
  expect_equal(read_page_size(f), c(240, 201))

  # passing the value is what works
  h <- tempfile(fileext = ".pdf")
  on.exit(unlink(h), add = TRUE)
  tutplot_gini(file = h, width = tutplot_opts$col[["width"]], height = 6)
  expect_equal(read_page_size(h), 72 * c(99, 6))
})

test_that("set_figure_par() restores what it found, both ways", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  keys <- c("mar", "mgp", "tcl", "cex.axis", "bty", "las")
  for (leg in c(TRUE, FALSE)) {
    before <- graphics::par(keys)
    op <- set_figure_par(reserve_legend = leg)
    # it set what the object says
    want <- if (leg) tutplot_opts$mar_legend else tutplot_opts$mar_plain
    expect_identical(graphics::par("mar"), want)
    # no box, and horizontal numbers
    expect_identical(graphics::par("bty"), "n")
    expect_equal(graphics::par("las"), 1)
    graphics::par(op)
    expect_identical(graphics::par(keys), before)
  }
})

test_that("only a figure with a key above its panel reserves room for one", {
  figures <- list_figures()
  tops <- c(
    tutplot_updatefactor = 3,
    tutplot_modelweight = 3,
    tutplot_weightupdate = 3,
    tutplot_gini = 1.9,
    tutplot_importance = 1.9,
    tutplot_logocv = 1.9,
    tutplot_benchmark = 1.9
  )
  for (name in names(tops)) {
    panels <- record_calls(figures[[name]](NULL))$panels
    expect_length(panels, 1L)
    expect_equal(
      panels[[1]]$mar[3],
      tops[[name]],
      label = paste0("the top margin of ", name, "()")
    )
  }
})

# every figure that has axes, and the two plot() methods that share their code
list_axis_figures <- function() {
  figures <- list_figures()
  # a tree and two schemes
  without <- c("tutplot_cstump", "tutplot_logoscheme", "tutplot_gridscheme")
  importance <- gauge(boosted_stumps(n_iter = 5))
  c(
    figures[setdiff(names(figures), without)],
    list(
      plot.gauge = \(file) plot(importance),
      plot.logo_cv = \(file) plot(nested),
      # their second form, with ordinary ticks in place of named ones
      "tutplot_updatefactor() of four curves" = \(file) {
        tutplot_updatefactor(alpha = c(0.8, 0.6, 0.4, 0.2))
      },
      "tutplot_weightupdate() of five weights" = \(file) {
        d2 <- rep(c(0.004, 0.006, 0.008, 0.01), length.out = 141)
        tutplot_weightupdate(d1 = rep(1 / 141, 141), d2 = d2)
      }
    )
  )
}

test_that("no figure draws a box or a grid", {
  figures <- list_axis_figures()
  for (name in names(figures)) {
    drawn <- record_column(figures[[name]](NULL))
    # plot() calls box() under its box type, which draws nothing for "n"
    boxes <- vapply(
      find_calls(drawn$calls, "C_box"),
      \(call) call$bty %||% drawn$panels[[1]]$bty,
      character(1)
    )
    expect_true(all(boxes == "n"), label = paste("no box in", name))

    # grid() and abline() record the same call, which takes `h` 3rd and `v`
    # 4th. The one line allowed is the dashed one at a factor of 1
    ablines <- find_calls(drawn$calls, "C_abline")
    heights <- unlist(lapply(ablines, `[[`, 4))
    expected <- if (startsWith(name, "tutplot_updatefactor")) 1
    expect_identical(heights, expected, label = paste("the lines in", name))
    expect_null(unlist(lapply(ablines, `[[`, 5)), label = name)
  }
})

test_that("all axes share one tick, one line width and horizontal numbers", {
  figures <- list_axis_figures()
  for (name in names(figures)) {
    drawn <- record_column(figures[[name]](NULL))
    axes <- find_calls(drawn$calls, "C_axis")
    expect_gt(length(axes), 1L)
    for (axis in axes) {
      # what the call sets itself, or what holds in its panel
      read <- function(key) axis[[key]] %||% drawn$panels[[1]][[key]]
      label <- paste("side", axis[[2]], "of", name)
      expect_equal(read("las"), 1, label = paste("`las` on", label))
      expect_identical(
        read("tcl"),
        tutplot_opts$tcl,
        label = paste("`tcl` on", label)
      )
      # C_axis takes `labels` 3rd, `lwd` 10th, `lwd.ticks` 11th, `col` 12th and
      # `col.ticks` 13th after its name; NULL is the black of the text
      expect_false(isFALSE(axis[[4]]), label = paste("bare ticks on", label))
      expect_identical(c(axis[[11]], axis[[12]]), c(1, 1), label = label)
      expect_null(c(axis[[13]], axis[[14]], axis$col.axis), label = label)
      # plot() of a logo_cv() result keeps R's own distance and text size
      if (name != "plot.logo_cv") {
        expect_identical(read("mgp")[2], tutplot_opts$mgp[2], label = label)
        expect_identical(
          read("cex.axis"),
          tutplot_opts$cex_axis,
          label = label
        )
      }
    }
  }
})

test_that("a category axis is one T per category, cut two ticks wide", {
  figures <- list_axis_figures()
  sides <- c(
    tutplot_logocv = 1,
    tutplot_benchmark = 1,
    plot.logo_cv = 1,
    tutplot_importance = 2,
    plot.gauge = 2
  )
  # in inches: a quarter of a text line of 9 points, set 1.2 apart
  tick <- 0.25 * 9 * 1.2 / 72
  for (name in names(sides)) {
    side <- sides[[name]]
    drawn <- record_column(figures[[name]](NULL))
    marks <- read_category_axis(drawn$calls, side)

    # the panel's edges in user units, and user units per inch, for x and y
    window <- find_calls(drawn$calls, "C_plot_window")[[1]]
    widen <- \(limits) limits + c(-1, 1) * 0.04 * diff(limits)
    x <- if (identical(window$xaxs, "i")) window[[2]] else widen(window[[2]])
    y <- widen(window[[3]])
    per_inch <- c(diff(x), diff(y)) / drawn$panels[[1]]$pin
    along <- per_inch[side]
    across <- per_inch[3 - side]

    # one T at each label, on the edge of the panel
    labeled <- Filter(
      \(call) isFALSE(call[[5]]),
      find_calls(drawn$calls, "C_axis")
    )
    expect_length(labeled, 1L)
    expect_identical(labeled[[1]][[2]], side)
    expect_equal(marks$at, as.numeric(labeled[[1]][[3]]), label = name)
    expect_length(labeled[[1]][[4]], nrow(marks))
    expect_equal(marks$edge, rep(c(y[1], x[1])[side], nrow(marks)))

    # the line fills the slot but for one tick at each end
    expect_equal(
      (marks$at - marks$from) / along,
      rep(0.5 / along - tick, nrow(marks))
    )
    expect_equal(
      (marks$to - marks$at) / along,
      rep(0.5 / along - tick, nrow(marks))
    )
    cuts <- (marks$from[-1] - marks$to[-nrow(marks)]) / along
    expect_equal(cuts, rep(2 * tick, nrow(marks) - 1L), label = name)
    # and the stem points away from the panel, one tick long
    expect_equal((marks$edge - marks$tip) / across, rep(tick, nrow(marks)))
  }
})

test_that("draw_category_axis() keeps only the stems of very narrow slots", {
  draw <- function(n) {
    drawn <- record_column({
      set_figure_par()
      graphics::plot.new()
      graphics::plot.window(xlim = c(0.5, n + 0.5), ylim = c(0, 1))
      draw_category_axis(1, at = seq_len(n), labels = seq_len(n))
    })
    read_category_axis(drawn$calls, side = 1)
  }
  # 100 slots in a column are narrower than the cut: no line turned around
  narrow <- draw(100)
  expect_identical(narrow$from, narrow$at)
  expect_identical(narrow$to, narrow$at)
  expect_true(all(narrow$tip < narrow$edge))
  # and a single category has its T
  single <- draw(1)
  expect_true(single$from < 1 && single$to > 1)
})

test_that("a stem is as long as a tick of axis(), whatever the line height", {
  # the lengths of a stem and a tick on the x-axis, read from the PDF
  read_lengths <- function(...) {
    path <- tempfile(fileext = ".pdf")
    on.exit(unlink(path), add = TRUE)
    grDevices::pdf(path, width = 5, height = 5, compress = FALSE)
    graphics::par(...)
    graphics::plot.new()
    graphics::plot.window(xlim = c(0.5, 3.5), ylim = c(0, 1))
    draw_category_axis(1, at = 1:3, labels = letters[1:3])
    graphics::axis(3, at = 1:3)
    grDevices::dev.off()
    lines <- grep(" l +S$", readLines(path, warn = FALSE), value = TRUE)
    ends <- lapply(strsplit(lines, "[^0-9.-]+"), \(x) as.numeric(x[1:4]))
    upright <- Filter(\(x) x[1] == x[3], ends)
    expect_length(upright, 6L)
    vapply(upright, \(x) abs(x[2] - x[4]), numeric(1))
  }
  settings <- list(
    list(tcl = -0.25),
    list(tcl = -0.25, mex = 0.7),
    list(tcl = -0.5, mfrow = c(2, 2))
  )
  for (setting in settings) {
    lengths <- do.call(read_lengths, setting)
    # the PDF rounds to a hundredth of a point
    expect_lt(diff(range(lengths)), 0.021)
  }
})

test_that("the y-axis title keeps its distance from horizontal numbers", {
  # the figures with an ordinary title; the boundary figures place their own
  figures <- list_axis_figures()
  boundaries <- startsWith(names(figures), "tutplot_bound")
  lying <- names(figures) %in% c("tutplot_importance", "plot.gauge")
  figures <- figures[!boundaries & !lying]
  # wider numbers than any other
  figures$"tutplot_logocv() of a count" <- \(file) {
    res <- nested
    res$estimates[, "tp"] <- c(0, 1000, 5000, 9000, 9999, 12000, 100)
    tutplot_logocv(res, metric = "tp", bootstrap = FALSE)
  }
  for (name in names(figures)) {
    drawn <- record_column(figures[[name]](NULL))
    panel <- drawn$panels[[1]]
    titles <- Filter(
      \(call) !is.null(call[[5]]) && !identical(call[[5]], ""),
      find_calls(drawn$calls, "C_title")
    )
    expect_length(titles, 1L)
    line <- titles[[1]][[6]]

    # the numbers on the axis: named, placed, or left to plot()
    axis <- find_y_axes(drawn$calls)
    numbers <- if (!length(axis)) {
      limits <- find_calls(drawn$calls, "C_plot_window")[[1]][[3]]
      format(grDevices::axisTicks(find_panel_range(limits), log = FALSE))
    } else if (is.character(axis[[1]][[4]])) {
      axis[[1]][[4]]
    } else {
      format(axis[[1]][[3]], trim = TRUE)
    }
    sizes <- record_column({
      graphics::par(panel["cex.axis"])
      c(
        max(graphics::strwidth(numbers, "inches", graphics::par("cex.axis"))),
        max(graphics::strheight(numbers, "inches", graphics::par("cex.axis")))
      )
    })$value
    # in lines of 9 points, set 1.2 apart: from the numbers to the title, as
    # far as from rotated numbers to a title in its usual place
    sizes <- sizes / (9 * 1.2 / 72)
    expect_equal(
      line - panel$mgp[2] - sizes[1],
      panel$mgp[1] - panel$mgp[2] - sizes[2],
      label = paste("the title's distance in", name)
    )
    # the margin grew by the same length, and by no more
    usual <- if (name == "plot.logo_cv") 5.1 else tutplot_opts$mar_plain[2]
    expect_equal(panel$mar[2] - usual, line - panel$mgp[1], label = name)
  }
})

test_that("measure_plain_shift() measures the numbers plot() draws", {
  record_column({
    set_figure_par()
    limits <- list(c(0, 0.5), c(0, 2.65), c(-3, 120), c(0, 0.0021), c(1, 1))
    for (ylim in limits) {
      expected <- measure_plain_shift(ylim)
      plot(NULL, xlim = c(0, 1), ylim = ylim)
      drawn <- format(graphics::axTicks(2), trim = TRUE)
      if (diff(ylim) > 0) {
        expect_equal(expected, measure_tick_labels(drawn)$shift)
      }
      expect_true(is.finite(expected) && expected >= 0)
    }
  })
  # wide numbers move the title further than narrow ones
  shifts <- record_column({
    set_figure_par()
    c(measure_plain_shift(c(0, 1)), measure_plain_shift(c(0, 1e4)))
  })$value
  expect_gt(shifts[2], shifts[1])
  # no ticks, no room
  expect_identical(measure_tick_labels(character())$shift, 0)
})

test_that("no curve cuts the marked dot of tutplot_modelweight()", {
  calls <- record_column(tutplot_modelweight())$calls
  drawn <- Filter(
    \(call) identical(call[[1]]$name, "C_plotXY") && length(call[[2]]$x) > 0L,
    calls
  )
  # C_plotXY takes the type 2nd: three curves, then the dot
  types <- vapply(drawn, \(call) call[[3]], character(1))
  expect_identical(types, c("l", "l", "l", "p"))
  dot <- drawn[[4]]
  expect_length(dot[[2]]$x, 1L)
  expect_identical(dot[[4]], 19)
  expect_identical(dot[[6]], "gray20")
  # its dashed lines still lie under the curves
  names <- vapply(calls, \(call) call[[1]]$name, character(1))
  expect_lt(which(names == "C_segments")[2], which(names == "C_plotXY")[2])
})

test_that("tutplot_boundary() draws at the manuscript's full text width", {
  skip_if_not(nzchar(Sys.which("pdfinfo")), "pdfinfo not available")
  f <- tempfile(fileext = ".pdf")
  g <- tempfile(fileext = ".pdf")
  on.exit(unlink(c(f, g)), add = TRUE)

  tutplot_boundary(stump(), data = altmext_splits$train, file = f)
  # derived from the object rather than hardcoded, so the two cannot disagree
  expect_equal(
    round(read_page_size(f)),
    unname(round(tutplot_opts$full * 72)),
    tolerance = 1
  )

  # `full`, not `col` -- this is the assertion that catches the two being
  # crossed, since both are plausible page sizes on their own
  tutplot_gini(file = g)
  expect_gt(read_page_size(f)[1], read_page_size(g)[1])
})

test_that("tutplot_boundary() takes either learner, and writes no file", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  trn <- altmext_splits$train
  before <- list.files(".", pattern = "\\.pdf$")

  # a single stump: two leaves, so the score takes exactly two values
  one <- tutplot_boundary(stump(), data = trn, resolution = 40)
  expect_identical(one$features, c("power.o", "n.o"))
  expect_identical(dim(one$z), c(40L, 40L))
  expect_length(unique(as.vector(one$z)), 2L)

  # an ensemble: the same call, and the margin takes many values. `n_iter` is small
  # because this is about the wrapper, not about boosting
  ens <- rpart::rpart(
    replicate ~ .,
    data = trn[, c("power.o", "n.o", "replicate")],
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = 20, eta = 1, verbose = FALSE, check_inputs = FALSE)
  many <- tutplot_boundary(ens, data = trn, resolution = 40)
  expect_identical(many$features, c("power.o", "n.o"))
  expect_gt(length(unique(as.vector(many$z))), 2L)

  # `file = NULL` draws on the current device and leaves no file behind
  expect_identical(list.files(".", pattern = "\\.pdf$"), before)
})

test_that("tutplot_boundary() shades by the score, not by the class", {
  # both printed boundaries are margin-shaded, which is what makes the stump
  # and the ensemble comparable. The returned grid is the same under either
  # shading, so only the formal can witness this
  expect_identical(eval(formals(tutplot_boundary)$shade), "margin")

  # and the axis labels are not baked in, so a different pair of features
  # cannot end up captioned as power and sample size
  expect_null(eval(formals(tutplot_boundary)$xlab))
  expect_null(eval(formals(tutplot_boundary)$ylab))
})

test_that("tutplot_boundary() names the classes in title case", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  paths <- replicate(4, tempfile(fileext = ".pdf"))
  on.exit(unlink(paths), add = TRUE)
  trn <- altmext_splits$train

  # the color bar's ends, then the class legend
  tutplot_boundary(stump(), data = trn, resolution = 20, file = paths[1])
  tutplot_boundary(
    stump(),
    data = trn,
    resolution = 20,
    shade = "class",
    file = paths[2]
  )
  for (path in paths[1:2]) {
    drawn <- read_pdf_text(path)
    expect_match(drawn, "Failure", fixed = TRUE, useBytes = TRUE)
    expect_match(drawn, "Success", fixed = TRUE, useBytes = TRUE)
    expect_no_match(drawn, "failure", fixed = TRUE, useBytes = TRUE)
  }

  # without the outcome in `data`, the bar falls back to its own names
  tutplot_boundary(
    stump(),
    data = trn[, c("power.o", "n.o")],
    resolution = 20,
    file = paths[3]
  )
  expect_match(
    read_pdf_text(paths[3]),
    "Negative",
    fixed = TRUE,
    useBytes = TRUE
  )
  expect_match(
    read_pdf_text(paths[3]),
    "Positive",
    fixed = TRUE,
    useBytes = TRUE
  )

  # axis labels the caller passes are drawn as given
  tutplot_boundary(
    stump(),
    data = trn,
    resolution = 20,
    xlab = "Power",
    ylab = "Sample Size",
    file = paths[4]
  )
  expect_match(
    read_pdf_text(paths[4]),
    "Sample Size",
    fixed = TRUE,
    useBytes = TRUE
  )
  expect_no_match(read_pdf_text(paths[4]), "n.o", fixed = TRUE, useBytes = TRUE)
})

test_that("tutplot_boundary() draws no key for misclassified points", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  paths <- replicate(2, tempfile(fileext = ".pdf"))
  on.exit(unlink(paths), add = TRUE)
  trn <- altmext_splits$train

  flawed <- tutplot_boundary(
    stump(),
    data = trn,
    resolution = 20,
    file = paths[1]
  )
  tutplot_boundary(
    stump(),
    data = trn,
    resolution = 20,
    shade = "class",
    file = paths[2]
  )
  # there are misclassified points to key, and still no key
  expect_gt(flawed$n_misclassified, 0L)
  for (path in paths) {
    drawn <- read_pdf_text(path)
    expect_no_match(drawn, "Correct", fixed = TRUE, useBytes = TRUE)
    expect_no_match(drawn, "Misclassified", fixed = TRUE, useBytes = TRUE)
  }
  # the count is the caption's, not the figure's
  expect_no_match(
    read_pdf_text(paths[1]),
    paste(flawed$n_misclassified, "of"),
    fixed = TRUE,
    useBytes = TRUE
  )
})

test_that("only the color bar marks the boundary", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  paths <- replicate(3, tempfile(fileext = ".pdf"))
  on.exit(unlink(paths), add = TRUE)
  trn <- altmext_splits$train

  tutplot_boundary(stump(), data = trn, resolution = 20, file = paths[1])
  tutplot_boundary(
    stump(),
    data = trn,
    resolution = 20,
    shade = "class",
    file = paths[2]
  )
  tutplot_boundary(
    stump(),
    data = trn,
    resolution = 20,
    add_colorbar = FALSE,
    file = paths[3]
  )
  expect_match(
    read_pdf_text(paths[1]),
    "Boundary",
    fixed = TRUE,
    useBytes = TRUE
  )
  for (path in paths[2:3]) {
    expect_no_match(
      read_pdf_text(path),
      "Boundary",
      fixed = TRUE,
      useBytes = TRUE
    )
  }
})

test_that("tutplot_logoscheme() builds one fold per project, test on the diagonal", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  g <- drop_holz()$pid
  f <- tutplot_logoscheme(g)

  # one iteration per project, and every row accounted for
  expect_identical(f$k, length(unique(g)))
  expect_identical(sum(f$n), length(g))
  expect_identical(as.integer(f$n[["rpp"]]), sum(g == "rpp"))

  # heights are the project shares, so they carry the imbalance; ML3 falls
  # under the default minimum height, so the exact shares need it off
  exact <- tutplot_logoscheme(g, min_height = 0)
  expect_equal(sum(exact$heights), 1)
  expect_equal(exact$heights, as.numeric(exact$n) / sum(exact$n))
  expect_equal(max(exact$heights), sum(g == "rpp") / length(g))
  # with the minimum, the heights still fill the figure and the largest
  # project still draws the tallest row
  expect_equal(sum(f$heights), 1)
  expect_identical(f$levels[which.max(f$heights)], "rpp")
})

test_that("tutplot_logoscheme() draws the order it is given, not table()'s", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # `table()` sorts, which would silently rearrange the manuscript's figure;
  # every project, in an order that is not the sorted one
  pid <- drop_holz()$pid
  given <- rev(sort(unique(pid)))
  f <- tutplot_logoscheme(pid, levels = given)
  expect_identical(f$levels, given)
  expect_identical(names(f$n), given)
  expect_false(identical(names(f$n), sort(given)))

  # a factor brings its own order
  g <- factor(pid, levels = given)
  expect_identical(tutplot_logoscheme(g)$levels, given)

  # and a level that is not in the data is refused rather than drawn empty
  expect_error(
    tutplot_logoscheme(pid, levels = c(given, "nope")),
    "nope"
  )
  # as is a `group` with no rows
  expect_error(
    tutplot_logoscheme(character()),
    "`group` must name the project each row belongs to.",
    fixed = TRUE
  )
})

test_that("tutplot_logoscheme() equal blocks hide what proportional ones show", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  prp <- tutplot_logoscheme(drop_holz()$pid, proportional = TRUE)
  flat <- tutplot_logoscheme(drop_holz()$pid, proportional = FALSE)

  expect_equal(flat$heights, rep(1 / flat$k, flat$k))
  expect_false(isTRUE(all.equal(prp$heights, flat$heights)))
  # the counts are the same either way; only the drawing differs
  expect_identical(prp$n, flat$n)

  # the fact the proportional variant exists to show: one fold holds out more
  # than it trains on
  tot <- sum(prp$n)
  expect_true(any(prp$n > tot - prp$n))
})

test_that("tutplot_logoscheme() keeps thin projects tall enough to label", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # of altmext's seven projects, only ML3 falls below: 5 percent of the rows
  f <- tutplot_logoscheme(altmext$pid)
  expect_equal(sum(f$heights), 1)
  expect_equal(f$heights[f$levels == "ml3"], 0.06)
  expect_true(all(f$heights[f$levels != "ml3"] > 0.06))
  # no smaller project is drawn taller than a larger one
  expect_true(all(diff(f$heights[order(f$n)]) >= -1e-12))

  # 0 switches the minimum off
  exact <- tutplot_logoscheme(altmext$pid, min_height = 0)
  expect_equal(exact$heights, as.numeric(exact$n) / sum(exact$n))

  # ML2 holds 11 percent, but raising ML1 and ML3 to 0.1 leaves it 0.09, so
  # it is raised in a second round
  g <- rep(c("ml1", "ml3", "ml2", "rpp"), c(1, 1, 11, 87))
  expect_equal(
    tutplot_logoscheme(g, min_height = 0.1)$heights,
    c(0.1, 0.1, 0.1, 0.7)
  )
})

test_that("tutplot_logoscheme() draws only the projects in `levels`", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  shown <- c("rpp", "holz", "ml3")
  f <- tutplot_logoscheme(altmext$pid, levels = shown)
  expect_identical(f$k, 3L)
  expect_identical(names(f$n), shown)
  # the shares are of the shown projects only: ML3 holds 8 percent of these
  # rows, so nothing needs raising
  expect_equal(f$heights, as.numeric(f$n) / sum(f$n))
})

test_that("tutplot_logoscheme() refuses a minimum the projects cannot fit", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_error(
    tutplot_logoscheme(altmext$pid, min_height = 0.2),
    "at most 1/7"
  )
  # equal blocks have no minimum to fit
  expect_no_error(
    tutplot_logoscheme(altmext$pid, proportional = FALSE, min_height = 0.2)
  )
})

test_that("Figure 1's first column draws each project as its test box does", {
  paper <- c("ml1", "rpp", "ml3", "eerp", "ssrp", "ml2")
  drawn <- record_calls(
    tutplot_logoscheme(drop_holz()$pid, levels = paper),
    width = tutplot_opts$full[["width"]],
    height = tutplot_opts$full[["height"]],
    pointsize = tutplot_opts$pointsize
  )
  colors <- unname(color_projects(paper))
  read_fill <- function(calls) vapply(calls, \(call) call[[4]], character(1))
  boxes <- find_calls(drawn$calls, "C_polygon")

  # the first column ends left of x = 0.5, where Iteration 1 begins
  first <- Filter(\(call) max(call[[2]]) < 0.5, boxes)
  expect_length(first, length(paper))
  expect_identical(read_fill(first), colors)
  # project j's test box: column j, row j, above the performance boxes
  tst_boxes <- lapply(seq_along(paper), function(j) {
    column <- Filter(
      function(call) {
        min(call[[2]]) > j - 0.5 &&
          max(call[[2]]) < j + 0.5 &&
          min(call[[3]]) >= 0
      },
      boxes
    )
    column[[j]]
  })
  expect_identical(read_fill(first), read_fill(tst_boxes))

  # each name in its test box's ink, so a dark fill gets white letters
  read_ink <- function(calls) vapply(calls, \(call) call[[9]], character(1))
  texts <- find_calls(drawn$calls, "C_text")
  nms_drawn <- Filter(\(call) identical(call[[2]]$x, -0.07), texts)
  expect_identical(
    vapply(nms_drawn, \(call) call[[3]], character(1)),
    toupper(paper)
  )
  tst_labels <- Filter(\(call) identical(call[[3]], "Test"), texts)
  expect_identical(read_ink(nms_drawn), read_ink(tst_labels))
  expect_identical(read_ink(nms_drawn), choose_ink(colors))
  # the paper's six colors need both inks
  expect_setequal(read_ink(nms_drawn), c("white", "grey15"))
})

# a scheme at its manuscript size: its return value, and one row per box and
# per label, in drawing order
read_scheme_marks <- function(..., draw_scheme = tutplot_logoscheme) {
  drawn <- record_calls(
    draw_scheme(...),
    width = tutplot_opts$full[["width"]],
    height = tutplot_opts$full[["height"]],
    pointsize = tutplot_opts$pointsize
  )
  boxes <- lapply(find_calls(drawn$calls, "C_polygon"), function(call) {
    data.frame(
      left = min(call[[2]]),
      right = max(call[[2]]),
      bottom = min(call[[3]]),
      top = max(call[[3]]),
      fill = call[[4]],
      edge = call[[5]],
      lwd = call$lwd
    )
  })
  labels <- lapply(find_calls(drawn$calls, "C_text"), function(call) {
    data.frame(
      x = call[[2]]$x,
      y = call[[2]]$y,
      label = call[[3]],
      size = call[[8]],
      ink = call[[9]]
    )
  })
  window <- find_calls(drawn$calls, "C_plot_window")[[1]]
  list(
    value = drawn$value,
    boxes = do.call(rbind, boxes),
    labels = do.call(rbind, labels),
    xlim = window[[2]],
    ylim = window[[3]]
  )
}

# the seven projects in the order of the nested figure, HOLZ out of place
seven <- c("eerp", "holz", "ml1", "ml2", "ml3", "rpp", "ssrp")

test_that("tutplot_logoscheme() draws a thin edge on every box", {
  six <- setdiff(seven, "holz")
  boxes <- read_scheme_marks(altmext$pid, levels = six)$boxes

  # six projects, 36 test and training boxes, six performance boxes
  expect_identical(nrow(boxes), 48L)
  expect_false(anyNA(boxes$edge))
  # half of R's default width
  expect_identical(unique(boxes$lwd), 0.5)

  # EERP's #440154 by hand, without the fractions, which rgb() drops: the full
  # boxes times 0.72; the pale ones, at 22 percent over white, #D5C7D9 times
  # 0.85
  expect_identical(unique(boxes$edge[boxes$fill == "#440154FF"]), "#30003C")
  expect_identical(unique(boxes$edge[boxes$fill == "#44015438"]), "#B5A9B8")

  # every edge is darker than its fill on white paper, by one share for the
  # full boxes and another for the pale ones
  channels <- grDevices::col2rgb(boxes$fill, alpha = TRUE)
  alpha <- rep(channels["alpha", ] / 255, each = 3)
  on_paper <- channels[1:3, ] * alpha + 255 * (1 - alpha)
  pale <- endsWith(boxes$fill, "38")
  expect_identical(sum(pale), 30L)
  shares <- rep(ifelse(pale, 0.85, 0.72), each = 3)
  # to two steps of 255: a pale edge loses its fraction twice
  expect_lt(
    max(abs(grDevices::col2rgb(boxes$edge) - on_paper * shares)),
    2
  )
})

test_that("tutplot_logoscheme(nested) draws the inner folds in small", {
  plain <- read_scheme_marks(altmext$pid, levels = seven)
  marks <- read_scheme_marks(altmext$pid, levels = seven, nested = TRUE)
  expect_identical(marks$value, plain$value)
  boxes <- marks$boxes
  # the same thin edge everywhere
  expect_false(anyNA(boxes$edge))
  expect_identical(unique(boxes$lwd), 0.5)

  # only the panels are blue-gray, and only the inner boxes narrow
  tinted <- boxes$fill == "#EAEEF4"
  narrow <- boxes$right - boxes$left < 0.5
  panels <- boxes[tinted, ]
  small <- boxes[narrow, ]
  # a panel above and one below each test box, none past the outer rows
  expect_identical(nrow(panels), 12L)
  expect_identical(unique(panels$edge), "#8E9BB0")

  rows <- boxes[seq_along(seven), ]
  colors <- grDevices::col2rgb(color_projects(seven))
  blend <- function(share) {
    grDevices::rgb(t(colors * share + 255 * (1 - share)), maxColorValue = 255)
  }
  for (j in seq_along(seven)) {
    label <- paste("iteration", j)
    # the panels span the rows of the first column that they stand for
    panel <- panels[panels$left > j - 0.5 & panels$right < j + 0.5, ]
    above <- if (j > 1) c(rows$bottom[j - 1], rows$top[1])
    below <- if (j < 7) c(rows$bottom[7], rows$top[j + 1])
    expect_equal(
      c(rbind(panel$bottom, panel$top)),
      c(above, below),
      label = paste("the panels of", label)
    )

    # six folds side by side, each with a box for every project but the test
    # project, inside the panel
    others <- setdiff(seq_along(seven), j)
    inner <- small[small$left > j - 0.5 & small$right < j + 0.5, ]
    expect_identical(nrow(inner), 36L, label = paste("the boxes of", label))
    expect_equal(inner$bottom, rep(rows$bottom[others] + 0.007, 6))
    expect_equal(inner$top, rep(rows$top[others] - 0.007, 6))
    share <- (panel$right[1] - panel$left[1] - 2 * 0.022) / 6
    starts <- panel$left[1] + 0.022 + (0:5) * share
    expect_equal(inner$left, rep(starts + 0.008, each = 6))
    expect_equal(inner$right, rep(starts + share - 0.008, each = 6))

    # each project is held out in one fold, in row order, and stronger there
    held_out <- c(diag(6)) == 1
    expect_identical(
      inner$fill,
      ifelse(held_out, blend(0.6)[others], blend(0.22)[others]),
      label = paste("the fills of", label)
    )
    # each edge is a darker shade of its own fill
    expect_identical(
      inner$edge,
      ifelse(held_out, darken(inner$fill), darken(inner$fill, by = 0.85)),
      label = paste("the edges of", label)
    )
    # painted first, or a panel would hide the small boxes on it
    expect_lt(
      max(as.integer(rownames(panel))),
      min(as.integer(rownames(inner)))
    )
  }

  # EERP's #440154 by hand, without the fractions: at 60 percent over white,
  # and its edge at 0.72; at 22 percent, and its edge at 0.85
  expect_identical(unique(small$edge[small$fill == "#8E6698"]), "#66496D")
  expect_identical(unique(small$edge[small$fill == "#D5C7D9"]), "#B5A9B8")

  # all else is as in the plain scheme, without its training boxes and labels
  expect_equal(
    boxes[!tinted & !narrow, ],
    plain$boxes[!endsWith(plain$boxes$fill, "38"), ],
    ignore_attr = "row.names"
  )
  expect_equal(
    marks$labels,
    plain$labels[plain$labels$label != "Training", ],
    ignore_attr = "row.names"
  )
})

test_that("tutplot_logoscheme(last) moves one project and no other color", {
  six <- setdiff(seven, "holz")
  yellow <- "#FDE725FF"
  # the first column's boxes: each project's color, top to bottom
  read_colors <- function(marks) {
    levels <- marks$value$levels
    stats::setNames(marks$boxes$fill[seq_along(levels)], levels)
  }

  for (nested in c(FALSE, TRUE)) {
    marks <- read_scheme_marks(
      altmext$pid,
      levels = seven,
      nested = nested,
      last = "holz"
    )
    expect_identical(marks$value$levels, c(six, "holz"))
    expect_identical(names(marks$value$n), c(six, "holz"))
    expect_identical(marks$value$n[["holz"]], sum(altmext$pid == "holz"))
    # as in the figure without HOLZ, and as tutplot_logocv(last) draws them
    expect_identical(
      read_colors(marks),
      c(color_projects(six), holz = yellow)
    )
    # the last row and the last iteration are HOLZ
    names_drawn <- marks$labels$label[marks$labels$x == -0.07]
    expect_identical(names_drawn, toupper(c(six, "holz")))
    results <- grep("^Performance", marks$labels$label, value = TRUE)
    expect_identical(results[7], "Performance\nHOLZ")
    # its test and performance boxes take the yellow and its edge, too
    holz <- marks$boxes[marks$boxes$fill == yellow, ]
    expect_identical(nrow(holz), 3L)
    expect_identical(unique(holz$edge), "#B6A61A")
    # the pale and the small boxes follow, too
    colors <- c(color_projects(six), yellow)
    narrow <- marks$boxes$right - marks$boxes$left < 0.5
    pale <- endsWith(marks$boxes$fill, "38")
    expect_setequal(
      marks$boxes$fill[if (nested) narrow else pale],
      if (nested) {
        c(fade_color(colors, 0.6), fade_color(colors, 0.22))
      } else {
        grDevices::adjustcolor(colors, alpha.f = 0.22)
      }
    )
    # row heights move with the project; one that is last anyway only changes
    # its color
    in_place <- c(six, "holz")
    drawn <- read_scheme_marks(altmext$pid, levels = in_place, nested = nested)
    expect_equal(marks$value, drawn$value)
    expect_equal(
      read_scheme_marks(
        altmext$pid,
        levels = in_place,
        nested = nested,
        last = "holz"
      ),
      marks
    )
  }

  # the others keep the order given, here not the alphabetical one
  expect_identical(
    read_scheme_marks(
      altmext$pid,
      levels = c("rpp", "holz", "eerp", "ssrp"),
      last = "holz"
    )$value$levels,
    c("rpp", "eerp", "ssrp", "holz")
  )

  # without `levels`, the others keep the order they have without `last`
  given <- unique(altmext$pid)
  moved <- read_scheme_marks(altmext$pid, last = given[1])
  expect_identical(moved$value$levels, c(given[-1], given[1]))
  expect_identical(
    read_colors(moved),
    c(color_projects(given[-1]), stats::setNames(yellow, given[1]))
  )
  # a project that is last anyway only changes its color
  expect_identical(
    read_scheme_marks(altmext$pid, levels = seven, last = "ssrp")$value,
    read_scheme_marks(altmext$pid, levels = seven)$value
  )
})

test_that("tutplot_logoscheme() checks `nested` and `last` before it draws", {
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path), add = TRUE)
  devices <- grDevices::dev.list()
  # `file` is set, so a check that comes too late leaves a file or a device
  expect_refused <- function(..., message) {
    expect_error(
      tutplot_logoscheme(altmext$pid, ..., file = path),
      message,
      fixed = TRUE
    )
    expect_false(file.exists(path))
    expect_identical(grDevices::dev.list(), devices)
  }

  for (nested in list(NA, "yes", NULL, c(TRUE, TRUE))) {
    expect_refused(nested = nested, message = "must be `TRUE` or `FALSE`")
  }
  # with one of two projects held out, the inner LOGO-CV has only one left
  expect_refused(
    levels = c("rpp", "holz"),
    nested = TRUE,
    message = "needs at least three projects"
  )

  # names match by case, as in the data, and must be in the figure
  for (last in list("HOLZ", "nope", NA, c("eerp", "rpp"), character(0))) {
    expect_refused(
      levels = seven,
      last = last,
      message = "one project in the figure: eerp, holz, ml1, ml2, ml3, rpp, ssrp."
    )
  }
  expect_refused(
    levels = c("eerp", "ml1", "rpp"),
    last = "holz",
    message = "one project in the figure: eerp, ml1, rpp."
  )

  # three projects are enough: two folds of two boxes in each iteration, next
  # to four panels and three boxes each for projects, tests and results
  marks <- read_scheme_marks(
    altmext$pid,
    levels = c("ml1", "rpp", "holz"),
    nested = TRUE
  )
  expect_identical(nrow(marks$boxes), 25L)
})

test_that("tutplot_gridscheme() draws one small LOGO-CV per setting", {
  six <- setdiff(seven, "holz")
  marks <- read_scheme_marks(
    altmext$pid,
    levels = six,
    draw_scheme = tutplot_gridscheme
  )
  boxes <- marks$boxes
  # six projects; for each of four settings a frame, 36 small boxes, six
  # estimates and a summary
  expect_identical(nrow(boxes), 6L + 4L * (1L + 36L + 6L + 1L))
  # the same thin edge everywhere
  expect_false(anyNA(boxes$edge))
  expect_identical(unique(boxes$lwd), 0.5)
  # nothing lies outside the plot window, where it would be cut off
  expect_true(all(boxes$left > marks$xlim[1] & boxes$right < marks$xlim[2]))
  expect_true(all(boxes$bottom > marks$ylim[1] & boxes$top < marks$ylim[2]))
  expect_lt(max(marks$labels$y), marks$ylim[2])

  # the projects on the left are those of the plain scheme
  rows <- boxes[seq_along(six), ]
  plain <- read_scheme_marks(altmext$pid, levels = six)
  expect_equal(rows, plain$boxes[seq_along(six), ])
  leftmost <- marks$labels$x == -0.07
  expect_identical(marks$labels$label[leftmost], toupper(six))
  expect_equal(
    marks$labels[leftmost, ],
    plain$labels[plain$labels$x == -0.07, ]
  )

  full <- unname(color_projects(six))
  pale <- grDevices::rgb(
    t(grDevices::col2rgb(full) * 0.22 + 255 * 0.78),
    maxColorValue = 255
  )
  # the fourth column has no box: it stands for the settings in between
  columns <- c(1, 2, 3, 5)
  expect_setequal(round((boxes$left + boxes$right)[-(1:6)] / 2), columns)
  for (j in columns) {
    label <- paste("column", j)
    column <- boxes[boxes$left > j - 0.5 & boxes$right < j + 0.5, ]
    narrow <- column$right - column$left < 0.5
    above <- column$bottom > 0

    # a white frame over all rows
    frame <- column[!narrow & above, ]
    # drawn first, so its white does not cover the small boxes
    expect_identical(
      which(!narrow & above),
      1L,
      label = paste("the frame of", label)
    )
    expect_equal(c(frame$left, frame$right), j + c(-0.47, 0.47))
    expect_equal(c(frame$bottom, frame$top), c(rows$bottom[6], rows$top[1]))
    expect_identical(frame$fill, "white")
    expect_identical(frame$edge, "#8E9BB0")

    # six folds side by side, each with a box for every project
    small <- column[narrow & above, ]
    expect_identical(nrow(small), 36L, label = paste("the boxes of", label))
    share <- (0.94 - 2 * 0.03) / 6
    starts <- frame$left + 0.03 + (0:5) * share
    expect_equal(small$left, rep(starts + 0.012, each = 6))
    expect_equal(small$right, rep(starts + share - 0.012, each = 6))
    expect_equal(small$bottom, rep(rows$bottom + 0.007, 6))
    expect_equal(small$top, rep(rows$top - 0.007, 6))
    # fold m holds out project m, in its full color; the others are pale
    held_out <- c(diag(6)) == 1
    expect_identical(
      small$fill,
      ifelse(held_out, full, pale),
      label = paste("the fills of", label)
    )
    expect_identical(
      small$edge,
      ifelse(held_out, darken(full), darken(pale, by = 0.85)),
      label = paste("the edges of", label)
    )

    # one estimate per fold, below its boxes and in its project's color
    estimates <- column[narrow & !above, ]
    expect_equal(estimates$left, starts + 0.012)
    expect_equal(estimates$right, starts + share - 0.012)
    expect_equal(estimates$top - estimates$bottom, rep(0.045, 6))
    expect_lt(max(estimates$top), 0)
    expect_identical(estimates$fill, full)
    expect_identical(estimates$edge, darken(full))
  }

  # EERP's #440154 by hand, without the fractions: its edge at 0.72; at 22
  # percent over white, and its edge at 0.85
  expect_identical(unique(boxes$edge[boxes$fill == "#440154FF"]), "#30003C")
  expect_identical(unique(boxes$edge[boxes$fill == "#D5C7D9"]), "#B5A9B8")
})

test_that("tutplot_gridscheme() marks one setting and labels the columns", {
  six <- setdiff(seven, "holz")
  read_grid <- function(...) {
    marks <- read_scheme_marks(
      altmext$pid,
      levels = six,
      ...,
      draw_scheme = tutplot_gridscheme
    )
    boxes <- marks$boxes
    # the boxes below the rows: the estimates' tops give the gap, and the wide
    # ones are the summaries
    below <- boxes[boxes$top < 0, ]
    marks$gap_y <- -max(below$top)
    marks$summaries <- below[below$right - below$left > 0.5, ]
    marks$labels <- marks$labels[marks$labels$x != -0.07, ]
    marks
  }
  marks <- read_grid()
  labels <- marks$labels
  gap_y <- marks$gap_y
  # 0.09 of a column in height units, by hand: 0.09 * 1.36 / 6.12, times the
  # panel's 6.595 by 4.685 inches
  expect_equal(gap_y, 0.02 * 6.595 / 4.685)

  # by default, the second of 18 settings
  expect_identical(
    marks$summaries$fill,
    c("#EAEEF4", "#56657D", "#EAEEF4", "#EAEEF4")
  )
  # #56657D at 0.72, by hand
  expect_identical(
    marks$summaries$edge,
    c("#8E9BB0", "#3D485A", "#8E9BB0", "#8E9BB0")
  )
  expect_equal(marks$summaries$top, rep(-gap_y - 0.06, 4))
  expect_equal(marks$summaries$bottom, rep(-gap_y - 0.14, 4))
  expect_equal(marks$summaries$left, c(1, 2, 3, 5) - 0.47)
  expect_equal(marks$summaries$right, c(1, 2, 3, 5) + 0.47)

  results <- labels[labels$label == "Performance", ]
  expect_equal(results$x, c(1, 2, 3, 5))
  expect_equal(results$y, rep(-gap_y - 0.10, 4))
  expect_identical(results$ink, c("grey30", "white", "grey30", "grey30"))
  headers <- labels[startsWith(labels$label, "Setting"), ]
  expect_identical(headers$label, paste("Setting", c(1, 2, 3, 18)))
  expect_equal(headers$x, c(1, 2, 3, 5))
  # as the headers of tutplot_logoscheme()
  plain <- read_scheme_marks(altmext$pid, levels = six)$labels
  iterations <- plain[startsWith(plain$label, "Iteration"), ]
  for (style in c("y", "size", "ink")) {
    expect_identical(unique(headers[[style]]), unique(iterations[[style]]))
  }

  # the fourth column: dots level with the headers, the rows and the summaries
  dots <- labels[labels$label == "...", ]
  expect_equal(dots$x, rep(4, 3))
  expect_equal(dots$y, c(1.05, 0.5, -gap_y - 0.07))
  expect_identical(unique(dots$size), 1.4)
  expect_identical(unique(dots$ink), "grey40")
  # and no other text
  expect_identical(nrow(labels), 4L + 4L + 3L)

  # the last setting can carry the mark, and its header the grid's size
  last <- read_grid(n_setting = 1320, marked_setting = 1320)
  expect_identical(
    last$summaries$fill,
    c("#EAEEF4", "#EAEEF4", "#EAEEF4", "#56657D")
  )
  expect_true("Setting 1320" %in% last$labels$label)
  expect_false("Setting 18" %in% last$labels$label)
  # nothing else in the figure moves
  expect_equal(
    last$boxes[c("left", "right", "bottom", "top")],
    marks$boxes[c("left", "right", "bottom", "top")]
  )
})

test_that("tutplot_gridscheme() returns the scheme's facts", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  given <- rev(setdiff(seven, "holz"))
  old_par <- graphics::par(no.readonly = TRUE)
  expect_invisible(tutplot_gridscheme(altmext$pid, levels = given))
  # par() is as the caller left it
  expect_identical(graphics::par("mar"), old_par$mar)
  expect_identical(graphics::par("lwd"), old_par$lwd)

  facts <- tutplot_gridscheme(
    altmext$pid,
    levels = given,
    n_setting = 24,
    marked_setting = 3
  )
  expect_named(facts, c("n", "k", "levels", "heights", "settings", "marked"))
  # the first four are those of tutplot_logoscheme(), in the order given
  expect_identical(facts[1:4], tutplot_logoscheme(altmext$pid, levels = given))
  expect_identical(facts$levels, given)
  expect_identical(facts$settings, c(1, 2, 3, 24))
  expect_identical(facts$marked, 3)

  # equal blocks, as in tutplot_logoscheme()
  flat <- tutplot_gridscheme(drop_holz()$pid, proportional = FALSE)
  expect_equal(flat$heights, rep(1 / 6, 6))
  # 0 switches the minimum off
  exact <- tutplot_gridscheme(altmext$pid, min_height = 0)
  expect_equal(exact$heights, as.numeric(exact$n) / sum(exact$n))

  # a project's color goes by its name, not by its row
  marks <- read_scheme_marks(
    altmext$pid,
    levels = given,
    draw_scheme = tutplot_gridscheme
  )
  expect_identical(marks$boxes$fill[1:6], unname(color_projects(given)))
})

test_that("tutplot_gridscheme() writes a page of the size asked for", {
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path), add = TRUE)
  read_page <- function(...) {
    tutplot_gridscheme(altmext$pid, ..., file = path)
    page <- grep(
      "MediaBox",
      readLines(path, warn = FALSE),
      value = TRUE,
      useBytes = TRUE
    )
    sub(".*MediaBox \\[(.*)\\].*", "\\1", page, useBytes = TRUE)
  }
  # pdf() rounds the page down to whole points
  expect_identical(read_page(), "0 0 499 355")
  expect_identical(read_page(width = 5, height = 4), "0 0 360 288")
  expect_identical(
    eval(formals(tutplot_gridscheme)$pointsize),
    tutplot_opts$pointsize
  )
})

test_that("tutplot_gridscheme() checks its arguments before it draws", {
  path <- tempfile(fileext = ".pdf")
  on.exit(unlink(path), add = TRUE)
  devices <- grDevices::dev.list()
  # `file` is set, so a check that comes too late leaves a file or a device
  expect_refused <- function(..., group = altmext$pid, message) {
    expect_error(
      tutplot_gridscheme(group, ..., file = path),
      message,
      fixed = TRUE
    )
    expect_false(file.exists(path))
    expect_identical(grDevices::dev.list(), devices)
  }

  expect_refused(group = character(), message = "must name the project")
  expect_refused(levels = c("rpp", "nope"), message = "not in `group`: nope")
  # one project alone leaves nothing to train on
  expect_refused(levels = "rpp", message = "needs at least two projects")
  expect_refused(min_height = 0.2, message = "at most 1/7")
  expect_refused(min_height = "0", message = "`min_height` is not a numeric")

  for (n_setting in list(4, 0, -18, 18.5, NA_real_, Inf, c(18, 24))) {
    expect_refused(
      n_setting = n_setting,
      message = "`n_setting` must be one whole number, 5 or more"
    )
  }
  for (n_setting in list("18", NULL, NA)) {
    expect_refused(
      n_setting = n_setting,
      message = "`n_setting` is not a numeric"
    )
  }

  # a setting behind the dots cannot be marked, nor one outside the grid
  for (marked_setting in list(4, 17, 19, 0, 1.5, NA_real_, c(1, 2))) {
    expect_refused(
      marked_setting = marked_setting,
      message = "must be one of the settings drawn: 1, 2, 3, 18."
    )
  }
  for (marked_setting in list("2", NULL, NA)) {
    expect_refused(
      marked_setting = marked_setting,
      message = "`marked_setting` is not a numeric"
    )
  }

  # the smallest grid and the fewest projects it draws: two projects, and four
  # settings of one frame, four boxes, two estimates and a summary
  marks <- read_scheme_marks(
    altmext$pid,
    levels = c("ml1", "rpp"),
    n_setting = 5,
    marked_setting = 5,
    draw_scheme = tutplot_gridscheme
  )
  expect_identical(nrow(marks$boxes), 2L + 4L * (1L + 4L + 2L + 1L))
})

test_that("draw_roundrect() keeps its corners circular on any panel", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  # a radius in user units would go oval here; one in inches must not
  plot(NULL, xlim = c(0, 10), ylim = c(0, 1), axes = FALSE)
  usr <- graphics::par("usr")
  pin <- graphics::par("pin")
  rx <- 0.04 * (usr[2] - usr[1]) / pin[1]
  ry <- 0.04 * (usr[4] - usr[3]) / pin[2]
  # same size on paper, very different in user units
  expect_gt(rx / ry, 3)
  expect_silent(draw_roundrect(1, 0.1, 3, 0.9, col = "grey80"))
})

test_that("draw_roundrect() draws a box without room as a line", {
  calls <- record_calls({
    plot(NULL, xlim = c(0, 10), ylim = c(0, 1), axes = FALSE)
    # the insets took more than the height, then more than the width
    draw_roundrect(1, 0.6, 3, 0.4, col = "grey80")
    draw_roundrect(6, 0.1, 5, 0.9, col = "grey80")
  })$calls
  lines <- find_calls(calls, "C_polygon")
  expect_equal(range(lines[[1]][[2]]), c(1, 3))
  expect_equal(range(lines[[1]][[3]]), c(0.5, 0.5))
  expect_equal(range(lines[[2]][[2]]), c(5.5, 5.5))
  expect_equal(range(lines[[2]][[3]]), c(0.1, 0.9))
})

test_that("the schemes keep the boxes of a very thin row in that row", {
  # one row of 201 gets a height of 0.005, less than the insets of its boxes
  group <- rep(c("a", "b", "c"), c(80, 1, 120))
  check_thin_row <- function(..., n_box) {
    marks <- read_scheme_marks(group, min_height = 0, ...)
    # the bottom and the top of project b's row; a box that sticks out of the
    # row is missing from the count
    row <- 1 - c(81, 80) / 201
    inside <- marks$boxes$bottom >= row[1] & marks$boxes$top <= row[2]
    expect_identical(sum(inside), n_box)
    # its boxes are lines at the row's middle
    expect_equal(marks$boxes$bottom[inside], rep(mean(row), n_box))
    expect_equal(marks$boxes$top[inside], rep(mean(row), n_box))
  }
  # one box on the left, and one per iteration
  check_thin_row(n_box = 4L)
  # one on the left, one test box, and two folds in each of the other iterations
  check_thin_row(nested = TRUE, n_box = 6L)
  # one on the left, and three folds in each of four settings
  check_thin_row(draw_scheme = tutplot_gridscheme, n_box = 13L)
})

test_that("the schemes leave out a label its row has no room for", {
  # exact shares: ML3 holds 5 percent of the rows, too few for a line of text
  read_labels <- function(...) {
    read_scheme_marks(altmext$pid, min_height = 0, ...)$labels$label
  }
  plain <- read_labels()
  expect_false("ML3" %in% plain)
  expect_true(all(toupper(setdiff(seven, "ml3")) %in% plain))
  # nor any "Training" or "Test" in its row: six rows of seven are left
  expect_identical(sum(plain %in% c("Training", "Test")), 6L * 7L)
  expect_false("ML3" %in% read_labels(draw_scheme = tutplot_gridscheme))
})

test_that("choose_ink() picks readable text for both ends of viridis", {
  pal <- viridisLite::viridis(5)
  expect_identical(choose_ink(pal[1]), "white")
  expect_identical(choose_ink(pal[5]), "grey15")
  expect_identical(choose_ink(c("#440154", "#FDE725")), c("white", "grey15"))
})

test_that("color_projects() colors by name, alphabetically without case", {
  paper <- c("ml1", "rpp", "ml3", "eerp", "ssrp", "ml2")
  colors <- color_projects(paper)
  ramp <- viridisLite::viridis(6, end = tutplot_opts$viridis_end)

  # one color per project, named by it, in the order given
  expect_identical(names(colors), paper)
  # the ramp goes out in alphabetical order, whatever order the input has
  expect_identical(unname(colors[sort(paper)]), ramp)
  expect_identical(color_projects(rev(paper)), colors[rev(paper)])
  # a repeated project gets one color
  expect_identical(color_projects(c(paper, "ml1")), colors)

  # capitals change no color, though C collation sorts "ML1" before "eerp"
  expect_identical(unname(color_projects(toupper(paper))), unname(colors))
  expect_identical(
    unname(color_projects(c("ML1", "eerp"))),
    viridisLite::viridis(2, end = tutplot_opts$viridis_end)[2:1]
  )
})

test_that("color_projects(last) gives one project the very end of the scale", {
  yellow <- viridisLite::viridis(1, begin = 1)
  colors <- color_projects(c("rpp", "holz", "eerp"), last = "holz")
  # in the order given, and the others as without it
  expect_named(colors, c("rpp", "holz", "eerp"))
  expect_identical(colors[["holz"]], yellow)
  expect_identical(colors[-2], color_projects(c("rpp", "eerp")))
  expect_identical(color_projects("holz", last = "holz"), c(holz = yellow))
})

test_that("axis labels are title case, as APA asks", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  f <- tempfile(fileext = ".pdf")
  g <- tempfile(fileext = ".pdf")
  on.exit(unlink(c(f, g)), add = TRUE)

  # the labels are literals inside the drawing code, not defaults, so
  # `formals()` cannot see them -- assert on what is actually drawn
  tutplot_updatefactor(file = f)
  expect_match(read_pdf_text(f), "Weight Update Factor")
  expect_no_match(read_pdf_text(f), "Weight update factor")

  tutplot_weightupdate(file = g)
  expect_match(read_pdf_text(g), "Study Effect")
  expect_no_match(read_pdf_text(g), "Study effect")
})

test_that("tutplot_logoscheme() leaves the figure's title to the caption", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)

  tutplot_logoscheme(drop_holz()$pid, file = f)
  out <- read_pdf_text(f)

  # the axis label and the column headers stay
  expect_match(out, "Data")
  expect_match(out, "Iteration 1")
  # the in-panel title does not: it duplicated the numbered caption
  expect_no_match(out, "Leave-Project-Out Cross-Validation")
})

# ---- tutplot_importance(): the lollipop chart, shared with plot.gauge() ----

test_that("tutplot_importance() draws the gauge rows, most important first", {
  imp <- gauge(boosted_stumps())

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)

  expect_invisible(tutplot_importance(imp))
  drawn <- tutplot_importance(imp)
  expect_identical(drawn$variable, imp$variable)
  expect_identical(drawn$importance, imp$importance)

  top <- tutplot_importance(imp, top_n = 2)
  expect_identical(top$variable, imp$variable[1:2])
})

test_that("tutplot_importance() restores par() and writes no file by default", {
  wd <- local_empty_dir()
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  keys <- c("mar", "mgp", "tcl", "cex.axis", "bty", "las")
  before <- graphics::par(keys)

  tutplot_importance(gauge(boosted_stumps()))

  expect_identical(graphics::par(keys), before)
  expect_identical(list.files(wd), character(0))
})

test_that("tutplot_importance() writes one PDF and leaves the device stack intact", {
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)

  before <- length(grDevices::dev.list())
  tutplot_importance(gauge(boosted_stumps()), file = f)

  expect_true(file.exists(f))
  expect_identical(length(grDevices::dev.list()), before)
})

test_that("tutplot_importance() refuses what gauge() did not make, or an empty gauge", {
  expect_error(
    tutplot_importance(data.frame(variable = "x", importance = 100)),
    "gauge()",
    fixed = TRUE
  )

  bare <- rpart::rpart(replicate ~ power.o, data = altmext_splits$train, cp = 1)
  empty <- gauge(list(t1 = list(h = bare, alpha = 0.5)))
  expect_error(tutplot_importance(empty), "no variable was split on")
})

test_that("plot.gauge() and tutplot_importance() share one drawing", {
  # the listing's plot() and the printed figure are one picture; only the case
  # of the axis title differs, and tutplot_importance() has no argument for it
  imp <- gauge(boosted_stumps())
  shown <- record_calls(plot(imp))
  printed <- record_calls(tutplot_importance(imp))
  expect_identical(shown$panels, printed$panels)

  changed <- which(!mapply(identical, shown$calls, printed$calls))
  expect_length(changed, 1L)
  titles <- lapply(list(shown, printed), \(drawn) drawn$calls[[changed]])
  expect_identical(titles[[1]][[1]]$name, "C_title")
  read_case <- function(call) unlist(Filter(is.character, as.list(call)))
  expect_identical(
    tolower(read_case(titles[[1]])),
    tolower(read_case(titles[[2]]))
  )
  expect_false("xlab" %in% names(formals(tutplot_importance)))
})

# the lines of a lollipop chart, one row each, in drawing order; its other
# segments belong to the y-axis
read_lollipop_lines <- function(calls) {
  lines <- Filter(Negate(is_category_line), find_calls(calls, "C_segments"))
  # C_segments takes x0, y0, x1 and y1
  rows <- lapply(lines, \(call) {
    data.frame(
      from = call[[2]],
      to = call[[4]],
      y = call[[3]],
      lwd = call$lwd,
      col = call$col
    )
  })
  do.call(rbind, rows)
}

test_that("tutplot_importance() puts one outline around a line and its dot", {
  imp <- gauge(boosted_stumps())
  colors <- viridisLite::viridis(4, end = tutplot_opts$viridis_end)
  calls <- record_column(tutplot_importance(imp))$calls

  # per predictor, line and dot in a darker color, then both in their own: an
  # outline drawn later would cross the place where they meet
  marks <- Filter(Negate(is_category_line), calls)
  kinds <- vapply(marks, \(call) call[[1]]$name, character(1))
  expect_identical(
    kinds[kinds %in% c("C_segments", "C_plotXY")],
    rep(c("C_segments", "C_plotXY"), 8)
  )
  lines <- read_lollipop_lines(calls)
  dots <- read_marks(calls)
  expect_identical(lines$col, c(rbind(darken(colors), colors)))
  expect_identical(dots$col, lines$col)

  # the darker copy lies at the same place, and it is wider by the outline, half
  # of it on each side. From the top down, so that a dot covers the line above
  expect_identical(lines$to, rep(imp$importance, each = 2))
  expect_identical(dots$x, lines$to)
  expect_equal(lines$y, rep(4:1, each = 2))
  expect_equal(dots$y, lines$y)
  expect_equal(lines$lwd, rep(c(3.6, 3), 4))
  expect_equal(dots$lwd, rep(c(1.6, 1), 4))
  expect_identical(dots$cex, rep(2.2, 8))
})

test_that("the lollipops start at zero, a small step right of the y-axis", {
  # the shares the manuscript prints
  imp <- structure(
    data.frame(
      variable = c("p_value.o", "power.o", "n.o", "effect_size.o"),
      importance = c(33.7, 23.6, 21.5, 21.2)
    ),
    class = c("gauge", "data.frame")
  )
  for (draw in list(tutplot_importance, plot)) {
    drawn <- record_column(draw(imp))
    x_axis <- find_calls(drawn$calls, "C_axis")[[1]]
    expect_identical(x_axis[[2]], 1)
    # ticks from zero, not from the edge of the panel
    expect_equal(x_axis[[3]], seq(0, 35, 5))
    # the step is 4 percent of the scale, the room plot() leaves elsewhere
    edge <- read_category_axis(drawn$calls, side = 2)$edge[1]
    expect_equal(edge, -0.04 * 38.7)
    lines <- read_lollipop_lines(drawn$calls)
    expect_identical(lines$from[lines$lwd == 3], numeric(4))
    expect_true(all(lines$from > edge))
  }
  # a single share of 100 ends the scale
  imp <- gauge(boosted_stumps(n_iter = 1))
  x_axis <- find_calls(record_column(plot(imp))$calls, "C_axis")[[1]]
  expect_equal(range(x_axis[[3]]), c(0, 100))
})

test_that("a lollipop's outline is closed at zero", {
  drawn <- record_calls({
    graphics::plot.new()
    graphics::plot.window(xlim = c(0, 10), ylim = c(0, 2), xaxs = "i")
    draw_lollipop(5, 1, "#9AD93C", outline = 0.3)
    # one line width, in units of the x-axis
    graphics::xinch(1 / 96)
  })
  line <- find_calls(drawn$calls, "C_segments")[[1]]
  # as far beyond zero as above and below the line, and not cut off there
  expect_equal(line[[2]], -0.3 * drawn$value)
  expect_identical(line$lend, "butt")
  expect_identical(line$xpd, NA)
})

test_that("a predictor that no tree used is an outlined dot at zero", {
  # a single stump splits on one predictor, and the others keep a share of 0
  imp <- gauge(boosted_stumps(n_iter = 1))
  expect_identical(imp$importance, c(100, 0, 0, 0))
  calls <- record_column(tutplot_importance(imp))$calls

  dots <- read_marks(calls)[-(1:2), ]
  expect_identical(dots$x, numeric(6))
  expect_equal(dots$lwd, rep(c(1.6, 1), 3))
  # no dot is cut in half at the edge of the panel, neither at 0 nor at 100
  clips <- lapply(find_calls(calls, "C_plotXY"), \(call) call$xpd)
  expect_identical(clips, rep(list(NA), 8))
  # its line is only the end of the outline, 0.3 line widths: the dot covers it
  lines <- read_lollipop_lines(calls)
  expect_identical(lines$to[-(1:2)], numeric(6))
  expect_identical(lines$from, rep(lines$from[1:2], 4))
  expect_identical(lines$from[2], 0)
})

test_that("tutplot_importance() draws labels in place of variable names", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  imp <- gauge(boosted_stumps())
  f <- tempfile(fileext = ".pdf")
  g <- tempfile(fileext = ".pdf")
  # a device of our own for the last call, which has no file
  grDevices::pdf(NULL)
  on.exit(
    {
      grDevices::dev.off()
      unlink(c(f, g))
    },
    add = TRUE
  )

  # plain text; a variable without an entry keeps its name
  drawn <- tutplot_importance(
    imp,
    labels = c(n.o = "Sample Size", power.o = "Power"),
    file = f
  )
  text <- read_pdf_text(f)
  expect_match(text, "Sample Size", fixed = TRUE, useBytes = TRUE)
  expect_match(text, "Power", fixed = TRUE, useBytes = TRUE)
  expect_no_match(text, "n.o", fixed = TRUE, useBytes = TRUE)
  expect_match(text, "effect_size.o", fixed = TRUE, useBytes = TRUE)
  # the rows it returns keep the names in the data
  expect_identical(drawn$variable, imp$variable)

  # plotmath, for an italic p
  tutplot_importance(
    imp,
    labels = list(p_value.o = quote(italic(p) ~ Value), n.o = "Sample Size"),
    file = g
  )
  text <- read_pdf_text(g)
  expect_match(text, "Value", fixed = TRUE, useBytes = TRUE)
  expect_match(text, "Sample Size", fixed = TRUE, useBytes = TRUE)
  expect_no_match(text, "p_value.o", fixed = TRUE, useBytes = TRUE)
  # an expression vector works as well as a list
  expect_no_error(
    tutplot_importance(imp, labels = expression(p_value.o = italic(p) ~ Value))
  )

  skip_if_not(nzchar(Sys.which("pdffonts")), "pdffonts not available")
  expect_true(any(grepl("Oblique", read_pdf_fonts(g), useBytes = TRUE)))
  expect_false(any(grepl("Oblique", read_pdf_fonts(f), useBytes = TRUE)))
})

test_that("tutplot_importance() puts plain-text labels on the y-axis", {
  # read off the display list, so this runs where pdftotext is missing
  imp <- gauge(boosted_stumps())
  labels <- c(n.o = "Sample Size", power.o = "Power")
  drawn <- record_calls(tutplot_importance(imp, labels = labels))
  named <- imp$variable %in% names(labels)
  expected <- imp$variable
  expected[named] <- labels[imp$variable[named]]
  # one character vector, the top row last, as axis() draws from the bottom
  expect_identical(find_y_axes(drawn$calls)[[1]][[4]], rev(expected))
})

test_that("tutplot_importance() refuses labels it cannot place", {
  imp <- gauge(boosted_stumps())
  expect_error(
    tutplot_importance(imp, labels = c(nope = "Nope", n.o = "Sample Size")),
    "not in `importance`: nope"
  )
  expect_error(tutplot_importance(imp, labels = "Power"), "must be named")
  expect_error(
    tutplot_importance(imp, labels = list(n.o = 1)),
    "Each entry of `labels` must be one string or a plotmath expression."
  )
})

test_that("tutplot_importance() sizes the left margin to the labels drawn", {
  imp <- gauge(boosted_stumps())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  long <- quote(italic(p) ~ "Value with a very long tail of words")

  # the margin is measured on what axis() draws, not on the variable names
  measured <- NULL
  real_margin <- compute_left_margin
  local_mocked_bindings(
    compute_left_margin = function(labels) {
      measured <<- labels
      real_margin(labels)
    }
  )
  tutplot_importance(imp, labels = list(p_value.o = long))
  expect_true(is.expression(measured))
  expect_true(any(vapply(measured, identical, logical(1), long)))
  expect_false("p_value.o" %in% as.character(measured))

  # a label wider than its name widens the margin
  set_figure_par(reserve_legend = FALSE)
  expect_gt(
    compute_left_margin(as.expression(list(long))),
    compute_left_margin("p_value.o")
  )
})

test_that("tutplot_importance() draws an expression() entry as its plotmath", {
  imp <- gauge(boosted_stumps())
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  measured <- NULL
  real_margin <- compute_left_margin
  local_mocked_bindings(
    compute_left_margin = function(labels) {
      measured <<- labels
      real_margin(labels)
    }
  )
  label <- quote(italic(p) ~ Value)
  tutplot_importance(imp, labels = list(p_value.o = as.expression(label)))
  # one expression vector of calls, not an expression nested in another
  expect_true(is.expression(measured))
  expect_true(any(vapply(measured, identical, logical(1), label)))
})

test_that("plot.gauge() draws the variable names as typed", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  f <- tempfile(fileext = ".pdf")
  on.exit(unlink(f), add = TRUE)

  grDevices::pdf(f)
  plot(gauge(boosted_stumps()))
  grDevices::dev.off()

  text <- read_pdf_text(f)
  expect_match(text, "p_value.o", fixed = TRUE, useBytes = TRUE)
  expect_match(text, "n.o", fixed = TRUE, useBytes = TRUE)
})

test_that("the figure titles its axis in title case, plot() in sentence case", {
  skip_if_not(nzchar(Sys.which("pdftotext")), "pdftotext not available")
  imp <- gauge(boosted_stumps())
  f <- tempfile(fileext = ".pdf")
  g <- tempfile(fileext = ".pdf")
  # a device of our own, so nothing is left open if a call fails
  grDevices::pdf(NULL)
  on.exit(
    {
      grDevices::dev.off()
      unlink(c(f, g))
    },
    add = TRUE
  )

  tutplot_importance(imp, file = f)
  grDevices::pdf(g)
  plot(imp)
  grDevices::dev.off()

  figure <- read_pdf_text(f)
  expect_match(figure, "Relative Importance (%)", fixed = TRUE, useBytes = TRUE)
  expect_no_match(figure, "Relative importance", fixed = TRUE, useBytes = TRUE)
  method <- read_pdf_text(g)
  expect_match(method, "Relative importance (%)", fixed = TRUE, useBytes = TRUE)
  expect_no_match(method, "Relative Importance", fixed = TRUE, useBytes = TRUE)
})
