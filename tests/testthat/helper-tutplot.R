# Read what a figure drew off the display list: each element of `calls` is one
# drawing call, its C entry point first, then the evaluated arguments. `panels`
# holds the par() settings each panel starts with, such as its margins, which
# the display list lacks. `...` goes to pdf(), for the manuscript's size
record_calls <- function(expr, ...) {
  grDevices::pdf(NULL, ...)
  on.exit(grDevices::dev.off(), add = TRUE)
  grDevices::dev.control("enable")
  panels <- list()
  hooks <- getHook("plot.new")
  setHook("plot.new", \(...) {
    panels[[length(panels) + 1L]] <<- graphics::par(no.readonly = TRUE)
  })
  on.exit(setHook("plot.new", hooks, "replace"), add = TRUE)
  value <- force(expr)
  calls <- lapply(grDevices::recordPlot()[[1]], \(item) item[[2]])
  list(value = value, calls = calls, panels = panels)
}

# the calls to one C entry point, such as "C_plotXY" or "C_axis"
find_calls <- function(calls, name) {
  Filter(\(call) identical(call[[1]]$name, name), calls)
}

# the scale of a project or benchmark figure: the panel's limits, the height of
# the n labels and the ticks of the y-axis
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

# the dashed segments of a project or benchmark figure: the reference line and,
# when asked, the mean of the estimates
find_dashed <- function(calls) {
  Filter(\(call) identical(call$lty, 2), find_calls(calls, "C_segments"))
}

# whether a segments() call belongs to an axis of categories: black, one line
# width, flat ends. No other line of a figure is all three
is_category_line <- function(call) {
  identical(call$col, "black") &&
    identical(call$lwd, 1) &&
    identical(call$lend, "butt")
}

# the flat T's of a category axis, one row per category: the line runs from
# `from` to `to` along the axis at `edge`, and the stem at `at` ends at `tip`
read_category_axis <- function(calls, side) {
  drawn <- Filter(is_category_line, find_calls(calls, "C_segments"))
  if (length(drawn) != 2L) {
    stop("a category axis takes two segments() calls, got ", length(drawn), ".")
  }
  # C_segments takes x0, y0, x1 and y1
  along <- if (side == 1) c(2, 4) else c(3, 5)
  across <- if (side == 1) c(3, 5) else c(2, 4)
  line <- drawn[[1]]
  stem <- drawn[[2]]
  # the line lies on the axis, and the stem starts there and leaves it upright
  stopifnot(
    line[[across[1]]] == line[[across[2]]],
    line[[across[1]]] == stem[[across[1]]],
    stem[[along[1]]] == stem[[along[2]]]
  )
  data.frame(
    at = as.numeric(stem[[along[1]]]),
    from = line[[along[1]]],
    to = line[[along[2]]],
    edge = line[[across[1]]],
    tip = stem[[across[2]]]
  )
}

# the lines the bars of draw_logo_cv() are made of, one row each, in drawing
# order; its other segments are dashed or belong to the x-axis
read_bars <- function(calls) {
  segments <- Filter(
    \(call) !identical(call$lty, 2) && !is_category_line(call),
    find_calls(calls, "C_segments")
  )
  rows <- lapply(segments, \(call) {
    data.frame(
      x = call[[2]],
      lower = unname(call[[3]]),
      upper = unname(call[[5]]),
      lwd = call$lwd,
      lend = call$lend,
      col = call$col,
      # a band, not its outline: only the color of a band has an opacity
      band = nchar(call$col) == 9L
    )
  })
  do.call(rbind, rows)
}

# the bands among them as they look: `bottom` and `top` are the outermost points
# drawn, where a round end reaches past its line by half the line width
read_bands <- function(drawn) {
  bars <- read_bars(drawn$calls)
  bands <- bars[bars$band, ]
  reach <- ifelse(bands$lend == "round", bands$lwd / 2, 0) * measure_lwd(drawn)
  bands$bottom <- bands$lower - reach
  bands$top <- bands$upper + reach
  bands
}

# one line width, in units of the y-axis of a figure with one panel
measure_lwd <- function(drawn) {
  limits <- find_calls(drawn$calls, "C_plot_window")[[1]][[3]]
  # plot() widens the limits by 4 percent at each end, and a device draws 96
  # line widths to the inch
  1.08 * diff(limits) / drawn$panels[[1]]$pin[2] / 96
}

# the marks points() drew, one row each, in drawing order
read_marks <- function(calls) {
  # plot(NULL) records a call without points
  drawn <- Filter(
    \(call) identical(call[[3]], "p") && length(call[[2]]$x) > 0L,
    find_calls(calls, "C_plotXY")
  )
  # C_plotXY takes the points 1st, `pch` 3rd, `col` 5th, `cex` 7th and `lwd` 8th
  rows <- lapply(drawn, \(call) {
    data.frame(
      x = call[[2]]$x,
      y = call[[2]]$y,
      pch = call[[4]],
      col = call[[6]],
      cex = call[[8]],
      lwd = call[[9]]
    )
  })
  marks <- do.call(rbind, rows)
  # without a symbol, nothing is drawn
  marks[!is.na(marks$pch), ]
}

# the dots of a project figure as they look, from left to right: the last mark
# at a position lies on top, after the white halo and the outline
read_dots <- function(calls) {
  marks <- read_marks(calls)
  marks <- marks[!duplicated(marks$x, fromLast = TRUE), ]
  marks[order(marks$x), ]
}

# an ensemble that fits its data without error: two stumps carve the set, and
# a few rounds find them
fit_separable <- function() {
  set.seed(1)
  data <- data.frame(
    power.o = stats::runif(60),
    n.o = stats::runif(60, 10, 500)
  )
  data$replicate <- factor(
    ifelse(data$power.o > 0.6 & data$n.o > 200, "success", "failure"),
    levels = c("failure", "success")
  )
  fit <- rpart::rpart(
    replicate ~ power.o + n.o,
    data = data,
    method = "class",
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = 10, eta = 1, verbose = FALSE, check_inputs = FALSE)
  list(fit = fit, data = data)
}

# a LOGO-CV of a small ensemble over the six projects, without intervals
logocv_res <- function() {
  df_noholz <- drop_holz()
  fit <- rpart::rpart(
    replicate ~ power.o + effect_size.o + n.o + p_value.o,
    data = df_noholz,
    method = "class",
    maxdepth = 1,
    model = TRUE
  ) |>
    adaboost(n_iter = 5, eta = 1, verbose = FALSE)
  logo_cv(fit, data = df_noholz, group = "pid", verbose = FALSE)
}

# Move to a new, empty working directory until the calling test ends, where the
# Rplots.pdf of R's default device would show. Returns its path
local_empty_dir <- function(env = parent.frame()) {
  path <- tempfile("figures")
  dir.create(path)
  old <- setwd(path)
  restore <- function() {
    setwd(old)
    unlink(path, recursive = TRUE)
  }
  # as on.exit() in the calling test would
  do.call(on.exit, list(as.call(list(restore)), add = TRUE), envir = env)
  path
}

# the text and the fonts a PDF draws; callers match bytes, because both tools
# print UTF-8 and pdf() draws a hyphen as a minus sign
read_pdf_text <- function(path) {
  paste(system2("pdftotext", c(path, "-"), stdout = TRUE), collapse = " ")
}
read_pdf_fonts <- function(path) system2("pdffonts", path, stdout = TRUE)

# the width and height of a PDF's page, in points
read_page_size <- function(path) {
  # pdfinfo prints dates in the system encoding; match bytes, not characters
  out <- system2("pdfinfo", path, stdout = TRUE)
  size <- grep("^Page size", out, value = TRUE, useBytes = TRUE)
  as.numeric(regmatches(size, gregexpr("[0-9.]+", size))[[1]])[1:2]
}
