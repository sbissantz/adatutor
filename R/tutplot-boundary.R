#' Plot a two-feature decision boundary
#'
#' Draws the region each class is assigned to over a grid of two features,
#' with the boundary between them and the data on top. Takes a single rpart
#' tree or an [adaboost()] ensemble. The boundary is the zero line of a
#' continuous score: the margin for an ensemble, and the fitted probability of
#' the second class minus 0.5 for a tree.
#'
#' @param fit An rpart tree or a fit from [adaboost()].
#' @param data A data frame with the model's predictors and the outcome. It
#'   supplies the points, and its range sets each of `xlim` and `ylim` that is
#'   `NULL`. Predictors other than `features` are held at their median in
#'   `data`.
#' @param features The names of the two features. `NULL` works when the model
#'   has exactly two predictors and stops otherwise.
#' @param shade `"margin"` or `"class"`. `"margin"` lays the viridis scale
#'   over the score, centered on zero, so the classes sit at its ends. For a
#'   tree, the scale runs from -0.5 to 0.5. For an ensemble, it runs to the
#'   largest absolute margin inside the plotting window, so its colors compare
#'   only across plots of one fit on the same `xlim` and `ylim`, and only when
#'   the fit has exactly the two plotted predictors. `"class"` tints each side
#'   in a flat color.
#' @param resolution The number of grid points per axis.
#' @param palette Two colors, for the negative and the positive class.
#'   Defaults to `viridisLite::viridis(2)`.
#' @param opacity The opacity of the fill. Defaults to 0.18 for `"class"` and
#'   0.65 for `"margin"`.
#' @param show_points Whether to draw the data. Each point is filled with the
#'   color of its observed class; misclassified points are paler and smaller.
#' @param legend_pos Where to put the legend of `shade = "class"`: `"top"`
#'   puts it above the panel, and any other [graphics::legend()] keyword puts
#'   it inside. `shade = "margin"` draws no legend, only the color bar. `NULL`
#'   leaves out both. The legend and the color bar name the classes by the
#'   outcome's levels.
#' @param add_colorbar Whether `shade = "margin"` draws a color bar above the
#'   panel. Without it, the figure has no key. A panel too narrow for the bar
#'   and its end labels gets no bar.
#' @param main,subtitle An optional title and gray subtitle above the panel.
#' @param xlab,ylab Axis labels. `NULL` uses the feature names.
#' @param xlim,ylim The plotting range of the first and the second feature,
#'   each as two finite numbers in increasing order. The shading and the
#'   boundary are computed over this range at `resolution` points per axis, and
#'   points outside it are left out. `NULL` uses the range in `data`. The same
#'   limits put two plots of one fit on the same axes, such as one of the
#'   training set and one of the test set. The two show the same boundary only
#'   when the fit has exactly the two plotted predictors: any other predictor
#'   is held at its median in `data`, which differs between the sets.
#'   [tutplot_boundaries()] draws such plots side by side in one figure.
#' @param xticks,yticks Where to put the ticks of the x-axis and the y-axis,
#'   as finite numbers. Ticks outside `xlim` and `ylim` are left out. `NULL`
#'   lets [graphics::axis()] place them.
#' @param file A path to write a PDF to, or `NULL` to draw on the current
#'   device.
#' @param width,height,pointsize Passed to [grDevices::pdf()]; ignored when
#'   `file` is `NULL`.
#' @param ... Passed to [graphics::plot()].
#'
#' @return Invisibly, a list with the axis sequences `x1` and `x2`, the matrix
#'   of scores `z`, the feature names `features`, the number of misclassified
#'   points `n_misclassified`, and the number of points with an observed class
#'   `n_points`. The counts cover all rows of `data`, including those outside
#'   `xlim` and `ylim`. They are `NA` when `data` has no outcome column. An
#'   outcome that is not a two-level factor, 0/1, -1/1, or logical gives `NA`
#'   counts with `show_points = FALSE` and an error with `show_points = TRUE`.
#'
#' @family tutorial plots
#' @seealso [tutplot] for the other figures.
#'
#' @examples
#' data(altmext_splits)
#' train <- altmext_splits$train
#'
#' # a stump, drawn as the boundary it makes
#' h <- rpart::rpart(
#'   replicate ~ power.o + n.o,
#'   data = train,
#'   method = "class",
#'   maxdepth = 1
#' )
#' grid <- tutplot_boundary(h, train, resolution = 60)
#' grid$features
#' # the points the stump puts in the wrong class, and all points
#' grid$n_misclassified
#' grid$n_points
#'
#' # flat tints instead of the margin scale
#' tutplot_boundary(h, train, resolution = 60, shade = "class")
#'
#' # the test set on the axes of the training set, up to a sample size of 750
#' test <- altmext_splits$test
#' tutplot_boundary(
#'   h,
#'   test,
#'   resolution = 60,
#'   xlim = range(train$power.o),
#'   ylim = c(0, 750)
#' )
#'
#' @export
tutplot_boundary <- function(
  fit,
  data,
  features = NULL,
  shade = "margin",
  resolution = 150,
  palette = NULL,
  opacity = NULL,
  show_points = TRUE,
  legend_pos = "top",
  add_colorbar = TRUE,
  main = NULL,
  subtitle = NULL,
  xlab = NULL,
  ylab = NULL,
  xlim = NULL,
  ylim = NULL,
  xticks = NULL,
  yticks = NULL,
  file = NULL,
  width = tutplot_opts$full[["width"]],
  height = tutplot_opts$full[["height"]],
  pointsize = tutplot_opts$pointsize,
  ...
) {
  # scalar default: a vector would make formals() contradict the docs
  shade <- match.arg(shade, c("class", "margin"))
  check_df(data)
  check_resolution(resolution)
  check_limits(xlim)
  check_limits(ylim)
  check_ticks(xticks)
  check_ticks(yticks)

  roles <- read_variables(fit)
  predictors <- roles$predictors
  if (is.null(features)) {
    if (length(predictors) != 2L) {
      stop(
        "`features` must name two columns: this model has ",
        length(predictors),
        " predictors (",
        paste(predictors, collapse = ", "),
        "). Pick the two to plot rather than leaving it to be guessed.",
        call. = FALSE
      )
    }
    features <- predictors
  }
  if (length(features) != 2L) {
    stop("`features` must name exactly two columns.", call. = FALSE)
  }
  check_columns(data, features)

  # the limits drive the grid as well as the window, so the shading fills a
  # window wider than the data and keeps its resolution in a narrower one
  xlim <- xlim %||% range(data[[features[1]]], na.rm = TRUE)
  ylim <- ylim %||% range(data[[features[2]]], na.rm = TRUE)
  surface <- compute_surface(fit, data, features, xlim, ylim, resolution)
  points <- prepare_points(fit, data, roles$outcome, show_points)
  labels <- points$labels

  if (is.null(palette)) {
    # the scale's two ends are the classes; nothing in between is claimed
    palette <- viridisLite::viridis(2)
  }
  if (is.null(opacity)) {
    # a flat tint only has to hint; a ramp has to be read, so it needs weight
    opacity <- if (shade == "class") 0.18 else 0.65
  }

  # the same tests decide what is drawn and the room it gets: only the class
  # legend at "top" and the color bar sit in the strip above the panel
  legend_drawn <- shade == "class" && !is.null(legend_pos) && !is.null(labels)
  colorbar_drawn <- shade == "margin" &&
    isTRUE(add_colorbar) &&
    !is.null(legend_pos)
  strip_drawn <- (legend_drawn && identical(legend_pos, "top")) ||
    colorbar_drawn

  # size the top margin from what is drawn: strip, sub-title and title. A color
  # bar skipped for lack of room keeps its band: room is known only after par()
  top_margin <- 1.0 +
    (if (strip_drawn) 1.9 else 0) +
    (if (!is.null(subtitle)) 1.2 else 0) +
    (if (!is.null(main)) 1.4 else 0)
  # after the checks and the grid, so a rejected argument writes no file
  if (!is.null(file)) {
    grDevices::pdf(file, width = width, height = height, pointsize = pointsize)
    on.exit(grDevices::dev.off(), add = TRUE)
  }
  old_par <- graphics::par(mar = c(4.4, 4.8, top_margin, 1.4) + 0.1)
  # run before the dev.off() above, so par() is restored on the right device
  on.exit(graphics::par(old_par), add = TRUE, after = FALSE)

  # no box, and no axes yet: draw_axes() adds them on top of the shading
  graphics::plot(
    NULL,
    xlim = range(surface$x1),
    ylim = range(surface$x2),
    axes = FALSE,
    xlab = "",
    ylab = "",
    ...
  )
  draw_surface(surface, fit, shade, palette, opacity)
  draw_axes(c(1, 2), drop_outside(xticks, xlim), drop_outside(yticks, ylim))
  draw_axis_title(xlab %||% features[1], side = 1)
  draw_axis_title(ylab %||% features[2], side = 2)
  if (!is.null(main)) {
    graphics::mtext(
      main,
      3,
      line = top_margin - 1.5,
      adj = 0,
      font = 2,
      cex = 0.95
    )
  }
  if (!is.null(subtitle)) {
    graphics::mtext(
      subtitle,
      3,
      line = if (strip_drawn) strip_layout$subtitle else 0.5,
      adj = 0,
      cex = tutplot_opts$cex_note,
      col = "grey45"
    )
  }

  if (!is.null(points$class)) {
    draw_points(
      points,
      data[[features[1]]],
      data[[features[2]]],
      palette,
      xlim,
      ylim
    )
  }
  if (legend_drawn) {
    draw_class_legend(labels, palette, legend_pos)
  }
  if (colorbar_drawn) {
    # the ramp's ends are the classes, so the bar is the legend
    draw_colorbar(opacity, labels)
  }

  invisible(list(
    x1 = surface$x1,
    x2 = surface$x2,
    z = surface$z,
    features = features,
    n_misclassified = points$n_misclassified,
    n_points = points$n_points
  ))
}

#' Plot one decision boundary over several data sets
#'
#' Draws the boundary of one fit in panels side by side, one per data set,
#' such as the training set and the test set. The panels share the axes, the
#' shading, the boundary and one key above them, and each shows the points of
#' its own data set. Only the left panel carries the y-axis.
#'
#' The fit must have exactly the two plotted predictors: any other predictor
#' would be held at its median in each data set, so the panels would not show
#' the same boundary.
#'
#' @inheritParams tutplot_boundary
#' @param data A list of two or more data frames, one per panel from left to
#'   right, each with the two features and, for the points, the outcome. The
#'   list's names, if any, name the counts that are returned.
#' @param features The names of the two features, for the x-axis and the
#'   y-axis. They must be the fit's two predictors. `NULL` takes them in the
#'   order of the model.
#' @param add_colorbar Whether `shade = "margin"` draws a color bar centered
#'   above the panels. Without it, the figure has no key. `shade = "class"`
#'   draws the class legend there instead, if a data set has an outcome.
#' @param xlim,ylim The plotting range of the first and the second feature,
#'   shared by all panels, each as two finite numbers in increasing order. The
#'   shading and the boundary are computed over this range at `resolution`
#'   points per axis, and points outside it are left out. `NULL` uses the
#'   range over all data sets.
#' @param width,height,pointsize Passed to [grDevices::pdf()]; ignored when
#'   `file` is `NULL`. The default width is the `full` width of
#'   [tutplot_opts], and the default height suits two panels.
#' @param ... Passed to [graphics::plot()] for each panel. `main` and `sub`
#'   are refused: they would title every panel and cover the key.
#'
#' @return Invisibly, a list with what the panels share: the axis sequences
#'   `x1` and `x2`, the matrix of scores `z` and the feature names `features`.
#'   It also holds the counts of each panel: the number of misclassified points
#'   `n_misclassified` and the number of points with an observed class
#'   `n_points`, each an integer vector with one element per data set, named
#'   as `data` is. The counts cover all rows of a data set, including those
#'   outside `xlim` and `ylim`, and are `NA` for a data set without an outcome
#'   column.
#'
#' @family tutorial plots
#' @seealso [tutplot_boundary()] for one data set.
#'
#' @examples
#' data(altmext_splits)
#' train <- altmext_splits$train
#' test <- altmext_splits$test
#'
#' # a stump of two predictors, on the training and the test set
#' h <- rpart::rpart(
#'   replicate ~ power.o + n.o,
#'   data = train,
#'   method = "class",
#'   maxdepth = 1
#' )
#' drawn <- tutplot_boundaries(
#'   h,
#'   list(train = train, test = test),
#'   resolution = 60,
#'   xlim = range(train$power.o),
#'   ylim = c(0, 750),
#'   xlab = "Power",
#'   ylab = "Sample Size"
#' )
#' # the stump's errors in each set
#' drawn$n_misclassified
#' drawn$n_points
#'
#' @export
tutplot_boundaries <- function(
  fit,
  data,
  features = NULL,
  shade = "margin",
  resolution = 150,
  palette = NULL,
  opacity = NULL,
  show_points = TRUE,
  add_colorbar = TRUE,
  xlab = NULL,
  ylab = NULL,
  xlim = NULL,
  ylim = NULL,
  xticks = NULL,
  yticks = NULL,
  file = NULL,
  width = tutplot_opts$full[["width"]],
  height = 3.66,
  pointsize = tutplot_opts$pointsize,
  ...
) {
  shade <- match.arg(shade, c("class", "margin"))
  check_df_list(data)
  check_resolution(resolution)
  check_limits(xlim)
  check_limits(ylim)
  check_ticks(xticks)
  check_ticks(yticks)
  titles <- intersect(c("main", "sub"), ...names())
  if (length(titles)) {
    stop(
      "`",
      titles[1],
      "` would title every panel and cover the key. Put the title in the ",
      "figure's caption instead.",
      call. = FALSE
    )
  }

  roles <- read_variables(fit)
  predictors <- roles$predictors
  # any other predictor is held at each data set's own median, so the panels
  # would show different surfaces
  if (length(predictors) != 2L) {
    stop(
      "`fit` must have exactly the two plotted predictors: this model has ",
      length(predictors),
      " (",
      paste(predictors, collapse = ", "),
      "). With more, each panel would hold the others at its own data's ",
      "medians and show a different boundary.",
      call. = FALSE
    )
  }
  features <- features %||% predictors
  if (length(features) != 2L || !setequal(features, predictors)) {
    stop(
      "`features` must name the fit's two predictors, ",
      paste(predictors, collapse = " and "),
      ".",
      call. = FALSE
    )
  }
  for (i in seq_along(data)) {
    check_columns(data[[i]], features, argument = paste0("data[[", i, "]]"))
  }

  # one window for all panels, so they compare
  find_pooled_range <- function(feature, argument) {
    values <- unlist(lapply(data, `[[`, feature))
    # range() warns and returns Inf when it has no value to read
    limits <- suppressWarnings(range(values, na.rm = TRUE))
    if (!all(is.finite(limits))) {
      stop(
        "`",
        argument,
        "` cannot be set from the data: no data set has a finite value of ",
        feature,
        ". Give `",
        argument,
        "`.",
        call. = FALSE
      )
    }
    limits
  }
  xlim <- xlim %||% find_pooled_range(features[1], "xlim")
  ylim <- ylim %||% find_pooled_range(features[2], "ylim")
  # scored once: the fit has no other predictor to hold at a data set's median
  surface <- compute_surface(fit, NULL, features, xlim, ylim, resolution)
  points <- lapply(data, \(set) {
    prepare_points(fit, set, roles$outcome, show_points)
  })
  # one key names the classes of all panels, so they must be coded alike
  labels <- unique(Filter(Negate(is.null), lapply(points, `[[`, "labels")))
  if (length(labels) > 1L) {
    stop(
      "The data sets code the outcome differently. Give the outcome the ",
      "same classes, in the same order, in every data set.",
      call. = FALSE
    )
  }
  labels <- if (length(labels)) labels[[1]]

  if (is.null(palette)) {
    # the scale's two ends are the classes; nothing in between is claimed
    palette <- viridisLite::viridis(2)
  }
  if (is.null(opacity)) {
    # a flat tint only has to hint; a ramp has to be read, so it needs weight
    opacity <- if (shade == "class") 0.18 else 0.65
  }
  # a class legend needs class names; with none, no data set shows its points
  legend_drawn <- shade == "class" && !is.null(labels)
  colorbar_drawn <- shade == "margin" && isTRUE(add_colorbar)
  # in lines: the left margin of tutplot_boundary(), and on top one line plus
  # the strip it draws its key in
  top_margin <- 1.0 + (if (legend_drawn || colorbar_drawn) 1.9 else 0)
  margin <- c(4.0, 4.9, top_margin, 1.0)
  xticks <- drop_outside(xticks, xlim)
  yticks <- drop_outside(yticks, ylim)

  # after the checks and the grid, so a rejected argument writes no file; the
  # figure can still turn out too small, and then its file is removed
  finished <- FALSE
  if (!is.null(file)) {
    grDevices::pdf(file, width = width, height = height, pointsize = pointsize)
    on.exit(
      {
        grDevices::dev.off()
        if (!finished) {
          unlink(file)
        }
      },
      add = TRUE
    )
  }
  # mar alone is restored: it puts the plot region back on margins, and a
  # device too small for a plot reports a plt that cannot be set back
  old_mar <- graphics::par("mar")
  on.exit(graphics::par(mar = old_mar), add = TRUE, after = FALSE)
  # plt places the panels, but find_strip_y() reads a line's height off
  # mai / mar, which a top margin of 0 on the device would leave undefined
  graphics::par(mar = margin)
  # in a layout, plot.new() is what moves to the cell the figure is drawn in,
  # so the figure is opened before the panels are sized from that cell
  graphics::par(plt = c(0, 1, 0, 1))
  graphics::plot.new()
  regions <- place_panels(length(data), margin)

  for (i in seq_along(data)) {
    graphics::par(plt = regions$panels[[i]], new = TRUE)
    graphics::plot(
      NULL,
      xlim = range(surface$x1),
      ylim = range(surface$x2),
      axes = FALSE,
      xlab = "",
      ylab = "",
      ...
    )
    draw_surface(surface, fit, shade, palette, opacity)
    # the panels share the y-axis, so only the first one draws it
    if (i == 1L) {
      draw_axes(c(1, 2), xticks, yticks)
      draw_axis_title(ylab %||% features[2], side = 2)
    } else {
      draw_axes(1, xticks)
    }
    if (!is.null(points[[i]]$class)) {
      draw_points(
        points[[i]],
        data[[i]][[features[1]]],
        data[[i]][[features[2]]],
        palette,
        xlim,
        ylim
      )
    }
  }

  # one region over all panels centers the x label and the key over them
  graphics::par(plt = regions$all, new = TRUE)
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 1))
  draw_axis_title(xlab %||% features[1], side = 1)
  if (legend_drawn) {
    draw_class_legend(labels, palette, "top")
  }
  if (colorbar_drawn) {
    draw_colorbar(opacity, labels)
  }

  finished <- TRUE
  invisible(list(
    x1 = surface$x1,
    x2 = surface$x2,
    z = surface$z,
    features = features,
    n_misclassified = vapply(points, `[[`, integer(1), "n_misclassified"),
    n_points = vapply(points, `[[`, integer(1), "n_points")
  ))
}

#' Score a grid of two features over the plotting window
#'
#' @param data The data whose medians hold the predictors other than
#'   `features`; `NULL` when there are none.
#' @return A list with the axis sequences `x1` and `x2`, the matrix of scores
#'   `z`, and `undivided`, whether one class covers the whole window.
#' @noRd
compute_surface <- function(fit, data, features, xlim, ylim, resolution) {
  make_axis <- function(limits) {
    seq(limits[1], limits[2], length.out = resolution)
  }
  x1 <- make_axis(xlim)
  x2 <- make_axis(ylim)

  # expand.grid varies x1 fastest, so nrow = length(x1) gives the layout
  # image() and contour() expect
  grid <- expand.grid(stats::setNames(list(x1, x2), features))
  for (predictor in setdiff(read_variables(fit)$predictors, features)) {
    grid[[predictor]] <- stats::median(data[[predictor]], na.rm = TRUE)
  }
  z <- matrix(score_grid(fit, grid), nrow = resolution)

  undivided <- all(z > 0, na.rm = TRUE) || all(z <= 0, na.rm = TRUE)
  if (undivided) {
    warning(
      "the model assigns one class over the whole plotting window, so there ",
      "is no boundary to draw.",
      call. = FALSE
    )
  }
  list(x1 = x1, x2 = x2, z = z, undivided = undivided)
}

#' Read the classes of a data set's points and whether the fit got them right
#'
#' @return A list with the title-case class names `labels`, each point's class
#'   `class` as 0 or 1, the flags `misclassified`, and the counts
#'   `n_misclassified` and `n_points`. Without an outcome, all but the counts
#'   are `NULL`, and the counts are `NA`. `class` is `NULL` unless the points
#'   are drawn.
#' @noRd
prepare_points <- function(fit, data, outcome, show_points) {
  labels <- read_class_labels(data, outcome)
  if (!is.null(labels)) {
    # title case like every other label the figures draw
    labels <- tools::toTitleCase(labels)
  }

  n_misclassified <- NA_integer_
  n_points <- NA_integer_
  misclassified <- NULL
  if (!is.null(labels)) {
    misclassified <- find_misclassified(fit, data, outcome)
  }
  if (!is.null(misclassified)) {
    n_misclassified <- sum(misclassified, na.rm = TRUE)
    n_points <- sum(!is.na(misclassified))
  }
  class <- NULL
  if (show_points && !is.null(labels)) {
    # stops for an outcome that is not two classes
    class <- as_binary(data[[outcome]])
  }
  list(
    labels = labels,
    class = class,
    misclassified = misclassified,
    n_misclassified = n_misclassified,
    n_points = n_points
  )
}

#' Shade the plot window by the score and draw the boundary on it
#' @noRd
draw_surface <- function(surface, fit, shade, palette, opacity) {
  x1 <- surface$x1
  x2 <- surface$x2
  z <- surface$z
  # useRaster: one image instead of resolution^2 rectangles, so no white
  # seams and a pdf about 14 times smaller; needs make_axis()'s equal grid
  if (shade == "class") {
    # zlim ties 0 and 1 to the two colors: a window of one class is a constant
    # matrix, which image() would otherwise draw in the first color
    graphics::image(
      x1,
      x2,
      (z > 0) * 1,
      col = grDevices::adjustcolor(palette, alpha.f = opacity),
      zlim = c(0, 1),
      add = TRUE,
      useRaster = TRUE
    )
  } else {
    # the whole viridis scale, centered on zero: the classes sit at its ends,
    # uncertainty in the middle; the ends reach as far as the score can
    reach <- find_reach(fit, z)
    n_colors <- 64L
    breaks <- seq(-reach, reach, length.out = n_colors + 1L)
    ramp <- viridisLite::viridis(n_colors)
    # nudge the extremes inside: a pure leaf sits exactly on an outer break
    nudge <- (2 * reach) / (2 * n_colors)
    clamped <- pmin(pmax(z, -reach + nudge), reach - nudge)
    graphics::image(
      x1,
      x2,
      clamped,
      col = grDevices::adjustcolor(ramp, alpha.f = opacity),
      breaks = breaks,
      add = TRUE,
      useRaster = TRUE
    )
  }

  # no zero line to draw, and contour() warns on a flat surface
  if (!surface$undivided) {
    graphics::contour(
      x1,
      x2,
      z,
      levels = 0,
      add = TRUE,
      drawlabels = FALSE,
      lwd = 1.0,
      col = "grey15"
    )
  }
}

#' Draw the axes on sides 1 and 2 as the other figures have them
#'
#' @param xticks,yticks Where to put the ticks; `NULL` lets axis() place them.
#' @noRd
draw_axes <- function(sides, xticks = NULL, yticks = NULL) {
  # not set_figure_par(): these figures have margins of their own
  draw_axis <- function(side, at) {
    graphics::axis(
      side,
      at = at,
      mgp = tutplot_opts$mgp,
      tcl = tutplot_opts$tcl,
      cex.axis = tutplot_opts$cex_axis,
      las = 1
    )
  }
  if (1 %in% sides) {
    draw_axis(1, xticks)
  }
  if (2 %in% sides) {
    draw_axis(2, yticks)
  }
}

#' Label the x-axis (side 1) or the y-axis (side 2)
#' @noRd
draw_axis_title <- function(text, side) {
  graphics::mtext(text, side = side, line = if (side == 1) 2.7 else 3.5)
}

#' Draw the points of one data set inside the limits
#'
#' @param points The output of prepare_points().
#' @param x,y The two features of each point.
#' @noRd
draw_points <- function(points, x, y, palette, xlim, ylim) {
  misclassified <- points$misclassified
  look <- style_points(points$class, misclassified, palette)
  # left out rather than cut at the edge: plot() pads the window by 4
  # percent, and a point in that band would sit outside the shading
  outside <- find_outside(x, y, xlim, ylim)
  # one call, misclassified first, so the correct points are drawn on top
  drawn <- setdiff(order(!misclassified), which(outside))
  graphics::points(
    x[drawn],
    y[drawn],
    pch = 21,
    cex = look$cex[drawn],
    lwd = look$lwd[drawn],
    col = look$ring[drawn],
    bg = look$fill[drawn]
  )
}

#' Draw the legend of the class shading
#'
#' @param legend_pos `"top"` for the strip above the plot region, or another
#'   legend() keyword for inside it.
#' @noRd
draw_class_legend <- function(labels, palette, legend_pos) {
  legend_args <- list(
    legend = rev(labels),
    pch = 21,
    pt.bg = rev(palette),
    col = rev(choose_ink(palette)),
    pt.lwd = ring_width[["correct"]],
    pt.cex = 1.2,
    bty = "n",
    cex = tutplot_opts$cex_note,
    xpd = NA
  )
  if (identical(legend_pos, "top")) {
    # centered in the margin above the panel, so it never covers a study
    usr <- graphics::par("usr")
    legend_args$x <- (usr[1] + usr[2]) / 2
    # one row, so the box's middle is the text's line
    legend_args$y <- find_strip_y(strip_layout$legend)
    legend_args$xjust <- 0.5
    legend_args$yjust <- 0.5
    legend_args$horiz <- TRUE
    # each key its own width; `horiz` otherwise pads all to the widest label
    legend_args$text.width <- NA
    legend_args$x.intersp <- 0.7
  } else {
    legend_args$x <- legend_pos
  }
  do.call(graphics::legend, legend_args)
}

#' Place panels side by side in the figure region
#'
#' @param n The number of panels.
#' @param margin The margins around all panels in lines, in the order of
#'   `par("mar")`.
#' @return A list with `panels`, one `par("plt")` region per panel from left
#'   to right, and `all`, one region over all panels.
#' @noRd
place_panels <- function(n, margin) {
  # in margin lines, so the layout scales with the text
  line <- graphics::par("csi") * graphics::par("mex")
  margin <- stats::setNames(margin, c("bottom", "left", "top", "right")) * line
  # a gap of 0.3 lines keeps the panels apart without a second y-axis
  gap <- 0.3 * line
  figure <- graphics::par("fin")
  panel_width <- (figure[1] -
    margin[["left"]] -
    margin[["right"]] -
    (n - 1) * gap) /
    n
  bottom <- margin[["bottom"]] / figure[2]
  top <- 1 - margin[["top"]] / figure[2]
  if (panel_width <= 0 || bottom >= top) {
    stop(
      "The figure is too small for ",
      n,
      " panels. Make it wider or taller.",
      call. = FALSE
    )
  }
  lefts <- margin[["left"]] + (seq_len(n) - 1) * (panel_width + gap)
  place <- function(left, right) {
    c(left / figure[1], right / figure[1], bottom, top)
  }
  list(
    panels = lapply(lefts, \(left) place(left, left + panel_width)),
    all = place(lefts[1], lefts[n] + panel_width)
  )
}

#' Drop the ticks that lie outside the limits
#'
#' @return The ticks inside, or `NULL` when `ticks` is `NULL`.
#' @noRd
drop_outside <- function(ticks, limits) {
  ticks[ticks >= limits[1] & ticks <= limits[2]]
}

#' Flag the points that lie outside the limits
#'
#' @return One logical per point. A missing coordinate can make it `NA`;
#'   which() then keeps the point in, and points() skips it.
#' @noRd
find_outside <- function(x, y, xlim, ylim) {
  x < xlim[1] | x > xlim[2] | y < ylim[1] | y > ylim[2]
}

#' Read predictor and outcome names off a fitted model
#' @noRd
read_variables <- function(fit) {
  # the stored formula may be `outcome ~ .`; the fitted trees carry the names
  model_terms <- if (inherits(fit, "rpart")) {
    fit$terms
  } else if (inherits(fit, "adaboost")) {
    fit[[1]]$h$terms
  } else {
    stop(
      "`fit` must be an rpart object or the output of adaboost().",
      call. = FALSE
    )
  }
  if (is.null(model_terms)) {
    stop(
      "`fit` carries no model terms to read feature names from.",
      call. = FALSE
    )
  }
  list(
    predictors = attr(model_terms, "term.labels"),
    outcome = all.vars(model_terms)[1L]
  )
}

#' Reduce a tree or an ensemble to a signed score whose zero is the boundary
#' @noRd
score_grid <- function(fit, newdata) {
  if (inherits(fit, "rpart")) {
    prob <- stats::predict(fit, newdata = newdata, type = "prob")
    return(prob[, ncol(prob)] - 0.5)
  }
  stats::predict(
    fit,
    newdata,
    type = "margin",
    verbose = FALSE,
    check_inputs = FALSE
  )
}

#' Flag the points the model assigns to the other class
#'
#' @return One logical per row of `data`, `NA` where the outcome is missing,
#'   or `NULL` when the outcome is not two classes.
#' @noRd
find_misclassified <- function(fit, data, outcome) {
  # only the outcome may fail quietly; a failing predict() still stops
  observed <- tryCatch(as_binary(data[[outcome]]), error = \(e) NULL)
  if (is.null(observed)) {
    return(NULL)
  }
  predicted <- score_grid(fit, data) > 0
  unname(predicted != (observed == 1L))
}

#' Style each point by its class and by whether the model got it right
#'
#' @return A data frame with one row per point, in the order given, and the
#'   columns `fill`, `ring`, `cex` and `lwd`.
#' @noRd
style_points <- function(class, misclassified, palette) {
  fill <- palette[class + 1]
  ring <- choose_ink(palette)[class + 1]
  pale <- !is.na(misclassified) & misclassified
  data.frame(
    fill = ifelse(pale, grDevices::adjustcolor(fill, alpha.f = 0.55), fill),
    ring = ifelse(pale, grDevices::adjustcolor(ring, alpha.f = 0.8), ring),
    cex = ifelse(pale, 1.05, 1.2),
    lwd = ifelse(pale, ring_width[["misclassified"]], ring_width[["correct"]])
  )
}

# thin rings, like the outlines of the other figures, but in a contrasting
# color: dots overlap here and would merge if ringed in their own darkened color
ring_width <- c(correct = 0.5, misclassified = 0.25)

#' Lay out the strip above the panel, in margin lines up from its top edge
#' @noRd
strip_layout <- list(
  # lines follow the text size, not the device, so the strip looks the same
  # at any figure size; "Boundary" sits halfway between panel and bar
  label = 0.65,
  bar = c(1.3, 1.83),
  # the class legend's row, level with the bar's top edge
  legend = 1.83,
  # at least 4 pt above the strip's highest ink, the class legend's dots, at
  # pointsize 9; 2.4 gives only 3.9 pt
  subtitle = 2.41
)

#' Turn margin lines above the panel's top edge into a y in user units
#' @noRd
find_strip_y <- function(lines) {
  usr <- graphics::par("usr")
  line_height <- graphics::par("mai")[3] / graphics::par("mar")[3]
  usr[4] + lines * line_height * (usr[4] - usr[3]) / graphics::par("pin")[2]
}

#' Find how far the color scale should reach
#' @noRd
find_reach <- function(fit, z) {
  # a tree's score lies in [-0.5, 0.5], so anchor the scale for a fixed
  # reading; a boosted margin depends on T and eta, so use its observed maximum
  if (inherits(fit, "rpart")) {
    return(0.5)
  }
  max(abs(z), na.rm = TRUE)
}

#' Read the class names for the region labels
#' @noRd
read_class_labels <- function(data, outcome) {
  if (is.null(outcome) || !outcome %in% names(data)) {
    return(NULL)
  }
  values <- data[[outcome]]
  if (is.factor(values)) levels(values) else c("0", "1")
}

#' Draw the margin color bar above the panel
#' @noRd
draw_colorbar <- function(opacity, labels) {
  # its ends carry the class names, so no caption
  usr <- graphics::par("usr")
  width <- usr[2] - usr[1]
  # the class legend's size
  cex <- tutplot_opts$cex_note
  low_label <- if (is.null(labels)) "Negative" else labels[1]
  high_label <- if (is.null(labels)) "Positive" else labels[2]
  center <- (usr[1] + usr[2]) / 2
  gap <- 0.015 * width
  # shorter on a narrow device or at a large pointsize, so neither end label
  # leaves the panel; the same room on both sides keeps the bar centered
  label_width <- max(graphics::strwidth(c(low_label, high_label), cex = cex))
  half <- min(0.18 * width, width / 2 - gap - label_width)
  # no room for the bar between its end labels: draw none rather than mirror it
  if (half <= 0) {
    return(invisible())
  }
  left <- center - half
  right <- center + half
  bottom <- find_strip_y(strip_layout$bar[1])
  top <- find_strip_y(strip_layout$bar[2])

  # one image, not 64 rectangles, so no seams show between the colors; the
  # panel's 64 colors, so the bar matches its shading
  ramp <- grDevices::adjustcolor(viridisLite::viridis(64L), alpha.f = opacity)
  graphics::rasterImage(
    grDevices::as.raster(matrix(ramp, nrow = 1L)),
    left,
    bottom,
    right,
    top,
    interpolate = FALSE,
    xpd = NA
  )
  graphics::rect(
    left,
    bottom,
    right,
    top,
    border = "grey65",
    lwd = 0.6,
    xpd = NA
  )

  # the scale is centered on zero, so the vote tips at the bar's middle; flat
  # ends, so the mark stops at the bar's edges
  middle <- (left + right) / 2
  graphics::segments(
    middle,
    bottom,
    middle,
    top,
    lwd = 1,
    lend = "butt",
    col = "grey15",
    xpd = NA
  )
  graphics::text(
    middle,
    find_strip_y(strip_layout$label),
    "Boundary",
    cex = cex,
    xpd = NA
  )

  graphics::text(
    left - gap,
    (bottom + top) / 2,
    low_label,
    adj = c(1, 0.5),
    cex = cex,
    xpd = NA
  )
  graphics::text(
    right + gap,
    (bottom + top) / 2,
    high_label,
    adj = c(0, 0.5),
    cex = cex,
    xpd = NA
  )
}
