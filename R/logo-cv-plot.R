#' Prepare the per-project figure, checking the arguments on the way
#'
#' @param ylim The range of values to show, or `NULL` to fit it to the values.
#' @param last The project to place last, or `NULL` to keep the rows sorted.
#' @return The pieces draw_logo_cv() takes, and in `facts`, what it returns.
#' @noRd
prepare_logo_cv <- function(
  x,
  metric,
  levels,
  baseline,
  ylab,
  add_keys,
  ylim = NULL,
  last = NULL
) {
  # callers run it before par() or pdf(), so a bad argument opens no device

  # a factor would pick the bands' column by its code
  metric <- as.character(metric)
  estimates <- read_metric_rows(x, metric)
  if (!is.null(last)) {
    # the bands and the rest below follow this order; order() leaves ties as
    # they are, so the other projects stay sorted
    estimates <- estimates[order(estimates$project == last), , drop = FALSE]
  }
  levels <- sort(levels)

  intervals <- compute_bands(x$ci, estimates$project, metric, levels)
  bands <- intervals$bands

  reference <- find_reference(metric, baseline, estimates$base_rate)

  scale <- fit_scale(
    c(estimates$estimate, unlist(bands), reference$values),
    ylim
  )

  banded <- !is.null(x$ci) && any(!vapply(bands, is.null, logical(1)))
  key_bands <- add_keys && banded
  key_reference <- add_keys && nzchar(reference$label)

  read_widest <- function(i, bound) {
    if (is.null(bands[[i]])) NA_real_ else bands[[i]][bound, length(levels)]
  }
  positions <- seq_len(nrow(estimates))
  facts <- data.frame(
    project = estimates$project,
    n = estimates$n,
    estimate = estimates$estimate,
    lower = vapply(positions, read_widest, numeric(1), bound = 1L),
    upper = vapply(positions, read_widest, numeric(1), bound = 2L),
    rejected = intervals$rejection_rate,
    row.names = NULL,
    stringsAsFactors = FALSE
  )

  list(
    estimates = estimates,
    levels = levels,
    bands = bands,
    reference = reference,
    ylim = scale$ylim,
    tick_range = scale$tick_range,
    label_height = scale$label_height,
    ylab = ylab,
    bounds = find_bounds(metric),
    key_bands = key_bands,
    key_reference = key_reference,
    facts = facts
  )
}

#' Fit the vertical scale to the values, or to the `ylim` asked for
#'
#' @param values Every value the figure draws; missing ones are left out.
#' @return The panel's `ylim`, the `tick_range` and the `label_height` of the
#'   row of sizes.
#' @noRd
fit_scale <- function(values, ylim) {
  # one rule for the project and the benchmark figures
  if (is.null(ylim)) {
    data_range <- range(values, na.rm = TRUE)
    padding <- max(diff(data_range), 0.05) * 0.14
    ylim <- c(data_range[1] - padding, data_range[2] + padding * 2)
    if (!all(is.finite(ylim))) {
      stop("need finite 'ylim' values", call. = FALSE)
    }
    return(list(
      ylim = ylim,
      tick_range = ylim,
      label_height = data_range[2] + padding * 1.5
    ))
  }
  if (any(values < ylim[1] | values > ylim[2], na.rm = TRUE)) {
    stop(
      "`ylim` must include every value the figure draws, from ",
      format(min(values, na.rm = TRUE), digits = 3),
      " to ",
      format(max(values, na.rm = TRUE), digits = 3),
      ".",
      call. = FALSE
    )
  }
  # shares of `ylim`, not of the data, so two figures with the same `ylim`
  # share the axis and the height of the n labels
  list(
    ylim = ylim + c(-0.04, 0.2) * diff(ylim),
    tick_range = ylim,
    label_height = ylim[2] + 0.12 * diff(ylim)
  )
}

#' Find the smallest and the largest value a metric can take
#' @noRd
find_bounds <- function(metric) {
  # ticks only where the metric can go: the headroom for the n labels is not
  # a value. The counts have no upper bound
  if (metric == "mcc") {
    c(-1, 1)
  } else if (metric %in% c("tp", "tn", "fp", "fn")) {
    c(0, Inf)
  } else {
    c(0, 1)
  }
}

#' Draw the per-project estimates and bands; return what was drawn
#'
#' @param figure The output of prepare_logo_cv().
#' @param mark_mean Whether to draw the mean of the finite estimates as a
#'   thin, light dashed line.
#' @param colors One color per row of `figure$estimates`, or `NULL` to color
#'   each project by its name.
#' @param padj Passed to the x-axis labels; 0.5 centers labels of two lines.
#' @param marker The plotting symbol of the estimates.
#' @param marker_size,halo_size The `cex` of the symbol and of the white halo
#'   under it for a widest band of `marker_band`; both scale with `widest_band`.
#' @param line_end The ends of the bands, as `lend` in [graphics::par()]:
#'   `"round"` or `"butt"`. Both end at the limits of the interval.
#' @noRd
draw_logo_cv <- function(
  figure,
  main = NULL,
  label_project = identity,
  italic_n = FALSE,
  mark_mean = FALSE,
  colors = NULL,
  padj = NA,
  marker = 19,
  marker_size = 1.15,
  halo_size = 1.6,
  line_end = "round"
) {
  estimates <- figure$estimates
  levels <- figure$levels
  bands <- figure$bands
  reference <- figure$reference
  ylim <- figure$ylim
  tick_range <- figure$tick_range
  bounds <- figure$bounds
  n_projects <- nrow(estimates)
  positions <- seq_len(n_projects)

  if (is.null(colors)) {
    # by name, so a project has the color tutplot_logoscheme() gives it
    colors <- unname(color_projects(estimates$project)[estimates$project])
  }

  # round: pretty() returns 1 as 1.0000000000000002, which the filter drops
  ticks <- round(pretty(ylim), 10)
  ticks <- ticks[
    ticks >= max(tick_range[1], bounds[1]) &
      ticks <= min(tick_range[2], bounds[2])
  ]
  # the caller restores the margins
  shift <- measure_tick_labels(format(ticks, trim = TRUE))$shift
  graphics::par(mar = graphics::par("mar") + c(0, shift, 0, 0))

  graphics::plot(
    NULL,
    xlim = c(0.5, n_projects + 0.5),
    ylim = ylim,
    xaxt = "n",
    yaxt = "n",
    xlab = "",
    ylab = "",
    main = main
  )
  graphics::title(ylab = figure$ylab, line = graphics::par("mgp")[1] + shift)
  graphics::axis(2, at = ticks)
  draw_category_axis(
    1,
    at = positions,
    labels = label_project(estimates$project),
    padj = padj,
    # by default, axis() leaves out a label within the width of an "m" of the
    # one before; half that gap keeps all seven projects at column width
    gap.axis = 0.5
  )

  if (any(is.finite(reference$values))) {
    graphics::segments(
      positions - 0.42,
      reference$values,
      positions + 0.42,
      reference$values,
      col = "gray55",
      lty = 2,
      lwd = 2
    )
  }

  # each project counts once; NaN, and so no line, when no estimate is finite
  mean_estimate <- mean(estimates$estimate[is.finite(estimates$estimate)])
  # one segment per project, like the reference line; under the bands and dots
  if (mark_mean && is.finite(mean_estimate)) {
    graphics::segments(
      positions - 0.42,
      mean_estimate,
      positions + 0.42,
      mean_estimate,
      col = "gray75",
      lty = 2,
      lwd = 1.2
    )
  }

  widths <- seq(widest_band, narrowest_band, length.out = length(levels))
  opacities <- seq(1, 0.32, length.out = length(levels))
  # a round end adds half the line width, so the line starts and stops that much
  # inside the interval, and the tip of its end lies on the limit
  inset <- if (line_end == "round") {
    graphics::yinch(convert_lwd(widths) / 2)
  } else {
    0
  }
  # flat ends do not grow with the width, so the outline reaches past them by
  # as much as it shows on the sides
  overhang <- if (line_end == "butt") {
    graphics::yinch(convert_lwd(outline_width))
  } else {
    0
  }
  # without bands, or with bands of no length, a project is only its marker
  bare <- vapply(
    bands,
    \(band) is.null(band) || !isTRUE(min(band) < max(band)),
    logical(1)
  )
  for (i in positions) {
    band <- bands[[i]]
    if (is.null(band)) {
      next
    }
    # a round band shorter than its width becomes a dot that wide at its middle
    middle <- colMeans(band)
    band[1, ] <- pmin(band[1, ] + inset, middle)
    band[2, ] <- pmax(band[2, ] - inset, middle)
    # one outline around the whole bar: its bands in a darker color, then in
    # white, which also hides the dashed lines behind the pale bands
    if (!bare[i]) {
      graphics::segments(
        i,
        band[1, ] - overhang,
        i,
        band[2, ] + overhang,
        lwd = widths + 2 * outline_width,
        lend = line_end,
        col = darken(colors[i])
      )
      graphics::segments(
        i,
        band[1, ],
        i,
        band[2, ],
        lwd = widths,
        lend = line_end,
        col = "white"
      )
    }
    for (k in seq_along(levels)) {
      graphics::segments(
        i,
        band[1, k],
        i,
        band[2, k],
        lwd = widths[k],
        lend = line_end,
        col = grDevices::adjustcolor(colors[i], alpha.f = opacities[k])
      )
    }
  }

  # with or without a bar, so a project has one marker size in every figure
  marker_scale <- widest_band / marker_band
  marker_size <- marker_size * marker_scale
  halo_size <- halo_size * marker_scale

  # halo first, so the estimate stays legible against the darkest band
  graphics::points(
    positions,
    estimates$estimate,
    pch = marker,
    cex = halo_size,
    col = "white"
  )
  graphics::points(
    positions[!bare],
    estimates$estimate[!bare],
    pch = marker,
    cex = marker_size,
    col = colors[!bare]
  )
  # a marker without a bar stands on white, so it gets an outline itself
  draw_outlined_points(
    positions[bare],
    estimates$estimate[bare],
    pch = marker,
    cex = marker_size,
    colors = colors[bare]
  )

  # fold size drives the band widths, so it belongs on the plot
  n_labels <- if (italic_n) {
    # paste() keeps the plain " = " and its spaces; `==` and `~` set it
    # tighter and add the Symbol font
    as.expression(lapply(
      estimates$n,
      \(size) bquote(paste(italic(n), " = ", .(size)))
    ))
  } else {
    paste0("n = ", estimates$n)
  }
  graphics::text(
    positions,
    figure$label_height,
    n_labels,
    cex = tutplot_opts$cex_note,
    col = "gray30"
  )

  # keys go in the margin rather than over the data
  if (figure$key_bands) {
    graphics::mtext(
      paste0(
        "Bootstrap intervals: ",
        paste0(round(100 * levels), "%", collapse = ", ")
      ),
      side = 3,
      line = 0.25,
      adj = 1,
      cex = tutplot_opts$cex_note,
      col = "gray35"
    )
  }
  if (figure$key_reference) {
    graphics::mtext(
      reference$label,
      side = 3,
      line = 0.25,
      adj = 0,
      cex = tutplot_opts$cex_note,
      col = "gray35"
    )
  }

  figure$facts
}

#' Take one metric's rows of the long table, sorted by project
#' @noRd
read_metric_rows <- function(x, metric) {
  long <- as.data.frame(x)
  estimates <- long[long$metric == metric, , drop = FALSE]
  if (nrow(estimates) == 0L) {
    stop("no estimates for metric `", metric, "`.", call. = FALSE)
  }
  estimates[order(estimates$project), , drop = FALSE]
}

#' Compute each project's bands from its bootstrap draws
#'
#' @return A list of `bands` and `rejection_rate`, the share of resamples
#'   each bootstrap rejected.
#' @noRd
compute_bands <- function(ci, projects, metric, levels) {
  bands <- vector("list", length(projects))
  rejection_rate <- rep(0, length(projects))
  for (i in seq_along(projects)) {
    project_ci <- ci[[projects[i]]]
    draws <- attr(project_ci, "draws")
    if (is.null(draws) || !metric %in% colnames(draws)) {
      next
    }
    # from the draws, so any level can be asked for later
    bands[[i]] <- vapply(
      levels,
      function(level) {
        tail_prob <- (1 - level) / 2
        stats::quantile(
          draws[, metric],
          c(tail_prob, 1 - tail_prob),
          na.rm = TRUE
        )
      },
      numeric(2)
    )
    n_dropped <- project_ci$drop[1]
    rejection_rate[i] <- n_dropped /
      (n_dropped + attr(project_ci, "n_resample"))
  }
  list(bands = bands, rejection_rate = rejection_rate)
}

#' Find the reference line and its key
#' @noRd
find_reference <- function(metric, baseline, base_rate) {
  n_projects <- length(base_rate)
  if (!identical(baseline, "auto")) {
    if (length(baseline) == 1L && is.na(baseline)) {
      return(list(values = rep(NA_real_, n_projects), label = ""))
    }
    return(list(
      values = rep(as.numeric(baseline), n_projects),
      label = paste0("Dashed line: ", signif(baseline, 3))
    ))
  }
  # where a useless model scores; for acc, one that always predicts the larger
  # class, and for the precision metrics, the base rate
  if (metric %in% c("auroc", "bacc")) {
    list(values = rep(0.5, n_projects), label = "Dashed line: chance (0.5)")
  } else if (metric == "mcc") {
    list(values = rep(0, n_projects), label = "Dashed line: no association (0)")
  } else if (metric == "acc") {
    list(
      values = pmax(base_rate, 1 - base_rate),
      label = "Dashed line: majority-class rate"
    )
  } else if (
    metric %in% c("auprc", "ppv", "f1") || grepl("^patk(_|$)", metric)
  ) {
    list(values = base_rate, label = "Dashed line: base rate of each project")
  } else {
    list(values = rep(NA_real_, n_projects), label = "")
  }
}
