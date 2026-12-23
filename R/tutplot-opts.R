#' Shared figure settings
#'
#' The sizes, margins and palette end that the `tutplot_*()` functions draw
#' with. Changing a copy of this list has no effect. To change a figure's size
#' or text size, pass `width`, `height` or `pointsize` together with `file`.
#'
#' @format A list of ten settings:
#' * `col`, `full`: Figure sizes in inches, 3.345 by 2.8 and 6.94 by 4.94.
#'   The widths are the manuscript's column and text widths, so a figure
#'   prints at the size it is drawn. `full` is the default size of
#'   [tutplot_logoscheme()], [tutplot_gridscheme()] and [tutplot_boundary()],
#'   `col` of the other figures. [tutplot_cstump()] takes the `col` width but is
#'   1.6 inches tall.
#' * `pointsize`: 9. Axis titles and the text of a tree's nodes print at this
#'   size.
#' * `mar_plain`, `mar_legend`: Margins. The legend version has more room on
#'   top.
#' * `mgp`, `tcl`: Axis placement and tick length.
#' * `cex_axis`, `cex_note`: Text sizes relative to `pointsize`, 0.9 each:
#'   `cex_axis` for tick labels, `cex_note` for legends, keys and labels
#'   inside a figure. A PDF draws text in whole points, so both print at 8 pt.
#' * `viridis_end`: 0.85, which stops the viridis palette before its yellow.
#'
#' @family tutorial plots
#' @export
tutplot_opts <- list(
  # the manuscript's column and text widths: pdf() rounds the page down, so 8 pt
  # prints at 8 pt or more. Under 2.75 in, the update-factor figure loses 0.61
  col = c(width = 3.345, height = 2.8),
  full = c(width = 6.94, height = 4.94),
  pointsize = 9,
  mar_plain = c(2.9, 2.9, 1.9, 0.6),
  mar_legend = c(2.9, 2.9, 3.0, 0.6),
  mgp = c(1.7, 0.45, 0),
  tcl = -0.25,
  # pdf() rounds text to whole points: 0.9 of 9 pt draws at 8 pt
  cex_axis = 0.9,
  cex_note = 0.9,
  viridis_end = 0.85
)

#' Stop unless a flag is `TRUE` or `FALSE`
#' @noRd
check_flag <- function(x) {
  if (!isTRUE(x) && !isFALSE(x)) {
    stop(
      "`",
      deparse1(substitute(x)),
      "` must be `TRUE` or `FALSE`.",
      call. = FALSE
    )
  }
}

#' Stop unless `bands` are levels strictly between 0 and 1
#' @noRd
check_bands <- function(bands) {
  valid <- is.numeric(bands) &&
    length(bands) > 0L &&
    !anyNA(bands) &&
    all(bands > 0 & bands < 1)
  if (!valid) {
    stop(
      "`bands` must be levels between 0 and 1, such as 0.95.",
      call. = FALSE
    )
  }
}

# returns the old settings for on.exit(): one session renders every figure. No
# box around the panel, and horizontal numbers on both axes
set_figure_par <- function(reserve_legend = TRUE) {
  graphics::par(
    bty = "n",
    las = 1,
    mar = if (reserve_legend) {
      tutplot_opts$mar_legend
    } else {
      tutplot_opts$mar_plain
    },
    mgp = tutplot_opts$mgp,
    tcl = tutplot_opts$tcl,
    cex.axis = tutplot_opts$cex_axis
  )
}

#' Measure horizontal tick labels and the room they need beside the y-axis
#'
#' @return A list with the labels' `height` in inches and `shift`: the lines by
#'   which the left margin and the axis title move out to make room for them.
#' @noRd
measure_tick_labels <- function(labels, cex = graphics::par("cex.axis")) {
  # reads the current device: call after set_figure_par() and before plot()
  if (!length(labels)) {
    return(list(height = 0, shift = 0))
  }
  # strheight() can read a closed device's cached height of "M"; measuring at
  # another size first makes the next call measure on this device
  graphics::strheight("M", units = "inches", cex = 2 * cex)
  height <- max(graphics::strheight(labels, units = "inches", cex = cex))
  width <- max(graphics::strwidth(labels, units = "inches", cex = cex))
  # horizontal labels reach out by their width, rotated ones by their height;
  # the difference keeps the title as far from the labels as plot() puts it
  line <- graphics::par("csi") * graphics::par("mex")
  shift <- (width - height) / line
  list(height = height, shift = max(shift, 0))
}

#' Measure the room for the numbers plot() gives an ordinary y-axis
#'
#' @return The `shift` of measure_tick_labels().
#' @noRd
measure_plain_shift <- function(ylim) {
  ticks <- grDevices::axisTicks(find_panel_range(ylim), log = FALSE)
  measure_tick_labels(format(ticks, trim = TRUE))$shift
}

#' Find the range a panel shows for the limits plot() is given
#' @noRd
find_panel_range <- function(limits) {
  # plot() widens them by 4 percent at each end (yaxs = "r")
  range(limits) + c(-1, 1) * 0.04 * diff(range(limits))
}

#' Draw the axis of categories, cut between neighbors
#'
#' Each category gets a flat T: a line along its slot, and a stem as long as a
#' tick that points at its label.
#'
#' @param side 1 for the x-axis or 2 for the y-axis.
#' @param at The positions of the categories, one unit apart.
#' @param ... Passed to [graphics::axis()], which draws the labels.
#' @noRd
draw_category_axis <- function(side, at, labels, ...) {
  graphics::axis(side, at = at, labels = labels, tick = FALSE, ...)

  usr <- graphics::par("usr")
  # the length of a tick in inches, then in the units along the axis
  line <- graphics::par("csi") * graphics::par("mex")
  tick <- abs(graphics::par("tcl")) * line
  if (side == 1) {
    along <- graphics::xinch(tick)
    edge <- usr[3]
    tip <- edge - graphics::yinch(tick)
  } else {
    along <- graphics::yinch(tick)
    edge <- usr[1]
    tip <- edge - graphics::xinch(tick)
  }
  # flat ends, so the lines and the cuts between them keep their lengths
  draw_segments <- function(from, to, end) {
    if (side == 1) {
      graphics::segments(from, edge, to, end, lwd = 1, lend = "butt", xpd = NA)
    } else {
      graphics::segments(edge, from, end, to, lwd = 1, lend = "butt", xpd = NA)
    }
  }
  # each line stops one tick before its slot does, so a cut is two ticks wide;
  # a slot narrower than the cut keeps only its stem
  half <- max(0.5 - along, 0)
  draw_segments(at - half, at + half, edge)
  draw_segments(at, at, tip)
}

# legend centered in the top margin (`xpd = NA`), so it never covers a
# curve; `text.width = NA` stops `horiz` padding entries to the widest. Returns
# the middle of each key's line, for a dot that legend() cannot draw
draw_legend <- function(labels, cex = 1, ..., pad = 0) {
  usr <- graphics::par("usr")
  middle <- (usr[1] + usr[2]) / 2
  char_width <- cex *
    graphics::par("cex") *
    graphics::xyinch(graphics::par("cin"))[1]
  # in character widths: between a key and its label, and along a key's line
  gap <- 0.7
  line_length <- 1.2
  text_width <- NA
  if (pad != 0) {
    # no key follows the last label, so a pad there would only be blank
    pads <- c(rep(pad, length(labels) - 1L), 0)
    text_width <- graphics::strwidth(labels, units = "user", cex = cex) +
      pads * char_width
    # legend() centers its box, which starts 0.3 character widths before a
    # key of line and dot but ends 0.5 after the last label
    middle <- middle + 0.1 * char_width
  }
  drawn <- graphics::legend(
    x = middle,
    y = usr[4] + 0.055 * (usr[4] - usr[3]),
    xjust = 0.5,
    yjust = 0,
    horiz = TRUE,
    xpd = NA,
    bty = "n",
    text.width = text_width,
    x.intersp = gap,
    seg.len = line_length,
    cex = cex,
    legend = labels,
    ...
  )
  invisible(list(
    x = drawn$text$x - (gap + line_length / 2) * char_width,
    y = drawn$text$y
  ))
}

# `radius` is in inches, converted per axis so corners stay circular, and
# clamped to half the box so thin blocks become stadiums
draw_roundrect <- function(
  left,
  bottom,
  right,
  top,
  col,
  radius = 0.04,
  border = NA,
  lwd = graphics::par("lwd")
) {
  # insets can use up a thin box: draw it flat at its middle, not turned over
  if (top < bottom) {
    top <- bottom <- (bottom + top) / 2
  }
  if (right < left) {
    right <- left <- (left + right) / 2
  }
  usr <- graphics::par("usr")
  pin <- graphics::par("pin")
  radius_x <- min(radius * (usr[2] - usr[1]) / pin[1], (right - left) / 2)
  radius_y <- min(radius * (usr[4] - usr[3]) / pin[2], (top - bottom) / 2)
  angle <- seq(0, pi / 2, length.out = 12)
  graphics::polygon(
    c(
      right - radius_x + radius_x * sin(angle),
      right - radius_x + radius_x * cos(angle),
      left + radius_x - radius_x * sin(angle),
      left + radius_x - radius_x * cos(angle)
    ),
    c(
      bottom + radius_y - radius_y * cos(angle),
      top - radius_y + radius_y * sin(angle),
      top - radius_y + radius_y * cos(angle),
      bottom + radius_y - radius_y * sin(angle)
    ),
    col = col,
    border = border,
    lwd = lwd
  )
}

# the thin edges, in line widths. `outline_width` is how much of an outline
# shows, whatever it surrounds:
# * a bar or a pin lies on a darker line that is wider by twice this, 0.6
# * a dot keeps its size and shows a ring of this width inside its edge
# * a bubble has a border of this width, centered on its edge
# `edge_width` is the whole border of a box in the schemes, half of R's default
outline_width <- 0.3
edge_width <- 0.5

# the bars of draw_logo_cv(), in line widths: their widest and narrowest band.
# The sizes of its markers are set for a widest band of `marker_band` and scale
# with `widest_band`, so a new width needs no new sizes
widest_band <- 9
narrowest_band <- 2.2
marker_band <- 9

#' Convert line widths to inches
#' @noRd
convert_lwd <- function(lwd) {
  lwd / 96
}

#' Darken a color, for an outline
#' @noRd
darken <- function(col, by = 0.72) {
  grDevices::rgb(t(grDevices::col2rgb(col)) * by, maxColorValue = 255)
}

#' Draw marks with an outline in their darkened color
#'
#' The outline lies inside a mark, so the mark is as large as without it.
#'
#' @param pch,cex The plotting symbols and their sizes. Only the solid symbols,
#'   15 to 20, have an area to outline; any other is drawn as it is.
#' @param colors One color per mark.
#' @param ... Passed to [graphics::points()].
#' @noRd
draw_outlined_points <- function(x, y, pch, cex, colors, ...) {
  # how far the sides of symbols 15 to 20 lie from the center, relative to the
  # radius of symbol 19; missing for any other symbol
  reach <- c(1, 1, 0.78, sqrt(1 / 2), 1, 2 / 3)[match(pch, 15:20)]
  solid <- !is.na(reach)
  edges <- colors
  edges[solid] <- darken(colors[solid])
  graphics::points(x, y, pch = pch, cex = cex, col = edges, ...)

  # the solid ones again in their own color, smaller by the outline on every
  # side; `radius` is that of symbol 19 at a `cex` of 1, in inches
  radius <- 0.1875 * graphics::par("cin")[2] * graphics::par("cex")
  graphics::points(
    x,
    y,
    pch = ifelse(solid, pch, NA),
    cex = cex - convert_lwd(outline_width) / (reach * radius),
    col = colors,
    ...
  )
}

#' Blend colors with white, keeping a share of the color
#' @noRd
fade_color <- function(colors, share) {
  grDevices::rgb(
    t(grDevices::col2rgb(colors)) * share + 255 * (1 - share),
    maxColorValue = 255
  )
}

#' Give each project its color, the same in every figure
#'
#' @return One color per distinct project, in the order given, named by
#'   project.
#' @noRd
color_projects <- function(projects, last = NULL) {
  projects <- unique(as.character(projects))
  others <- setdiff(projects, last)
  # compare in lowercase, so "ML1" in the scheme gets the color of "ml1" in the
  # estimates; radix sorts the same in every locale
  alphabetical <- order(tolower(others), others, method = "radix")
  colors <- character(length(others))
  colors[alphabetical] <- viridisLite::viridis(
    length(others),
    end = tutplot_opts$viridis_end
  )
  names(colors) <- others
  # `last` takes the very end of the scale, past `viridis_end` on purpose, so
  # the others keep the colors they have without it
  colors[setdiff(projects, others)] <- viridisLite::viridis(1, begin = 1)
  colors[projects]
}
