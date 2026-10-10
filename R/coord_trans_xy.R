#' Transformed XY Cartesian coordinate system
#'
#' `coord_trans_xy` behaves similarly to [ggplot2::coord_trans()] in that it
#' occurs after statistical transformation and will affect the visual appearance
#' of geoms. The main difference is that it takes a single transformer that is
#' applied to the x and y axes simultaneously. Any transformers produced by
#' [ggforce::linear_trans()] that have x and y arguments should work, but any
#' other transformers produced using [scales::trans_new()] that take x and y
#' arguments should also work. Axis limits will be adjusted to account for
#' transformation unless limits are specified with `xlim` or `ylim`.
#'
#' @details As with other non-linear coordinate systems, geoms whose points are
#'   calculated from other aesthetics (e.g., [ggplot2::geom_rect()],
#'   [ggplot2::geom_tile()], [ggplot2::geom_hline()]) are converted to polygons
#'   or paths before they are transformed. [ggplot2::geom_raster()] requires
#'   ggplot2 version 4.0.0 or higher (where it falls back to drawing
#'   rectangles); with older versions, use [ggplot2::geom_tile()] instead.
#'
#' @param trans Transformer for x and y axes.
#' @importFrom ggplot2 ggproto
#' @importFrom ggforce linear_trans
#' @inheritParams ggplot2::coord_cartesian
#' @export
#' @examples
#' # make transformer
#' library(ggforce)
#' trans <- linear_trans(shear(2, 0), rotate(-pi / 3))
#'
#' # set up data to be plotted
#' square <- data.frame(x = c(0, 0, 4, 4), y = c(0, 1, 1, 0))
#' points <- data.frame(x = runif(100, 0, 4), y = runif(100, 0, 1))
#'
#' # plot data normally
#' library(ggplot2)
#' ggplot(data = points, aes(x = x, y = y)) +
#'   geom_polygon(data = square, fill = NA, color = "black") +
#'   geom_point(color = "black") +
#'   coord_cartesian(expand = FALSE) +
#'   theme_classic()
#'
#' # plot data with transformation
#' ggplot(data = points, aes(x = x, y = y)) +
#'   geom_polygon(data = square, fill = NA, color = "black") +
#'   geom_point(color = "black") +
#'   coord_trans_xy(trans = trans, expand = FALSE) +
#'   theme_classic()
coord_trans_xy <- function(trans = NULL, xlim = NULL, ylim = NULL,
                           expand = FALSE, default = FALSE, clip = "on") {
  if (is.null(trans)) trans <- linear_trans(translate(0, 0))
  if (!is(trans, "transform")) {
    cli::cli_abort("`trans` must be a linear transformation, such as that
                   produced by `ggforce::linear_trans()`")
  }

  # check arguments
  clip <- arg_match0(clip, c("off", "on"))
  check_bool(expand)
  check_bool(default)

  ggproto(NULL, CoordTransXY,
    trans = trans,
    limits = list(x = xlim, y = ylim),
    expand = expand,
    default = default,
    clip = clip
  )
}

default_expansion <- function(...) {
  asNamespace("ggplot2")$default_expansion(...)
}

expand_range4 <- function(...) {
  asNamespace("ggplot2")$expand_range4(...)
}

dist_euclidean <- function(...) {
  asNamespace("ggplot2")$dist_euclidean(...)
}

#' @rdname coord_trans_xy
#' @format NULL
#' @usage NULL
#' @importFrom ggplot2 ggproto CoordCartesian CoordTrans ggproto_parent
#' @importFrom ggplot2 transform_position element_render
#' @importFrom grid grobTree
#' @importFrom scales rescale squish_infinite
#' @importFrom utils packageVersion
#' @export
CoordTransXY <- ggproto("CoordTransXY", CoordTrans,
  distance = function(self, x, y, panel_params) {
    max_dist <- dist_euclidean(panel_params$x.range, panel_params$y.range)
    points_trans <- self$trans$transform(x, y)
    dist_euclidean(points_trans$x, points_trans$y) / max_dist
  },
  backtransform_range = function(self, panel_params) {
    corners <- expand.grid(x = panel_params$x.range, y = panel_params$y.range)
    ranges <- self$trans$inverse(corners$x, corners$y)
    list(
      x = range(ranges$x),
      y = range(ranges$y)
    )
  },
  setup_panel_params = function(self, scale_x, scale_y, params = list()) {
    # TODO: handle discrete scales?
    expansion_x <- default_expansion(scale_x, expand = self$expand)
    expansion_y <- default_expansion(scale_y, expand = self$expand)
    limits <- data.frame(
      x = if (is.null(self$limits$x)) scale_x$get_limits() else self$limits$x,
      y = if (is.null(self$limits$y)) scale_y$get_limits() else self$limits$y
    )
    lims <- expand.grid(x = limits$x, y = limits$y)
    lims_trans <- self$trans$transform(lims$x, lims$y)
    limits_trans <- data.frame(
      x = range(lims_trans$x),
      y = range(lims_trans$y)
    )
    # range expansion expects increasing order, which may not hold for
    # reciprocal coord transformations
    if (all(is.finite(limits_trans$x)) && diff(limits_trans$x) < 0) {
      range_x_coord <- rev(expand_range4(rev(limits_trans$x), expansion_x))
    } else {
      range_x_coord <- expand_range4(limits_trans$x, expansion_x)
    }
    if (all(is.finite(limits_trans$y)) && diff(limits_trans$y) < 0) {
      range_y_coord <- rev(expand_range4(rev(limits_trans$y), expansion_y))
    } else {
      range_y_coord <- expand_range4(limits_trans$y, expansion_y)
    }
    expand_range <- expand.grid(x = range_x_coord, y = range_y_coord)
    final_scale_limits <- self$trans$inverse(expand_range$x, expand_range$y)
    # round to make all platforms have identical results
    final_scale_limits$x <- signif(final_scale_limits$x, 10)
    final_scale_limits$y <- signif(final_scale_limits$y, 10)

    scale_range_x <- final_scale_limits$x[1:2]
    scale_range_y <- final_scale_limits$y[c(1, 3)]
    scale_range_x_sec <- final_scale_limits$x[3:4]
    scale_range_y_sec <- final_scale_limits$y[c(2, 4)]

    # calculate break information
    out_x <- scale_x$break_info(sort(scale_range_x))
    out_y <- scale_y$break_info(sort(scale_range_y))

    # secondary axis breaks are potentially different
    out_x_sec <- scale_x$break_info(sort(scale_range_x_sec))
    out_y_sec <- scale_y$break_info(sort(scale_range_y_sec))

    # range in coord space
    out_x$range <- range(range_x_coord)
    out_y$range <- range(range_y_coord)
    c(
      list(
        x = view_scale_primary(scale_x, continuous_range = sort(scale_range_x)),
        x.sec = view_scale_secondary(scale_x,
                                     continuous_range = sort(scale_range_x_sec)),
        x.range = out_x$range,
        x.range.coord = range_x_coord,
        x.full.range = final_scale_limits$x[c(1, 4)],
        x.labels = out_x$labels,
        x.major = rescale(out_x$major_source, 0:1, scale_range_x),
        x.minor = rescale(out_x$minor_source, 0:1, scale_range_x),
        x.sec.labels = out_x_sec$sec.labels,
        x.sec.major = rescale(out_x_sec$sec.major_source,
                              0:1, scale_range_x_sec),
        x.sec.minor = rescale(out_x_sec$sec.minor_source,
                              0:1, scale_range_x_sec)
      ),
      list(
        y = view_scale_primary(scale_y, continuous_range = sort(scale_range_y)),
        y.sec = view_scale_secondary(scale_y,
                                     continuous_range = sort(scale_range_y_sec)),
        y.range = out_y$range,
        y.range.coord = range_y_coord,
        y.full.range = final_scale_limits$y[c(1, 4)],
        y.labels = out_y$labels,
        y.major = rescale(out_y$major_source, 0:1, scale_range_y),
        y.minor = rescale(out_y$minor_source, 0:1, scale_range_y),
        y.sec.labels = out_y_sec$sec.labels,
        y.sec.major = rescale(out_y_sec$sec.major_source,
                              0:1, scale_range_y_sec),
        y.sec.minor = rescale(out_y_sec$sec.minor_source,
                              0:1, scale_range_y_sec)
      )
    )
  },
  render_bg = function(self, panel_params, theme) {
    # gridlines span the whole panel (meeting their axis ticks at its edges),
    # so draw them across the panel's data range and clip them to the panel
    grid <- trans_xy_grid(self, panel_params, theme,
                          self$backtransform_range(panel_params))
    inject(grobTree(element_render(theme, "panel.background"), !!!grid))
  },
  transform = function(self, data, panel_params) {
    new_data <- data
    # transform x and y coordinates
    if ("x" %in% colnames(new_data)) {
      # layer data always has a group column, unlike axis guide data
      is_guide <- !"group" %in% colnames(data)
      # hacks for axis tick labels
      # ggplot2 < 4.0.0 flags primary axes with -Inf instead of Inf
      prim <- if (packageVersion("ggplot2") > "3.5.2") Inf else -Inf
      if (is_guide && isTRUE(all(data$x == prim))) {
        # left (primary y) axis
        new_data$y <- rescale(data$y, 0:1, panel_params$y$continuous_range)
      } else if (is_guide && isTRUE(all(data$x == -prim))) {
        # right (secondary y) axis
        new_data$y <- rescale(data$y, 0:1, panel_params$y.sec$continuous_range)
      } else if (is_guide && isTRUE(all(data$y == prim))) {
        # bottom (primary x) axis
        new_data$x <- rescale(data$x, 0:1, panel_params$x$continuous_range)
      } else if (is_guide && isTRUE(all(data$y == -prim))) {
        # top (secondary x) axis
        new_data$x <- rescale(data$x, 0:1, panel_params$x.sec$continuous_range)
      }
      # hacks for axis lines
      else if (is_guide && length(unique(data$y)) == 1) {
        # horizontal axis line
        yr <- self$backtransform_range(panel_params)$y
        cont <- if (abs(data$y[1] - max(yr)) <= abs(data$y[1] - min(yr))) {
          panel_params$x$continuous_range            # bottom (primary x)
        } else {
          panel_params$x.sec$continuous_range        # top (secondary x)
        }
        new_data$x <- pmax(0, pmin(1, rescale(data$x, 0:1, cont)))
      } else if (is_guide && length(unique(data$x)) == 1) {
        # vertical axis line
        xr <- self$backtransform_range(panel_params)$x
        cont <- if (abs(data$x[1] - max(xr)) <= abs(data$x[1] - min(xr))) {
          panel_params$y$continuous_range            # left (primary y)
        } else {
          panel_params$y.sec$continuous_range        # right (secondary y)
        }
        new_data$y <- pmax(0, pmin(1, rescale(data$y, 0:1, cont)))
      } else {                                       # geoms: transform normally
        temp_data <- self$trans$transform(data$x, data$y)
        new_data$x <- rescale(temp_data$x, 0:1, panel_params$x.range.coord)
        new_data$y <- rescale(temp_data$y, 0:1, panel_params$y.range.coord)
      }
    }
    # transform end points for segments
    if ("xend" %in% colnames(new_data)) {
      temp_data <- self$trans$transform(new_data$xend, new_data$yend)
      new_data$xend <- rescale(temp_data$x, 0:1, panel_params$x.range.coord)
      new_data$yend <- rescale(temp_data$y, 0:1, panel_params$y.range.coord)
    }
    transform_position(new_data, squish_infinite, squish_infinite)
  }
)

# gridline breaks across the panel's full data range: the axis's evenly spaced
# breaks are extended to the parts of the panel that the axis doesn't cover,
# while breaks set explicitly by the user are used as given
# list of transformed gridline grobs spanning the data range `lim`, clipped to
# the panel
trans_xy_grid <- function(coord, panel_params, theme, lim) {
  grid_lines <- function(breaks, type) {
    breaks <- breaks[!is.na(breaks)]
    if (type %in% c("major.x", "minor.x")) {
      x <- rep(breaks, each = 2)
      y <- rep(lim$y, length(breaks))
    } else {
      x <- rep(lim$x, length(breaks))
      y <- rep(breaks, each = 2)
    }
    if (length(breaks) == 0) return(NULL)
    pts <- coord$trans$transform(x, y)
    segs <- clip_segments(
      matrix(rescale(pts$x, 0:1, panel_params$x.range.coord), ncol = 2,
             byrow = TRUE),
      matrix(rescale(pts$y, 0:1, panel_params$y.range.coord), ncol = 2,
             byrow = TRUE)
    )
    if (nrow(segs$x) == 0) return(NULL)
    element_render(theme, paste0("panel.grid.", type),
                   x = as.vector(t(segs$x)), y = as.vector(t(segs$y)),
                   id.lengths = rep(2, nrow(segs$x)))
  }
  x_breaks <- panel_breaks(panel_params$x, lim$x)
  y_breaks <- panel_breaks(panel_params$y, lim$y)
  list(
    grid_lines(y_breaks$minor, "minor.y"),
    grid_lines(x_breaks$minor, "minor.x"),
    grid_lines(y_breaks$major, "major.y"),
    grid_lines(x_breaks$major, "major.x")
  )
}

panel_breaks <- function(view_scale, limits) {
  scale <- view_scale$scale
  if (is.numeric(scale$breaks)) {
    major <- scale$get_breaks(limits)
  } else {
    major <- view_scale$get_breaks()
    major <- sort(major[!is.na(major)])
    step <- diff(major)
    tol <- 1e-8 * step[1]
    if (length(step) > 0 && all(abs(step - step[1]) < tol)) {
      n <- seq(ceiling((min(limits) - major[1] - tol) / step[1]),
               floor((max(limits) - major[1] + tol) / step[1]))
      major <- major[1] + n * step[1]
    }
  }
  major <- major[!is.na(major)]
  minor <- scale$get_breaks_minor(b = major, limits = limits)
  list(major = major, minor = setdiff(minor[!is.na(minor)], major))
}

# clip line segments (rows of start/end coordinates) to the unit square,
# dropping any that fall entirely outside of it (Liang-Barsky)
clip_segments <- function(x, y) {
  dx <- x[, 2] - x[, 1]
  dy <- y[, 2] - y[, 1]
  p <- cbind(-dx, dx, -dy, dy)
  q <- cbind(x[, 1], 1 - x[, 1], y[, 1], 1 - y[, 1])
  r <- q / p
  t0 <- pmax(0, apply(ifelse(p < 0, r, -Inf), 1, max))
  t1 <- pmin(1, apply(ifelse(p > 0, r, Inf), 1, min))
  keep <- t0 <= t1 & !apply(p == 0 & q < 0, 1, any)
  # squish floating point error back into the unit square
  clamp <- function(v) pmin(pmax(v, 0), 1)
  list(
    x = clamp(cbind(x[, 1] + t0 * dx, x[, 1] + t1 * dx))[keep, , drop = FALSE],
    y = clamp(cbind(y[, 1] + t0 * dy, y[, 1] + t1 * dy))[keep, , drop = FALSE]
  )
}

view_scale_primary <- function(...) {
  asNamespace("ggplot2")$view_scale_primary(...)
}

view_scale_secondary <- function(...) {
  asNamespace("ggplot2")$view_scale_secondary(...)
}

