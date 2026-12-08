#' Stack panels as layers in a pseudo-3D block
#'
#' `facet_stack` arranges panels in a single column like [ggplot2::facet_wrap()]
#' with `ncol = 1`, but draws them as stacked layers of a pseudo-3D block. It is
#' designed to be used with [coord_trans_xy()]: each panel is drawn as the
#' transformed (e.g., sheared) plane of the plotting area, vertical edges are
#' drawn between the corners of adjacent planes, and strips are drawn beside
#' each plane (on the right by default).
#'
#' Like [facet_wrap_color()], the background and label colors of the strips can
#' be specified with the `colors` and `lab_colors` arguments.
#' `facet_stack_geo(...)` is an alias of `facet_stack()` with the default of
#' `colors` set to `rbind(periods, stages)`.
#'
#' If multiple faceting variables are supplied, the strips are nested like in
#' [facet_nested_wrap_color()]: each variable gets its own column of strips
#' (the first variable furthest from the planes), and a strip spans all
#' adjacent planes that share its value and the values of the preceding
#' variables.
#'
#' @details The vertical distance between planes is controlled by the
#'   `panel.spacing.y` theme element. Negative values will cause the planes to
#'   overlap. Planes are drawn from the bottom up, so an opaque
#'   `panel.background` fill will hide whatever is behind (i.e., below) it.
#'
#'   Scales are always fixed across planes. [coord_trans_xy()] transforms data
#'   units, so planes with different ranges would have different shapes.
#'
#'   Gridlines are drawn only within each plane. When `clip = "on"` in
#'   [coord_trans_xy()] (the default), layers are also clipped to their plane
#'   on graphics devices that support clipping paths (e.g., [grDevices::pdf()],
#'   [grDevices::png()] with the cairo type, ragg, and svglite).
#'
#' @param colors Specifies which colors to use to replace the strip backgrounds.
#'   See [facet_wrap_color()] for details. If `NULL` (the default), the strips
#'   are not recolored.
#' @param as.table If `TRUE` (the default), the planes are stacked so that the
#'   first level is on top. If `FALSE`, the first level is on the bottom.
#' @param strip.position Either "right" (the default) or "left". As in
#'   [ggplot2::facet_wrap()], left strips are placed between the planes and the
#'   y axes unless the `strip.placement` theme element is "outside".
#' @param edges Logical. Should vertical edges be drawn between the corners of
#'   adjacent planes? The edges use the `panel.border` theme element if it is
#'   not blank, otherwise they use `axis.line`.
#' @inheritParams ggplot2::facet_wrap
#' @inheritParams facet_wrap_color
#' @importFrom ggplot2 ggproto facet_wrap
#' @importFrom rlang arg_match0
#' @family faceting functions
#' @export
#' @examples
#' library(ggplot2)
#' library(ggforce)
#' df <- data.frame(x = runif(60), y = runif(60),
#'                  time = rep(c("before", "during", "after"), each = 20))
#' df$time <- factor(df$time, levels = c("after", "during", "before"))
#' ggplot(df, aes(x, y)) +
#'   geom_point() +
#'   coord_trans_xy(trans = linear_trans(shear(1, 0))) +
#'   facet_stack(vars(time)) +
#'   theme_classic() +
#'   theme(panel.border = element_rect(fill = NA),
#'         panel.spacing.y = unit(1, "cm"))
#'
#' # nested, colored strips
#' df2 <- data.frame(x = runif(80), y = runif(80),
#'                   period = rep(c("Triassic", "Permian"), each = 40),
#'                   stage = rep(c("Olenekian", "Induan", "Changhsingian",
#'                                 "Wuchiapingian"), each = 20))
#' df2$period <- factor(df2$period, levels = unique(df2$period))
#' df2$stage <- factor(df2$stage, levels = unique(df2$stage))
#' ggplot(df2, aes(x, y)) +
#'   geom_point() +
#'   coord_trans_xy(trans = linear_trans(shear(1, 0))) +
#'   facet_stack_geo(vars(period, stage)) +
#'   theme_classic() +
#'   theme(panel.border = element_rect(fill = NA),
#'         panel.spacing.y = unit(1, "cm"))
facet_stack <- function(facets, colors = NULL, shrink = TRUE,
                        labeller = "label_value", lab_colors = "auto",
                        as.table = TRUE, strip.position = "right",
                        drop = TRUE, edges = TRUE) {
  check_bool(edges)
  strip.position <- arg_match0(strip.position, c("right", "left"))
  # reuse facet_wrap's layout and data mapping; only drawing is customized
  fw <- facet_wrap(facets, ncol = 1, shrink = shrink,
                   labeller = labeller, as.table = as.table, drop = drop,
                   strip.position = strip.position)
  params <- fw$params
  params$edges <- edges
  params$colors <- if (!is.null(colors)) convert_colors(colors)
  params$lab_colors <- convert_lab_colors(lab_colors)
  ggproto(NULL, FacetStack, shrink = fw$shrink, params = params)
}

#' @export
#' @rdname facet_stack
facet_stack_geo <- function(facets, colors = rbind(periods, stages),
                            shrink = TRUE, labeller = "label_value",
                            lab_colors = "auto", as.table = TRUE,
                            strip.position = "right", drop = TRUE,
                            edges = TRUE) {
  facet_stack(facets = facets, colors = colors, shrink = shrink,
              labeller = labeller, lab_colors = lab_colors,
              as.table = as.table, strip.position = strip.position,
              drop = drop, edges = edges)
}

#' @rdname facet_stack
#' @format NULL
#' @usage NULL
#' @importFrom ggplot2 ggproto calc_element render_strips zeroGrob
#' @importFrom grid unit gTree gList viewport polygonGrob segmentsGrob gpar
#' @importFrom grid grobWidth grobHeight unit.c
#' @importFrom gtable gtable gtable_add_grob
#' @export
FacetStack <- ggproto("FacetStack", FacetWrapColor,
  draw_panels = function(self, panels, layout, x_scales, y_scales, ranges,
                         coord, data, theme, params) {
    if (!inherits(coord, "CoordTransXY")) {
      cli::cli_abort(c(
        "{.fn facet_stack} only works with {.fn coord_trans_xy}.",
        i = paste0("For example, add {.code coord_trans_xy(trans = ",
                   "ggforce::linear_trans(shear(1, 0)))} to your plot.")
      ))
    }
    n <- nrow(layout)
    # bottom panel first so that higher planes are drawn on top
    ord <- order(layout$ROW, decreasing = TRUE)
    layout <- layout[ord, , drop = FALSE]
    panels <- panels[ord]
    ranges <- ranges[layout$PANEL]

    gap <- calc_element("panel.spacing.y", theme) %||% unit(5.5, "pt")
    h <- (unit(1, "npc") - (n - 1) * gap) * (1 / n)
    ys <- lapply(seq_len(n) - 1, function(i) i * (h + gap))
    layer_vp <- function(i) viewport(y = ys[[i]], height = h, just = "bottom")

    # plane outlines in panel npc, in the order of the data corners
    corners <- lapply(ranges, function(r) plane_corners(coord, r))

    bg_el <- calc_element("panel.background", theme)
    border_el <- calc_element("panel.border", theme)
    edge_el <- if (inherits(border_el, "element_blank")) {
      calc_element("axis.line", theme)
    } else {
      border_el
    }
    grobs <- list()
    for (i in seq_len(n)) {
      # backgrounds and borders are redrawn as planes
      layers <- panels[[i]]$children
      layers <- layers[-c(1, length(layers))]
      plane <- corners[[i]]
      # gridlines only span the plane, unlike in a single coord_trans_xy() panel
      lim <- list(x = ranges[[i]]$x$limits, y = ranges[[i]]$y$limits)
      grid <- trans_xy_grid(coord, ranges[[i]], theme, lim)
      # clip layers to the plane (on devices that support clipping paths)
      clip_vp <- if (coord$clip == "on") {
        viewport(clip = polygonGrob(plane$x, plane$y))
      }
      grobs[[length(grobs) + 1]] <- gTree(
        children = gList(
          plane_grob(plane, bg_el, fill = TRUE),
          inject(gList(!!!grid)),
          gTree(children = inject(gList(!!!layers)), vp = clip_vp,
                name = "layers"),
          plane_grob(plane, border_el, fill = FALSE)
        ),
        vp = layer_vp(i)
      )
      # edges up to the next plane are drawn above this plane but below the next
      if (params$edges && i < n && !inherits(edge_el, "element_blank")) {
        lo <- corners[[i]]
        hi <- corners[[i + 1]]
        grobs[[length(grobs) + 1]] <- segmentsGrob(
          x0 = unit(lo$x, "npc"), y0 = ys[[i]] + h * lo$y,
          x1 = unit(hi$x, "npc"), y1 = ys[[i + 1]] + h * hi$y,
          gp = edge_gpar(edge_el)
        )
      }
    }
    stack <- gTree(children = inject(gList(!!!grobs)))

    # one grob per run of planes, each spanning the heights of its planes
    plane_column <- function(grobs, lo = seq_len(n), hi = lo) {
      gTree(children = inject(gList(!!!lapply(seq_along(grobs), function(i) {
        vp <- viewport(y = ys[[lo[i]]], height = ys[[hi[i]]] + h - ys[[lo[i]]],
                       just = "bottom")
        gTree(children = gList(grobs[[i]]), vp = vp)
      }))))
    }
    # nested strips, innermost variable next to the planes; each strip spans
    # adjacent planes that share its value (and outer values)
    side <- params$strip.position
    vars <- names(params$facets)
    strip_cols <- lapply(rev(seq_along(vars)), function(j) {
      key <- inject(paste(!!!unname(lapply(layout[vars[seq_len(j)]],
                                           as.character)), sep = "\r"))
      runs <- rle(key)$lengths
      hi <- cumsum(runs)
      lo <- hi - runs + 1
      labels <- layout[lo, vars[j], drop = FALSE]
      attr(labels, "facet") <- "wrap"
      strips <- render_strips(y = labels, labeller = params$labeller,
                              theme = theme)$y[[side]]
      # strips are built here rather than by FacetWrapColor, so color them here
      strips <- lapply(strips, color_strip, params = params)
      list(grob = plane_column(strips, lo, hi), width = stack_max_width(strips))
    })

    # y axes for each plane, x axis for the bottom plane only
    axes_y <- lapply(ranges, function(r) coord$render_axis_v(r, theme)$left)
    axis_y_col <- plane_column(axes_y)
    axis_x <- coord$render_axis_h(ranges[[1]], theme)$bottom

    # columns from left to right, following facet_wrap()'s strip placement
    col <- function(grob, width, name) {
      list(grob = grob, width = width, name = name)
    }
    panel <- col(stack, unit(1, "null"), "panel-1-1")
    axis <- col(axis_y_col, stack_max_width(axes_y), "axis-l-1-1")
    strips <- lapply(seq_along(strip_cols), function(j) {
      col(strip_cols[[j]]$grob, strip_cols[[j]]$width,
          paste0("strip-", substr(side, 1, 1), "-", j))
    })
    cols <- if (side == "right") {
      c(list(axis, panel), strips)
    } else if ((calc_element("strip.placement.y", theme) %||% "inside") ==
                 "inside") {
      c(list(axis), rev(strips), list(panel))
    } else {
      # strips outside the y axes are padded away from them
      pad <- col(zeroGrob(), calc_element("strip.switch.pad.wrap", theme) %||%
                   unit(0, "pt"), "strip-pad")
      c(rev(strips), list(pad, axis, panel))
    }
    table <- gtable(
      widths = inject(unit.c(!!!lapply(cols, `[[`, "width"))),
      heights = unit.c(unit(1, "null"), grobHeight(axis_x))
    )
    for (j in seq_along(cols)) {
      table <- gtable_add_grob(table, cols[[j]]$grob, t = 1, l = j,
                               clip = "off", name = cols[[j]]$name)
    }
    panel_col <- which(vapply(cols, `[[`, "", "name") == "panel-1-1")
    table <- gtable_add_grob(table, axis_x, t = 2, l = panel_col,
                             clip = "off", name = "axis-b-1-1")
    table
  }
)

# transformed corners of a panel's plotting area, in npc
plane_corners <- function(coord, panel_params) {
  xr <- panel_params$x$limits
  yr <- panel_params$y$limits
  df <- data.frame(x = xr[c(1, 2, 2, 1)], y = yr[c(1, 1, 2, 2)])
  out <- coord$transform(df, panel_params)
  out[c("x", "y")]
}

plane_grob <- function(plane, el, fill = TRUE) {
  if (inherits(el, "element_blank")) return(zeroGrob())
  polygonGrob(plane$x, plane$y, gp = gpar(
    fill = if (fill) el$fill else NA,
    col = el$colour,
    lwd = (el$linewidth %||% 0.5) * ggplot2::.pt,
    lty = el$linetype %||% 1
  ))
}

edge_gpar <- function(el) {
  gpar(col = el$colour, lwd = (el$linewidth %||% 0.5) * ggplot2::.pt,
       lty = el$linetype %||% 1)
}

stack_max_width <- function(grobs) {
  inject(max(!!!lapply(grobs, grobWidth)))
}
