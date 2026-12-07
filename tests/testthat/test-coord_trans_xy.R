test_that("coord_trans_xy() works", {
  trans <- ggforce::linear_trans(shear(2, 0), rotate(-pi / 3))
  square <- data.frame(x = c(-2, -2, 2, 2), y = c(-2, 2, 2, -2))
  points <- data.frame(
    x = rep(seq(-2, 2, 0.25), each = 17),
    y = rep(seq(-2, 2, 0.25), 17),
    color = rep(seq(1, 17, 1), each = 17)
  )
  gg <- ggplot(data = points, aes(x = x, y = y, color = color)) +
    geom_polygon(data = square, fill = NA, color = "black") +
    geom_point() +
    scale_x_continuous(sec.axis = sec_axis(~.)) +
    coord_trans_xy(trans = trans, expand = FALSE) +
    theme_classic()
  expect_true(is_ggplot(gg))
  params <- ggplot_build(gg)$layout$panel_params[[1]]
  points_trans <- trans$transform(points$x, points$y)
  expect_equal(params$x.range, range(points_trans$x))
  expect_equal(params$y.range, range(points_trans$y))
  expect_true(is(ggplot_build(gg)$layout$panel_params[[1]]$x.sec, "ViewScale"))
  expect_equal(ggplot_build(gg)$layout$panel_params[[1]]$x$limits, c(-2, 2))
  expect_doppelganger_deeptime("coord_trans_xy() without expansion", gg)

  gg <- ggplot(data = points, aes(x = x, y = y, color = color)) +
    geom_polygon(data = square, fill = NA, color = "black") +
    geom_point() +
    scale_x_continuous(sec.axis = sec_axis(~.)) +
    scale_y_continuous(sec.axis = sec_axis(~.)) +
    coord_trans_xy(trans = trans, expand = TRUE) +
    theme_classic()
  expect_true(is_ggplot(gg))
  expect_equal(ggplot_build(gg)$layout$panel_params[[1]]$x$limits, c(-2, 2))
  expect_doppelganger_deeptime("coord_trans_xy() with expansion", gg)

  # check that reflect transformation works
  trans <- ggforce::linear_trans(shear(0.5, 0.5), reflect(1, 0))
  gg <- ggplot(points, aes(x, y)) +
    geom_polygon(data = square, fill = NA, colour = "black") +
    geom_point(size = 0.4) +
    scale_x_continuous(sec.axis = sec_axis(~.)) +
    scale_y_continuous(sec.axis = sec_axis(~.)) +
    coord_trans_xy(trans = trans, xlim = c(-2, 2), ylim = c(-2, 2)) +
    theme_classic()
  expect_doppelganger_deeptime("coord_trans_xy() with reflect", gg)

  # check that reverse scales work
  trans <- ggforce::linear_trans(shear(0.5, 0), rotate(-pi / 4))
  gg <- ggplot(points, aes(x, y)) +
    geom_polygon(data = square, fill = NA, colour = "black") +
    geom_point(size = 0.4) +
    scale_x_reverse(sec.axis = sec_axis(~ .)) +
    scale_y_reverse(sec.axis = sec_axis(~ .)) +
    coord_trans_xy(trans = trans, expand = FALSE) +
    theme_classic()
  expect_doppelganger_deeptime("coord_trans_xy() with reverse scales", gg)

  # check that capped axes work
  trans <- ggforce::linear_trans(shear(0.5, 0.5), reflect(1, 0))
  gg <- ggplot(points, aes(x, y)) +
    geom_polygon(data = square, fill = NA, colour = "black") +
    geom_point(size = 0.4) +
    scale_x_continuous(sec.axis = sec_axis(~., breaks = seq(-1, 2, 1)), breaks = seq(-1, 2, 1)) +
    scale_y_continuous(sec.axis = sec_axis(~., breaks = seq(-5, 0, 1)), breaks = seq(0, 5, 1)) +
    coord_trans_xy(trans = trans) +
    theme_classic() +
    guides(
      x = guide_axis(cap = "both"),
      x.sec = guide_axis(cap = "lower"),
      y = guide_axis(cap = "both"),
      y.sec = guide_axis(cap = "upper")
    )
  expect_doppelganger_deeptime("coord_trans_xy() with capped axes", gg)

  # check that layers with a single x or y value are not treated as axes
  gg <- ggplot() +
    geom_polygon(data = square, aes(x = x, y = y), fill = NA,
                 color = "black") +
    geom_hline(yintercept = 1, color = "red") +
    geom_vline(xintercept = 1, color = "blue") +
    geom_line(data = data.frame(x = c(-1, 1), y = -1), aes(x = x, y = y)) +
    annotate("point", x = 1.5, y = -1.5, size = 3) +
    annotate("text", x = -1, y = 0.5, label = "A", size = 6) +
    coord_trans_xy(trans = trans) +
    theme_void()
  pp <- ggplot_build(gg)$layout$panel_params[[1]]
  # back-transform drawn npc coordinates to data coordinates
  to_data <- function(grob) {
    g <- if (inherits(grob, "gTree")) grob$children[[1]] else grob
    trans$inverse(scales::rescale(as.numeric(g$x), pp$x.range.coord, 0:1),
                  scales::rescale(as.numeric(g$y), pp$y.range.coord, 0:1))
  }
  expect_equal(unique(round(to_data(layer_grob(gg, 2)[[1]])$y, 8)), 1)
  expect_equal(unique(round(to_data(layer_grob(gg, 3)[[1]])$x, 8)), 1)
  expect_equal(unique(round(to_data(layer_grob(gg, 4)[[1]])$y, 8)), -1)
  expect_equal(unlist(to_data(layer_grob(gg, 5)[[1]])), c(x = 1.5, y = -1.5))
  expect_equal(unlist(to_data(layer_grob(gg, 6)[[1]])), c(x = -1, y = 0.5))
  expect_doppelganger_deeptime("coord_trans_xy() with single value layers", gg)

  # check that gridlines are transformed and clipped to the panel
  trans <- ggforce::linear_trans(shear(2, 0), rotate(-pi / 3))
  gg <- ggplot(data = points, aes(x = x, y = y)) +
    geom_point() +
    coord_trans_xy(trans = trans, expand = TRUE) +
    theme_bw()
  built <- ggplot_build(gg)
  grill <- built$layout$coord$render_bg(built$layout$panel_params[[1]],
                                        theme_bw())
  grid_x <- unlist(lapply(grill$children[-1], function(g) as.numeric(g$x)))
  grid_y <- unlist(lapply(grill$children[-1], function(g) as.numeric(g$y)))
  expect_true(all(is.finite(c(grid_x, grid_y))))
  expect_true(all(grid_x >= 0 & grid_x <= 1 & grid_y >= 0 & grid_y <= 1))
  expect_doppelganger_deeptime("coord_trans_xy() with gridlines", gg)

  # check errors
  gg <- ggplot(data = points, aes(x = x, y = y, color = color)) +
    geom_polygon(data = square, fill = NA, color = "black") +
    geom_point() +
    scale_x_continuous(sec.axis = sec_axis(~.)) +
    coord_trans_xy(expand = FALSE) +
    theme_classic()
  expect_true(is_ggplot(gg))
  params <- ggplot_build(gg)$layout$panel_params[[1]]
  expect_equal(params$x.range, range(points$x))
  expect_equal(params$y.range, range(points$y))
  expect_doppelganger_deeptime("coord_trans_xy() with no trans", gg)
  expect_error({
    ggplot(data = points, aes(x = x, y = y, color = color)) +
      geom_polygon(data = square, fill = NA, color = "black") +
      geom_point() +
      coord_trans_xy(trans = 5, expand = TRUE)
  })
})
