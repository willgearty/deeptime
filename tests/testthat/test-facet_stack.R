test_that("facet_stack() works", {
  set.seed(1)
  df <- data.frame(x = runif(60, -0.4, 0.4), y = runif(60, -0.4, 0.4),
                   time = rep(c("before", "during", "after"), each = 20))
  df$time <- factor(df$time, levels = c("after", "during", "before"))
  gg <- ggplot(df, aes(x, y)) +
    geom_point() +
    coord_trans_xy(trans = ggforce::linear_trans(shear(2, 0))) +
    facet_stack(vars(time)) +
    theme_classic() +
    theme(panel.border = element_rect(fill = NA),
          panel.spacing.y = unit(1, "cm"))
  expect_true(is(ggplot_build(gg)$layout$facet, "FacetStack"))
  # the first level is on top unless as.table = FALSE
  top_level <- function(gg) {
    lay <- ggplot_build(gg)$layout$layout
    as.character(lay$time[lay$ROW == 1])
  }
  expect_equal(top_level(gg), "after")
  expect_equal(top_level(gg + facet_stack(vars(time), as.table = FALSE)),
               "before")
  gg_gtable <- ggplot_gtable(ggplot_build(gg))
  expect_true(all(c("panel-1-1", "strip-r-1", "axis-b-1-1") %in%
                    gg_gtable$layout$name))
  expect_doppelganger_deeptime("facet_stack", gg)
  expect_doppelganger_deeptime("facet_stack without edges",
                               gg + facet_stack(vars(time), edges = FALSE))

  # gridlines are drawn only within each plane
  gg <- ggplot(df, aes(x, y)) +
    geom_point() +
    coord_trans_xy(trans = ggforce::linear_trans(shear(2, 0))) +
    facet_stack(vars(time)) +
    theme_bw() +
    theme(panel.spacing.y = unit(1, "cm"))
  expect_doppelganger_deeptime("facet_stack with gridlines", gg)

  # layers are clipped to their plane unless clip = "off"
  layer_clips <- function(gg) {
    gt <- ggplot_gtable(ggplot_build(gg))
    stack <- gt$grobs[[which(gt$layout$name == "panel-1-1")]]
    planes <- Filter(function(g) inherits(g, "gTree"), stack$children)
    lapply(planes, function(p) p$children[["layers"]]$vp$clip)
  }
  expect_true(all(vapply(layer_clips(gg), inherits, logical(1),
                         "GridClipPath")))
  gg_off <- gg + coord_trans_xy(trans = ggforce::linear_trans(shear(2, 0)),
                                clip = "off")
  expect_true(all(vapply(layer_clips(gg_off), is.null, logical(1))))

  # nested, colored strips
  df2 <- data.frame(x = runif(80, -0.4, 0.4), y = runif(80, -0.4, 0.4),
                    period = rep(c("Triassic", "Permian"), each = 40),
                    stage = rep(c("Olenekian", "Induan", "Changhsingian",
                                  "Wuchiapingian"), each = 20))
  df2$period <- factor(df2$period, levels = unique(df2$period))
  df2$stage <- factor(df2$stage, levels = unique(df2$stage))
  gg <- ggplot(df2, aes(x, y)) +
    geom_point() +
    coord_trans_xy(trans = ggforce::linear_trans(shear(2, 0))) +
    facet_stack_geo(vars(period, stage)) +
    theme_classic() +
    theme(panel.border = element_rect(fill = NA))
  gt <- ggplot_gtable(ggplot_build(gg))
  n_strips <- function(name) {
    length(gt$grobs[[which(gt$layout$name == name)]]$children)
  }
  expect_equal(n_strips("strip-r-1"), 4)
  expect_equal(n_strips("strip-r-2"), 2)
  expect_doppelganger_deeptime("facet_stack_geo nested", gg)

  # left strips sit between the planes and the y axes unless placed outside
  col_order <- function(gg) {
    gt <- ggplot_gtable(ggplot_build(gg))
    lay <- gt$layout[grepl("^(strip|axis-l|panel)", gt$layout$name), ]
    lay$name[order(lay$l)]
  }
  gg_left <- gg + facet_stack_geo(vars(period, stage), strip.position = "left")
  expect_equal(col_order(gg_left),
               c("axis-l-1-1", "strip-l-2", "strip-l-1", "panel-1-1"))
  expect_equal(col_order(gg_left + theme(strip.placement = "outside")),
               c("strip-l-2", "strip-l-1", "strip-pad", "axis-l-1-1",
                 "panel-1-1"))
  expect_equal(col_order(gg),
               c("axis-l-1-1", "panel-1-1", "strip-r-1", "strip-r-2"))
  expect_doppelganger_deeptime("facet_stack_geo left", gg_left)

  expect_error(ggplot_gtable(ggplot_build(
    ggplot(df, aes(x, y)) + geom_point() + facet_stack(vars(time))
  )), "coord_trans_xy")
  expect_error(facet_stack(vars(time), edges = "yes"))
  expect_error(facet_stack(vars(time), colors = 1))
  expect_error(facet_stack(vars(time), strip.position = "top"))
})
