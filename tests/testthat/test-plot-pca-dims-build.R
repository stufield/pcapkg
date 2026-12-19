
# Setup ----
# These build the plots and look at the layers: no snapshot of the picture
#   (those are skipped on a Mac), so they run everywhere
sim_pca <- center_scale(log10_ft(simdata), center = TRUE, scale = FALSE) |>
  feature_matrix() |>
  prcomp2()
n_samp <- nrow(sim_pca$x)
n_feat <- nrow(sim_pca$rotation)

# the data of the layer `i` of a built plot
layer <- function(p, i = 1L) {
  suppressWarnings(ggplot2::ggplot_build(p))$data[[i]]
}

# Testing ----
test_that("`plot_pca_dims()` gives each point the color of `col`", {
  cols <- rep(c("red", "blue"), length.out = n_samp)    # 2 colors, alternating
  b <- layer(plot_pca_dims(sim_pca, "x", dims = 1:2L, classes = NULL, col = cols))
  expect_equal(nrow(b), n_samp)
  # the colors went to the levels (sorted) not the points: all red
  expect_equal(unique(b$colour[seq(1L, n_samp, by = 2L)]), "red")
  expect_equal(unique(b$colour[seq(2L, n_samp, by = 2L)]), "blue")
})

test_that("`plot_pca_dims()` colors by `col` over `classes`, point by point", {
  cols <- c(rep("green", n_samp / 2), rep("purple", n_samp / 2))
  b <- layer(plot_pca_dims(sim_pca, "x", dims = 1:2L,
                           classes = rep(c("a", "b"), length.out = n_samp),
                           col = cols))
  expect_equal(b$colour, cols)
})

test_that("`plot_pca_dims()` with 1 color colors all points the same", {
  b <- layer(plot_pca_dims(sim_pca, "x", dims = 1:2L, classes = NULL, col = "green"))
  expect_equal(unique(b$colour), "green")
  b <- layer(plot_pca_dims(sim_pca, "r", dims = 1:2L, classes = NULL, col = "green"))
  expect_equal(nrow(b), n_feat)
  expect_equal(unique(b$colour), "green")
})

test_that("`plot_pca_dims()` colors by `classes`, one color for each class", {
  cls <- rep(c("ctl", "dis"), length.out = n_samp)
  b <- layer(plot_pca_dims(sim_pca, "x", dims = 1:2L, classes = cls))
  expect_length(unique(b$colour), 2L)
  expect_equal(b$colour[cls == "ctl"] |> unique() |> length(), 1L)
  expect_false(identical(unique(b$colour[cls == "ctl"]), unique(b$colour[cls == "dis"])))
})

test_that("`plot_pca_dims()` colors by `scores`, along a gradient", {
  scores <- seq_len(n_samp)
  b <- layer(plot_pca_dims(sim_pca, "x", dims = 1:2L, classes = NULL, scores = scores))
  expect_equal(nrow(b), n_samp)
  # the lowest score has the first color of the gradient, the highest the last
  grad <- topo_colors(n_feat)
  expect_equal(b$colour[which.min(scores)], grad[1L])
  expect_equal(b$colour[which.max(scores)], grad[n_feat])
  expect_equal(b$colour[1L], grad[1L])
})

test_that("`plot_pca_dims()` colors constant `scores` with 1 color (was `NaN`)", {
  b <- layer(plot_pca_dims(sim_pca, "x", dims = 1:2L, classes = NULL,
                           scores = rep(3, n_samp)))
  expect_equal(length(unique(b$colour)), 1L)
  expect_false(anyNA(b$colour))
})

test_that("`.map_color()` maps the values to the colors, the lowest to the first", {
  scheme <- c("a", "b", "c", "d", "e")
  expect_equal(.map_color(1:5, scheme), scheme)
  expect_equal(.map_color(c(10, 30), scheme), c("a", "e"))
  expect_equal(.map_color(c(5, 5, 5), scheme), rep("c", 3L))      # constant
  expect_length(.map_color(1:50, scheme), 50L)
})

test_that("`plot_pca_dims(add_ellipse = TRUE)` is 1 ellipse for points of a `col`", {
  p <- plot_pca_dims(sim_pca, "r", dims = 1:2L, classes = NULL,
                     col = rep(c("red", "blue"), length.out = n_feat),
                     add_ellipse = TRUE)
  stats <- vapply(p@layers, function(.l) class(.l$stat)[1L], "")
  expect_equal(sum(stats == "StatEllipse"), 1L)
  b <- layer(p, which(stats == "StatEllipse"))
  expect_length(unique(b$group), 1L)             # 1 ellipse of all of the points
})

test_that("`plot_pca_dims(add_ellipse = TRUE)` draws the ellipse in the `col`", {
  # was "black", whatever the `col`
  p <- plot_pca_dims(sim_pca, "r", dims = 1:2L, classes = NULL, col = "red",
                     add_ellipse = TRUE)
  stats <- vapply(p@layers, function(.l) class(.l$stat)[1L], "")
  b <- layer(p, which(stats == "StatEllipse"))
  expect_equal(unique(b$colour), "red")
})

test_that("`plot_pca_dims()` has the defaults `dims = 1:2` and `classes = NULL`", {
  # `classes` had no default: 'argument "classes" is missing, with no default'
  p <- plot_pca_dims(sim_pca, "x")
  expect_s3_class(p, "ggplot")
  b <- layer(p)
  expect_equal(nrow(b), n_samp)
  expect_equal(b$x, unname(sim_pca$x[, 1L]))
  expect_equal(b$y, unname(sim_pca$x[, 2L]))
  expect_equal(nrow(layer(plot_pca_dims(sim_pca, "rotation"))), n_feat)
})

test_that("`plot_pca_dims(add_ellipse = TRUE)` says that a projection has none", {
  expect_message(plot_pca_dims(sim_pca, "x", add_ellipse = TRUE),
                 "no ellipse will be plotted")
  expect_no_message(plot_pca_dims(sim_pca, "r", add_ellipse = TRUE))
})

test_that("`plot_pca_dims()` plots the dimensions asked for, and checks them", {
  b <- layer(plot_pca_dims(sim_pca, "x", dims = c(3L, 5L)))
  expect_equal(b$x, unname(sim_pca$x[, 3L]))
  expect_equal(b$y, unname(sim_pca$x[, 5L]))
  expect_error(plot_pca_dims(sim_pca, "x", dims = c(1L, 99L)),
               "`dims` must be 2 whole number(s) from 1 to 40.", fixed = TRUE)
  expect_error(plot_pca_dims(sim_pca, "x", dims = 1:3), "`dims` must be 2 whole")
  expect_error(plot_pca_dims(sim_pca, "x", dims = c(0L, 1L)), "from 1 to")
  expect_error(plot_pca_dims(sim_pca, "x", dims = c(1.5, 2)), "whole number")
  expect_error(plot_pca_dims(sim_pca, "x", dims = c(NA, 2L)), "whole number")
  expect_error(plot_pca_dims(sim_pca, "x", dims = "PC1"), "whole number")
})

test_that("`check_dims()` is silent for dimensions of the components, or errors", {
  expect_invisible(check_dims(1:2, 5L))
  expect_equal(check_dims(c(2, 5), 5L), c(2, 5))
  expect_invisible(check_dims(1:4, 5L, n = NULL))
  expect_error(check_dims(1:4, 5L), "2 whole number(s) from 1 to 5.", fixed = TRUE)
  expect_error(check_dims(6L, 5L, n = 1L, arg = "dim"),
               "`dim` must be 1 whole number(s) from 1 to 5.", fixed = TRUE)
  expect_error(check_dims(c(1L, 9L), 5L, n = NULL), "`dims` must be whole numbers")
})

test_that("`plot_pca_dims()` needs the `value`, `x` or `rotation`", {
  expect_error(plot_pca_dims(sim_pca), "Invalid `value = ` argument: NA.", fixed = TRUE)
  expect_error(plot_pca_dims(sim_pca, "projection"), "should be one of")
})

test_that("`plot_pca_dims()` labels the axes with the % of the variance, or `xlab`", {
  p <- plot_pca_dims(sim_pca, "x", dims = c(1L, 3L))
  pct <- function(i) format(sim_pca$sdev[i]^2 / sum(sim_pca$sdev^2) * 100, digits = 2)
  expect_equal(ggplot2::get_labs(p)$x, sprintf("Component 1 (%s%%)", pct(1L)))
  expect_equal(ggplot2::get_labs(p)$y, sprintf("Component 3 (%s%%)", pct(3L)))
  expect_equal(ggplot2::get_labs(p)$title, "PCA Plot (projection)")
  expect_equal(ggplot2::get_labs(plot_pca_dims(sim_pca, "r"))$title,
               "PCA Plot (rotation)")
  p2 <- plot_pca_dims(sim_pca, "x", xlab = "My x", ylab = "My y", main = "My title")
  expect_equal(unname(unlist(ggplot2::get_labs(p2)[c("x", "y", "title")])),
               c("My x", "My y", "My title"))
})

test_that("`plot_pca_dims()` sets the limits of the axes, the legend and the points", {
  p <- plot_pca_dims(sim_pca, "x", xlim = c(-5, 5), ylim = c(-2, 2))
  expect_equal(p@scales$get_scales("x")$limits, c(-5, 5))
  expect_equal(p@scales$get_scales("y")$limits, c(-2, 2))
  cls <- rep(c("a", "b"), length.out = n_samp)
  bottom <- plot_pca_dims(sim_pca, "x", classes = cls, legend_pos = "bottom")
  expect_equal(bottom@theme$legend.position, "bottom")
  expect_equal(plot_pca_dims(sim_pca, "x", classes = cls)@theme$legend.position, "right")
  expect_equal(plot_pca_dims(sim_pca, "x")@theme$legend.position, "none")  # 1 class
  b <- layer_data_of(plot_pca_dims(sim_pca, "x", pt_cex = 5, pt_pch = 17))
  expect_equal(unique(b$size), 5)
  expect_equal(unique(b$shape), 17)
})

test_that("`plot_pca_dims()` has the 0,0 lines, and 1 ellipse for each class", {
  p <- plot_pca_dims(sim_pca, "r", classes = rep(c("a", "b"), length.out = n_feat),
                     add_ellipse = TRUE)
  g <- vapply(p@layers, function(.l) class(.l$geom)[1L], "")
  expect_equal(sum(g == "GeomHline"), 1L)
  expect_equal(sum(g == "GeomVline"), 1L)
  b <- layer_data_of(p, which(g == "GeomPath"))
  expect_length(unique(b$group), 2L)
})
