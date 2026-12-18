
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

test_that("`plot_pca_dims()` colors by `col` over `classes`, in the order of the points", {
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
