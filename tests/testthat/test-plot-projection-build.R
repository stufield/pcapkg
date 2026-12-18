
# Setup ----
sim_pca <- center_scale(log10_ft(simdata), center = TRUE, scale = FALSE) |>
  feature_matrix() |>
  prcomp2()
n_samp <- nrow(sim_pca$x)

# Testing ----
test_that("`plot_projection()` plots the samples in the first 2 dimensions", {
  b <- layer_data_of(plot_projection(sim_pca))
  expect_equal(nrow(b), n_samp)
  expect_equal(b$x, unname(sim_pca$x[, 1L]))
  expect_equal(b$y, unname(sim_pca$x[, 2L]))
  expect_equal(unique(b$shape), 19)
  b <- layer_data_of(plot_projection(sim_pca, dims = c(2L, 4L)))
  expect_equal(b$x, unname(sim_pca$x[, 2L]))
  expect_equal(b$y, unname(sim_pca$x[, 4L]))
})

test_that("`plot_projection()` marks the `samples` with a larger diamond", {
  keep <- rownames(sim_pca$x)[c(2L, 7L, 9L)]
  b <- layer_data_of(plot_projection(sim_pca, samples = keep))
  marked <- rownames(sim_pca$x) %in% keep
  expect_equal(b$shape[marked], rep(23, 3L))
  expect_equal(unique(b$shape[!marked]), 19)
  expect_equal(unique(b$size[marked]), 4)
  expect_equal(unique(b$size[!marked]), 2.5)
})

test_that("`plot_projection()` keeps `pt_cex` for the points that are not marked", {
  # it was 2.5 for them: `pt_cex` was ignored if there were `samples`
  keep <- rownames(sim_pca$x)[1:2]
  b <- layer_data_of(plot_projection(sim_pca, samples = keep, pt_cex = 1.5))
  expect_equal(unique(b$size[-(1:2)]), 1.5)
  b <- layer_data_of(plot_projection(sim_pca, pt_cex = 1.5))
  expect_equal(unique(b$size), 1.5)
})

test_that("`plot_projection()` needs the names of the samples, and warns of none", {
  nameless <- sim_pca
  rownames(nameless$x) <- NULL
  expect_error(plot_projection(nameless, samples = "a"),
               "`samples` needs the names of the samples")
  expect_s3_class(plot_projection(nameless), "ggplot")        # not with `samples`
  expect_warning(plot_projection(sim_pca, samples = "not-a-sample"),
                 "None of the `samples` are in the projection.", fixed = TRUE)
})

test_that("`plot_projection()` colors by `classes`, `col` and `scores`", {
  cls <- rep(c("ctl", "dis"), length.out = n_samp)
  b <- layer_data_of(plot_projection(sim_pca, classes = cls))
  expect_length(unique(b$colour), 2L)
  b <- layer_data_of(plot_projection(sim_pca, col = "green"))
  expect_equal(unique(b$colour), "green")
  b <- layer_data_of(plot_projection(sim_pca, scores = seq_len(n_samp)))
  # a gradient of as many colors as the features, along the scores
  expect_equal(length(unique(b$colour)), nrow(sim_pca$rotation))
  expect_equal(b$colour[1L], topo_colors(nrow(sim_pca$rotation))[1L])
})

test_that("`plot_projection()` checks the length of `classes`, `scores` and `col`", {
  expect_error(plot_projection(sim_pca, classes = 1:3),
               "Inappropriate length of the `classes =` argument")
  expect_error(plot_projection(sim_pca, scores = 1:3),
               "The length of `scores = ` must be the same length")
  expect_error(plot_projection(sim_pca, col = c("red", "blue")),
               "The length of `col = ` must be either 1")
  expect_error(plot_projection(sim_pca, classes = 1:n_samp, dims = c(1L, 99L)),
               "from 1 to 40")
})
