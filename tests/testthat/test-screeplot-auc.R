
# Setup ----
sim_pca <- center_scale(log10_ft(simdata), center = TRUE, scale = FALSE) |>
  feature_matrix() |>
  prcomp2()
n_samp <- nrow(sim_pca$x)
# 2 classes that PC1 separates (an AUC of 1)
sep <- factor(ifelse(sim_pca$x[, 1L] > median(sim_pca$x[, 1L]), "hi", "lo"))

# Testing ----
test_that("`screeplot_auc()` is a bar of the variance for each of the `nPCs`", {
  p <- screeplot_auc(sim_pca, sep, nPCs = 8L, main = "My Scree")
  expect_s3_class(p, "ggplot")
  b <- layer_data_of(p)
  expect_equal(nrow(b), 8L)
  expect_equal(b$y, sim_pca$sdev[1:8]^2)
  expect_equal(ggplot2::get_labs(p)$title, "My Scree")
  expect_equal(layer_data_of(screeplot_auc(sim_pca, sep))$x |> length(), 20L)  # default
})

test_that("`screeplot_auc()` colors the bars by the AUC of the component", {
  b <- layer_data_of(screeplot_auc(sim_pca, sep, nPCs = 5L))
  grad <- rev(viridisLite::viridis(100))
  # PC1 separates the 2 classes: AUC = 1, the last color of the gradient
  expect_equal(libml::calc_auc(sep, sim_pca$x[, 1L]), 1)
  expect_equal(b$fill[1L], grad[100L])
  # the other components do not: they are in the lower part of the gradient
  other <- vapply(2:5, function(.i) libml::calc_auc(sep, sim_pca$x[, .i]), 0.1)
  idx <- pmax(1, floor((other - 0.5) * 200))
  expect_equal(b$fill[2:5], grad[idx])
})

test_that("`screeplot_auc()` with 1 class has the AUC of 0.5 for all components", {
  b <- layer_data_of(screeplot_auc(sim_pca, rep("a", n_samp), nPCs = 3L))
  expect_equal(unique(b$fill), rev(viridisLite::viridis(100))[1L])
})

test_that("`screeplot_auc()` can use another projection, and accepts text classes", {
  proj <- sim_pca$x[, 3:6]
  p <- screeplot_auc(sim_pca, as.character(sep), auc.proj = proj, nPCs = 10L)
  b <- layer_data_of(p)
  expect_equal(nrow(b), 4L)                         # `nPCs` is cut to the columns
})

test_that("`screeplot_auc()` checks the classes and `nPCs`", {
  expect_error(screeplot_auc(sim_pca, sep[1:10]),
               "`auc.classes` must have a class for each sample (100), not 10.",
               fixed = TRUE)
  three <- factor(rep(c("a", "b", "c"), length.out = n_samp))
  expect_error(screeplot_auc(sim_pca, three), "An AUC is for 2 classes, and")
  expect_error(screeplot_auc(sim_pca, three), "'a', 'b', 'c'", fixed = TRUE)
  # a level with no sample is not a class
  with_unused <- factor(sep, levels = c("hi", "lo", "unused"))
  expect_s3_class(screeplot_auc(sim_pca, with_unused), "ggplot")
  for ( bad in list(0, -1, NA_real_, c(1, 2), "a") ) {
    expect_error(screeplot_auc(sim_pca, sep, nPCs = bad),
                 "`nPCs` must be a single number >= 1.", fixed = TRUE)
  }
})

test_that("`screeplot_auc()` is an error for classes with a missing value", {
  cls <- sep
  cls[3L] <- NA
  expect_error(screeplot_auc(sim_pca, cls), "cannot have missing values")
})
