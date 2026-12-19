
# Setup ----------
pca <- center_scale(log10_ft(simdata), center = TRUE, scale = FALSE) |>
  feature_matrix() |>
  prcomp2()
scores <- withr::with_seed(101, rnorm(length(get_analytes(simdata))))
p_classes <- simdata$class_response
r_classes <- withr::with_seed(123, sample(simdata$class_response,
                                          nrow(pca$rotation),
                                          replace = TRUE))

# Testing ----------
test_that("`plot_pca_dims()` works as expected with default values", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_defaults",
    plot_pca_dims(pca, value = "r", dims = 1:2L, classes = NULL)
  )
})

test_that("`plot_pca_dims()` colors points when 'col' is specified", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_color",
    plot_pca_dims(pca, value = "r", dims = 1:2L, col = "red", classes = NULL)
  )
})

test_that("`plot_pca_dims()` controls point appearance via 'pt_cex' and 'pt.bg'", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_pointSize",
    plot_pca_dims(pca, value = "x", dims = 1:2L, classes = p_classes, pt_cex = 10)
  )
})

test_that("`plot_pca_dims(add_ellipse = TRUE)` adds an ellipse to the plot", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_ellipse",
    plot_pca_dims(pca, value = "r", dims = 1:2L, col = "red",
                  classes = NULL, add_ellipse = TRUE)
  )
})

test_that("`plot_pca_dims(add_ellipse = TRUE)` adds an ellipse for each class", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_classEllipse",
    plot_pca_dims(pca, value = "r", dims = 1:2L, classes = r_classes,
                  add_ellipse = TRUE)
  )
})

test_that("plot_pca_dims() colors points when a vector is provided to 'col'", {
  col_vec <- withr::with_seed(345, unlist(sample(col_palette,
                                                 nrow(pca$rotation),
                                                 replace = TRUE)))
  vdiffr::expect_doppelganger(
    "plot_pca_dims_colorVector",
    plot_pca_dims(pca, value = "r", dims = 1:2L, col = col_vec, classes = NULL)
  )
})

test_that("plot_pca_dims() colors by class when 'classes' is provided", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_classes",
    plot_pca_dims(pca, value = "x", dims = 1:2L, classes = p_classes)
  )
})

test_that("plot_pca_dims() colors the points by class for a rotation plot", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_rotationClasses",
    plot_pca_dims(pca, value = "r", dims = 1:2L, classes = r_classes)
  )
})

test_that("plot_pca_dims() colors the points by score when scores are provided", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_scores",
    plot_pca_dims(pca, value = "r", dims = 1:2L, classes = NULL, scores = scores)
  )
})

test_that("plot_pca_dims() throws an error when not enough scores are provided", {
  expect_error(
    plot_pca_dims(pca, value = "x", dims = 1:2L, classes = NULL, scores = scores),
    "The length of `scores = ` must be the same length as the plot type*"
  )
})

test_that("plot_pca_dims() throws an error when not enough classes are provided", {
  expect_error(
    plot_pca_dims(pca, value = "r", dims = 1:2L, classes = r_classes[1:4]),
    "The length of `classes = ` must be the same length as the plot type"
  )
})

test_that("plot_pca_dims() produces a legend for 'rotation' plots w/ classes", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_rotationLegend",
    plot_pca_dims(pca, value = "rotation", dims = 1:2L, classes = r_classes)
  )
})

test_that("plot_pca_dims() axes have customizable labels", {
  vdiffr::expect_doppelganger(
    "plot_pca_dims_axisLabels",
    plot_pca_dims(pca, value = "rotation", dims = 1:2L, classes = NULL,
                  main = "Title Test",
                  xlab = "x-axis test", ylab = "y-axis test")
  )
})
