
# Setup ----
pca <- center_scale(log10_ft(simdata), center = TRUE, scale = FALSE) |>
  feature_matrix() |>
  prcomp2()


# Testing ----
test_that("`plot_projection()` produces the expected plot when default args are used", {
  vdiffr::expect_doppelganger(
    "plot_projection_defaults",
    plot_projection(pca)
  )
})

test_that("`plot_projection()` produces the expected plot when 'col' is provided", {
  vdiffr::expect_doppelganger(
    "plot_projection_col",
    plot_projection(pca, col = "green")
  )
})

test_that("`plot_projection()` produces the expected plot when 'classes' are provided", {
  vdiffr::expect_doppelganger(
    "plot_projection_classes",
    plot_projection(pca, classes = simdata$class_response)
  )
})

test_that("`plot_projection()` produces an error when too few 'classes' are provided", {
  expect_error(plot_projection(pca, classes = simdata$class_response[1:5]),
               "Inappropriate length of the `classes =` argument*")
})
