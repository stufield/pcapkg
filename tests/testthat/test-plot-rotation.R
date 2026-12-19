# Setup ----------
withr::with_seed(123, {
  pca <- center_scale(log10_ft(simdata), center = TRUE, scale = FALSE) |>
    feature_matrix() |> prcomp2()
  class <- sample(simdata$class_response, 40L)
  all  <- get_analytes(simdata)
  set1 <- all[1:3L]
  set2 <- sample(all[10:20L], 3L)
  set3 <- sample(all[25:30L], 3L)
  set4 <- sample(all[30:35L], 3L)
  set5 <- all[37:40L]
})


# Testing ----------
test_that("`plot_rotation()` produces the expected plot when default args are used", {
  vdiffr::expect_doppelganger(
    "plot_rotation_defaults",
    plot_rotation(pca)
  )
})

test_that("`plot_rotation()` produces the expected plot when 'col' is provided", {
  vdiffr::expect_doppelganger(
    "plot_rotation_color",
    plot_rotation(pca, col = "blue")
  )
})

test_that("`plot_rotation()` produces the expected plot when 'classes' are provided", {
  vdiffr::expect_doppelganger(
    "plot_rotation_classes",
    plot_rotation(pca, classes = class)
  )
})

test_that("`plot_rotation()` produces the expected plot when 'features' are provided", {
  vdiffr::expect_doppelganger(
    "plot_rotation_set1",
    plot_rotation(pca, set2 = set1)
  )
})

test_that("`plot_rotation()` modifies point size when 'features' vectors are provided", {
  vdiffr::expect_doppelganger(
    "plot_rotation_set2",
    plot_rotation(pca,
                  set1 = set1,
                  set2 = set2,
                  set3 = set3,
                  set4 = set4,
                  set5 = set5)
  )
})
