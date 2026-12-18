
# Setup ----
pca <- pca(log10_ft(simdata))

# Testing ----
test_that("`get_top_pca_rotation()` returns the names of the features", {
  top <- get_top_pca_rotation(pca, dims = 1:2L, n = 5L)
  expect_s3_class(top, "tbl_df")
  expect_named(top, c("PC1", "PC2"))
  expect_equal(dim(top), c(5L, 2L))
  expect_type(top$PC1, "character")
  # the names of the features, as they were row numbers ("7", "9", ...)
  expect_true(all(top$PC1 %in% pca$rotation$Feature))
  expect_true(all(top$PC2 %in% pca$rotation$Feature))
  expect_false(any(grepl("^[0-9]+$", top$PC1)))
})

test_that("`get_top_pca_rotation()` orders the features by the absolute loading", {
  top <- get_top_pca_rotation(pca, dims = 1:3L, n = 10L)
  for ( d in names(top) ) {
    loads <- pca$rotation[[d]][match(top[[d]], pca$rotation$Feature)]
    expect_equal(abs(loads), sort(abs(loads), decreasing = TRUE))
    expect_equal(top[[d]][1L], pca$rotation$Feature[which.max(abs(pca$rotation[[d]]))])
  }
})

test_that("`get_top_pca_rotation()` defaults to 5 dimensions and 30 features", {
  top <- get_top_pca_rotation(pca)
  expect_equal(dim(top), c(30L, 5L))
  expect_named(top, paste0("PC", 1:5))
  expect_equal(nrow(get_top_pca_rotation(pca, 1L, n = 1000L)), nrow(pca$rotation))
})

test_that("`get_top_pca_rotation()` is an error for an object that is not a `pca`", {
  expect_error(get_top_pca_rotation(list()), "inherits(x, \"pca\")", fixed = TRUE)
})

test_that("`get_top_pca_rotation()` checks the dimensions", {
  expect_error(get_top_pca_rotation(pca, dims = 99L), "`dims` must be whole numbers")
  expect_error(get_top_pca_rotation(pca, dims = c(1L, 41L)), "from 1 to 40")
  expect_error(get_top_pca_rotation(pca, dims = 0L), "from 1 to 40")
})
