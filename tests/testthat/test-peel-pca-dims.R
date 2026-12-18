
# Setup ----
withr::with_seed(1, {
  x <- matrix(rnorm(30 * 8), 30L, 8L, dimnames = list(NULL, paste0("f", 1:8)))
})
x  <- scale(x, scale = FALSE)
pr <- prcomp2(x)

# the score of each row on a component: 0 once it is peeled
score <- function(data, dim) as.numeric(as.matrix(data) %*% pr$rotation[, dim])

# Testing ----
test_that("`peel_pca()` takes the part of a row on an eigen vector out", {
  v   <- pr$rotation[, 1L]
  row <- x[1L, ]
  out <- peel_pca(row, v)
  expect_equal(sum(out * v), 0, tolerance = 1e-12)         # nothing on `v`
  expect_equal(out + sum(row * v) * v, row)                # only that part
})

test_that("`peel_pca_dims()` of 1 dimension leaves no score on it", {
  res <- peel_pca_dims(x, pr, 1L)
  expect_s3_class(res, "data.frame")
  expect_equal(dim(res), dim(x))
  expect_equal(names(res), colnames(x))
  expect_equal(score(res, 1L), rep(0, nrow(x)), tolerance = 1e-10)
  expect_gt(max(abs(score(res, 2L))), 0.1)                 # the others are there
})

test_that("`peel_pca_dims()` of 2 dimensions leaves no score on either", {
  # only the last of the dimensions was peeled
  res <- peel_pca_dims(x, pr, 1:2)
  expect_equal(score(res, 1L), rep(0, nrow(x)), tolerance = 1e-10)
  expect_equal(score(res, 2L), rep(0, nrow(x)), tolerance = 1e-10)
  expect_gt(max(abs(score(res, 3L))), 0.1)
  # the same as the data less their projection on the 2 components
  proj <- x %*% pr$rotation[, 1:2] %*% t(pr$rotation[, 1:2])
  expect_equal(as.matrix(res), unname(x - proj), ignore_attr = TRUE, tolerance = 1e-10)
})

test_that("`peel_pca_dims()` of all dimensions leaves nothing", {
  res <- peel_pca_dims(x, pr, seq_len(ncol(pr$rotation)))
  expect_equal(max(abs(as.matrix(res))), 0, tolerance = 1e-8)
})
