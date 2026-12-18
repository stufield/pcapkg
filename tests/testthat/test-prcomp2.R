withr::local_options(list(digits = 6L))

# Setup ----
# create fake names
fake_name <- function(n = 1) {
  replicate(n, {
    paste0("ft_", paste0(sample(1000:9999, 1), "_", sample(1:99, 1)))
  })
}

# create fake rownames
fake_rn <- function(n = 1) {
  x <- round(runif(n, 10000000, 99999999))
  paste0(x, "_", sample(1:9, length(x), replace = TRUE))
}

# create random data
withr::with_seed(1, {
  n <- 20
  p <- 100
  x <- matrix(rnorm(n * p), nrow = n, ncol = p)
  colnames(x) <- fake_name(p)
  rownames(x) <- fake_rn(n)
  pr <- prcomp2(x)
})


# Testing ----
test_that("`prcomp2()` returns the correct object", {
  expect_s3_class(pr, "prcomp")
  expect_length(pr, 5L)
  expect_named(
    pr,
    c("sdev", "rotation", "x", "basis", "single.vals")
  )
})

test_that("`prcomp2()` function returns the correct rotation", {
  expect_true(is.matrix(pr$rotation))
  expect_equal(dim(pr$rotation), c(p, n))
  expect_equal(rownames(pr$rotation), colnames(x))
  expect_equal(colnames(pr$rotation), paste0("PC", 1:n))
  expect_snapshot(abs(colSums(pr$rotation)))   # abs to work Mac/Linux
})

test_that("`prcomp2()` returns the correct projection values", {
  expect_true(is.matrix(pr$x))
  expect_equal(dim(pr$x), c(n, n))
  expect_equal(rownames(pr$x), rownames(x))
  expect_equal(colnames(pr$x), paste0("PC", 1:n))
  expect_snapshot(abs(colSums(pr$x)))   # abs to work Mac/Linux
})

test_that("`prcomp2()` returns the correct sdev", {
  expect_type(pr$sdev, "double")
  expect_length(pr$sdev, n)
  expect_equal(sum(pr$sdev), 46.3075433, tolerance = 1e-04)
})

test_that("`prcomp2()` returns the correct single.vals", {
  expect_type(pr$single.vals, "double")
  expect_length(pr$single.vals, n)
  expect_equal(sum(pr$single.vals), 201.8499, tolerance = 1e-04)
})

test_that("`prcomp2()` returns the correct basis", {
  expect_true(is.matrix(pr$basis))
  expect_equal(dim(pr$basis), c(n, n))
  expect_snapshot(abs(colSums(pr$basis)))   # abs to work Mac/Linux
})

test_that("`prcomp2()` checks that the data are numbers, with no missing values", {
  expect_error(prcomp2(data.frame(a = c("x", "y", "z", "w"), b = 1:4)),
               "Non-numerics detected")          # was the codes of the text
  expect_error(prcomp2(data.frame(a = factor(c("x", "y", "x", "y")), b = 1:4)),
               "Non-numerics detected")
  expect_error(prcomp2(matrix(letters[1:6], 3L)), "Non-numerics detected")
  expect_error(prcomp2(matrix(c(1, NA, 3, 4, 5, 6), 3L)),
               "cannot have missing or infinite values")
  expect_error(prcomp2(matrix(c(1, Inf, 3, 4, 5, 6), 3L)),
               "cannot have missing or infinite values")
  expect_error(prcomp2(matrix(1:4, 1L)), "needs at least 2 rows")
  expect_s3_class(prcomp2(data.frame(a = c(1, 2, 4, 7), b = c(3, 1, 2, 5))), "prcomp")
})

test_that("`prcomp2()` checks `tol`, and drops the components below it", {
  for ( bad in list(-1, "a", c(0.1, 0.2), NA_real_) ) {
    expect_error(prcomp2(x, tol = bad), "`tol` must be `NULL` or a single number >= 0.",
                 fixed = TRUE)
  }
  res <- suppressMessages(prcomp2(x, tol = 0.5))
  expect_lt(ncol(res$rotation), n)
  expect_equal(ncol(res$x), ncol(res$rotation))
  expect_length(res$sdev, ncol(res$rotation))
  expect_length(res$single.vals, ncol(res$rotation))   # were all of them
  expect_equal(ncol(res$basis), ncol(res$rotation))    # were all of them
  expect_message(prcomp2(x, tol = 0.5), "thresholding to `tol`")
})

test_that("`prcomp2()` is an error for a scaled constant column", {
  expect_error(prcomp2(scale(cbind(1:4, rep(1, 4L)))),
               "Cannot rescale a constant/zero column to unit variance.", fixed = TRUE)
})

test_that("`prcomp2()` of a data frame is that of its matrix", {
  df <- as.data.frame(x[, 1:10])
  expect_equal(prcomp2(df), prcomp2(as.matrix(df)))
})
