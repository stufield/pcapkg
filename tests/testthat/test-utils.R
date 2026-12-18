
# Testing ----
test_that("`get_seq()` and `add_seq()` convert the form of a SeqId", {
  expect_equal(get_seq(c("seq.2802.68", "seq.4330.4", "foo")),
               c("2802-68", "4330-4", "foo"))
  expect_equal(add_seq(c("2802-68", "4330-4_5")), c("seq.2802.68", "seq.4330.4"))
  expect_equal(add_seq(get_seq("seq.1000.1")), "seq.1000.1")
  expect_error(add_seq(1:3), "inherits(x, \"character\")", fixed = TRUE)
})

test_that("`is_seq()`, `get_analytes()` and `get_meta()` split the features and the rest", {
  nms <- c("id", "seq.2802.68", "seq.10000.28", "seq.4914.10.3", "class", "age")
  expect_equal(is_seq(nms), c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_equal(get_analytes(nms), c("seq.2802.68", "seq.10000.28", "seq.4914.10.3"))
  expect_equal(get_meta(nms), c("id", "class", "age"))
  df <- data.frame(id = 1, seq.2802.68 = 2, class = "a")
  expect_equal(get_analytes(df), "seq.2802.68")
  expect_equal(get_meta(df), c("id", "class"))
  expect_equal(get_analytes(simdata), names(simdata)[grepl("^seq\\.", names(simdata))])
  expect_equal(get_analytes(character(0)), character(0))
})

test_that("`get_col_meta()` is the `Col.Meta` of the data, or the features", {
  expect_s3_class(get_col_meta(simdata), "tbl_df")
  expect_true("SeqId" %in% names(get_col_meta(simdata)))
  df <- data.frame(id = 1:2, seq.2802.68 = 1:2, seq.9251.29 = 3:4)
  expect_equal(get_col_meta(df),
               tibble::tibble(feature = c("seq.2802.68", "seq.9251.29")))
})

test_that("`log10_ft()` takes the log of the features only, and keeps the class", {
  df <- data.frame(id = c(1, 10), seq.2802.68 = c(10, 100), seq.9251.29 = c(1000, 1))
  res <- log10_ft(df)
  expect_equal(res$seq.2802.68, c(1, 2))
  expect_equal(res$seq.9251.29, c(3, 0))
  expect_equal(res$id, c(1, 10))
  expect_equal(class(res), class(df))
  expect_equal(class(log10_ft(simdata)), class(simdata))
})

test_that("`match_seq()` finds the ids in `y` of the features in `x`, in any form", {
  x <- c("seq.1000.1", "seq.2000.2", "seq.3000.3")
  expect_equal(match_seq(x, c("2000-2", "3000-3", "9999-9")), c("2000-2", "3000-3"))
  expect_equal(match_seq(x, "seq.1000.1"), "seq.1000.1")
  expect_equal(match_seq(x, character(0)), character(0))
})

test_that("`topo_colors()` is a reversed topographic palette of `n` colors", {
  cols <- topo_colors(5L, 1)
  expect_length(cols, 5L)
  expect_equal(cols, rev(grDevices::topo.colors(5L, alpha = 1)))
  expect_length(topo_colors(10L, 0.5), 10L)
})
