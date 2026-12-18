
# Setup ------
pca   <- pca(simdata)
scree <- plot_scree(pca)
feats <- add_seq(get_col_meta(simdata)$SeqId)
p     <- length(feats)
n     <- nrow(simdata)
meta  <- get_meta(simdata)


# Testing ----
test_that("the `pca` function returns shape object", {
  expect_s3_class(pca, "pca")
  expect_named(pca, c("projection", "rotation"))
})

test_that("the `pca` function returns the correct projection element", {
  expect_s3_class(pca$projection, "tbl_df")
  expect_equal(dim(pca$projection), # + 1 for new `.id` column during merge
               c(nrow(simdata), 1 + min(n, p) + length(meta)))
  expect_true(all(meta %in% names(pca$projection)))
  expect_true(".id" %in% names(pca$projection))
  expect_equal(pca$projection$.id, rownames(simdata))
  expect_true(all(paste0("PC", 1:p) %in% names(pca$projection)))
})

test_that("the `pca` function returns the correct rotation element", {
  expect_s3_class(pca$rotation, "tbl_df")
  expect_equal(pca$rotation$Feature, feats)
  expect_equal(dim(pca$rotation), c(p, ncol(get_col_meta(simdata)) + p + 1L))
  expect_true(all(paste0("PC", 1:p) %in% names(pca$rotation)))
  tbl <- dplyr::mutate(get_col_meta(simdata), Feature = add_seq(SeqId))
  expect_equal(names(tbl),
               names(dplyr::select(pca$rotation, -starts_with("PC"))) # nolint
  )
})

test_that("the `pca` function returns the correct attributes", {
  atts <- attributes(pca)
  expect_type(atts, "list")
  expect_equal(atts$names, c("projection", "rotation"))
  expect_named(atts, c("names", "class", "sdev", "single.vals", "basis"))
  expect_type(atts$sdev, "double")
  expect_length(atts$sdev, min(n, p))
  expect_type(atts$single.vals, "double")
  expect_length(atts$single.vals, min(n, p))
  expect_true(is.matrix(atts$basis))
  expect_equal(dim(atts$basis), c(n, p))
})

test_that("the data from the `plot_scree()` call has the correct values", {
  expect_s3_class(scree, "ggplot")
  expect_s3_class(scree@data, "tbl_df")
  expect_equal(dim(scree@data), c(15L, 4L))
  expect_named(scree@data, c("Component", "value", "y", "cum_perc"))
  scree_data <- dplyr::select_if(scree@data, is.numeric) |> colSums()
  expect_equal(scree_data, c(Component = 120,
                             value     = 6.65450784823549e+06,
                             y         = 6.50392626461307e-01))
  expect_equal(scree@data$cum_perc,
               c("7%", "14%", "20%", "25%", "30%", "34%", "38%", "42%",
                 "46%", "50%", "53%", "57%", "59%", "62%", "65%"))
})

test_that("`plot.pca()` checks `dims`", {
  expect_error(plot(pca, "r", dims = c(1L, 99L)),
               "`dims` must be 2 whole number(s) from 1 to 40.", fixed = TRUE)
  expect_error(plot(pca, "r", dims = 1L), "`dims` must be 2 whole")
  p <- plot(pca, "r", dims = c(2L, 3L))
  expect_s3_class(p, "ggplot")
  expect_match(ggplot2::get_labs(p)$x, "^PC2 \\(")
  expect_match(ggplot2::get_labs(p)$y, "^PC3 \\(")
})


# Input ----
feats_df <- function() {
  # a data frame that is not a `soma_adat`: the features are passed
  df <- as.data.frame(log10_ft(simdata))
  class(df) <- "data.frame"
  df
}

test_that("`pca()` needs `features` for a data frame that is not an adat", {
  df <- feats_df()
  expect_error(pca(df), "`features` must be passed")
  res <- pca(df, features = get_analytes(simdata))
  expect_s3_class(res, "pca")
  expect_equal(res$rotation$Feature, get_analytes(simdata))
})

test_that("`pca()` checks `data`, `features`, `center` and `scale`", {
  df <- feats_df()
  ft <- get_analytes(simdata)
  expect_error(pca(as.matrix(df[, ft]), features = ft), "`data` must be a data frame.")
  expect_error(pca(df, features = c("nope", "zzz")),
               "The `features` are not in `data`: 'nope', 'zzz'", fixed = TRUE)
  expect_error(pca(df, features = c(ft[1:2], ft[1L])), "must be unique column names")
  expect_error(pca(df, features = character(0)), "must be unique column names")
  expect_error(pca(df, features = 1:3), "must be unique column names")
  expect_error(pca(df, features = ft, center = NA), "`center` must be `TRUE` or `FALSE`.",
               fixed = TRUE)
  expect_error(pca(df, features = ft, scale = "yes"), "`scale` must be `TRUE` or `FALSE`.",
               fixed = TRUE)
})

test_that("`pca()` says which `features` are not numbers, or have missing values", {
  df <- feats_df()
  ft <- get_analytes(simdata)
  df2 <- df
  df2[[ft[2L]]] <- as.character(df2[[ft[2L]]])     # was the codes of the text
  expect_error(pca(df2, features = ft), paste0("must be numeric: '", ft[2L], "'"),
               fixed = TRUE)
  df3 <- df
  df3[[ft[3L]]][5L] <- NA                          # was "infinite or missing"
  expect_error(pca(df3, features = ft),
               paste0("cannot have missing or infinite values: '", ft[3L], "'"),
               fixed = TRUE)
  df3[[ft[3L]]][5L] <- Inf
  expect_error(pca(df3, features = ft), "missing or infinite values")
  expect_error(pca(df[1L, ], features = ft), "needs at least 2 rows")
})

test_that("`pca()` of a data frame has the sample names in `.id` and the other columns", {
  df <- feats_df()
  rownames(df) <- paste0("s", seq_len(nrow(df)))
  res <- pca(df, features = get_analytes(simdata))
  expect_equal(res$projection$.id, rownames(df))
  expect_true(all(get_meta(df) %in% names(res$projection)))
})


# Scree ----
test_that("`plot_scree()` is a bar for each of the components, as a % of the variance", {
  p <- plot_scree(pca, n = 6L)
  b <- layer_data_of(p)
  expect_equal(nrow(b), 6L)
  vars <- attributes(pca)$sdev^2
  expect_equal(b$y, (vars / sum(vars) * 100)[1:6])
  expect_equal(ggplot2::get_labs(p)$y, "% Total Variance")
  expect_equal(ggplot2::get_labs(p)$x, "Cumulative Percentage (n = 6)")
  expect_s3_class(p@layers[[1L]]$geom, "GeomBar")
})

test_that("`plot_scree(type = 'lines')` has points and a line, with no warning", {
  p <- plot_scree(pca, n = 6L, type = "lines")
  geoms <- vapply(p@layers, function(.l) class(.l$geom)[1L], "")
  expect_equal(unname(geoms), c("GeomPoint", "GeomLine"))
  # `size` of a line was deprecated for `linewidth`
  expect_no_warning(ggplot2::ggplot_build(p))
  expect_equal(plot_scree(pca, type = "l")@layers |> length(), 2L)    # matched
})

test_that("`plot_scree()` checks `n` and `x`", {
  expect_error(plot_scree(pca, n = 100L),
               "`n` must be 1 whole number(s) from 1 to 40.", fixed = TRUE)
  expect_error(plot_scree(pca, n = 0L), "from 1 to 40")
  expect_error(plot_scree(pca, n = 1:2), "`n` must be 1 whole")
  expect_error(plot_scree(list()), "inherits(x, \"pca\")", fixed = TRUE)
  expect_equal(nrow(layer_data_of(plot_scree(pca, n = 40L))), 40L)  # was an error
})

test_that("`pca()` of a tibble or a grouped data frame is that of the data frame", {
  df  <- feats_df()
  ft  <- get_analytes(simdata)
  ref <- pca(df, features = ft)
  tbl <- pca(tibble::as_tibble(df), features = ft)
  expect_equal(tbl$rotation, ref$rotation)
  expect_equal(tbl$projection$PC1, ref$projection$PC1)
  expect_equal(tbl$projection$.id, as.character(seq_len(nrow(df))))   # no row names
  grp <- pca(dplyr::group_by(df, gender), features = ft)
  expect_equal(grp$rotation, ref$rotation)
  expect_equal(nrow(grp$projection), nrow(df))
})

test_that("`pca()` can scale the features, and needs a center or a scale", {
  ft <- get_analytes(simdata)
  unscaled <- pca(feats_df(), features = ft)
  scaled   <- pca(feats_df(), features = ft, scale = TRUE)
  expect_false(isTRUE(all.equal(attributes(scaled)$sdev, attributes(unscaled)$sdev)))
  # scaled to unit variance: the total variance is the number of features
  expect_equal(sum(attributes(scaled)$sdev^2), length(ft))
  expect_error(pca(feats_df(), features = ft, center = FALSE),
               "At least 1 of 'center' or 'scale' must be `TRUE`", fixed = TRUE)
})
