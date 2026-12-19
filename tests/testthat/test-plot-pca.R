
# Setup ----
pca <- pca(log10_ft(simdata))
n_samp <- nrow(pca$projection)
n_feat <- nrow(pca$rotation)

geoms <- function(p) unname(vapply(p@layers, function(.l) class(.l$geom)[1L], ""))

# Testing ----
test_that("`plot()` of the rotation plots the features, labeled with the variance", {
  p <- plot(pca, "rotation")
  b <- layer_data_of(p)
  expect_equal(nrow(b), n_feat)
  expect_equal(b$x, pca$rotation$PC1)
  expect_equal(b$y, pca$rotation$PC2)
  vars <- prop.table(attributes(pca)$sdev^2)
  expect_equal(ggplot2::get_labs(p)$x, sprintf("PC1 (%s%%)", round(vars[1L] * 100, 2L)))
  expect_equal(ggplot2::get_labs(p)$y, sprintf("PC2 (%s%%)", round(vars[2L] * 100, 2L)))
  expect_equal(p@theme$legend.position, "none")
  expect_false("GeomText" %in% geoms(p))
})

test_that("`plot()` of the rotation identifies the top 10 features of each dimension", {
  p <- plot(pca, "r", identify = TRUE)
  expect_true("GeomText" %in% geoms(p))
  txt <- layer_data_of(p, which(geoms(p) == "GeomText"))
  rot <- pca$rotation
  top <- union(head(rot$Feature[order(abs(rot$PC1), decreasing = TRUE)], 10L),
               head(rot$Feature[order(abs(rot$PC2), decreasing = TRUE)], 10L))
  expect_equal(nrow(txt), length(top))
  expect_setequal(txt$label, top)
})

test_that("`plot()` of the projection colors by an unquoted variable", {
  p <- plot(pca, "projection", color = class_response)
  b <- layer_data_of(p)
  expect_equal(nrow(b), n_samp)
  expect_equal(b$x, pca$projection$PC1)
  expect_length(unique(b$colour), length(unique(simdata$class_response)))
  expect_equal(p@theme$legend.position, "right")
  # also for an expression, and for a column of another kind
  b2 <- layer_data_of(plot(pca, "p", color = gender))
  expect_length(unique(b2$colour), length(unique(simdata$gender)))
  b3 <- layer_data_of(plot(pca, "p", color = age > 50))
  expect_length(unique(b3$colour), 2L)
})

test_that("`plot()` of the projection takes `color` as a string, with a warning", {
  expect_warning(p <- plot(pca, "p", color = "class_response"),
                 "The `color` param should be a naked string!")
  expect_length(unique(layer_data_of(p)$colour),
                length(unique(simdata$class_response)))
})

test_that("`plot()` of the projection needs a `color`", {
  expect_error(plot(pca, "projection"),
               "The `color` param cannot be missing for projections.", fixed = TRUE)
})

test_that("`plot()` of the projection labels the points with `id.labels`", {
  p <- plot(pca, "p", color = class_response, id.labels = SampleId)
  expect_true("GeomText" %in% geoms(p))
  txt <- layer_data_of(p, which(geoms(p) == "GeomText"))
  expect_equal(nrow(txt), n_samp)
  expect_equal(txt$label, as.character(simdata$SampleId))
  p2 <- plot(pca, "p", color = class_response, identify = TRUE, id.labels = id)
  expect_true("GeomText" %in% geoms(p2))
})

test_that("`plot()` passes `...` to the points, e.g. the alpha", {
  b <- layer_data_of(plot(pca, "p", color = class_response, shape = 3))
  expect_equal(unique(b$shape), 3)
  expect_equal(unique(layer_data_of(plot(pca, "r"))$alpha), 0.6)
})

test_that("`print()` of a `pca` shows the dimensions of the rotation and projection", {
  out <- capture.output(res <- print(pca))
  expect_identical(res, pca)
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "PCA Object")
  expect_match(txt, sprintf("Rotation +%i x %i \\(PC1:PC%i\\)", n_feat,
                            ncol(pca$rotation), length(attributes(pca)$sdev)))
  expect_match(txt, sprintf("Projection +%i x %i", n_samp, ncol(pca$projection)))
  expect_match(txt, "Projection variables", fixed = TRUE)
  expect_match(txt, "'.id'", fixed = TRUE)
})

# `color` and the objects of the session ----
test_that("`plot()` colors by the column, whatever is in the session with its name", {
  # an object with the name of a column used to break the plot, or to be the color
  age <- 30
  gender <- "female"
  class_response <- rep(c("x", "y", "z"), length.out = n_samp)
  # the column `age` (some are over 50, some not), not the `30` of the session
  expect_gt(max(simdata$age), 50)
  expect_lt(min(simdata$age), 50)
  b <- layer_data_of(plot(pca, "p", color = age > 50))
  expect_length(unique(b$colour), 2L)
  b <- layer_data_of(plot(pca, "p", color = gender))
  expect_length(unique(b$colour), 2L)                  # the 2 of the column
  b <- layer_data_of(plot(pca, "p", color = class_response))
  expect_length(unique(b$colour), length(unique(simdata$class_response)))
})

test_that("`plot()` takes a variable of the session that is not a column", {
  grp <- rep(c("a", "b", "c"), length.out = n_samp)    # not a column of the data
  b <- layer_data_of(plot(pca, "p", color = grp))
  expect_length(unique(b$colour), 3L)
  expect_equal(b$colour[1L] == b$colour[4L], TRUE)     # in the order of the samples
  expect_false(b$colour[1L] == b$colour[2L])
  # a vector of the wrong length is an error
  expect_error(plot(pca, "p", color = grp[1:10]), "100")
})

test_that("`plot()` takes a variable of the session that holds a column name", {
  col <- "gender"
  expect_warning(p <- plot(pca, "p", color = col),
                 "The `color` param should be a naked string!")
  expect_length(unique(layer_data_of(p)$colour), 2L)
})

test_that("`plot()` says that a string is not a column, or an object is not found", {
  expect_error(suppressWarnings(plot(pca, "p", color = "not_a_column")),
               "The `color` param is not a column of the projection: 'not_a_column'",
               fixed = TRUE)
  expect_error(plot(pca, "p", color = no_such_object_anywhere),
               "no_such_object_anywhere")
})
