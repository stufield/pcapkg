
# Setup ----
sim_pca <- center_scale(log10_ft(simdata), center = TRUE, scale = FALSE) |>
  feature_matrix() |>
  prcomp2()
feats <- rownames(sim_pca$rotation)
n_feat <- length(feats)

# the geoms of the layers of a plot
geoms <- function(p) unname(vapply(p@layers, function(.l) class(.l$geom)[1L], ""))

# Testing ----
test_that("`plot_rotation()` plots the features in the first 2 dimensions", {
  p <- plot_rotation(sim_pca, auto_ident = FALSE)
  b <- layer_data_of(p)
  expect_equal(nrow(b), n_feat)
  expect_equal(b$x, unname(sim_pca$rotation[, 1L]))
  expect_equal(b$y, unname(sim_pca$rotation[, 2L]))
  expect_equal(unique(b$shape), 19)
  expect_equal(unique(b$size), 2.5)
  expect_false("GeomText" %in% geoms(p))
})

test_that("`plot_rotation()` labels the top 10 features of each dimension", {
  p <- plot_rotation(sim_pca)
  expect_true("GeomText" %in% geoms(p))
  txt <- layer_data_of(p, which(geoms(p) == "GeomText"))
  # 5 of each end of each of the 2 dimensions: 20 at most, less the shared
  ord1 <- feats[order(sim_pca$rotation[, 1L])]
  ord2 <- feats[order(sim_pca$rotation[, 2L])]
  top <- union(c(head(ord1, 5L), tail(ord1, 5L)), c(head(ord2, 5L), tail(ord2, 5L)))
  expect_equal(nrow(txt), length(top))
  expect_setequal(txt$label, gsub("^seq\\.", "", top))   # the `seq.` is removed
  expect_lte(length(top), 20L)
  expect_equal(unique(txt$size), 3)                      # `lab_cex`
  expect_equal(unique(layer_data_of(plot_rotation(sim_pca, lab_cex = 5),
                                    which(geoms(p) == "GeomText"))$size), 5)
})

test_that("`plot_rotation()` marks the features of `set1` to `set5`", {
  s <- feats[c(1L, 3L, 5L, 7L, 9L)]
  p <- plot_rotation(sim_pca, set1 = s[1L], set2 = s[2L], set3 = s[3L],
                     set4 = s[4L], set5 = s[5L], auto_ident = FALSE)
  b <- layer_data_of(p)
  expect_equal(nrow(b), n_feat)
  expect_equal(b$shape[match(s, feats)], c(23, 24, 22, 21, 25))
  expect_equal(b$size[match(s, feats)], rep(4, 5L))
  others <- setdiff(seq_len(n_feat), match(s, feats))
  expect_equal(unique(b$shape[others]), 19)
  expect_equal(unique(b$size[others]), 2.5)
})

test_that("`plot_rotation()` marks a feature given in another form of its id", {
  # `1000-1` for `seq.1000.1`: the plot had a point too many
  s <- c(feats[2L], sub("^seq\\.", "", feats[2L]) |> sub(pattern = "\\.", replacement = "-"))
  b <- layer_data_of(plot_rotation(sim_pca, set1 = s, auto_ident = FALSE))
  expect_equal(nrow(b), n_feat)
  expect_equal(b$shape[2L], 23)
})

test_that("`plot_rotation()` colors by `classes`, `col` and `scores`", {
  cls <- rep(c("a", "b"), length.out = n_feat)
  b <- layer_data_of(plot_rotation(sim_pca, classes = cls, auto_ident = FALSE))
  expect_length(unique(b$colour), 2L)
  b <- layer_data_of(plot_rotation(sim_pca, col = "green", auto_ident = FALSE))
  expect_equal(unique(b$colour), "green")
  b <- layer_data_of(plot_rotation(sim_pca, scores = rnorm(n_feat), auto_ident = FALSE))
  expect_gt(length(unique(b$colour)), 2L)
})

test_that("`plot_rotation()` plots the dimensions asked for, and checks them", {
  b <- layer_data_of(plot_rotation(sim_pca, dims = c(3L, 4L), auto_ident = FALSE))
  expect_equal(b$x, unname(sim_pca$rotation[, 3L]))
  expect_equal(b$y, unname(sim_pca$rotation[, 4L]))
  expect_error(plot_rotation(sim_pca, dims = c(1L, 99L)), "from 1 to 40")
  expect_error(plot_rotation(sim_pca, classes = 1:3), "The length of `classes = `")
})
