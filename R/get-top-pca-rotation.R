#' Get Top Features by PCA Dimension
#'
#' Interrogates the rotation in each dimension defined by `dims`
#'   and orders the features by the value of the principal
#'   components in that dimension. Each dimension is
#'   represented by a column of the resulting data frame.
#'
#' @param x A `pca` class object.
#' @param dims `integer(n)`. Vector of which dimensions to interrogate.
#' @param n `integer(1)`. The limit on how many features
#'   to report (i.e. the rows of the resulting data frame).
#'
#' @return A data frame of the top features ordered by the principal
#'   components given in the selected dimension.
#'
#' @author Stu Field, Michael R. Mehan
#'
#' @examples
#' pca <- pca(pcapkg:::log10_ft(simdata))
#' get_top_pca_rotation(pca, n = 10L)
#' @importFrom tibble as_tibble
#' @importFrom stats setNames
#' @export
get_top_pca_rotation <- function(x, dims = 1:5L, n = 30L) {
  stopifnot(inherits(x, "pca"))
  check_dims(dims, length(attributes(x)$sdev), n = NULL)
  dims <- paste0("PC", dims)
  # the features are in the `Feature` column: the rotation is a tibble, and
  #   its `rownames()` are the numbers of the rows
  feats <- x$rotation$Feature
  lapply(setNames(dims, dims), function(.d) {
    head(feats[order(abs(x$rotation[[.d]]), decreasing = TRUE)], n)
  }) |>
    as_tibble()
}
