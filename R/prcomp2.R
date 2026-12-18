#' Principal Component Analysis
#'
#' Performs a principal components analysis on the given data matrix
#'   and returns the results as a `prcomp` class object. This
#'   function is "borrowed" from [stats::prcomp()], except
#'   with some extra returned components of the `SVD` that are not
#'   returned by the standard function as well as hard coding
#'   the projection to be returned and some simple data checks.
#'
#' @inheritParams stats::prcomp
#'
#' @return A `prcomp` class object.
#'
#' @note We've simply hijacked [prcomp()] and added elements to the return value.
#' @author Stu Field, Mike R. Mehan
#'
#' @seealso [prcomp()], [svd()]
#' @export
prcomp2 <- function(x, tol = NULL) {

  # `data.matrix()` turns text or a factor into numbers (the codes): check
  #   the columns of a data frame before
  numeric_cols <- if ( is.data.frame(x) ) {
    vapply(x, is.numeric, NA)
  } else {
    is.numeric(x)
  }
  if ( !all(numeric_cols) ) {
    stop(
      "Non-numerics detected in data matrix! Please run `feature_matrix(x)` upstream.",
      call. = FALSE
    )
  }

  if ( !inherits(x, "matrix") ) {
    x  <- data.matrix(x)
  }

  if ( nrow(x) < 2L ) {
    stop("The data matrix needs at least 2 rows (samples).", call. = FALSE)
  }
  if ( !is.null(tol) && !( is.numeric(tol) && length(tol) == 1L && !is.na(tol) &&
                           tol >= 0 ) ) {
    stop("`tol` must be `NULL` or a single number >= 0.", call. = FALSE)
  }

  sc <- attr(x, "scaled:scale")

  if ( any( sc == 0 ) ) {
    stop("Cannot rescale a constant/zero column to unit variance.", call. = FALSE)
  }

  # a column scaled while it was constant is all `NaN`: that is said above
  if ( anyNA(x) || any(!is.finite(x)) ) {
    stop("The data matrix cannot have missing or infinite values.", call. = FALSE)
  }

  s   <- base::svd(x)
  D   <- s$d
  s$d <- s$d / sqrt(max(1, nrow(x) - 1))

  if ( !is.null(tol) ) {
    # we get rank at least one even for a 0 matrix.
    signal_done("thresholding to `tol`:", value(tol))
    rank <- sum(s$d > (s$d[1L] * tol))
    if ( rank < ncol(x) ) {
      s$v <- s$v[, 1L:rank, drop = FALSE]
      s$u <- s$u[, 1L:rank, drop = FALSE]    # the `basis`, `sdev` and the
      s$d <- s$d[1L:rank]                    #   `single.vals` have 1 for each
      D   <- D[1L:rank]                      #   component, as the rotation
    }
  }

  dimnames(s$v) <- list(colnames(x), paste0("PC", seq_len(ncol(s$v))))

  list(
    sdev        = s$d,            # variance
    rotation    = s$v,            # rotation-loadings
    x           = (x %*% s$v),    # projection-sample space
    basis       = s$u,            # basis
    single.vals = D               # eigen vectors
  ) |>
    structure(class = "prcomp")
}
