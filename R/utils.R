
# The functions of `helpr` for SomaScan ids, which `helpr` does not export (they
#   were fetched with `getFromNamespace()`: a change in `helpr` could break this
#   package at install, with no warning). They are small: `seq.1234.56` is the
#   `1234-56` of a SeqId
get_seq <- function(x) sub("\\.", "-", sub("^seq\\.", "", x))

add_seq <- function(x) {
  stopifnot(inherits(x, "character"))
  x <- vapply(strsplit(x, "_", fixed = TRUE), `[[`, i = 1L, "")
  paste0("seq.", sub("-", ".", x))
}

is_seq <- function(x) {
  grepl("[0-9]{4,5}[-.][0-9]{1,3}([._][0-9]{1,3})?$", x)
}

get_analytes <- function(x) {
  if ( inherits(x, "data.frame") ) {
    x <- names(x)
  }
  x[is_seq(x)]
}

get_meta <- function(x) {
  if ( inherits(x, "data.frame") ) {
    x <- names(x)
  }
  setdiff(x, get_analytes(x))
}

get_col_meta <- function(x) {
  attr(x, "Col.Meta") %||% tibble::tibble(feature = get_analytes(x))
}

log10_ft <- function(x) {
  cls  <- class(x)
  cols <- get_analytes(x)
  for ( i in cols ) x[[i]] <- log10(x[[i]])
  structure(x, class = cls)
}

#' @importFrom tibble tibble
#' @noRd
match_seq <- function(x, y) {
  xtbl <- tibble(x = x, seq = get_seq(x))
  ytbl <- tibble(y = as.character(y), seq = get_seq(y))  # rm class
  df <- dplyr::left_join(xtbl, ytbl, by = "seq")
  df$y[!is.na(df$y)]
}

col_palette <- list(
  purple     = "#24135F",
  lightgreen = "#00A499",
  lightgrey  = "#707372",
  magenta    = "#840B55",
  lightblue  = "#006BA6",
  yellow     = "#D69A2D",
  darkgreen  = "#007A53",
  darkblue   = "#1B365D",
  darkgrey   = "#54585A",
  blue       = "#004C97"
)

par_def <- list(mgp = c(2.00, 0.75, 0.00), mar = c(3, 4, 3, 1))

#' @importFrom grDevices topo.colors
#' @noRd
topo_colors <- function(n, alpha) {
  grDevices::topo.colors(n = n, alpha = alpha, rev = TRUE)
}

# `dims`: the whole numbers (`n` of them, or any if `n` is `NULL`) of the
#   components that are in the plot or the table, from 1 to `max`. Otherwise
#   the error is "subscript out of bounds", or an object `PC99` that is not found
check_dims <- function(dims, max, n = 2L, arg = "dims") {
  whole <- is.numeric(dims) && length(dims) > 0L && !anyNA(dims) &&
    all(dims == round(dims))
  ok <- whole && all(dims >= 1L & dims <= max) && ( is.null(n) || length(dims) == n )
  if ( !ok ) {
    what <- if ( is.null(n) ) "whole numbers" else paste(n, "whole number(s)")
    stop("`", arg, "` must be ", what, " from 1 to ", max, ".", call. = FALSE)
  }
  invisible(dims)
}

# The `features` of the data to decompose: columns of the data that are numbers
#   with no missing values. The rest was "undefined columns selected", "infinite
#   or missing values in 'x'", or silently the codes of the levels of a factor
check_features <- function(data, features) {
  bad <- !is.character(features) || length(features) == 0L || anyNA(features)
  if ( bad || anyDuplicated(features) > 0L ) {
    stop("`features` must be unique column names of `data`.", call. = FALSE)
  }
  miss <- setdiff(features, names(data))
  if ( length(miss) > 0L ) {
    stop("The `features` are not in `data`: ", value(miss), call. = FALSE)
  }
  num <- vapply(data[features], is.numeric, NA)
  if ( !all(num) ) {
    stop("The `features` must be numeric: ", value(features[!num]), call. = FALSE)
  }
  nonfinite <- vapply(data[features], function(.x) any(!is.finite(.x)), NA)
  if ( any(nonfinite) ) {
    stop("The `features` cannot have missing or infinite values: ",
         value(features[nonfinite]), call. = FALSE)
  }
  if ( nrow(data) < 2L ) {
    stop("`data` needs at least 2 rows (samples).", call. = FALSE)
  }
  invisible(features)
}

# The checks of `prcomp2()` that do not need the matrix: `data.matrix()` turns
#   text or a factor into numbers (the codes), so the columns of a data frame
#   are checked before; and `tol`
check_prcomp_input <- function(x, tol) {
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
  bad_tol <- !is.null(tol) &&
    !( is.numeric(tol) && length(tol) == 1L && !is.na(tol) && tol >= 0 )
  if ( bad_tol ) {
    stop("`tol` must be `NULL` or a single number >= 0.", call. = FALSE)
  }
  invisible(x)
}
