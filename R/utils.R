
get_seq  <- function(x) sub("\\.", "-", sub("^seq\\.", "", x))
add_seq <- getFromNamespace("add_seq", "helpr")
get_analytes <- getFromNamespace("get_analytes", "helpr")
get_meta <- getFromNamespace("get_meta", "helpr")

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

# calculate AUC
# specifically (only!) for binary 2 class problems
auc <- function(truth, probs) {
  truth <- as.factor(truth)
  levs  <- levels(truth)
  tab   <- table(truth)
  stopifnot(length(tab) == 2L)  # binary only
  idx <- lapply(as.factor(levs), function(.x) which(truth == .x))
  auc <- 0.5
  c1 <- 1L
  c2 <- 2L
  n1 <- as.numeric(tab[levs[c1]])
  n2 <- as.numeric(tab[levs[c2]])
  if ( n1 > 0 && n2 > 0 ) {
    r <- rank(c(probs[idx[[c1]]], probs[idx[[c2]]]))
    auc <- (sum(r[1:n1]) - n1 * (n1 + 1) / 2) / (n1 * n2)
  }
  as.numeric(max(auc, 1 - auc))
}

# `dims`: the whole numbers (`n` of them, or any if `n` is `NULL`) of the
#   components that are in the plot or the table, from 1 to `max`. Otherwise
#   the error is "subscript out of bounds", or an object `PC99` that is not found
check_dims <- function(dims, max, n = 2L, arg = "dims") {
  ok <- is.numeric(dims) && length(dims) >= 1L && !anyNA(dims) &&
    all(dims == round(dims)) && all(dims >= 1L) && all(dims <= max) &&
    ( is.null(n) || length(dims) == n )
  if ( !ok ) {
    stop("`", arg, "` must be ", ifelse(is.null(n), "whole numbers",
                                         paste(n, "whole number(s)")),
         " from 1 to ", max, ".", call. = FALSE)
  }
  invisible(dims)
}

# The `features` of the data to decompose: columns of the data that are numbers
#   with no missing values. The rest was "undefined columns selected", "infinite
#   or missing values in 'x'", or silently the codes of the levels of a factor
check_features <- function(data, features) {
  if ( !is.character(features) || length(features) == 0L || anyNA(features) ||
       anyDuplicated(features) > 0L ) {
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
  bad <- vapply(data[features], function(.x) any(!is.finite(.x)), NA)
  if ( any(bad) ) {
    stop("The `features` cannot have missing or infinite values: ",
         value(features[bad]), call. = FALSE)
  }
  if ( nrow(data) < 2L ) {
    stop("`data` needs at least 2 rows (samples).", call. = FALSE)
  }
  invisible(features)
}
