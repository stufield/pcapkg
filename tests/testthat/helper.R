
# the data of the 1st layer of a built plot (the picture is not a snapshot)
layer_data_of <- function(p, i = 1L) {
  suppressWarnings(ggplot2::ggplot_build(p))$data[[i]]
}
