#' Parse takes a vector of n lines and returns m expressions.
#' See https://github.com/tidyverse/ggplot2/issues/2864 for discussion.
#'
#' @noRd
parse_safe <- function(text) {
  stopifnot(is.character(text))
  out <- vector("expression", length(text))
  for (i in seq_along(text)) {
    expr <- parse(text = text[[i]])
    out[[i]] <- if (length(expr) == 0) NA else expr[[1]]
  }
  out
}

#' Transform y_position values into the scale's transformed coordinate space
#'
#' @noRd
transform_y_position <- function(y_position, y_scale) {
  if (is.null(y_position) || is.null(y_scale)) {
    return(y_position)
  }
  y_scale$transform(y_position)
}
