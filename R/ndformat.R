#' @title Format Numeric Values to a Fixed Number of Decimal Places
#' @description Formats a numeric vector to a specified number of decimal places
#'   as character strings with trailing zeros preserved, converting \code{NA}
#'   entries to a single space string (\code{" "}).
#'
#' @param x A numeric vector of values to format.
#' @param nd An integer specifying the number of decimal places to round and
#'   format to.
#'
#' @return A character vector of the same length as \code{x} containing the
#'   formatted numbers, or \code{" "} for \code{NA} values.
#'
#' @details Each non-missing element is rounded using \code{round(x, nd)} and
#'   formatted with fixed decimal places via \code{sprintf("\%.<nd>f", ...)}.
#'   Missing values (\code{NA}) are returned as \code{" "} (a single space) so
#'   empty cells maintain height and alignment in HTML tables.
#'
#' @examples
#' ndformat(c(3.14159, 2, 0.004, NA), nd = 2)
#' # Returns: c("3.14", "2.00", "0.00", " ")
#'
#' @export

ndformat <- function(x, nd) {
  out <- rep(" ", length(x))
  valid <- !is.na(x)
  
  if (any(valid)) {
    fmt <- paste0("%.", nd, "f")
    out[valid] <- sprintf(fmt, round(x[valid], nd))
  }
  
  out
}