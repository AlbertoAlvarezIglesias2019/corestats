#' @title Format P-Values for Display
#' @description Formats a numeric vector of p-values to three decimal places as
#'   character strings, applying standard threshold labels (\code{"<0.001"} and
#'   \code{">0.999"}) at extreme values and converting \code{NA} entries to empty
#'   strings.
#'
#' @param pv A numeric vector of p-values (typically between 0 and 1).
#'
#' @return A character vector of the same length as \code{pv} containing the
#'   formatted p-values (\code{"<0.001"}, \code{">0.999"}, \code{"0.xxx"}, or
#'   \code{""} for \code{NA} values).
#'
#' @details Values strictly less than \code{0.001} are formatted as
#'   \code{"<0.001"}, and values strictly greater than \code{0.999} are formatted
#'   as \code{">0.999"}. All other non-missing values are rounded to three decimal
#'   places and formatted with trailing zeros using \code{sprintf("\%.3f", ...)}.
#'   Missing values (\code{NA}) return \code{""} so they render cleanly in HTML
#'   tables.
#'
#' @examples
#' pvformat(c(0.0001, 0.0456, 0.5, 0.9995, NA))
#' # Returns: c("<0.001", "0.046", "0.500", ">0.999", "")
#'
#' @export

pvformat <- function(pv) {
  out <- character(length(pv))
  valid <- !is.na(pv)
  
  if (any(valid)) {
    v <- pv[valid]
    formatted <- sprintf("%.3f", round(v, 3))
    formatted[v < 0.001] <- "<0.001"
    formatted[v > 0.999] <- ">0.999"
    out[valid] <- formatted
  }
  
  out
}