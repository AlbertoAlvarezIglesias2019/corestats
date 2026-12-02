#' @title Calculate Statistical Power for a One-Sample Proportion Test (Normal Approximation)
#' @description Computes the statistical power (\eqn{1 - \beta}) for a one-sample
#'   proportion hypothesis test given sample size (\eqn{n}), null proportion
#'   (\eqn{p_0}), and alternative proportion (\eqn{p_a}) using the unpooled normal
#'   approximation method. Fully vectorized over \code{n} and \code{p_alt}.
#'
#' @param n Numeric vector of sample size(s) (positive numeric).
#' @param p_null Numeric value specifying the proportion under the null hypothesis
#'   (\eqn{p_0}), strictly between 0 and 1.
#' @param p_alt Numeric vector of proportion(s) under the alternative hypothesis
#'   (\eqn{p_a}), strictly between 0 and 1. Elements equal to \code{p_null} return
#'   \code{NA_real_}.
#' @param alpha Numeric value specifying the significance level (Type I error rate,
#'   \eqn{\alpha}), strictly between 0 and 1. Defaults to \code{0.05}.
#' @param alternative A character string specifying the alternative hypothesis
#'   direction. Must be one of \code{"two.sided"} (default), \code{"greater"},
#'   or \code{"less"}.
#'
#' @return A numeric vector containing the calculated statistical power (\eqn{1 - \beta}).
#'
#' @details Let \eqn{A = \sqrt{n}(p_a - p_0)}, \eqn{B = z_{1 - \alpha^*} \sqrt{p_0(1 - p_0)}},
#'   and \eqn{D = \sqrt{p_a(1 - p_a)}}:
#'   \itemize{
#'     \item For \code{alternative = "greater"} (\eqn{\alpha^* = \alpha}):
#'       \deqn{1 - \beta = 1 - \Phi\left(\frac{B - A}{D}\right)}
#'     \item For \code{alternative = "less"} (\eqn{\alpha^* = \alpha}):
#'       \deqn{1 - \beta = \Phi\left(\frac{-B - A}{D}\right)}
#'     \item For \code{alternative = "two.sided"} (\eqn{\alpha^* = \alpha / 2}):
#'       \deqn{1 - \beta = \Phi\left(\frac{-B - A}{D}\right) + \left[1 - \Phi\left(\frac{B - A}{D}\right)\right]}
#'   }
#'
#' @seealso \code{\link{calculate_n_normal_approx}}, \code{\link[stats]{pnorm}},
#'   \code{\link[stats]{qnorm}}
#'
#' @importFrom stats pnorm qnorm
#'
#' @examples
#' # Example 1: Two-sided power for n = 100, p0 = 0.20, pa = 0.35
#' calculate_power_normal_approx(n = 100, p_null = 0.20, p_alt = 0.35)
#'
#' # Example 2: Vectorized evaluation across multiple alternative proportions
#' calculate_power_normal_approx(
#'   n = 80,
#'   p_null = 0.50,
#'   p_alt = c(0.40, 0.50, 0.65),
#'   alpha = 0.05,
#'   alternative = "two.sided"
#' )
#'
#' @export

calculate_power_normal_approx <- function(n, p_null, p_alt, alpha = 0.05,
                                          alternative = c("two.sided", "greater", "less")) {
  # 1. Input Validation
  alternative <- match.arg(alternative)
  
  if (any(n <= 0)) {
    stop("n must be strictly positive.", call. = FALSE)
  }
  if (any(p_null <= 0 | p_null >= 1) || any(p_alt <= 0 | p_alt >= 1)) {
    stop("p_null and p_alt must be strictly between 0 and 1.", call. = FALSE)
  }
  if (any(alpha <= 0 | alpha >= 1)) {
    stop("alpha must be strictly between 0 and 1.", call. = FALSE)
  }
  
  # 2. Critical Z-score and Standardized Terms
  alpha_adj <- if (alternative == "two.sided") alpha / 2 else alpha
  z_alpha <- stats::qnorm(1 - alpha_adj)
  
  term_a <- sqrt(n) * (p_alt - p_null)
  term_b <- z_alpha * sqrt(p_null * (1 - p_null))
  denom  <- sqrt(p_alt * (1 - p_alt))
  
  # 3. Compute Power via switch()
  power_value <- switch(alternative,
                        "two.sided" = stats::pnorm((-term_b - term_a) / denom) +
                          stats::pnorm((term_b - term_a) / denom, lower.tail = FALSE),
                        "greater"   = stats::pnorm((term_b - term_a) / denom, lower.tail = FALSE),
                        "less"      = stats::pnorm((-term_b - term_a) / denom)
  )
  
  # Return NA where p_alt == p_null (supports both scalar and vector p_alt)
  power_value[p_alt == p_null] <- NA_real_
  
  power_value
}