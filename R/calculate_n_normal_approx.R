#' @title Calculate Sample Size for a One-Sample Proportion Test (Normal Approximation)
#' @description Computes the unrounded sample size (\eqn{n}) required for a
#'   one-sample proportion hypothesis test using the standard normal approximation
#'   method. Supports vectorized inputs for \code{p_alt} and \code{power_val}.
#'
#' @param p_null Numeric value specifying the proportion under the null hypothesis
#'   (\eqn{p_0}), strictly between 0 and 1.
#' @param p_alt Numeric vector of proportion(s) under the alternative hypothesis
#'   (\eqn{p_a}), strictly between 0 and 1 and not equal to \code{p_null}.
#' @param power_val Numeric vector of target statistical power (\eqn{1 - \beta}),
#'   strictly between 0 and 1. Defaults to \code{0.80}.
#' @param alpha Numeric value specifying the significance level (Type I error rate,
#'   \eqn{\alpha}), strictly between 0 and 1. Defaults to \code{0.05}.
#' @param alternative A character string specifying the alternative hypothesis
#'   direction. Must be one of \code{"two.sided"} (default), \code{"greater"},
#'   or \code{"less"}.
#'
#' @return A numeric vector containing the unrounded required sample size(s)
#'   (\eqn{n}). Wrap the result in \code{ceiling()} to obtain an integer sample size.
#'
#' @details The sample size is calculated via the unpooled normal approximation formula:
#'   \deqn{n = \left( \frac{z_{1 - \alpha^*} \sqrt{p_0(1 - p_0)} + z_{1 - \beta} \sqrt{p_a(1 - p_a)}}{p_a - p_0} \right)^2}
#'   where \eqn{\alpha^* = \alpha / 2} for \code{alternative = "two.sided"} and
#'   \eqn{\alpha^* = \alpha} for one-sided alternatives (\code{"greater"} or \code{"less"}).
#'   Because the numerator is squared, the sign of \eqn{p_a - p_0} cancels out automatically,
#'   handling both \eqn{p_a > p_0} and \eqn{p_a < p_0} identically.
#'
#' @seealso \code{\link[stats]{qnorm}}, \code{\link[stats]{power.prop.test}}
#'
#' @importFrom stats qnorm
#'
#' @examples
#' # Example 1: Two-sided test for p0 = 0.20 vs pa = 0.35 at 80% power
#' n_exact <- calculate_n_normal_approx(p_null = 0.20, p_alt = 0.35)
#' ceiling(n_exact)
#'
#' # Example 2: One-sided test across multiple alternative proportions
#' calculate_n_normal_approx(
#'   p_null = 0.50,
#'   p_alt = c(0.60, 0.65, 0.70),
#'   power_val = 0.90,
#'   alpha = 0.05,
#'   alternative = "greater"
#' )
#'
#' @export

calculate_n_normal_approx <- function(p_null, p_alt, power_val = 0.80, alpha = 0.05,
                                      alternative = c("two.sided", "greater", "less")) {
  # 1. Input Validation
  alternative <- match.arg(alternative)
  
  if (any(p_null <= 0 | p_null >= 1) || any(p_alt <= 0 | p_alt >= 1)) {
    stop("p_null and p_alt must be strictly between 0 and 1.", call. = FALSE)
  }
  if (any(p_alt == p_null)) {
    stop("p_alt must not be equal to p_null.", call. = FALSE)
  }
  if (any(power_val <= 0 | power_val >= 1) || any(alpha <= 0 | alpha >= 1)) {
    stop("power_val and alpha must be strictly between 0 and 1.", call. = FALSE)
  }
  
  # 2. Critical Z-scores
  alpha_adj <- if (alternative == "two.sided") alpha / 2 else alpha
  z_alpha <- stats::qnorm(1 - alpha_adj)
  z_beta <- stats::qnorm(power_val)
  
  # 3. Normal Approximation Formula
  num <- z_alpha * sqrt(p_null * (1 - p_null)) + z_beta * sqrt(p_alt * (1 - p_alt))
  (num / (p_alt - p_null))^2
}