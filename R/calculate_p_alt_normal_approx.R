#' @title Calculate Detectable Alternative Proportion for a One-Sample Proportion Test
#' @description Solves for the detectable alternative proportion (\eqn{p_a}) given
#'   sample size (\eqn{n}), null proportion (\eqn{p_0}), and target power
#'   (\eqn{1 - \beta}) using the unpooled normal approximation method and numerical
#'   root-finding via \code{stats::uniroot()}.
#'
#' @param n Positive numeric value specifying the sample size (\eqn{n}).
#' @param p_null Numeric value specifying the proportion under the null hypothesis
#'   (\eqn{p_0}), strictly between 0 and 1.
#' @param power_val Numeric value specifying the target statistical power
#'   (\eqn{1 - \beta}), strictly between 0 and 1. Defaults to \code{0.80}.
#' @param alpha Numeric value specifying the significance level (Type I error rate,
#'   \eqn{\alpha}), strictly between 0 and 1. Defaults to \code{0.05}.
#' @param alternative A character string specifying the alternative hypothesis
#'   direction. Must be one of \code{"two.sided"} (default), \code{"greater"},
#'   or \code{"less"}.
#'
#' @return A numeric vector containing the detectable alternative proportion(s)
#'   \eqn{p_a}:
#'   \itemize{
#'     \item For \code{alternative = "greater"}: a single numeric value \eqn{p_a > p_0}.
#'     \item For \code{alternative = "less"}: a single numeric value \eqn{p_a < p_0}.
#'     \item For \code{alternative = "two.sided"}: a length-2 numeric vector
#'       \code{c(p_lower, p_upper)} containing both the lower (\eqn{p_a < p_0})
#'       and upper (\eqn{p_a > p_0}) detectable proportions.
#'   }
#'
#' @details Finds the root(s) \eqn{p_a \in (0, 1)} satisfying:
#'   \deqn{\frac{z_{1 - \alpha^*} \sqrt{p_0(1 - p_0)} + z_{1 - \beta} \sqrt{p_a(1 - p_a)}}{|p_a - p_0|} - \sqrt{n} = 0}
#'   where \eqn{\alpha^* = \alpha / 2} for \code{alternative = "two.sided"} and
#'   \eqn{\alpha^* = \alpha} for one-sided tests. Only the root interval(s) required
#'   by \code{alternative} are evaluated, avoiding unnecessary root-finding when
#'   \eqn{p_0} lies near 0 or 1.
#'
#' @seealso \code{\link{calculate_n_normal_approx}}, \code{\link{calculate_power_normal_approx}},
#'   \code{\link[stats]{uniroot}}, \code{\link[stats]{qnorm}}
#'
#' @importFrom stats qnorm uniroot
#'
#' @examples
#' # Example 1: Two-sided detectable proportions for n = 100, p0 = 0.20, power = 0.80
#' calculate_p_alt_normal_approx(n = 100, p_null = 0.20)
#'
#' # Example 2: One-sided upper detectable proportion (pa > p0)
#' calculate_p_alt_normal_approx(
#'   n = 100,
#'   p_null = 0.20,
#'   power_val = 0.80,
#'   alpha = 0.05,
#'   alternative = "greater"
#' )
#'
#' @export

calculate_p_alt_normal_approx <- function(n, p_null, power_val = 0.80, alpha = 0.05,
                                          alternative = c("two.sided", "greater", "less")) {
  # 1. Input Validation
  alternative <- match.arg(alternative)
  
  if (n <= 0) {
    stop("n must be strictly positive.", call. = FALSE)
  }
  if (p_null <= 0 || p_null >= 1) {
    stop("p_null must be strictly between 0 and 1.", call. = FALSE)
  }
  if (power_val <= 0 || power_val >= 1 || alpha <= 0 || alpha >= 1) {
    stop("power_val and alpha must be strictly between 0 and 1.", call. = FALSE)
  }
  
  # 2. Precompute Constant Terms Outside uniroot()
  alpha_adj <- if (alternative == "two.sided") alpha / 2 else alpha
  z_alpha <- stats::qnorm(1 - alpha_adj)
  z_beta <- stats::qnorm(power_val)
  
  null_term <- z_alpha * sqrt(p_null * (1 - p_null))
  sqrt_n <- sqrt(n)
  eps <- 1e-6
  
  # 3. Solve Only the Required Root Branch(es)
  solve_upper <- function() {
    stats::uniroot(
      f = function(p_alt) {
        (null_term + z_beta * sqrt(p_alt * (1 - p_alt))) / (p_alt - p_null) - sqrt_n
      },
      interval = c(p_null + eps, 1 - eps),
      tol = .Machine$double.eps^0.5
    )$root
  }
  
  solve_lower <- function() {
    stats::uniroot(
      f = function(p_alt) {
        (null_term + z_beta * sqrt(p_alt * (1 - p_alt))) / (p_null - p_alt) - sqrt_n
      },
      interval = c(eps, p_null - eps),
      tol = .Machine$double.eps^0.5
    )$root
  }
  
  switch(alternative,
         "greater"   = solve_upper(),
         "less"      = solve_lower(),
         "two.sided" = c(solve_lower(), solve_upper())
  )
}