#' @title Farrington–Manning Score Test and CI for Two Proportions
#' @description Computes the Farrington–Manning (1990) score test statistic,
#'   p-value, restricted MLEs, and inverted score confidence interval for the
#'   difference between two independent population proportions
#'   (\eqn{p_1 - p_2 = \delta_0}).
#'
#' @param x1 Number of successes in the first sample (non-negative numeric).
#' @param n1 Total number of trials in the first sample (positive numeric, \code{n1 >= x1}).
#' @param x2 Number of successes in the second sample (non-negative numeric).
#' @param n2 Total number of trials in the second sample (positive numeric, \code{n2 >= x2}).
#' @param conf.level Numeric confidence level strictly between 0 and 1.
#'   Defaults to \code{0.95}.
#' @param alternative A character string specifying the alternative hypothesis
#'   direction. Must be one of \code{"two.sided"} (default), \code{"less"},
#'   or \code{"greater"}.
#' @param nh_normal Numeric null hypothesis value for the difference in proportions
#'   (\eqn{p_1 - p_2 = \delta_0}) strictly between \code{-1} and \code{1}.
#'   Defaults to \code{0}.
#'
#' @return A one-row \code{data.frame} (with row name \code{"p1 - p2"}) containing:
#'   \itemize{
#'     \item \code{Estimate}: Observed difference (\eqn{\hat{p}_1 - \hat{p}_2}).
#'     \item \code{SE_Null}: Null-restricted standard error at \code{nh_normal}.
#'     \item \code{Lower_CI}: Lower bound of the score confidence interval.
#'     \item \code{Upper_CI}: Upper bound of the score confidence interval.
#'     \item \code{Conf_Level}: The specified confidence level.
#'     \item \code{Alternative}: The alternative hypothesis direction used.
#'     \item \code{Null_Value}: The specified null hypothesis difference (\code{nh_normal}).
#'     \item \code{Z_Statistic}: Signed score \eqn{z}-statistic.
#'     \item \code{ChiSq}: Score chi-squared statistic (\eqn{z^2}).
#'     \item \code{df}: Degrees of freedom (\code{1}).
#'     \item \code{p.value}: Corresponding p-value.
#'   }
#'
#' @importFrom stats pnorm qnorm uniroot
#'
#' @examples
#' # Example 1: Two-sided test against H0: p1 - p2 = 0
#' fm_score_prop_diff(x1 = 45, n1 = 100, x2 = 30, n2 = 100)
#'
#' # Example 2: One-sided test against non-zero null difference (p1 - p2 = 0.05)
#' fm_score_prop_diff(
#'   x1 = 45, n1 = 100,
#'   x2 = 30, n2 = 100,
#'   conf.level = 0.90,
#'   alternative = "greater",
#'   nh_normal = 0.05
#' )
#'
#' @export
fm_score_prop_diff <- function(x1, n1, x2, n2, conf.level = 0.95,
                               alternative = c("two.sided", "less", "greater"),
                               nh_normal = 0) {
  # 1. Input Validation
  alternative <- match.arg(alternative)
  
  if (conf.level <= 0 || conf.level >= 1) {
    stop("conf.level must be strictly between 0 and 1.", call. = FALSE)
  }
  if (x1 < 0 || x2 < 0 || n1 <= 0 || n2 <= 0 || x1 > n1 || x2 > n2) {
    stop("Invalid values for successes (x) or trials (n).", call. = FALSE)
  }
  if (nh_normal <= -1 || nh_normal >= 1) {
    stop("nh_normal must be strictly between -1 and 1.", call. = FALSE)
  }
  
  p1_hat <- x1 / n1
  p2_hat <- x2 / n2
  diff_prop <- p1_hat - p2_hat
  theta <- n2 / n1
  
  # 2. Internal helper: restricted MLEs and score z-statistic for a given delta
  fm_eval <- function(delta) {
    if (delta == 0) {
      p_pool <- (x1 + x2) / (n1 + n2)
      p1_tilde <- p_pool
      p2_tilde <- p_pool
    } else {
      a <- 1 + theta
      b <- -(1 + theta + p1_hat + theta * p2_hat - delta * (theta + 2))
      c_coef <- delta^2 - delta * (2 * p1_hat + theta + 1) + p1_hat + theta * p2_hat
      d <- p1_hat * delta * (1 - delta)
      
      v <- (b^3) / (3 * a)^3 - (b * c_coef) / (6 * a^2) + d / (2 * a)
      u_sq <- max(0, (b^2) / (3 * a)^2 - c_coef / (3 * a))
      u <- (if (v >= 0) 1 else -1) * sqrt(u_sq)
      
      if (u == 0) {
        p2_tilde <- -b / (3 * a)
      } else {
        ratio <- max(-1, min(1, v / (u^3)))
        w <- (pi + acos(ratio)) / 3
        p2_tilde <- 2 * u * cos(w) - b / (3 * a)
      }
      
      # Guard against tiny floating-point overshoot outside [0, 1]
      p2_tilde <- max(0, min(1, p2_tilde))
      p1_tilde <- max(0, min(1, p2_tilde + delta))
    }
    
    var_null <- (p1_tilde * (1 - p1_tilde) / n1) + (p2_tilde * (1 - p2_tilde) / n2)
    se_null <- sqrt(max(0, var_null))
    z_val <- if (se_null > 0) (diff_prop - delta) / se_null else 0
    
    list(z = z_val, se = se_null, p1_tilde = p1_tilde, p2_tilde = p2_tilde)
  }
  
  # 3. Hypothesis test at nh_normal
  res_null <- fm_eval(nh_normal)
  z_stat <- res_null$z
  se_null <- res_null$se
  chisq_val <- z_stat^2
  
  p_val <- switch(
    alternative,
    "greater"   = stats::pnorm(z_stat, lower.tail = FALSE),
    "less"      = stats::pnorm(z_stat, lower.tail = TRUE),
    "two.sided" = 2 * stats::pnorm(-abs(z_stat))
  )
  
  # 4. Inverted score confidence interval
  alpha <- 1 - conf.level
  z_crit <- stats::qnorm(if (alternative == "two.sided") 1 - alpha / 2 else 1 - alpha)
  eps <- 1e-7
  
  solve_bound <- function(target_z, lower, upper) {
    f <- function(d) fm_eval(d)$z - target_z
    f_low <- f(lower)
    f_high <- f(upper)
    if (sign(f_low) == sign(f_high)) {
      return(if (target_z > 0) -1 else 1)
    }
    stats::uniroot(f, interval = c(lower, upper), tol = 1e-8)$root
  }
  
  if (alternative == "two.sided") {
    lower_ci <- solve_bound(z_crit, -1 + eps, 1 - eps)
    upper_ci <- solve_bound(-z_crit, -1 + eps, 1 - eps)
  } else if (alternative == "greater") {
    lower_ci <- solve_bound(z_crit, -1 + eps, 1 - eps)
    upper_ci <- 1
  } else {
    lower_ci <- -1
    upper_ci <- solve_bound(-z_crit, -1 + eps, 1 - eps)
  }
  
  # 5. Return formatted data frame
  data.frame(
    Estimate    = diff_prop,
    SE_Null     = se_null,
    Lower_CI    = lower_ci,
    Upper_CI    = upper_ci,
    Conf_Level  = conf.level,
    Alternative = alternative,
    Null_Value  = nh_normal,
    Z_Statistic = z_stat,
    ChiSq       = chisq_val,
    df          = 1,
    p.value     = p_val,
    row.names   = "p1 - p2",
    stringsAsFactors = FALSE
  )
}