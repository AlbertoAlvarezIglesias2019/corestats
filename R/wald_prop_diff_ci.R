#' @title Wald Confidence Interval for the Difference Between Two Proportions
#' @description Computes the unpooled Wald confidence interval (two-sided or
#'   one-sided) for the difference between two independent population proportions
#'   (\eqn{p_1 - p_2}), constrained to the theoretical bounds \eqn{[-1, 1]}, along
#'   with the unpooled Wald \eqn{z}-statistic tested against a specified null
#'   hypothesis difference.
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
#'   (\eqn{p_1 - p_2 = \delta_0}) between \code{-1} and \code{1} inclusive.
#'   Defaults to \code{0}.
#'
#' @return A one-row \code{data.frame} (with row name \code{"p1 - p2"}) containing
#'   the following columns:
#'   \itemize{
#'     \item \code{Estimate}: Observed difference in sample proportions (\eqn{\hat{p}_1 - \hat{p}_2}).
#'     \item \code{SE}: Unpooled standard error of the difference.
#'     \item \code{Lower_CI}: Lower bound of the confidence interval (clamped at \code{-1}).
#'     \item \code{Upper_CI}: Upper bound of the confidence interval (clamped at \code{1}).
#'     \item \code{Conf_Level}: The specified confidence level.
#'     \item \code{Alternative}: The alternative hypothesis direction used.
#'     \item \code{Null_Value}: The specified null hypothesis difference (\code{nh_normal}).
#'     \item \code{Z_Statistic}: The Wald \eqn{z}-statistic \eqn{(\hat{p}_1 - \hat{p}_2 - \delta_0) / SE}.
#'   }
#'
#' @details The standard error is calculated using unpooled sample variances:
#'   \deqn{SE = \sqrt{\frac{\hat{p}_1(1 - \hat{p}_1)}{n_1} + \frac{\hat{p}_2(1 - \hat{p}_2)}{n_2}}}
#'   For \code{alternative = "two.sided"}, the interval is
#'   \eqn{(\hat{p}_1 - \hat{p}_2) \pm z_{1 - \alpha/2} \cdot SE}.
#'   For \code{alternative = "greater"}, the one-sided lower confidence bound is
#'   \eqn{(\hat{p}_1 - \hat{p}_2) - z_{1 - \alpha} \cdot SE} with \code{Upper_CI = 1}.
#'   For \code{alternative = "less"}, the one-sided upper confidence bound is
#'   \eqn{(\hat{p}_1 - \hat{p}_2) + z_{1 - \alpha} \cdot SE} with \code{Lower_CI = -1}.
#'
#' @seealso \code{\link[stats]{prop.test}}, \code{\link[stats]{qnorm}}
#'
#' @importFrom stats qnorm
#'
#' @examples
#' # Example 1: Two-sided 95% Wald confidence interval
#' wald_prop_diff_ci(x1 = 45, n1 = 100, x2 = 30, n2 = 100)
#'
#' # Example 2: One-sided 90% lower confidence bound with non-zero null difference
#' wald_prop_diff_ci(
#'   x1 = 45, n1 = 100,
#'   x2 = 30, n2 = 100,
#'   conf.level = 0.90,
#'   alternative = "greater",
#'   nh_normal = 0.05
#' )
#'
#' @export
wald_prop_diff_ci <- function(x1, n1, x2, n2, conf.level = 0.95,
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
  if (nh_normal < -1 || nh_normal > 1) {
    stop("nh_normal must be between -1 and 1.", call. = FALSE)
  }
  
  # 2. Core Point Estimate and Unpooled Standard Error
  p1_hat <- x1 / n1
  p2_hat <- x2 / n2
  diff_prop <- p1_hat - p2_hat
  se <- sqrt((p1_hat * (1 - p1_hat) / n1) + (p2_hat * (1 - p2_hat) / n2))
  
  # 3. Critical Z-value, Margin of Error, and Clamped Confidence Bounds
  alpha <- 1 - conf.level
  prob <- if (alternative == "two.sided") 1 - alpha / 2 else 1 - alpha
  me <- stats::qnorm(prob) * se
  
  bounds <- switch(
    alternative,
    "two.sided" = c(diff_prop - me, diff_prop + me),
    "greater"   = c(diff_prop - me, 1),
    "less"      = c(-1, diff_prop + me)
  )
  
  # 4. Wald Z-statistic against null hypothesis value (nh_normal)
  z_stat <- if (se > 0) (diff_prop - nh_normal) / se else 0
  
  # 5. Return Formatted Data Frame
  data.frame(
    Estimate    = diff_prop,
    SE          = se,
    Lower_CI    = max(-1, bounds[1L]),
    Upper_CI    = min(1, bounds[2L]),
    Conf_Level  = conf.level,
    Alternative = alternative,
    Null_Value  = nh_normal,
    Z_Statistic = z_stat,
    row.names   = "p1 - p2",
    stringsAsFactors = FALSE
  )
}