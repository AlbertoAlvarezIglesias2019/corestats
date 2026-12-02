#' @title Power and Sample Size Calculator for a One-Sample Proportion Test
#' @description Unified dispatcher for one-sample proportion power analysis using
#'   the unpooled normal approximation method. Automatically solves for whichever
#'   single parameter among sample size (\code{n}), alternative proportion
#'   (\code{p_alt}), or statistical power (\code{power}) is left as \code{NULL}.
#'
#' @param n Numeric value (or vector when solving for \code{power}) specifying the
#'   sample size. Leave as \code{NULL} to solve for sample size.
#' @param p_null Numeric value specifying the proportion under the null hypothesis
#'   (\eqn{p_0}), strictly between 0 and 1.
#' @param p_alt Numeric value (or vector when solving for \code{n} or \code{power})
#'   specifying the proportion under the alternative hypothesis (\eqn{p_a}).
#'   Leave as \code{NULL} to solve for the detectable alternative proportion.
#' @param power Numeric value (or vector when solving for \code{n}) specifying the
#'   target statistical power (\eqn{1 - \beta}). Leave as \code{NULL} to solve
#'   for power.
#' @param alpha Numeric value specifying the significance level (Type I error rate,
#'   \eqn{\alpha}), strictly between 0 and 1. Defaults to \code{0.05}.
#' @param alternative A character string specifying the alternative hypothesis
#'   direction. Must be one of \code{"two.sided"} (default), \code{"greater"},
#'   or \code{"less"}.
#'
#' @return A named \code{list} containing the power analysis inputs and calculated
#'   result:
#'   \itemize{
#'     \item \code{method}: Description of the statistical method used.
#'     \item \code{p_null}: Null hypothesis proportion (\eqn{p_0}).
#'     \item \code{p_alt}: Alternative hypothesis proportion(s) (\eqn{p_a}).
#'     \item \code{power}: Statistical power (\eqn{1 - \beta}).
#'     \item \code{sig.level}: Significance level (\eqn{\alpha}).
#'     \item \code{n}: Unrounded sample size (\eqn{n}).
#'     \item \code{required_n}: Integer sample size rounded up via \code{ceiling(n)}
#'       (included only when solving for \code{n}).
#'   }
#'
#' @details Exactly one of \code{n}, \code{p_alt}, or \code{power} must be
#'   \code{NULL}. Depending on which argument is \code{NULL}, this function
#'   delegates to \code{\link{calculate_n_normal_approx}},
#'   \code{\link{calculate_power_normal_approx}}, or
#'   \code{\link{calculate_p_alt_normal_approx}}.
#'
#' @seealso \code{\link{calculate_n_normal_approx}},
#'   \code{\link{calculate_power_normal_approx}},
#'   \code{\link{calculate_p_alt_normal_approx}},
#'   \code{\link{rcs_power1p_html}}
#'
#' @examples
#' # Example 1: Solve for sample size (n = NULL)
#' one_prop_power_calculator(p_null = 0.20, p_alt = 0.35, power = 0.80)
#'
#' # Example 2: Solve for statistical power (power = NULL)
#' one_prop_power_calculator(n = 100, p_null = 0.20, p_alt = 0.35)
#'
#' # Example 3: Solve for detectable alternative proportion (p_alt = NULL)
#' one_prop_power_calculator(n = 100, p_null = 0.20, power = 0.80, alternative = "greater")
#'
#' @export

one_prop_power_calculator <- function(n = NULL, p_null, p_alt = NULL, power = NULL,
                                      alpha = 0.05, alternative = c("two.sided", "greater", "less")) {
  # 1. Input Validation
  alternative <- match.arg(alternative)
  
  if (missing(p_null) || is.null(p_null)) {
    stop("The 'p_null' parameter must be provided.", call. = FALSE)
  }
  
  null_flags <- c(n = is.null(n), p_alt = is.null(p_alt), power = is.null(power))
  if (sum(null_flags) != 1L) {
    stop("Exactly one of 'n', 'p_alt', or 'power' must be NULL to solve for it.", call. = FALSE)
  }
  
  solve_target <- names(null_flags)[null_flags]
  required_n <- NULL
  
  # 2. Dispatch to the Appropriate Solver
  if (solve_target == "n") {
    n <- if (any(p_alt == p_null)) {
      ifelse(
        p_alt == p_null,
        Inf,
        calculate_n_normal_approx(
          p_null = p_null, p_alt = p_alt, power_val = power,
          alpha = alpha, alternative = alternative
        )
      )
    } else {
      calculate_n_normal_approx(
        p_null = p_null, p_alt = p_alt, power_val = power,
        alpha = alpha, alternative = alternative
      )
    }
    required_n <- ceiling(n)
    
  } else if (solve_target == "power") {
    power <- calculate_power_normal_approx(
      n = n, p_null = p_null, p_alt = p_alt,
      alpha = alpha, alternative = alternative
    )
    
  } else {
    p_alt <- calculate_p_alt_normal_approx(
      n = n, p_null = p_null, power_val = power,
      alpha = alpha, alternative = alternative
    )
  }
  
  # 3. Assemble Unified Output List
  out <- list(
    method    = "One-Sample Proportion Power Analysis (Normal Approximation)",
    p_null    = p_null,
    p_alt     = p_alt,
    power     = power,
    sig.level = alpha,
    n         = n
  )
  
  if (!is.null(required_n)) {
    out$required_n <- required_n
  }
  
  out
}