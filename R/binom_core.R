#' Calculate Binomial Confidence Intervals and Hypothesis Tests
#'
#' Computes confidence intervals—and, where applicable, test statistics and
#' p-values—for binomial proportions using one or more standard statistical
#' methods. This is a self-contained implementation designed to avoid a direct
#' dependency on \code{binom::binom.methods}.
#'
#' @param x Numeric vector of the number of successes.
#' @param n Numeric vector of the number of trials. If \code{length(x) != length(n)},
#'   the shorter vector is recycled to match the longer one via \code{cbind()}.
#' @param conf.level Numeric value or vector specifying the confidence level(s)
#'   (default is \code{0.95}).
#' @param methods Character vector specifying which confidence interval method(s)
#'   to compute. Allowed values (partial matching supported) are \code{"exact"}
#'   (Clopper-Pearson), \code{"agresti-coull"} (or \code{"ac"}),
#'   \code{"asymptotic"} (Wald), and \code{"wilson"}. Defaults to all four.
#' @param alt_normal A character string specifying the alternative hypothesis direction.
#'   Can be "two.sided", "greater", or "less".
#' @param p0 Numeric value or vector specifying the null hypothesis proportion(s)
#'   for hypothesis testing (default is \code{0.5}).
#' @param ... Additional arguments (currently unused).
#'
#' @return A \code{data.frame} containing one row per observation per method,
#'   with an attribute \code{"conf.level"} set to the input \code{conf.level}.
#'   Columns include:
#'   \describe{
#'     \item{method}{Character; the method used (\code{"agresti-coull"},
#'       \code{"asymptotic"}, \code{"exact"}, or \code{"wilson"}).}
#'     \item{x}{Numeric; the number of successes.}
#'     \item{n}{Numeric; the number of trials.}
#'     \item{mean}{Numeric; the sample proportion (\code{x / n}).}
#'     \item{se}{Numeric; the standard error (populated only for the
#'       \code{"asymptotic"} method; \code{NA} otherwise).}
#'     \item{lower}{Numeric; the lower bound of the confidence interval.}
#'     \item{upper}{Numeric; the upper bound of the confidence interval.}
#'     \item{statistic}{Numeric; the z-test statistic under the null hypothesis
#'       (populated for \code{"asymptotic"} and \code{"wilson"}; \code{NA}
#'       otherwise).}
#'     \item{p.value}{Numeric; the p-value for testing \code{p = p0} under
#'       \code{alt_normal} (populated for \code{"asymptotic"}, \code{"wilson"},
#'       and \code{"exact"}; \code{NA} for \code{"agresti-coull"}).}
#'   }
#'
#' @details
#' Observations where \code{x > n} or \code{x < 0} are automatically dropped
#' with a warning. Unmatched values in \code{methods} trigger a warning (or an
#' error if no methods match).
#'
#' For the \code{"asymptotic"} and \code{"wilson"} methods, the test statistic
#' and p-value use the standard error under the null hypothesis,
#' \eqn{\sqrt{p_0(1 - p_0) / n}}, avoiding division by zero when \code{x = 0}
#' or \code{x = n}.
#'
#' @examples
#' # Calculate intervals and tests using all default methods
#' binom_core(x = 10, n = 20)
#'
#' # One-sided test against p0 = 0.3
#' binom_core(
#'   x = c(0, 5, 10),
#'   n = 10,
#'   conf.level = 0.99,
#'   methods = c("exact", "wilson"),
#'   alt_normal = "greater",
#'   p0 = 0.3
#' )
#'
#' binom_core(
#'   x = 25,
#'   n = 500,
#'   conf.level = 0.95,
#'   methods = "asymptotic",
#'   p0 = 0.04
#' )
#' 
#' @export
binom_core <- function(x, n,
                       conf.level = 0.95,
                       methods = c("exact", "ac", "asymptotic", "wilson"),
                       alt_normal = c("two.sided", "greater", "less"),
                       p0 = 0.5,
                       ...) {
  
  alt_normal <- match.arg(alt_normal)
  
  # Define allowed methods locally to avoid dependency on binom::binom.methods
  binom_methods <- c("agresti-coull", "ac", "asymptotic", "exact", "wilson")
  
  if (length(x) != length(n)) {
    m <- cbind(x = x, n = n)
    x <- m[, "x"]
    n <- m[, "n"]
  }
  
  method <- pmatch(methods, binom_methods)
  if (all(is.na(method))) {
    methods_str <- paste(paste("\"", methods, "\"", sep = ""), collapse = ", ")
    stop("method(s) ", methods_str, "\" not matched")
  }
  if (any(is.na(method))) {
    warning("method(s) ", methods[is.na(method)], " not matched")
    method <- method[!is.na(method)]
  }
  method <- binom_methods[method]
  
  out <- x > n | x < 0
  if (any(out)) {
    warning("observations with more successes than trials detected and removed")
    x <- x[!out]
    n <- n[!out]
  }
  
  xn <- data.frame(x = x, n = n)
  all.methods <- any(method == "all")
  p <- x / n
  p0 <- rep(p0, length.out = length(p))
  alpha <- 1 - conf.level
  alpha <- rep(alpha, length = length(p))
  
  # Use full alpha in one tail for one-sided CIs, half in each tail for two-sided
  alpha_ci <- if (alt_normal == "two.sided") 0.5 * alpha else alpha
  z <- qnorm(1 - alpha_ci)
  z2 <- z * z
  
  # Helper to set the unbounded side of a one-sided binomial CI
  apply_alt_bounds <- function(lcl, ucl) {
    if (alt_normal == "greater") {
      ucl <- rep(1, length(ucl))
    } else if (alt_normal == "less") {
      lcl <- rep(0, length(lcl))
    }
    list(lcl = lcl, ucl = ucl)
  }
  
  # Helper for null-hypothesis z-test (used by Wilson)
  se0 <- sqrt(p0 * (1 - p0) / n)
  z_stat <- (p - p0) / se0
  z_pval <- switch(
    alt_normal,
    "two.sided" = 2 * pnorm(-abs(z_stat)),
    "greater"   = pnorm(z_stat, lower.tail = FALSE),
    "less"      = pnorm(z_stat, lower.tail = TRUE)
  )
  
  res <- NULL
  
  # 1. Agresti-Coull (ac) - CI approximation only; no canonical test statistic/p-value
  if (any(method %in% c("agresti-coull", "ac")) || all.methods) {
    .x <- x + 0.5 * z2
    .n <- n + z2
    .p <- .x / .n
    lcl <- .p - z * sqrt(.p * (1 - .p) / .n)
    ucl <- .p + z * sqrt(.p * (1 - .p) / .n)
    b <- apply_alt_bounds(lcl, ucl)
    res.ac <- data.frame(
      method = rep("agresti-coull", NROW(x)),
      xn, mean = p, se = NA, lower = b$lcl, upper = b$ucl,
      statistic = NA_real_, p.value = NA_real_
    )
    res <- res.ac
  }
  
  # 2. Asymptotic (Wald)
  if (any(method == "asymptotic") || all.methods) {
    se <- sqrt(p * (1 - p) / n)
    lcl <- p - z * se
    ucl <- p + z * se
    b <- apply_alt_bounds(lcl, ucl)
    wald_z <- (p - p0) / se
    wald_pval <- switch(
      alt_normal,
      "two.sided" = 2 * pnorm(-abs(wald_z)),
      "greater"   = pnorm(wald_z, lower.tail = FALSE),
      "less"      = pnorm(wald_z, lower.tail = TRUE)
    )
    res.asymp <- data.frame(
      method = rep("asymptotic", NROW(x)),
      xn, mean = p, se = se, lower = b$lcl, upper = b$ucl,
      statistic = wald_z, p.value = wald_pval
    )
    res <- if (is.null(res)) res.asymp else rbind(res, res.asymp)
  }
  
  # 3. Exact (Clopper-Pearson) - exact p-value via binom.test(); no z/t statistic
  if (any(method == "exact") || all.methods) {
    x1 <- x == 0
    x2 <- x == n
    lb <- ub <- x
    lb[x1] <- 1
    ub[x2] <- n[x2] - 1
    lcl <- 1 - qbeta(1 - alpha_ci, n + 1 - x, lb)
    ucl <- 1 - qbeta(alpha_ci, n - ub, x + 1)
    if (any(x1)) lcl[x1] <- rep(0, sum(x1))
    if (any(x2)) ucl[x2] <- rep(1, sum(x2))
    b <- apply_alt_bounds(lcl, ucl)
    exact_pval <- mapply(
      function(xi, ni, p0i) binom.test(xi, ni, p = p0i, alternative = alt_normal)$p.value,
      x, n, p0
    )
    res.exact <- data.frame(
      method = rep("exact", NROW(x)),
      xn, mean = p, se = NA, lower = b$lcl, upper = b$ucl,
      statistic = NA_real_, p.value = exact_pval
    )
    res <- if (is.null(res)) res.exact else rbind(res, res.exact)
  }
  
  # 4. Wilson Score
  if (any(method == "wilson") || all.methods) {
    p1 <- p + 0.5 * z2 / n
    p2 <- z * sqrt((p * (1 - p) + 0.25 * z2 / n) / n)
    p3 <- 1 + z2 / n
    lcl <- (p1 - p2) / p3
    ucl <- (p1 + p2) / p3
    b <- apply_alt_bounds(lcl, ucl)
    res.wilson <- data.frame(
      method = rep("wilson", NROW(x)),
      xn, mean = p, se = NA, lower = b$lcl, upper = b$ucl,
      statistic = z_stat, p.value = z_pval
    )
    res <- if (is.null(res)) res.wilson else rbind(res, res.wilson)
  }
  
  attr(res, "conf.level") <- conf.level
  row.names(res) <- seq(nrow(res))
  res
}


