#' @title Calculate Bonferroni-Adjusted Confidence Intervals for Pairwise Proportions
#'
#' @description Performs pairwise comparisons of proportions across the levels of
#'   a grouping variable (\code{ccc}) for the first level of a response variable
#'   (\code{rrr}). Applies a Bonferroni correction to the confidence level
#'   (\eqn{\alpha = 0.05 / m}) to compute adjusted confidence intervals for the
#'   difference in proportions via \code{stats::prop.test()}.
#'
#' @param data A data frame containing the two categorical variables.
#' @param ccc A character string specifying the name of the grouping (column)
#'   categorical variable.
#' @param rrr A character string specifying the name of the response (row)
#'   categorical variable.
#'
#' @return A \code{data.frame} with one row per pairwise comparison and the
#'   following columns:
#'   \itemize{
#'     \item \code{group1}: The first group in the comparison.
#'     \item \code{group2}: The second group in the comparison.
#'     \item \code{estimate}: The difference in proportions (\code{p1 - p2}) for
#'       the first level of \code{rrr}.
#'     \item \code{conf.low}: The lower bound of the Bonferroni-adjusted confidence
#'       interval.
#'     \item \code{conf.high}: The upper bound of the Bonferroni-adjusted confidence
#'       interval.
#'   }
#'
#' @details Complete cases across \code{ccc} and \code{rrr} are extracted and
#'   tabulated into successes (the first factor level of \code{rrr}) versus total
#'   counts per group in \code{ccc}. All \eqn{m = \binom{k}{2}} unique pairs of
#'   groups are generated via \code{utils::combn()}, and \code{stats::prop.test()}
#'   is run for each pair with \code{conf.level = 1 - (0.05 / m)}.
#'
#' @seealso \code{\link[stats]{prop.test}}, \code{\link[utils]{combn}}
#'
#' @importFrom stats na.omit prop.test
#' @importFrom utils combn
#'
#' @examples
#' # Create a sample data frame
#' data_df <- data.frame(
#'   gender = factor(c(rep("Male", 30), rep("Female", 20), "Binary")),
#'   opinion = factor(c(rep("Agree", 15), rep("Disagree", 15), rep("Agree", 10), rep("Disagree", 10), "Disagree"))
#' )
#'
#' # Calculate the adjusted confidence intervals
#' intervals <- getintervals_bc(
#'   data = data_df,
#'   ccc = "gender",
#'   rrr = "opinion"
#' )
#'
#' # Print the results
#' print(intervals)
#'
#' @export

getintervals_bc <- function(data, ccc, rrr) {
  
  # 1. Extract complete cases for the two variables
  df <- stats::na.omit(data[, c(rrr, ccc), drop = FALSE])
  
  colu <- droplevels(as.factor(df[[ccc]]))
  rows <- droplevels(as.factor(df[[rrr]]))
  
  target_level <- levels(rows)[1]
  grp_levels <- levels(colu)
  
  # 2. Tabulate successes (first level of rrr) and totals per group in ccc
  is_target <- factor(rows == target_level, levels = c(TRUE, FALSE))
  xtab <- table(is_target, colu)
  
  successes <- xtab["TRUE", ]
  totals <- colSums(xtab)
  
  # 3. Generate all pairwise combinations (matches rstatix::pairwise_prop_test order)
  pairs <- utils::combn(grp_levels, 2L, simplify = FALSE)
  n_comparisons <- length(pairs)
  conf_level_adj <- 1 - (0.05 / n_comparisons)
  
  # 4. Run Bonferroni-adjusted prop.test for each pair
  res_list <- lapply(pairs, function(pair) {
    g1 <- pair[1L]
    g2 <- pair[2L]
    
    x_vec <- c(successes[[g1]], successes[[g2]])
    n_vec <- c(totals[[g1]], totals[[g2]])
    
    ptest <- suppressWarnings(
      stats::prop.test(x_vec, n_vec, conf.level = conf_level_adj)
    )
    
    data.frame(
      group1    = g1,
      group2    = g2,
      estimate  = unname(ptest$estimate[1L] - ptest$estimate[2L]),
      conf.low  = ptest$conf.int[1L],
      conf.high = ptest$conf.int[2L],
      stringsAsFactors = FALSE
    )
  })
  
  out <- do.call(rbind, res_list)
  row.names(out) <- NULL
  out
}