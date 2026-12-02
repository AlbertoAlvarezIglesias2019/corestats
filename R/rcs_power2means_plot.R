#' @title Plot Power Curves for Two-Sample t-Test
#'
#' @description
#' Generates an informative power curve plot for a two-sample t-test using data derived
#' from a set of power calculations (such as the output of \code{rcs_power2means_html}).
#' The plot visualizes statistical power (Y) across a range of true mean differences (X)
#' for one or more per-group sample sizes.
#'
#' @param pocu A data frame containing the necessary data for plotting the power curve.
#'   Expected columns:
#'   \itemize{
#'     \item \code{X}: The range of mean differences (effect sizes) used for the x-axis.
#'     \item \code{Y}: The calculated power corresponding to each \code{X} value for a given sample size.
#'     \item \code{Ss}: The per-group sample size(s) used for the calculation (used for grouping/aesthetics).
#'     \item \code{Diff}: The specific mean difference used for the initial calculation (for plotting a point).
#'     \item \code{ActualP}: The actual power achieved by the integer sample size (for plotting a point).
#'     \item \code{alt_ttest}: The type of alternative hypothesis (\code{"two.sided"}, \code{"greater"}, or \code{"less"}).
#'     \item \code{alpha}: The significance level (\eqn{\alpha}).
#'     \item \code{sd}: The assumed common standard deviation.
#'   }
#'
#' @return
#' A \code{ggplot} object showing power (Y-axis) versus the mean difference (X-axis),
#' styled with \code{theme_minimal()}, a unified legend for per-group sample size, and
#' calculation assumptions in a left-aligned caption.
#'
#' @details
#' The function relies solely on base R and \code{ggplot2}. It plots a power curve for
#' each unique per-group sample size (\code{Ss}) found in the data frame, mapping \code{Ss}
#' to both \code{colour} and \code{linetype} to create a unified legend, and highlights the
#' target mean difference (\code{Diff}) and achieved power (\code{ActualP}) with points
#' (mirrored at \eqn{\pm\text{Diff}} for two-sided tests).
#'
#' @examples
#' \dontrun{
#' results_power <- rcs_power2means_html(
#'   solvefor = "power",
#'   n = c(30, 60),
#'   delta = c(0.4, 0.8),
#'   sd = 1,
#'   sig.level = 0.05,
#'   alt_ttest = "greater"
#' )
#' rcs_power2means_plot(pocu = results_power$data_plot)
#' }
#'
#' @seealso
#' \code{\link{rcs_power2means_html}}, \code{\link[stats]{power.t.test}}, \code{\link[ggplot2]{ggplot}}
#' @importFrom ggplot2 ggplot aes geom_line geom_point geom_hline scale_y_continuous labs xlab ylab theme_minimal theme element_text .data
#' @export
rcs_power2means_plot <- function(pocu) {
  # Extract scalar metadata once
  alt_type  <- as.character(pocu$alt_ttest[1L])
  alpha_val <- pocu$alpha[1L]
  sd_val    <- pocu$sd[1L]
  
  # Fast base R lookup replacing dplyr::case_when()
  alt_symbols <- c(two.sided = "\u2260", greater = ">", less = "<")
  alte <- unname(alt_symbols[alt_type])
  
  # Pre-convert Ss to factor once so both layers share identical factor levels
  pocu$Ss <- factor(pocu$Ss)
  
  # Base R replacement for select() + distinct()
  datpo <- unique(pocu[, c("Diff", "Ss", "ActualP"), drop = FALSE])
  datpo$Diff <- as.numeric(datpo$Diff)
  datpo$ActualP <- as.numeric(datpo$ActualP)
  
  if (alt_type == "two.sided") {
    temp <- datpo
    temp$Diff <- -temp$Diff
    datpo <- rbind(datpo, temp)
  }
  
  capt <- sprintf(
    "Assumptions:\n\u03b1 = %s\nStDev = %s\nAlternative: %s",
    alpha_val, sd_val, alte
  )
  
  ggplot2::ggplot(
    pocu,
    ggplot2::aes(x = .data$X, y = .data$Y, colour = .data$Ss, linetype = .data$Ss)
  ) +
    ggplot2::geom_line() +
    ggplot2::geom_point(
      data = datpo,
      ggplot2::aes(x = .data$Diff, y = .data$ActualP),
      size = 3
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.2)
    ) +
    ggplot2::geom_hline(yintercept = alpha_val, linetype = "dashed", color = "red") +
    ggplot2::labs(
      title = "Power Curve for Two-Sample t-Test",
      color = "Sample Size",
      linetype = "Sample Size",
      caption = capt
    ) +
    ggplot2::xlab("Difference") +
    ggplot2::ylab("Power") +
    ggplot2::theme_minimal(base_size = 20) +
    ggplot2::theme(plot.caption = ggplot2::element_text(hjust = 0))
}