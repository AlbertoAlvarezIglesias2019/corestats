#' @title Generate a Boxplot with Non-Parametric Pairwise Comparison Results
#'
#' @description This function performs pairwise Mann-Whitney U (Wilcoxon rank-sum)
#'   tests and generates a boxplot annotated with significance bars and p-value stars
#'   to visualize post-hoc test results using base R, `data.table`, and `ggplot2`
#'   (no `rstatix` or `dplyr`).
#'
#' @param data A data frame containing the variables.
#' @param variable A character string specifying the name of the dependent variable
#'   (the continuous variable).
#' @param by A character string specifying the name of the grouping variable
#'   (the categorical variable).
#' @param type A character string specifying the p-value adjustment method for
#'   multiple comparisons. Valid options are:
#'   \itemize{
#'     \item `"none"`: No p-value adjustment.
#'     \item `"holm"`: Holm (1979) method.
#'     \item `"hochberg"`: Hochberg (1988) method.
#'     \item `"hommel"`: Hommel (1988) method.
#'     \item `"bonferroni"`: Bonferroni correction.
#'     \item `"BH"`: Benjamini & Hochberg (1995) false discovery rate method.
#'     \item `"BY"`: Benjamini & Yekutieli (2001) false discovery rate method.
#'   }
#'
#' @return A `ggplot` object representing the annotated boxplot.
#'
#' @seealso \code{\link[stats]{wilcox.test}}, \code{\link[stats]{p.adjust}}
#' @importFrom stats wilcox.test p.adjust
#' @importFrom utils combn
#' @importFrom data.table as.data.table data.table rbindlist fcase
#' @importFrom ggplot2 ggplot aes geom_boxplot geom_segment arrow unit geom_text labs coord_cartesian theme_minimal theme element_text .data
#'
#' @examples
#' # Create a sample data frame
#' data_df <- data.frame(
#'   len = c(4.2, 11.5, 7.3, 5.8, 6.4, 10, 11.2, 11.2, 5.2, 7,
#'           16.5, 16.5, 15.2, 17.3, 22.5, 17.3, 13.6, 14.5, 18.8, 15.5,
#'           23.6, 18.5, 33.9, 25.5, 26.4, 32.5, 26.7, 21.5, 23.3, 29.5),
#'   dose = factor(rep(c("Low", "Medium", "High"), each = 10))
#' )
#'
#' # Generate a boxplot with Holm correction
#' plot1 <- rcs_kruskal_ph_inference_plot(
#'   data = data_df,
#'   variable = "len",
#'   by = "dose",
#'   type = "holm"
#' )
#' print(plot1)
#'
#' # Generate a boxplot with Bonferroni correction
#' plot2 <- rcs_kruskal_ph_inference_plot(
#'   data = data_df,
#'   variable = "len",
#'   by = "dose",
#'   type = "bonferroni"
#' )
#' print(plot2)
#' @export
rcs_kruskal_ph_inference_plot <- function(data, variable, by, type = "holm") {
  
  # Ensure data is a data.table
  dt <- data.table::as.data.table(data)
  
  # Choose the display label for the adjustment method
  typelab <- data.table::fcase(
    type == "none",       "None",
    type == "holm",       "Holm",
    type == "hochberg",   "Hochberg",
    type == "hommel",     "Hommel",
    type == "bonferroni", "Bonferroni",
    type == "BH",         "Benjamini-Hochberg",
    type == "BY",         "Benjamini-Yekutieli",
    default =             "None"
  )
  
  by_col <- dt[[by]]
  by_levels <- if (is.factor(by_col)) levels(by_col) else levels(factor(by_col))
  if (length(by_levels) < 2) {
    stop("The grouping variable must have at least 2 levels.")
  }
  
  pairs <- utils::combn(by_levels, 2, simplify = FALSE)
  
  # Run pairwise Mann-Whitney U tests
  res_list <- lapply(pairs, function(p) {
    g1 <- p[1]
    g2 <- p[2]
    
    x1 <- dt[get(by) == g1, get(variable)]
    x2 <- dt[get(by) == g2, get(variable)]
    
    w_res <- suppressWarnings(
      stats::wilcox.test(
        x1,
        x2,
        paired = FALSE
      )
    )
    
    data.table::data.table(
      group1 = g1,
      group2 = g2,
      p = w_res$p.value
    )
  })
  
  fit <- data.table::rbindlist(res_list)
  
  if (type != "none") {
    fit[, p.adj := stats::p.adjust(p, method = type)]
  } else {
    fit[, p.adj := p]
  }
  fit[, p := NULL]
  
  # Assign significance star categories
  fit[, p.adj.signif := data.table::fcase(
    p.adj >= 0.05, "ns",
    p.adj >= 0.01 & p.adj < 0.05, "*",
    p.adj >= 0.001 & p.adj < 0.01, "**",
    p.adj < 0.001, "***"
  )]
  
  # Compute y-positions for the annotation bars
  max_val <- max(dt[[variable]], na.rm = TRUE)
  min_val <- min(dt[[variable]], na.rm = TRUE)
  y_range <- max_val - min_val
  if (y_range == 0) y_range <- abs(max_val)
  if (y_range == 0) y_range <- 1
  
  step <- y_range * 0.1
  fit[, y.position := max_val + seq_len(.N) * step]
  
  pwc <- fit
  max_y_pwc <- max(pwc$y.position, na.rm = TRUE)
  y_limits <- c(NA, max_y_pwc + step * 0.5)
  ytextbuffer <- step * 0.25
  
  # Build the ggplot object
  plot_signif <- ggplot2::ggplot(
    data = dt[!is.na(get(by)) & !is.na(get(variable))],
    ggplot2::aes(x = factor(.data[[by]], levels = by_levels), y = .data[[variable]])
  ) +
    # A. Add the boxplot
    ggplot2::geom_boxplot() +
    # B. Add the horizontal significance bars
    ggplot2::geom_segment(
      data = pwc,
      ggplot2::aes(x = group1, xend = group2, y = y.position, yend = y.position),
      inherit.aes = FALSE,
      lineend = "butt",
      arrow = ggplot2::arrow(ends = "both", angle = 80, length = ggplot2::unit(.1, "cm"))
    ) +
    # C. Add the text labels (p-adj stars)
    ggplot2::geom_text(
      data = pwc,
      ggplot2::aes(
        x = (as.numeric(factor(group1, levels = by_levels)) + as.numeric(factor(group2, levels = by_levels))) / 2,
        y = y.position + ytextbuffer,
        label = p.adj.signif
      ),
      inherit.aes = FALSE,
      size = 4,
      fontface = "bold"
    ) +
    # D. Add titles and labels
    ggplot2::labs(
      title = "Boxplot with Post Hoc Test Results",
      subtitle = paste0("Pairwise Mann-Whitney tests with ", typelab, " correction"),
      x = by,
      y = variable
    ) +
    # E. Set the y-axis limits
    ggplot2::coord_cartesian(ylim = y_limits) +
    # F. Customize the theme for a cleaner look
    ggplot2::theme_minimal(base_size = 18) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, size = 19, face = "bold"),
      plot.subtitle = ggplot2::element_text(hjust = 0.5, size = 15),
      axis.title = ggplot2::element_text(size = 17),
      axis.text = ggplot2::element_text(size = 19),
      legend.title = ggplot2::element_text(size = 15),
      legend.text = ggplot2::element_text(size = 13)
    )
  
  return(plot_signif)
}