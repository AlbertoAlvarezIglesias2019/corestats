#' @title Generate a Forest Plot of Non-Parametric Pairwise Comparison Results
#'
#' @description This function performs pairwise Mann-Whitney U (Wilcoxon rank-sum)
#'   tests with Hodges-Lehmann confidence intervals adjusted according to the
#'   selected multiple-comparison method and generates a forest plot using base R,
#'   `data.table`, and `ggplot2` (no `tidyverse`).
#'
#' @param data A data frame containing the variables.
#' @param variable A character string specifying the name of the dependent variable
#'   (the continuous variable).
#' @param by A character string specifying the name of the grouping variable
#'   (the categorical variable).
#' @param type A character string specifying the p-value and confidence interval
#'   adjustment method for multiple comparisons. Valid options are:
#'   \itemize{
#'     \item `"none"`: No adjustment (unadjusted 95% CIs).
#'     \item `"holm"`: Holm (1979) step-down adjustment.
#'     \item `"hochberg"`: Hochberg (1988) step-up adjustment.
#'     \item `"hommel"`: Hommel (1988) adjustment.
#'     \item `"bonferroni"`: Bonferroni adjustment.
#'     \item `"BH"`: Benjamini & Hochberg (1995) FCR-adjusted intervals.
#'     \item `"BY"`: Benjamini & Yekutieli (2001) FCR-adjusted intervals.
#'   }
#'
#' @return A `ggplot` object representing the forest plot of the pairwise comparisons.
#'
#' @seealso \code{\link[stats]{wilcox.test}}, \code{\link[stats]{p.adjust}}
#' @importFrom stats wilcox.test p.adjust
#' @importFrom utils combn
#' @importFrom data.table as.data.table data.table rbindlist fcase copy
#' @importFrom ggplot2 ggplot aes geom_errorbarh geom_point geom_vline scale_y_discrete labs theme_minimal theme element_text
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
#' # Generate a forest plot using Holm correction
#' plot1 <- rcs_kruskal_ph_interval_plot(
#'   data = data_df,
#'   variable = "len",
#'   by = "dose",
#'   type = "holm"
#' )
#' print(plot1)
#'
#' # Generate a forest plot using Bonferroni correction
#' plot2 <- rcs_kruskal_ph_interval_plot(
#'   data = data_df,
#'   variable = "len",
#'   by = "dose",
#'   type = "bonferroni"
#' )
#' print(plot2)
#' @export
rcs_kruskal_ph_interval_plot <- function(data, variable, by, type = "holm") {
  
  cole <- 0.95
  alpha <- 1 - cole
  
  # Ensure input is a data.table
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
  
  groups <- levels(factor(dt[[by]]))
  if (length(groups) < 2) {
    stop("The grouping variable must have at least 2 levels.")
  }
  
  pairs <- utils::combn(groups, 2, simplify = FALSE)
  m <- length(pairs)
  
  # --- 1. RUN INITIAL PAIRWISE MANN-WHITNEY TESTS ---
  res_list <- lapply(pairs, function(p) {
    g1 <- p[1]
    g2 <- p[2]
    
    x1 <- dt[get(by) == g1, get(variable)]
    x2 <- dt[get(by) == g2, get(variable)]
    
    w_res <- suppressWarnings(
      stats::wilcox.test(
        x1,
        x2,
        paired = FALSE,
        conf.int = TRUE,
        conf.level = cole
      )
    )
    
    data.table::data.table(
      group1 = g1,
      group2 = g2,
      estimate = unname(w_res$estimate),
      conf.low = w_res$conf.int[1],
      conf.high = w_res$conf.int[2],
      p = w_res$p.value
    )
  })
  
  fit <- data.table::rbindlist(res_list)
  
  # Adjust p-values
  if (type != "none") {
    fit[, p.adj := stats::p.adjust(p, method = type)]
  } else {
    fit[, p.adj := p]
  }
  
  # --- 2. COMPUTE METHOD-SPECIFIC ADJUSTED CONFIDENCE LEVELS ---
  ord <- order(fit$p)
  p_sorted <- fit$p[ord]
  
  alpha_adj_sorted <- switch(
    type,
    "none" = rep(alpha, m),
    "bonferroni" = rep(alpha / m, m),
    "holm" = {
      raw_a <- alpha / (m - seq_len(m) + 1)
      adj_a <- raw_a
      for (i in seq_len(m)) {
        if (i > 1 && p_sorted[i - 1] > adj_a[i - 1]) {
          adj_a[i] <- adj_a[i - 1]
        }
      }
      adj_a
    },
    "hochberg" = {
      raw_a <- alpha / (m - seq_len(m) + 1)
      rev(cummax(rev(raw_a)))
    },
    "hommel" = {
      k_hommel <- m
      for (j in m:1) {
        l_seq <- seq_len(j)
        if (all(p_sorted[m - j + l_seq] > (l_seq * alpha / j))) {
          k_hommel <- j
          break
        }
      }
      rep(alpha / k_hommel, m)
    },
    "BH" = {
      r_rej <- sum(fit$p.adj <= alpha, na.rm = TRUE)
      r_eff <- max(1L, r_rej)
      rep((r_eff * alpha) / m, m)
    },
    "BY" = {
      c_m <- sum(1 / seq_len(m))
      r_rej <- sum(fit$p.adj <= alpha, na.rm = TRUE)
      r_eff <- max(1L, r_rej)
      rep((r_eff * alpha) / (m * c_m), m)
    },
    rep(alpha, m)
  )
  
  # Map sorted adjusted alphas back to original pair order
  alpha_adj <- numeric(m)
  alpha_adj[ord] <- alpha_adj_sorted
  ci_levels <- 1 - alpha_adj
  
  # Recompute CIs for pairs whose adjusted confidence level differs from cole
  if (type != "none") {
    for (i in seq_len(m)) {
      if (abs(ci_levels[i] - cole) > 1e-12) {
        g1 <- fit$group1[i]
        g2 <- fit$group2[i]
        x1 <- dt[get(by) == g1, get(variable)]
        x2 <- dt[get(by) == g2, get(variable)]
        
        w_adj <- suppressWarnings(
          stats::wilcox.test(
            x1,
            x2,
            paired = FALSE,
            conf.int = TRUE,
            conf.level = ci_levels[i]
          )
        )
        fit$conf.low[i] <- w_adj$conf.int[1]
        fit$conf.high[i] <- w_adj$conf.int[2]
      }
    }
  }
  
  fit[, p := NULL]
  
  out <- data.table::copy(fit)
  out[, contrast := paste(group1, group2, sep = " - ")]
  out <- out[, .(contrast, estimate, conf.low, conf.high, p.adj)]
  
  # --- 3. CREATE THE FOREST PLOT ---
  plot_intervals <- ggplot2::ggplot(out, ggplot2::aes(x = estimate, y = contrast)) +
    # Add horizontal lines for confidence intervals
    ggplot2::geom_errorbarh(
      ggplot2::aes(xmin = conf.low, xmax = conf.high),
      height = 0.2,
      linewidth = 1.2
    ) +
    # Add points for the Hodges-Lehmann estimate
    ggplot2::geom_point(size = 3) +
    # Add a vertical reference line at 0
    ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "blue", linewidth = 2) +
    ggplot2::scale_y_discrete(limits = rev(out$contrast)) +
    # Define labels and titles with large font size
    ggplot2::labs(
      title = "Interval Plot of Group Differences (Mann-Whitney)",
      subtitle = paste0("Hodges-Lehmann confidence intervals (method = ", typelab, ")"),
      x = "Difference in Medians (Hodges-Lehmann Estimate)",
      y = "Contrast"
    ) +
    # Customize the theme to increase font sizes
    ggplot2::theme_minimal(base_size = 18) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 22, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 18),
      axis.title = ggplot2::element_text(size = 20),
      axis.text = ggplot2::element_text(size = 22),
      legend.title = ggplot2::element_text(size = 18),
      legend.text = ggplot2::element_text(size = 16)
    )
  
  return(plot_intervals)
}