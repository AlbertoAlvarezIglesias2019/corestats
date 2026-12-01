#' @title Generate an HTML Table of Non-Parametric Post-Hoc Pairwise Comparisons
#'
#' @description This function performs pairwise Mann-Whitney U (Wilcoxon rank-sum)
#'   tests with Hodges-Lehmann confidence intervals and formats the results into a
#'   styled HTML table using base R and `data.table` (no `tidyverse`). Both p-values
#'   and confidence intervals are adjusted according to the selected multiple-comparison
#'   method.
#'
#' @param data A data frame containing the variables.
#' @param variable A character string specifying the name of the dependent variable
#'   (the continuous variable).
#' @param by A character string specifying the name of the grouping variable
#'   (the categorical variable).
#' @param nd_num An integer specifying the number of decimal places to round the
#'   numeric results (estimates and confidence intervals). Defaults to 1.
#' @param font_size A numeric value for the font size of the table.
#' @param miss_yn A logical value indicating whether missing values should be handled.
#'   Defaults to `FALSE`.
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
#' @return A `kableExtra` HTML table object (`knitr::kable` object).
#'
#' @seealso \code{\link[stats]{wilcox.test}}, \code{\link[stats]{p.adjust}}
#' @importFrom stats wilcox.test p.adjust
#' @importFrom utils combn
#' @importFrom data.table as.data.table data.table rbindlist fcase copy
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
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
#' # Generate a post-hoc table using Holm correction
#' rcs_kruskal_posthoc(
#'   data = data_df,
#'   variable = "len",
#'   by = "dose",
#'   nd_num = 2,
#'   font_size = 14,
#'   type = "hochberg"
#' )
#' @export
rcs_kruskal_posthoc <- function(data, variable, by, nd_num = 1, font_size, miss_yn = FALSE, type = "holm") {
  
  cole <- 0.95
  alpha <- 1 - cole
  nd <- nd_num
  
  # --- 1. PREPARE DATA AND RUN INITIAL PAIRWISE TESTS ---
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
  
  # First pass: compute estimates, unadjusted p-values, and default CIs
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
      # Step-down alpha_i = alpha / (m - i + 1), bounded by previous steps
      raw_a <- alpha / (m - seq_len(m) + 1)
      # Once a step fails to reject (p_sorted[i] > raw_a[i]), subsequent steps cannot exceed it
      adj_a <- raw_a
      for (i in seq_len(m)) {
        if (i > 1 && p_sorted[i - 1] > adj_a[i - 1]) {
          adj_a[i] <- adj_a[i - 1]
        }
      }
      adj_a
    },
    "hochberg" = {
      # Step-up alpha_i = alpha / (m - i + 1), enforced monotonically from largest p downward
      raw_a <- alpha / (m - seq_len(m) + 1)
      rev(cummax(rev(raw_a)))
    },
    "hommel" = {
      # Hommel denominator k = max { j in 1..m : p_(m - j + l) > l * alpha / j for all l = 1..j }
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
      # Benjamini-Yekutieli (2005) FCR-adjusted CI: alpha_adj = R * alpha / m
      r_rej <- sum(fit$p.adj <= alpha, na.rm = TRUE)
      r_eff <- max(1L, r_rej)
      rep((r_eff * alpha) / m, m)
    },
    "BY" = {
      # Benjamini-Yekutieli (2005) FCR-adjusted CI under arbitrary dependence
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
  
  # --- 3. FORMAT TABLE DATA ---
  dframe <- data.table::copy(out)
  dframe[, `:=`(
    estimate = ndformat(estimate, nd),
    conf.low = ndformat(conf.low, nd),
    conf.high = ndformat(conf.high, nd),
    p.adj = pvformat(p.adj)
  )]
  dframe[, Ci := paste0("(", conf.low, ", ", conf.high, ")")]
  dframe <- dframe[, .(contrast, estimate, Ci, p.adj)]
  dframe <- as.data.frame(dframe)
  
  ci_header <- if (type == "none") {
    "95% CI<sup>1</sup>"
  } else {
    "95% adjusted CI<sup>1,2</sup>"
  }
  col_headers_html <- c("Contrast", "Diff in Medians<sup>1</sup>", ci_header, "Adjusted P-value<sup>2</sup>")
  
  # Create the HTML string for the table caption
  caption_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Post-Hoc Pairwise Comparisons (Mann-Whitney)</p>"
  )
  
  # Build footnotes
  fn1 <- "<i>Hodges-Lehmann estimate of location shift (difference in medians).</i>"
  fn2 <- paste0("<i>Using a ", typelab, " correction.</i>")
  footnotes_html <- c(fn1, fn2)
  
  # --- 4. BUILD THE KABLEEXTRA TABLE ---
  table_out_infe <- knitr::kable(
    dframe,
    format = "html",
    align = "lccc",
    col.names = col_headers_html,
    caption = caption_html,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:ncol(dframe),
      border_left = "0.5px solid #ddd",
      border_right = "0.5px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = nrow(dframe),
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    ) |>
    kableExtra::row_spec(
      row = 1:nrow(dframe),
      extra_css = "border-top: 1px solid #ddd;"
    ) |>
    kableExtra::footnote(
      number = footnotes_html,
      escape = FALSE
    )
  
  return(table_out_infe)
}
