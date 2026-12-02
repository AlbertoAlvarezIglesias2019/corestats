#' @title Perform Two-Sample Bootstrap Inference for Difference in Medians
#' @description This function conducts a two-sample bootstrap analysis to create a
#'   confidence interval and, optionally, a permutation-based hypothesis test for the
#'   difference in medians between two independent groups. It generates a confidence
#'   interval based on the percentile method and calculates a p-value using a simulated
#'   null distribution. The results are formatted into a customizable HTML table and
#'   optional plots of the null and bootstrap distributions.
#'
#' @param data A data frame containing the variables to be analyzed.
#' @param variable A character string specifying the name of the numeric response variable
#'   in the data frame.
#' @param by A character string specifying the name of the grouping variable (must have 2 levels).
#' @param conf_boot A numeric value between 0 and 1 specifying the confidence level
#'   for the bootstrap confidence interval.
#' @param nh_boot The numeric value of the null hypothesis difference in medians (\eqn{\nu_1 - \nu_2}).
#' @param alt_boot A character string specifying the alternative hypothesis
#'   direction. Must be one of `"greater"`, `"less"`, or `"two.sided"`.
#' @param nd_num The number of decimal places to round the numeric output to.
#' @param font_size The font size for the output HTML table.
#' @param testyn_boot A logical value. If \code{TRUE}, a p-value for the
#'   hypothesis test is included in the output. If \code{FALSE} (the default),
#'   only the confidence interval is shown.
#' @param boot_nullplot_yn A logical value. If \code{TRUE}, generates a \code{ggplot}
#'   object visualizing the null distribution. Defaults to \code{FALSE}.
#' @param boot_intervalplot_yn A logical value. If \code{TRUE}, generates a \code{ggplot}
#'   object visualizing the bootstrap confidence interval. Defaults to \code{FALSE}.
#' @return A list containing three elements:
#'   \item{table}{A \code{kableExtra} HTML table object showing the difference in medians,
#'     confidence interval, and p-value (if requested).}
#'   \item{plot_null}{A \code{ggplot} object visualizing the null distribution, or \code{NULL}.}
#'   \item{plot_interval}{A \code{ggplot} object visualizing the confidence interval, or \code{NULL}.}
#' @details This function is designed for use within a Jamovi module. It uses base R
#'   resampling and \code{data.table} for statistical computations and \code{kableExtra}
#'   for HTML table formatting, removing dependencies on \code{infer} and \code{dplyr}.
#'
#' @seealso \code{\link[kableExtra]{kableExtra}}
#'
#' @importFrom stats na.omit median quantile
#' @importFrom data.table as.data.table data.table fcase
#' @importFrom ggplot2 ggplot aes geom_histogram geom_vline annotate labs theme_minimal
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
#'
#' @examples
#' # Create a sample dataset
#' set.seed(123)
#' data_boot <- data.frame(
#'   group = factor(rep(c("A", "B"), each = 20)),
#'   value = c(rnorm(20, 10, 2), rnorm(20, 12.5, 2.5))
#' )
#'
#' # Example 1: Basic usage with a two-sided test and 95% confidence
#' boot_results <- rcs_mannwhitney_boot(
#'   data = data_boot,
#'   variable = "value",
#'   by = "group",
#'   conf_boot = 0.95,
#'   nh_boot = 0,
#'   alt_boot = "two.sided",
#'   nd_num = 3,
#'   font_size = 14,
#'   testyn_boot = TRUE
#' )
#' boot_results$table
#'
#' # Example 2: Exclude the p-value column
#' rcs_mannwhitney_boot(
#'   data = data_boot,
#'   variable = "value",
#'   by = "group",
#'   conf_boot = 0.95,
#'   nh_boot = 0,
#'   alt_boot = "two.sided",
#'   nd_num = 3,
#'   font_size = 14,
#'   testyn_boot = FALSE
#' )$table
#'
#' # Example 3: One-sided test with plots
#' call_boot <- rcs_mannwhitney_boot(
#'   data = data_boot,
#'   variable = "value",
#'   by = "group",
#'   conf_boot = 0.90,
#'   nh_boot = 0,
#'   alt_boot = "less",
#'   nd_num = 3,
#'   font_size = 14,
#'   testyn_boot = TRUE,
#'   boot_nullplot_yn = TRUE,
#'   boot_intervalplot_yn = TRUE
#' )
#' call_boot$plot_interval

rcs_mannwhitney_boot <- function(data, variable, by, conf_boot, nh_boot, alt_boot, nd_num, font_size,
                                 testyn_boot = FALSE, boot_nullplot_yn = FALSE, boot_intervalplot_yn = FALSE) {
  
  # =========================================================================
  # 1. DATA PREPARATION AND BOOTSTRAP / PERMUTATION RESAMPLING
  # =========================================================================
  
  # Convert to data.table, extract, and remove incomplete cases
  dt <- data.table::as.data.table(data)
  sub_dt <- stats::na.omit(
    data.table::data.table(
      rrr = dt[[variable]],
      ggg = as.factor(dt[[by]])
    )
  )
  
  # Split values strictly according to factor level order (Level 1 - Level 2)
  grp_levels <- levels(sub_dt$ggg)
  x1 <- sub_dt[ggg == grp_levels[1], rrr]
  x2 <- sub_dt[ggg == grp_levels[2], rrr]
  n1 <- length(x1)
  n2 <- length(x2)
  
  # Calculate observed difference in medians
  d_hat <- stats::median(x1) - stats::median(x2)
  
  # Generate bootstrap distribution of difference in medians (1,000 reps)
  # Resamples independently within each group, matching infer::generate(type = "bootstrap")
  boot_dist <- data.table::data.table(
    stat = replicate(
      1000,
      stats::median(sample(x1, size = n1, replace = TRUE)) -
        stats::median(sample(x2, size = n2, replace = TRUE))
    )
  )
  
  # Generate null distribution via permutation shifted to nh_boot
  # Matches infer::hypothesize(null = "independence") %>% generate(type = "permute")
  pooled <- c(x1, x2)
  n_tot <- n1 + n2
  
  perm_stats <- replicate(1000, {
    perm_idx <- sample.int(n_tot, size = n1, replace = FALSE)
    stats::median(pooled[perm_idx]) - stats::median(pooled[-perm_idx])
  })
  
  null_dist <- data.table::data.table(
    stat = perm_stats + nh_boot
  )
  
  # =========================================================================
  # 2. P-VALUE AND CONFIDENCE INTERVAL CALCULATION
  # =========================================================================
  
  # 1. Calculate p-value manually based on direction
  if (alt_boot == "greater") {
    pv <- mean(null_dist$stat >= d_hat)
  } else if (alt_boot == "less") {
    pv <- mean(null_dist$stat <= d_hat)
  } else {
    obs_diff <- abs(d_hat - nh_boot)
    null_diff <- abs(null_dist$stat - nh_boot)
    pv <- mean(null_diff >= obs_diff)
  }
  
  # Format the p-value
  pvalue <- pvformat(pv)
  
  # 2. Calculate directional percentile confidence interval
  alpha <- 1 - conf_boot
  
  if (alt_boot == "greater") {
    ci_lower <- stats::quantile(boot_dist$stat, probs = alpha)
    percentile_ci <- c(ci_lower, Inf)
    percentile_ci_str <- paste0("(", ndformat(ci_lower, nd_num), ", Inf)")
  } else if (alt_boot == "less") {
    ci_upper <- stats::quantile(boot_dist$stat, probs = 1 - alpha)
    percentile_ci <- c(-Inf, ci_upper)
    percentile_ci_str <- paste0("(-Inf, ", ndformat(ci_upper, nd_num), ")")
  } else { # "two.sided" / "two-sided"
    percentile_ci <- stats::quantile(boot_dist$stat, probs = c(alpha / 2, 1 - alpha / 2))
    percentile_ci_str <- paste0("(", paste(ndformat(percentile_ci, nd_num), collapse = ", "), ")")
  }
  
  # 3. Create ggplot equivalents for infer::visualize()
  plot_null <- NULL
  if (boot_nullplot_yn) {
    plot_null <- ggplot2::ggplot(null_dist, ggplot2::aes(x = stat)) +
      ggplot2::geom_histogram(bins = 30, fill = "gray80", color = "white") +
      ggplot2::geom_vline(xintercept = d_hat, color = "red", linewidth = 1, linetype = "dashed") +
      ggplot2::labs(title = "Null Distribution", x = "Difference in Medians", y = "Count") +
      ggplot2::theme_minimal()
  }
  
  plot_interval <- NULL
  if (boot_intervalplot_yn) {
    plot_interval <- ggplot2::ggplot(boot_dist, ggplot2::aes(x = stat)) +
      ggplot2::geom_histogram(bins = 15, fill = "gray30", color = "white") +
      ggplot2::annotate(
        "rect",
        xmin = percentile_ci[1],
        xmax = percentile_ci[2],
        ymin = 0,
        ymax = Inf,
        fill = "#56D6B5",
        alpha = 0.5
      ) +
      ggplot2::labs(
        title = "Simulation-Based Bootstrap Distribution of Difference in Medians",
        x = "stat",
        y = "count"
      ) +
      ggplot2::theme_minimal()
    
    # Add vertical boundary lines only for finite limits
    if (is.finite(percentile_ci[1])) {
      plot_interval <- plot_interval + ggplot2::geom_vline(xintercept = percentile_ci[1], color = "#2ECC71", linewidth = 1)
    }
    if (is.finite(percentile_ci[2])) {
      plot_interval <- plot_interval + ggplot2::geom_vline(xintercept = percentile_ci[2], color = "#2ECC71", linewidth = 1)
    }
  }
  
  # =========================================================================
  # 3. BUILD THE TABLE DATA AND HTML STRINGS
  # =========================================================================
  
  # Create the data frame for the table.
  dframe <- data.frame(
    Pe   = ndformat(d_hat, nd_num),
    Ci   = percentile_ci_str,
    Pval = pvalue,
    stringsAsFactors = FALSE
  )
  row.names(dframe) <- NULL
  
  # Define the table column headers with HTML formatting.
  col_headers_html <- c(
    "Bootstrap<br>Diff in Medians",
    paste0(conf_boot * 100, "% Bootstrap CI for &nu;<sub>1</sub> - &nu;<sub>2</sub><sup>1</sup>"),
    "P-value<sup>2</sup>"
  )
  
  # Conditionally remove the P-value column if not requested.
  if (!testyn_boot) {
    dframe <- dframe[, c("Pe", "Ci")]
    col_headers_html <- col_headers_html[!col_headers_html %in% "P-value<sup>2</sup>"]
  }
  
  # Create the HTML string for the table caption.
  caption_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Bootstrap inference</p>"
  )
  
  # Define the HTML strings for footnotes based on the test type.
  fn1 <- "<i>&nu;<sub>1</sub> - &nu;<sub>2</sub>: population difference in medians. Interval based on percentiles</i>"
  
  if (testyn_boot) {
    fn2_body <- data.table::fcase(
      alt_boot == "greater", paste0("H<sub>1</sub>: &nu;<sub>1</sub> - &nu;<sub>2</sub>&gt;", nh_boot),
      alt_boot == "less",    paste0("H<sub>1</sub>: &nu;<sub>1</sub> - &nu;<sub>2</sub>&lt;", nh_boot),
      default =              paste0("H<sub>1</sub>: &nu;<sub>1</sub> - &nu;<sub>2</sub>&ne;", nh_boot)
    )
    fn2 <- paste0("<i>", fn2_body, "</i>")
    footnotes_html <- c(fn1, fn2)
  } else {
    footnotes_html <- fn1
  }
  
  # =========================================================================
  # 4. BUILD THE KABLEEXTRA TABLE
  # =========================================================================
  
  table_out <- knitr::kable(
    dframe,
    format = "html",
    align = "c",
    col.names = col_headers_html,
    caption = caption_html,
    escape = FALSE
  ) |>
    # Style the table layout and font.
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    # Add borders and spacing to columns.
    kableExtra::column_spec(
      column = 1:ncol(dframe),
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    # Add horizontal borders to the header and bold the text.
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    # Add horizontal borders to the first data row.
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    ) |>
    # Add the footnotes to the bottom of the table.
    kableExtra::footnote(
      number = footnotes_html,
      escape = FALSE
    )
  
  # Return the table and the plots as a list.
  list(table = table_out, plot_null = plot_null, plot_interval = plot_interval)
}