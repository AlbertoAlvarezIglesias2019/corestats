#' @title Perform a Two-Sample Mann-Whitney U Test
#' @description This function conducts a Mann-Whitney U test (Wilcoxon Rank-Sum Test)
#'   to compare the difference in location between two independent groups. It calculates
#'   group descriptive statistics (median and IQR), the Hodges-Lehmann estimator of
#'   location shift with a confidence interval, and optional test statistics and p-value,
#'   presenting the results in customizable HTML tables.
#'
#' @param data A data frame containing the variables to be analyzed.
#' @param variable A character string specifying the name of the numeric dependent variable.
#' @param by A character string specifying the name of the grouping variable (must have 2 levels).
#' @param conf_test A numeric value between 0 and 1 specifying the confidence
#'   level for the confidence interval.
#' @param nh_test The numeric value of the null hypothesis difference in location (\eqn{\nu_1 - \nu_2}).
#' @param alt_test A character string specifying the alternative hypothesis
#'   direction. Must be one of `"greater"`, `"less"`, or `"two.sided"`.
#' @param nd_num The number of decimal places for rounding the numeric output.
#' @param font_size The font size for the output HTML tables. Defaults to 16.
#' @param miss_yn A logical value. If \code{TRUE}, columns for the number of
#'   missing values are included in the descriptive table. Defaults to \code{FALSE}.
#' @param testyn_test A logical value. If \code{TRUE}, the W-statistic and p-value
#'   for the hypothesis test are included in the inference table. Defaults to \code{FALSE}.
#' @param miss_text A character string for the missing values column headers.
#'   Defaults to `"Mis"`.
#' @return A list containing two elements:
#'   \item{table_summ}{A \code{kableExtra} HTML table object with group descriptive statistics.}
#'   \item{table_infe}{A \code{kableExtra} HTML table object with the Mann-Whitney test results.}
#' @details This test is the non-parametric alternative to an independent two-sample t-test,
#'   using \code{stats::wilcox.test()} from base R. It conditionally includes columns
#'   for missing values and hypothesis test results based on the \code{miss_yn} and
#'   \code{testyn_test} flags.
#' @seealso \code{\link[stats]{wilcox.test}}
#' @importFrom stats wilcox.test median IQR setNames
#' @importFrom data.table as.data.table
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling add_header_above column_spec row_spec footnote
#'
#' @examples
#' # Create example data
#' data_mannwhitney <- data.frame(
#'   group = factor(c("A", "A", "A", "A", "B", "B", "B", "B")),
#'   value = c(23, 25, 22, 24, 28, 30, 27, 29)
#' )
#'
#' # Example 1: Basic usage with a two-sided test and 95% confidence
#' rcs_mannwhitney_test(
#'   data = data_mannwhitney,
#'   variable = "value",
#'   by = "group",
#'   conf_test = 0.95,
#'   nh_test = 0,
#'   alt_test = "two.sided",
#'   nd_num = 3,
#'   font_size = 16,
#'   miss_yn = TRUE,
#'   testyn_test = TRUE
#' )
#'
#' # Example 2: Exclude the test statistics and p-value
#' rcs_mannwhitney_test(
#'   data = data_mannwhitney,
#'   variable = "value",
#'   by = "group",
#'   conf_test = 0.95,
#'   nh_test = 0,
#'   alt_test = "two.sided",
#'   nd_num = 3,
#'   testyn_test = FALSE
#' )
#'
#' # Example 3: Different confidence level and one-sided test
#' rcs_mannwhitney_test(
#'   data = data_mannwhitney,
#'   variable = "value",
#'   by = "group",
#'   conf_test = 0.90,
#'   nh_test = 0,
#'   alt_test = "less",
#'   nd_num = 3,
#'   testyn_test = TRUE
#' )

rcs_mannwhitney_test <- function(data, variable, by, conf_test, nh_test, alt_test, nd_num, font_size = 16,
                                 miss_yn = FALSE, testyn_test = FALSE, miss_text = "Mis") {
  
  # --- 1. PREPARE DATA AND CALCULATE DESCRIPTIVE STATISTICS ---
  
  # Convert to data.table and extract variables cleanly
  dt <- data.table::as.data.table(data)
  sub_dt <- data.table::data.table(
    rrr = dt[[variable]],
    ggg = as.factor(dt[[by]])
  )
  
  # Remove rows where the grouping variable itself is NA
  sub_dt <- sub_dt[!is.na(ggg)]
  grp_levels <- levels(sub_dt$ggg)
  
  # Summarize counts, missing values, medians, and IQRs per group
  summ_dt <- sub_dt[, .(
    n_tot = .N,
    mm    = sum(is.na(rrr)),
    medi  = stats::median(rrr, na.rm = TRUE),
    iqr   = stats::IQR(rrr, na.rm = TRUE)
  ), by = ggg]
  
  # Ensure rows are ordered strictly by factor levels
  summ_dt <- summ_dt[match(grp_levels, summ_dt$ggg)]
  
  # Adjust N depending on whether missing values are displayed
  nn <- if (miss_yn) summ_dt$n_tot else (summ_dt$n_tot - summ_dt$mm)
  mm <- summ_dt$mm
  esti_desc <- paste0(ndformat(summ_dt$medi, nd_num), " (", ndformat(summ_dt$iqr, nd_num), ")")
  
  # --- 2. BUILD DESCRIPTIVE STATISTICS TABLE ---
  
  dframe_summ <- data.frame(
    Variable = variable,
    N1       = nn[1],
    Mis1     = mm[1],
    Median1  = esti_desc[1],
    N2       = nn[2],
    Mis2     = mm[2],
    Median2  = esti_desc[2],
    stringsAsFactors = FALSE
  )
  row.names(dframe_summ) <- NULL
  
  col_headers_summ <- c(
    "Variable", "N", miss_text, "Median (IQR)", "N", miss_text, "Median (IQR)"
  )
  
  # Configure grouped column headers and separator offsets
  if (miss_yn) {
    header_vector <- stats::setNames(c(1, 3, 3), c(" ", grp_levels[1], grp_levels[2]))
    offset <- 1
  } else {
    dframe_summ$Mis1 <- NULL
    dframe_summ$Mis2 <- NULL
    col_headers_summ <- col_headers_summ[col_headers_summ != miss_text]
    header_vector <- stats::setNames(c(1, 2, 2), c(" ", grp_levels[1], grp_levels[2]))
    offset <- 0
  }
  
  caption_summ_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Descriptive Statistics</p>"
  )
  
  table_out_summ <- knitr::kable(
    dframe_summ,
    format = "html",
    align = "c",
    col.names = col_headers_summ,
    caption = caption_summ_html,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::add_header_above(header_vector) |>
    kableExtra::column_spec(
      column = 1:ncol(dframe_summ),
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(
      column = c(1, 3 + offset, 5 + 2 * offset),
      border_right = "3px solid #666"
    ) |>
    kableExtra::column_spec(
      column = 1,
      border_left = "3px solid #666",
      bold = TRUE
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    )
  
  # --- 3. RUN MANN-WHITNEY TEST AND BUILD INFERENCE TABLE ---
  
  fit <- suppressWarnings(
    stats::wilcox.test(
      rrr ~ ggg,
      data = sub_dt,
      mu = nh_test,
      conf.level = conf_test,
      alternative = alt_test,
      conf.int = TRUE
    )
  )
  
  # Format location difference, confidence interval, test statistic, and p-value
  esti_infe <- ndformat(fit$estimate, nd_num)
  out_ci <- ndformat(fit$conf.int, nd_num)
  ci <- paste0("(", paste0(out_ci, collapse = ", "), ")")
  
  st <- fit$statistic
  pval <- pvformat(fit$p.value)
  
  dframe_infe <- data.frame(
    Median = esti_infe,
    Ci     = ci,
    St     = st,
    Pval   = pval,
    stringsAsFactors = FALSE
  )
  row.names(dframe_infe) <- NULL
  
  col_headers_infe <- c(
    "Difference<br>in Location",
    paste0(conf_test * 100, "% CI for &nu;<sub>1</sub> - &nu;<sub>2</sub><sup>1</sup>"),
    "W-statistic",
    "P-value<sup>2</sup>"
  )
  
  # Conditionally remove hypothesis test columns
  if (!testyn_test) {
    dframe_infe$St <- NULL
    dframe_infe$Pval <- NULL
    col_headers_infe <- col_headers_infe[!col_headers_infe %in% c("W-statistic", "P-value<sup>2</sup>")]
  }
  
  caption_infe_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Mann-Whitney U Test</p>"
  )
  
  # Define footnotes based on alternative hypothesis
  fn1 <- if (alt_test == "two.sided") {
    "&nu;<sub>1</sub> - &nu;<sub>2</sub>: population difference in location (Two-sided interval)"
  } else {
    "&nu;<sub>1</sub> - &nu;<sub>2</sub>: population difference in location (One-sided interval)"
  }
  fn1 <- paste0("<i>", fn1, "</i>")
  
  if (testyn_test) {
    fn2 <- switch(alt_test,
                  "greater"   = paste0(fit$method, " H<sub>1</sub>: &nu;<sub>1</sub> - &nu;<sub>2</sub>&gt;", nh_test),
                  "less"      = paste0(fit$method, " H<sub>1</sub>: &nu;<sub>1</sub> - &nu;<sub>2</sub>&lt;", nh_test),
                  "two.sided" = paste0(fit$method, " H<sub>1</sub>: &nu;<sub>1</sub> - &nu;<sub>2</sub>&ne;", nh_test)
    )
    fn2 <- paste0("<i>", fn2, "</i>")
    footnotes_html <- c(fn1, fn2)
  } else {
    footnotes_html <- fn1
  }
  
  table_out_infe <- knitr::kable(
    dframe_infe,
    format = "html",
    align = "c",
    col.names = col_headers_infe,
    caption = caption_infe_html,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:ncol(dframe_infe),
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    ) |>
    kableExtra::footnote(
      number = footnotes_html,
      escape = FALSE
    )
  
  # Return both tables as a list
  list(table_summ = table_out_summ, table_infe = table_out_infe)
}