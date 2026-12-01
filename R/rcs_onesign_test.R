#' @title Perform a One-Sample Wilcoxon Signed-Rank Test
#' @description This function conducts a one-sample Wilcoxon Signed-Rank Test on a
#'   single variable. It calculates the sample pseudomedian along with a confidence
#'   interval and optional test statistics and p-value, presenting the results in a
#'   customizable HTML table.
#'
#' @param data A data frame containing the variable to be analyzed.
#' @param variable A character string specifying the name of the numeric variable.
#' @param conf_test A numeric value between 0 and 1 specifying the confidence
#'   level for the confidence interval.
#' @param nh_test The numeric value of the null hypothesis median (\eqn{\nu_0}).
#' @param alt_test A character string specifying the alternative hypothesis
#'   direction. Must be one of `"greater"`, `"less"`, or `"two.sided"`.
#' @param nd_num The number of decimal places for rounding the numeric output.
#' @param font_size The font size for the output HTML table. Defaults to 16.
#' @param miss_yn A logical value. If \code{TRUE}, a column for the number of
#'   missing values is included in the table. Defaults to \code{FALSE}.
#' @param testyn_test A logical value. If \code{TRUE}, the V-statistic and p-value
#'   for the hypothesis test are included in the table. Defaults to \code{FALSE}.
#' @param miss_text A character string for the missing values column header.
#'   Defaults to `"Mis"`.
#' @return A list containing one element:
#'   \item{table}{A \code{kableExtra} HTML table object with the test results.}
#' @details This test is the non-parametric alternative to a one-sample t-test,
#'   using \code{stats::wilcox.test()} from base R. It conditionally includes columns
#'   for missing values and hypothesis test results based on the \code{miss_yn} and
#'   \code{testyn_test} flags.
#' @seealso \code{\link[stats]{wilcox.test}}
#' @importFrom stats wilcox.test
#' @importFrom data.table as.data.table
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
#'
#' @examples
#' # Create example data
#' data_wilcoxon <- data.frame(
#'   rating = c(8, 7, 9, 6, 8, 10, 7, 5, 9, 8)
#' )
#'
#' # Example 1: Basic usage with a two-sided test and 95% confidence
#' rcs_onesign_test(
#'   data = data_wilcoxon,
#'   variable = "rating",
#'   conf_test = 0.95,
#'   nh_test = 7,
#'   alt_test = "two.sided",
#'   nd_num = 3,
#'   font_size = 16,
#'   miss_yn = TRUE,
#'   testyn_test = TRUE
#' )
#'
#' # Example 2: Exclude the test statistics and p-value
#' rcs_onesign_test(
#'   data = data_wilcoxon,
#'   variable = "rating",
#'   conf_test = 0.95,
#'   nh_test = 7,
#'   alt_test = "two.sided",
#'   nd_num = 3,
#'   testyn_test = FALSE
#' )
#'
#' # Example 3: Different confidence level and one-sided test
#' rcs_onesign_test(
#'   data = data_wilcoxon,
#'   variable = "rating",
#'   conf_test = 0.90,
#'   nh_test = 7,
#'   alt_test = "greater",
#'   nd_num = 3,
#'   testyn_test = TRUE
#' )

rcs_onesign_test <- function(data, variable, conf_test, nh_test, alt_test, nd_num, font_size = 16,
                             miss_yn = FALSE, testyn_test = FALSE, miss_text = "Mis") {
  
  # --- 1. PREPARE DATA AND RUN WILCOXON TEST ---
  
  # Convert to data.table and extract the variable efficiently
  dt <- data.table::as.data.table(data)
  x_val <- dt[[variable]]
  
  # Run the one-sample Wilcoxon signed-rank test.
  fit <- suppressWarnings(
    stats::wilcox.test(
      x_val,
      mu = nh_test,
      conf.level = conf_test,
      alternative = alt_test,
      paired = FALSE,
      conf.int = TRUE
    )
  )
  
  # Calculate and format descriptive statistics.
  esti <- ndformat(fit$estimate, nd_num)
  
  # Calculate and format the confidence interval.
  out_ci <- ndformat(fit$conf.int, nd_num)
  ci <- paste0("(", paste0(out_ci, collapse = ", "), ")")
  
  st <- fit$statistic
  pval <- pvformat(fit$p.value)
  
  # Get counts for N and missing values.
  nn <- length(x_val)
  mm <- sum(is.na(x_val))
  
  # Correct N if missing values are not to be included in the count.
  if (!miss_yn) nn <- sum(!is.na(x_val))
  
  # --- 2. BUILD THE TABLE DATA AND HTML STRINGS ---
  
  # Create the data frame for the kableExtra table.
  dframe <- data.frame(
    Variable = variable,
    N = nn,
    Mis = mm,
    Median = esti,
    Ci = ci,
    St = st,
    Pval = pval,
    stringsAsFactors = FALSE
  )
  row.names(dframe) <- NULL
  
  # Define the table column headers with HTML formatting.
  col_headers_html <- c(
    "Variable", "N", miss_text, "(Pseudo)Median",
    paste0(conf_test * 100, "% CI for &nu;<sup>1</sup>"),
    "V-statistic", "P-value<sup>2</sup>"
  )
  
  # Conditionally remove columns for missing values and hypothesis test.
  if (!miss_yn) {
    dframe$Mis <- NULL
    col_headers_html <- col_headers_html[col_headers_html != miss_text]
  }
  if (!testyn_test) {
    dframe$St <- NULL
    dframe$Pval <- NULL
    col_headers_html <- col_headers_html[!col_headers_html %in% c("V-statistic", "P-value<sup>2</sup>")]
  }
  
  # Create the HTML string for the table caption.
  caption_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>One-Sample Wilcoxon Signed-Rank Test</p>"
  )
  
  # Define the HTML strings for footnotes based on test type.
  fn1 <- if (alt_test == "two.sided") {
    "&nu;: population median (Two-sided interval)"
  } else {
    "&nu;: population median (One-sided interval)"
  }
  fn1 <- paste0("<i>", fn1, "<i>")
  
  if (testyn_test) {
    fn2 <- switch(alt_test,
                  "greater"   = paste0(fit$method, " H<sub>1</sub>: &nu;&gt;", nh_test),
                  "less"      = paste0(fit$method, " H<sub>1</sub>: &nu;&lt;", nh_test),
                  "two.sided" = paste0(fit$method, " H<sub>1</sub>: &nu;&ne;", nh_test)
    )
    fn2 <- paste0("<i>", fn2, "<i>")
    footnotes_html <- c(fn1, fn2)
  } else {
    footnotes_html <- fn1
  }
  
  # --- 3. BUILD THE KABLEEXTRA TABLE ---
  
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
    # Add vertical borders and padding to columns.
    kableExtra::column_spec(
      column = 1:ncol(dframe),
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    # Make the first column (Variable) bold.
    kableExtra::column_spec(
      column = 1,
      bold = TRUE
    ) |>
    # Add horizontal borders to the header and bold the text.
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd;; padding-left: 10px; padding-right: 10px;"
    ) |>
    # Add horizontal borders to the first data row.
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    ) |>
    # Add footnotes to the table.
    kableExtra::footnote(
      number = footnotes_html,
      escape = FALSE
    )
  
  # Return the table as a list.
  list(table = table_out)
}