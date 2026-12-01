#' @title Kruskal-Wallis Test and Summary Tables
#' @description This function performs a Kruskal-Wallis one-way analysis of variance
#'   by ranks, providing non-parametric descriptive statistics (medians, IQRs, and
#'   mean ranks) including an Overall summary row and a conditional Unknown count row,
#'   formatted as HTML tables using base R and `data.table` (no `tidyverse`).
#'
#' @param data A `data.frame` or `data.table` containing the variables.
#' @param variable A character string specifying the name of the numeric variable
#'   (dependent variable) for the analysis.
#' @param by A character string specifying the name of the categorical variable
#'   (independent variable) used for grouping.
#' @param nd_num An integer specifying the number of decimal places for formatting numeric values.
#' @param font_size An integer specifying the font size for the output tables.
#' @param miss_yn A logical value (`FALSE` by default) to include a missing values column
#'   in the descriptive statistics table.
#' @param miss_text A character string for the missing values column header. Defaults to `"Mis"`.
#'
#' @return A `list` containing two elements:
#'   \itemize{
#'     \item \strong{table_summ}: A `kableExtra` HTML table with group, Overall, and conditional Unknown counts.
#'     \item \strong{table_infe}: A `kableExtra` HTML table with the Kruskal-Wallis test results.
#'   }
#' @seealso \code{\link[stats]{kruskal.test}}
#' @importFrom stats kruskal.test median IQR complete.cases setNames
#' @importFrom data.table as.data.table setnames copy
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling add_header_above column_spec row_spec footnote
#'
#' @examples
#' # Example using the built-in `mtcars` dataset
#' mtcars$cyl <- as.factor(mtcars$cyl)
#'
#' # Run the Kruskal-Wallis test
#' kw_results <- rcs_kruskal_test(
#'   data = mtcars,
#'   variable = "mpg",
#'   by = "cyl",
#'   nd_num = 2,
#'   font_size = 14,
#'   miss_yn = TRUE
#' )
#'
#' # Access the tables
#' kw_results$table_summ
#' kw_results$table_infe
#'
#' @export
rcs_kruskal_test <- function(data, variable, by, nd_num = 1, font_size, miss_yn = FALSE,
                             miss_text = "Mis") {
  
  imis <- miss_yn
  nd <- nd_num
  
  # --- 1. PREPARE DATA AND CHECK SIZES ---
  dt <- data.table::copy(data.table::as.data.table(data))
  
  var_data <- dt[[variable]]
  by_data <- factor(dt[[by]])
  
  # Check valid sample sizes per group
  valid_idx <- stats::complete.cases(var_data, by_data)
  temp <- table(by_data[valid_idx])
  if (length(temp) < 2 || any(temp < 2)) return(NULL)
  
  # Run the Kruskal-Wallis test
  fit <- stats::kruskal.test(var_data ~ by_data)
  total_n <- sum(valid_idx)
  
  # Calculate SPSS-equivalent ranks (average ties across all valid cases)
  dt[, .kw_rank := NA_real_]
  dt[valid_idx, .kw_rank := rank(var_data[valid_idx], ties.method = "average")]
  
  # Calculate non-parametric descriptive statistics per known group
  fit2 <- dt[!is.na(get(by)), .(
    nn = .N,
    mm = sum(is.na(get(variable))),
    med = stats::median(get(variable), na.rm = TRUE),
    iqr = stats::IQR(get(variable), na.rm = TRUE),
    mrank = mean(.kw_rank, na.rm = TRUE)
  ), by = get(by)]
  data.table::setnames(fit2, 1, by)
  fit2[[by]] <- as.character(fit2[[by]])
  
  # Format group statistics
  fit2[, `:=`(
    med = ndformat(med, nd),
    iqr = ndformat(iqr, nd),
    mrank = ndformat(mrank, nd)
  )]
  
  # Calculate Overall summary row across valid groups (Mean Rank blank as in SPSS)
  fit2_total <- dt[!is.na(get(by)), .(
    grp = "Overall",
    nn = .N,
    mm = sum(is.na(get(variable))),
    med = ndformat(stats::median(get(variable), na.rm = TRUE), nd),
    iqr = ndformat(stats::IQR(get(variable), na.rm = TRUE), nd),
    mrank = ""
  )]
  data.table::setnames(fit2_total, 1, by)
  
  # Combine group rows and Overall row
  fit2 <- rbind(fit2, fit2_total)
  
  # Append Unknown row with counts only when missing grouping values exist and miss_yn==TRUE
  has_unk <- any(is.na(dt[[by]])) & miss_yn
  if (has_unk) {
    fit2_unk <- dt[is.na(get(by)), .(
      grp = miss_text,
      nn = .N,
      mm = sum(is.na(get(variable))),
      med = "",
      iqr = "",
      mrank = ""
    )]
    data.table::setnames(fit2_unk, 1, by)
    fit2 <- rbind(fit2, fit2_unk)
  }
  
  # --- 2. BUILD THE SUMMARY TABLE DATA AND HTML STRINGS ---
  dframe_summ <- data.table::copy(fit2)
  
  col_headers_html <- c(by, "N", miss_text, "Median", "IQR", "Mean Rank")
  if (!imis) {
    dframe_summ[, nn := nn - mm]
    dframe_summ[, mm := NULL]
    col_headers_html <- c(by, "N", "Median", "IQR", "Mean Rank")
  }
  
  dframe_summ_df <- as.data.frame(dframe_summ)
  row.names(dframe_summ_df) <- NULL
  
  header_vector <- stats::setNames(c(3, 3), c(" ", variable))
  if (!imis) {
    header_vector <- stats::setNames(c(2, 3), c(" ", variable))
  }
  
  caption_html_summ <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Descriptive Statistics</p>"
  )
  
  # Place horizontal line directly above Overall (second-to-last if Unknown exists, else last)
  sep_row <- if (has_unk) nrow(dframe_summ_df) - 1 else nrow(dframe_summ_df)
  
  alit <- if (!imis) "lcccc" else "lccccc"
  table_out_summ <- knitr::kable(
    dframe_summ_df,
    format = "html",
    align = alit,
    col.names = col_headers_html,
    caption = caption_html_summ,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::add_header_above(header_vector) |>
    kableExtra::column_spec(
      column = 1:ncol(dframe_summ_df),
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(
      column = 1,
      bold = TRUE
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = sep_row,
      extra_css = "border-top: 2px solid #666;"
    )
  
  # --- 3. BUILD THE INFERENCE DATA AND HTML STRINGS ---
  dframe_infe <- data.frame(
    TotalN = total_n,
    Statistic = ndformat(fit$statistic, 3),
    Df = as.character(fit$parameter),
    Pval = pvformat(fit$p.value),
    stringsAsFactors = FALSE
  )
  row.names(dframe_infe) <- NULL
  
  col_headers_infe <- c(
    "Total N",
    "Kruskal-Wallis H<sup>1</sup>",
    "df",
    "P-value"
  )
  
  caption_html_infe <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Kruskal-Wallis Test</p>"
  )
  
  table_out_infe <- knitr::kable(
    dframe_infe,
    format = "html",
    align = "cccc",
    col.names = col_headers_infe,
    caption = caption_html_infe,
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
      extra_css = "border-bottom: 1.5px solid #666; border-top: 1px solid #ddd;"
    ) |>
    kableExtra::footnote(
      number = "<i>The test statistic is adjusted for ties.</i>",
      escape = FALSE
    )
  
  list(table_summ = table_out_summ, table_infe = table_out_infe)
}