#' @title Perform a One-Proportion Test and Generate an HTML Table
#' @description This function performs a one-proportion test using \code{binom_core()}
#'   for confidence intervals, test statistics, and p-values. The results are
#'   formatted into a styled HTML table using \code{kableExtra}, utilizing
#'   \code{data.table} for data processing.
#'
#' @param data A data frame or data.table containing the variables for the test.
#' @param variable A variable from the \code{data} frame to use as the response. Must be unquoted or a string.
#' @param conf_normal A numeric value specifying the confidence level for the interval (e.g., 0.95).
#' @param alt_normal A character string specifying the alternative hypothesis direction.
#'   Can be \code{"two.sided"}, \code{"greater"}, or \code{"less"}.
#' @param nh_normal A numeric value for the null hypothesis proportion (p0).
#' @param nd_cat An integer specifying the number of decimal places for the output.
#'   When \code{output = "proportions"}, proportion estimates, SE, and CIs use \code{nd_cat + 2} decimal places.
#' @param font_size An integer to set the font size of the table.
#' @param miss_yn A logical value; if \code{TRUE}, missing values are included in the total 'N' count.
#'   If \code{FALSE}, they are excluded.
#' @param meth A character string specifying the confidence interval method to be used by
#'   \code{binom_core()}. Options include \code{"exact"}, \code{"ac"}, \code{"asymptotic"}, and \code{"wilson"}.
#' @param testyn_normal A logical value; if \code{TRUE}, the test statistic (when available) and
#'   p-value columns are included in the output table (for methods that support them).
#'   For the Wilson/score method, the chi-squared statistic (\eqn{z^2}) and \code{df = 1} are shown.
#' @param miss_text A character string for the missing-count column header (default is \code{"Mis"}).
#' @param output A character string specifying whether to display results as \code{"proportions"}
#'   or \code{"percentages"} (default is \code{"proportions"}).
#'
#' @return A \code{list} containing one element: \code{table}, which is a \code{kableExtra} HTML table object
#'   that summarizes the results of the one-proportion test.
#'
#' @examples
#' # Load necessary libraries
#' library(data.table)
#' library(knitr)
#' library(kableExtra)
#' library(gtsummary)
#' 
#' # Example 1: Basic usage with default settings on gtsummary's trial dataset
#' trial <- as.data.table(trial)
#' trial$response <- factor(trial$response, levels = c("1", "0"))
#' rcs_oneprop_normal(data = trial,
#'                    variable = "response",
#'                    conf_normal = 0.95,
#'                    alt_normal = "two.sided",
#'                    nh_normal = 0.5,
#'                    nd_cat = 3,
#'                    font_size = 16,
#'                    meth = "asymptotic",
#'                    output = "percentages")
#'
#' # Example 2: Exclude p-value and change CI method (proportions output)
#' rcs_oneprop_normal(data = trial,
#'                    variable = "response",
#'                    conf_normal = 0.95,
#'                    alt_normal = "two.sided",
#'                    nh_normal = 0.5,
#'                    nd_cat = 3,
#'                    font_size = 12,
#'                    testyn_normal = FALSE,
#'                    meth = "exact",
#'                    output = "proportions")
#'
#' # Example 3: Different null hypothesis and alternative direction
#' rcs_oneprop_normal(data = trial,
#'                    variable = "response",
#'                    conf_normal = 0.95,
#'                    alt_normal = "greater",
#'                    nh_normal = 0.6,
#'                    nd_cat = 3,
#'                    font_size = 12,
#'                    miss_yn = FALSE,
#'                    testyn_normal = TRUE,
#'                    meth = "exact")
#'
#' rcs_oneprop_normal(data = trial,
#'                    variable = "response",
#'                    conf_normal = 0.95,
#'                    alt_normal = "greater",
#'                    nh_normal = 0.6,
#'                    nd_cat = 3,
#'                    font_size = 12,
#'                    miss_yn = FALSE,
#'                    testyn_normal = TRUE,
#'                    meth = "wilson")
#'
rcs_oneprop_normal <- function(data, variable, conf_normal, alt_normal, nh_normal,
                               nd_cat, font_size, miss_yn = FALSE, meth, testyn_normal = FALSE,
                               miss_text = "Mis", output = c("proportions", "percentages")) {
  
  output <- match.arg(output)
  is_pct <- output == "percentages"
  scale_val <- if (is_pct) 100 else 1
  pct_sign <- if (is_pct) "%" else ""
  nd_prop <- if (is_pct) nd_cat else nd_cat + 2
  
  # Ensure data is handled as a data.table
  dt <- data.table::as.data.table(data)
  
  # --- 1. PREPARE DATA AND RUN TEST ---
  var_data <- factor(dt[[variable]])
  levelchosen <- levels(var_data)[1]
  
  xx <- sum(var_data == levelchosen, na.rm = TRUE)
  nn <- length(var_data)
  mm <- sum(is.na(var_data))
  valid_n <- nn - mm
  
  fit <- binom_core(
    x = xx,
    n = valid_n,
    conf.level = conf_normal,
    methods = meth,
    alt_normal = alt_normal,
    p0 = nh_normal
  )
  
  ci <- paste0("(", ndformat(fit$lower * scale_val, nd_prop), pct_sign, ", ",
               ndformat(fit$upper * scale_val, nd_prop), pct_sign, ")")
  sp <- paste0(ndformat(fit$mean * scale_val, nd_prop), pct_sign)
  
  has_se <- !is.na(fit$se)
  has_stat <- testyn_normal && !is.na(fit$statistic)
  has_pval <- testyn_normal && !is.na(fit$p.value)
  is_score <- fit$method == "wilson"
  
  # Correct N if missing values are not included in the count
  if (!miss_yn) nn <- valid_n
  
  # --- 2. BUILD THE SUMMARY TABLE DATA AND HTML STRINGS ---
  
  # Dynamically build table columns and headers
  dlist <- list(Variable = levelchosen, n = nn)
  col_headers <- c(variable, "N")
  
  if (miss_yn) {
    dlist$Mis <- mm
    col_headers <- c(col_headers, miss_text)
  }
  
  dlist$x <- xx
  dlist$Sp <- sp
  col_headers <- c(col_headers, "Event", "Sample p")
  
  if (has_se) {
    dlist$Se <- paste0(ndformat(fit$se * scale_val, nd_prop), pct_sign)
    col_headers <- c(col_headers, "SE Prop")
  }
  
  ci_header_name <- paste0(conf_normal * 100, "% CI for p<sup>1</sup>")
  dlist$Ci <- ci
  col_headers <- c(col_headers, ci_header_name)
  
  if (has_stat) {
    if (is_score) {
      dlist$ChiSq <- ndformat(fit$statistic^2, nd_cat)
      dlist$df <- 1
      col_headers <- c(col_headers, "&chi;<sup>2</sup>", "df")
    } else {
      dlist$Z <- ndformat(fit$statistic, nd_cat)
      col_headers <- c(col_headers, "Z-value")
    }
  }
  
  if (has_pval) {
    dlist$Pval <- pvformat(fit$p.value)
    col_headers <- c(col_headers, "P-value<sup>2</sup>")
  }
  
  dframe <- data.table::as.data.table(dlist)
  
  # Create the HTML string for the table caption
  caption_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Test for One Proportion</p>"
  )
  
  # Define method text using data.table::fcase
  metex <- data.table::fcase(
    fit$method == "exact", "Exact",
    fit$method == "agresti-coull", "Agresti-Coull",
    fit$method == "asymptotic", "Wald",
    fit$method == "wilson", "Wilson Score",
    default = fit$method
  )
  
  fn1 <- paste0("<i>Interval method: ", metex, "</i>")
  
  if (has_pval) {
    test_label <- data.table::fcase(
      fit$method == "exact", "Exact binomial test",
      fit$method == "asymptotic", "Normal approximation (Wald) z-test",
      fit$method == "wilson", "Score chi-squared test (without continuity correction)",
      default = "Hypothesis test"
    )
    
    h1_symbol <- data.table::fcase(
      alt_normal == "greater", "&gt; ",
      alt_normal == "less", "&lt; ",
      alt_normal == "two.sided", "&ne; "
    )
    
    fn2 <- paste0("<i>", test_label, "; H<sub>1</sub>: p ", h1_symbol, nh_normal, "</i>")
    footnotes_html <- c(fn1, fn2)
  } else {
    footnotes_html <- fn1
  }
  
  # --- 3. BUILD THE KABLEEXTRA TABLE ---
  
  table_out <- knitr::kable(
    as.data.frame(dframe),
    format = "html",
    align = "c",
    col.names = col_headers,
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
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 1px solid #666; border-top: 1px solid #ddd;"
    ) |>
    kableExtra::footnote(
      number = footnotes_html,
      escape = FALSE
    )
  
  list(table = table_out)
}