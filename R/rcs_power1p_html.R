#' @title Power and Sample Size Calculation for One-Sample Proportion Test
#' @description Calculates sample size (\code{n}), alternative proportion (\code{p2}),
#'   or statistical power for a one-sample proportion test using the normal approximation
#'   method. Handles vectors of input parameters (\code{n}, \code{p2}, \code{power}) and
#'   formats the results as a customizable HTML table along with data for power curve plots.
#'
#' @param solvefor A character string specifying the parameter to solve for.
#'   Must be one of \code{"n"} (sample size), \code{"p2"} (alternative proportion),
#'   or \code{"power"} (test power). Defaults to \code{"n"}.
#' @param n Numeric vector of sample size(s). Required if \code{solvefor} is
#'   \code{"power"} or \code{"p2"}. Defaults to \code{NULL}.
#' @param p1 Numeric value specifying the proportion under the null hypothesis (\eqn{p_0}).
#'   Must be strictly between 0 and 1.
#' @param p2 Numeric vector of proportion(s) under the alternative hypothesis (\eqn{p_a}).
#'   Required if \code{solvefor} is \code{"n"} or \code{"power"}. Defaults to \code{NULL}.
#' @param sig.level Numeric value specifying the significance level (Type I error rate, \eqn{\alpha}).
#' @param power Numeric vector of target statistical power (\eqn{1 - \beta}).
#'   Required if \code{solvefor} is \code{"n"} or \code{"p2"}. Defaults to \code{NULL}.
#' @param alt_test A character string specifying the alternative hypothesis direction.
#'   Must be one of \code{"two.sided"} (default), \code{"greater"}, or \code{"less"}.
#' @param font_size An integer specifying the font size for the output HTML table.
#'   Defaults to 16.
#' @param nd_num An integer specifying the number of decimal places for rounding numeric
#'   output. Defaults to 3.
#'
#' @return A list containing two elements:
#'   \item{table_out}{A \code{kableExtra} HTML table object with the power analysis results.}
#'   \item{data_plot}{A \code{data.table} containing coordinates (\code{X}, \code{Y}) and
#'     metadata to generate power curve plots.}
#'
#' @details When \code{solvefor = "n"}, the calculated sample size is rounded up via
#'   \code{ceiling()} to guarantee at least the target power, and \code{ActualP} reports
#'   the exact power achieved at that integer sample size. Relying on \code{data.table}
#'   eliminates external tidyverse dependencies and minimizes memory allocations.
#'
#' @seealso \code{\link{one_prop_power_calculator}}, \code{\link[knitr]{kable}},
#'   \code{\link[kableExtra]{kable_styling}}
#'
#' @importFrom data.table CJ rbindlist setorder fcase copy
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
#' @export
#'
#' @examples
#' # Example 1: Solve for Sample Size (n)
#' res_n <- rcs_power1p_html(
#'   solvefor = "n",
#'   p1 = 0.2,
#'   p2 = c(0.3, 0.4),
#'   sig.level = 0.05,
#'   power = 0.8,
#'   alt_test = "two.sided",
#'   nd_num = 3
#' )
#' res_n$table_out
#'
#' # Example 2: Solve for Power
#' res_pwr <- rcs_power1p_html(
#'   solvefor = "power",
#'   n = c(50, 100),
#'   p1 = 0.2,
#'   p2 = 0.3,
#'   sig.level = 0.05,
#'   alt_test = "greater",
#'   nd_num = 3
#' )
#' res_pwr$table_out

rcs_power1p_html <- function(solvefor = "n", n = NULL, p1, p2 = NULL, sig.level, power = NULL,
                             alt_test = "two.sided", font_size = 16, nd_num = 3) {
  
  # =========================================================================
  # 1. BUILD PARAMETER GRID & COMPUTE POWER / SAMPLE SIZE
  # =========================================================================
  
  # Omit the solved parameter so indexing pointer$<col>[i] evaluates to NULL
  pointer <- switch(solvefor,
                    "n"     = data.table::CJ(p_alt = p2, power = power, sorted = FALSE),
                    "p2"    = data.table::CJ(n = n, power = power, sorted = FALSE),
                    "power" = data.table::CJ(n = n, p_alt = p2, sorted = FALSE)
  )
  
  n_grid <- nrow(pointer)
  res_list <- vector("list", n_grid)
  
  for (i in seq_len(n_grid)) {
    fit <- one_prop_power_calculator(
      n = pointer$n[i],
      p_null = p1,
      p_alt = pointer$p_alt[i],
      alpha = sig.level,
      power = pointer$power[i],
      alternative = alt_test
    )
    
    ss_ceil <- ceiling(fit$n)
    
    if (solvefor == "n") {
      fittp <- one_prop_power_calculator(
        n = ss_ceil,
        p_null = p1,
        p_alt = pointer$p_alt[i],
        alpha = sig.level,
        power = NULL,
        alternative = alt_test
      )
      actual_p <- ndformat(fittp$power, nd_num)
    } else {
      actual_p <- NA_character_
    }
    
    res_list[[i]] <- list(
      p1      = fit$p_null,
      p2      = fit$p_alt,
      Ss      = ss_ceil,
      TargetP = fit$power,
      ActualP = actual_p
    )
  }
  
  dframe <- data.table::rbindlist(res_list)
  data.table::setorder(dframe, -Ss)
  
  # =========================================================================
  # 2. FORMAT DISPLAY TABLE & KABLEEXTRA STYLING
  # =========================================================================
  
  dafra <- data.table::copy(dframe)
  
  if (solvefor == "p2") {
    dafra[, p2 := ndformat(p2, nd_num)]
  } else if (solvefor == "power") {
    dafra[, TargetP := ndformat(TargetP, nd_num)]
  }
  
  col_headers_html <- c(
    "Prop null (p<sub>0</sub>)",
    "Prop alternative (p<sub>a</sub>)",
    "Sample Size",
    "Target Power",
    "Actual Power"
  )
  
  if (solvefor != "n") {
    dafra[, ActualP := NULL]
    col_headers_html <- col_headers_html[col_headers_html != "Actual Power"]
  }
  
  caption_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Results</p>"
  )
  
  fn1 <- "<i>Test for One proportion</i>"
  fn2_body <- data.table::fcase(
    alt_test == "greater", "Testing p = p<sub>0</sub> (versus p &gt; p<sub>0</sub>)",
    alt_test == "less",    "Testing p = p<sub>0</sub> (versus p &lt; p<sub>0</sub>)",
    default =              "Testing p = p<sub>0</sub> (versus p &ne; p<sub>0</sub>)"
  )
  fn2 <- paste0("<i>", fn2_body, "</i>")
  fn3 <- "<i>Calculating power for p<sub>a</sub></i>"
  fn4 <- paste0("<i>&alpha; = ", sig.level, "</i>")
  footnotes_html <- c(fn1, fn2, fn3, fn4)
  
  pico <- switch(solvefor, "n" = 3L, "p2" = 2L, "power" = 4L)
  
  table_out <- knitr::kable(
    dafra,
    format = "html",
    align = "c",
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
      column = seq_len(ncol(dafra)),
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(
      column = pico,
      bold = TRUE
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = nrow(dafra),
      extra_css = "border-bottom: 2px solid #666;"
    ) |>
    kableExtra::footnote(
      general = footnotes_html,
      escape = FALSE,
      general_title = ""
    )
  
  # =========================================================================
  # 3. GENERATE POWER CURVE COORDINATES
  # =========================================================================
  
  dframe[, `:=`(
    p1_num = as.numeric(p1),
    p2_num = as.numeric(p2)
  )]
  
  dframe[, `:=`(
    rangemin = switch(alt_test,
                      "greater"   = p1_num,
                      "less"      = p2_num,
                      "two.sided" = p1_num - abs(p2_num - p1_num)
    ),
    rangemax = switch(alt_test,
                      "greater"   = p2_num,
                      "less"      = p1_num,
                      "two.sided" = p1_num + abs(p2_num - p1_num)
    )
  )]
  
  dframe[, extra := (rangemax - rangemin) / 10]
  
  if (alt_test == "greater") {
    dframe[, rangemax := rangemax + extra]
  } else if (alt_test == "less") {
    dframe[, rangemin := rangemin - extra]
  } else {
    dframe[, `:=`(rangemin = rangemin - extra, rangemax = rangemax + extra)]
  }
  
  dframe[, `:=`(
    rangemin = pmax(rangemin, 1e-6),
    rangemax = pmin(rangemax, 1 - 1e-6)
  )]
  
  n_curves <- nrow(dframe)
  plot_list <- vector("list", n_curves)
  
  for (i in seq_len(n_curves)) {
    delta_range <- seq(dframe$rangemin[i], dframe$rangemax[i], length.out = 300L)
    
    # Vectorized power evaluation across all 300 points
    power_values <- one_prop_power_calculator(
      n = dframe$Ss[i],
      p_null = dframe$p1[i],
      p_alt = delta_range,
      alpha = sig.level,
      power = NULL,
      alternative = alt_test
    )$power
    
    tp <- if (solvefor == "n") dframe$ActualP[i] else dframe$TargetP[i]
    
    plot_list[[i]] <- list(
      p1        = dframe$p1[i],
      p2        = dframe$p2[i],
      Ss        = dframe$Ss[i],
      TargetP   = dframe$TargetP[i],
      X         = delta_range,
      Y         = power_values,
      alt_test  = alt_test,
      alpha     = sig.level,
      ActualP   = tp
    )
  }
  
  pocu <- data.table::rbindlist(plot_list)
  
  list(table_out = table_out, data_plot = pocu)
}