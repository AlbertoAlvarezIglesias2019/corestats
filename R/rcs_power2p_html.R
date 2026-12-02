#' @title Power and Sample Size Calculation for Two-Sample Proportion Test (HTML Table and Plot Data)
#'
#' @description
#' Calculates one of three quantities—sample size per group (\code{n}), group 2
#' proportion (\code{p2}), or \code{power}—for a **two-sample test of proportions**
#' using \code{\link[stats]{power.prop.test}}. Unlike standard power functions, this
#' function accepts **vectors** for input parameters and generates results for all
#' combinations. The primary output is a formatted HTML table, and the secondary
#' output is a data frame suitable for plotting power curves.
#'
#' @param solvefor A character string indicating the quantity to solve for. Must be one of
#'   \code{"n"}, \code{"p2"}, or \code{"power"}. The corresponding argument
#'   (\code{n}, \code{p2}, or \code{power}) is ignored internally when being solved for.
#' @param n A numeric vector of sample size(s) per group to use. Ignored if \code{solvefor = "n"}.
#' @param p1 A single numeric value for the proportion in group 1 (reference/baseline group).
#' @param p2 A numeric vector of expected proportion(s) in group 2. Ignored if \code{solvefor = "p2"}.
#' @param sig.level A single numeric value for the significance level (\eqn{\alpha}). Default is \code{0.05}.
#' @param power A numeric vector of desired statistical power values. Ignored if \code{solvefor = "power"}.
#' @param alt_ttest A character string specifying the alternative hypothesis. Must be one of
#'   \code{"two.sided"} (default), \code{"less"}, or \code{"greater"}.
#' @param font_size Numeric value specifying the font size (in pixels) for the HTML table. Default is \code{18}.
#' @param nd Integer specifying the number of decimal places passed to \code{ndformat}. Default is \code{1}.
#'
#' @return
#' A list containing two elements:
#' \itemize{
#'   \item \code{table_out}: An object of class \code{kableExtra::kbl}, which is an HTML table
#'     displaying the calculated results for all combinations of input parameters. The column
#'     corresponding to \code{solvefor} is highlighted in bold.
#'   \item \code{data_plot}: A data frame (\code{pocu}) containing the X and Y coordinates necessary
#'     to plot the power curve(s) for the calculated results with \code{ggplot2}.
#' }
#'
#' @details
#' The function uses the Cartesian product of the input vectors (via \code{expand.grid})
#' to calculate power, per-group sample size, or detectable group 2 proportion for every
#' possible combination.
#'
#' \strong{Note on \code{solvefor = "n"}}: The calculated per-group sample size (\code{Ss}) is
#' **rounded up** to the nearest whole number. When solving for \code{n}, the table includes
#' an \code{Actual Power} column showing the power achieved by using the rounded-up integer
#' sample size.
#'
#' The function relies on helper function \code{ndformat} and the \code{knitr} and
#' \code{kableExtra} packages.
#'
#' @examples
#' \dontrun{
#' # --- 1. Calculate Sample Size (n) per group ---
#' results_n <- rcs_power2p_html(
#'   solvefor = "n",
#'   p1 = 0.6,
#'   p2 = c(0.4, 0.5),
#'   sig.level = 0.05,
#'   power = c(0.80, 0.90),
#'   alt_ttest = "less",
#'   nd = 3
#' )
#' results_n$table_out
#'
#' # --- 2. Calculate Group 2 Proportion (p2) ---
#' results_p2 <- rcs_power2p_html(
#'   solvefor = "p2",
#'   n = c(50, 100),
#'   p1 = 0.2,
#'   sig.level = 0.05,
#'   power = 0.80,
#'   alt_ttest = "greater",
#'   nd = 3
#' )
#' results_p2$table_out
#'
#' # --- 3. Calculate Power for multiple N and p2 values ---
#' results_power <- rcs_power2p_html(
#'   solvefor = "power",
#'   n = c(50, 100),
#'   p1 = 0.2,
#'   p2 = c(0.3, 0.4),
#'   sig.level = 0.05,
#'   alt_ttest = "greater",
#'   nd = 3
#' )
#' results_power$table_out
#' }
#'
#' @seealso
#' \code{\link[stats]{power.prop.test}}, \code{\link[knitr]{kable}}, \code{\link[kableExtra]{kable_styling}}
#' @importFrom stats power.prop.test
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
#' @export
rcs_power2p_html <- function(solvefor = "n", n = NULL, p1, p2 = NULL, sig.level = 0.05,
                             power = NULL, alt_ttest = "two.sided", font_size = 18, nd = 1) {
  solvefor  <- match.arg(solvefor, c("n", "p2", "power"))
  alt_ttest <- match.arg(alt_ttest, c("two.sided", "less", "greater"))
  
  pointer <- switch(
    solvefor,
    n     = expand.grid(p2 = p2, power = power, KEEP.OUT.ATTRS = FALSE),
    p2    = expand.grid(n = n, power = power, KEEP.OUT.ATTRS = FALSE),
    power = expand.grid(n = n, p2 = p2, KEEP.OUT.ATTRS = FALSE)
  )
  
  alternative <- if (alt_ttest == "two.sided") "two.sided" else "one.sided"
  n_rows <- nrow(pointer)
  
  # --- 1. COMPUTE POWER / SAMPLE SIZE / P2 ---
  temp <- lapply(seq_len(n_rows), function(i) {
    n_i     <- if (solvefor == "n") NULL else pointer$n[i]
    p2_i    <- if (solvefor == "p2") NULL else pointer$p2[i]
    power_i <- if (solvefor == "power") NULL else pointer$power[i]
    
    fit <- stats::power.prop.test(
      n = n_i,
      p1 = p1,
      p2 = p2_i,
      sig.level = sig.level,
      power = power_i,
      alternative = alternative,
      strict = TRUE
    )
    
    ss_ceil <- ceiling(fit$n)
    
    if (solvefor == "n") {
      fittp <- stats::power.prop.test(
        n = ss_ceil,
        p1 = p1,
        p2 = p2_i,
        sig.level = sig.level,
        power = NULL,
        alternative = alternative,
        strict = TRUE
      )
      actual_p <- ndformat(fittp$power, nd)
    } else {
      actual_p <- NA
    }
    
    data.frame(
      p1 = fit$p1,
      p2 = fit$p2,
      Ss = ss_ceil,
      TargetP = fit$power,
      ActualP = actual_p,
      stringsAsFactors = FALSE
    )
  })
  
  dframe <- do.call(rbind, temp)
  dframe <- dframe[order(-dframe$Ss), , drop = FALSE]
  rownames(dframe) <- NULL
  
  # --- 2. FORMAT HTML DISPLAY TABLE ---
  dafra <- dframe
  if (solvefor == "p2") dafra$p2 <- ndformat(dafra$p2, nd)
  if (solvefor == "power") dafra$TargetP <- ndformat(dafra$TargetP, nd)
  
  col_headers_html <- c("Prop group 1", "Prop group 2", "Sample Size", "Target Power", "Actual Power")
  
  if (solvefor != "n") {
    dafra$ActualP <- NULL
    col_headers_html <- col_headers_html[1:4]
  }
  
  caption_html <- sprintf(
    "<p style='text-align: left; margin-left: 0; font-size: %spx; color: maroon; font-weight: bold;'>Results</p>",
    font_size + 2
  )
  
  fn2 <- switch(
    alt_ttest,
    greater   = "Testing p<sub>1</sub> = p<sub>2</sub> (versus p<sub>1</sub> &gt; p<sub>2</sub>)",
    less      = "Testing p<sub>1</sub> = p<sub>2</sub> (versus p<sub>1</sub> &lt; p<sub>2</sub>)",
    two.sided = "Testing p<sub>1</sub> = p<sub>2</sub> (versus p<sub>1</sub> &ne; p<sub>2</sub>)"
  )
  
  footnotes_html <- sprintf(
    "<i>%s</i>",
    c(
      "<span style='color: purple; font-weight: bold;'>The sample size is for each group</span>",
      "Test for two proportions",
      fn2,
      paste0("Calculating power for p<sub>1</sub> = ", dafra$p1[1L]),
      paste0("&alpha; = ", sig.level)
    )
  )
  
  pico <- switch(solvefor, p2 = 2L, n = 3L, power = 4L)
  
  table_out <- knitr::kable(
    dafra,
    format = "html",
    align = "c",
    col.names = col_headers_html,
    caption = caption_html,
    escape = FALSE
  )
  table_out <- kableExtra::kable_styling(
    table_out,
    full_width = FALSE,
    position = "left",
    font_size = font_size
  )
  table_out <- kableExtra::column_spec(
    table_out,
    column = seq_len(ncol(dafra)),
    border_left = "1px solid #ddd",
    border_right = "1px solid #ddd",
    extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
  )
  table_out <- kableExtra::column_spec(
    table_out,
    column = pico,
    bold = TRUE
  )
  table_out <- kableExtra::row_spec(
    table_out,
    row = 0,
    bold = TRUE,
    extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
  )
  table_out <- kableExtra::row_spec(
    table_out,
    row = nrow(dafra),
    extra_css = "border-bottom: 2px solid #666;"
  )
  table_out <- kableExtra::footnote(
    table_out,
    general = footnotes_html,
    escape = FALSE,
    general_title = ""
  )
  
  # --- 3. GENERATE POWER CURVE DATA ---
  p1_num   <- as.numeric(dframe$p1)
  p2_num   <- as.numeric(dframe$p2)
  diff_num <- abs(p2_num - p1_num)
  
  rangemin <- switch(
    alt_ttest,
    greater   = p1_num,
    less      = p2_num,
    two.sided = p1_num - diff_num
  )
  rangemax <- switch(
    alt_ttest,
    greater   = p2_num,
    less      = p1_num,
    two.sided = p1_num + diff_num
  )
  extra <- (rangemax - rangemin) / 10
  
  if (alt_ttest %in% c("less", "two.sided")) rangemin <- pmax(0, rangemin - extra)
  if (alt_ttest %in% c("greater", "two.sided")) rangemax <- pmin(1, rangemax + extra)
  
  curve_list <- lapply(seq_len(n_rows), function(i) {
    prop_range <- seq(rangemin[i], rangemax[i], length.out = 300L)
    power_values <- vapply(prop_range, function(d) {
      stats::power.prop.test(
        n = dframe$Ss[i],
        p1 = p1_num[i],
        p2 = d,
        sig.level = sig.level,
        power = NULL,
        alternative = alternative,
        strict = TRUE
      )$power
    }, numeric(1L))
    
    tp <- if (solvefor == "n") dframe$ActualP[i] else dframe$TargetP[i]
    
    data.frame(
      p1 = dframe$p1[i],
      p2 = dframe$p2[i],
      Ss = dframe$Ss[i],
      TargetP = dframe$TargetP[i],
      X = prop_range,
      Y = power_values,
      alt_ttest = alt_ttest,
      alpha = sig.level,
      ActualP = tp,
      stringsAsFactors = FALSE
    )
  })
  
  pocu <- do.call(rbind, curve_list)
  
  list(table_out = table_out, data_plot = pocu)
}