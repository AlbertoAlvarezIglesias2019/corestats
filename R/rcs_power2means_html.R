#' @title Power and Sample Size Calculation for Two-Sample t-Test (HTML Table and Plot Data)
#'
#' @description
#' Calculates one of three quantities—sample size per group (\code{n}), minimum detectable
#' difference (\code{delta}), or \code{power}—for a **two-sample t-test** using
#' \code{\link[stats]{power.t.test}}. Unlike standard power functions, this function accepts
#' **vectors** for input parameters and generates results for all combinations.
#' The primary output is a formatted HTML table, and the secondary output is a data frame
#' suitable for plotting power curves.
#'
#' @param solvefor A character string indicating the quantity to solve for. Must be one of
#'   \code{"n"}, \code{"delta"}, or \code{"power"}. The corresponding argument
#'   (\code{n}, \code{delta}, or \code{power}) is ignored internally when being solved for.
#' @param n A numeric vector of sample size(s) per group to use. Ignored if \code{solvefor = "n"}.
#' @param delta A numeric vector of expected difference(s) in means (\eqn{|\mu_1 - \mu_2|}).
#'   Ignored if \code{solvefor = "delta"}.
#' @param sd A single numeric value for the assumed common population standard deviation.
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
#' to calculate power, per-group sample size, or minimum detectable difference for every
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
#' # --- 1. Calculate Sample Size (n) per group for multiple Delta and Power values ---
#' results_n <- rcs_power2means_html(
#'   solvefor = "n",
#'   delta = c(5, 10),
#'   sd = 20,
#'   sig.level = 0.05,
#'   power = c(0.80, 0.90),
#'   alt_ttest = "two.sided",
#'   nd = 3
#' )
#' results_n$table_out
#'
#' # --- 2. Calculate Minimum Detectable Difference (Delta) ---
#' results_delta <- rcs_power2means_html(
#'   solvefor = "delta",
#'   n = c(20, 50),
#'   sd = 1.2,
#'   sig.level = 0.05,
#'   power = 0.90,
#'   alt_ttest = "less"
#' )
#' results_delta$table_out
#'
#' # --- 3. Calculate Power for multiple N and Delta values ---
#' results_power <- rcs_power2means_html(
#'   solvefor = "power",
#'   n = c(30, 60),
#'   delta = c(0.4, 0.8),
#'   sd = 1,
#'   sig.level = 0.05,
#'   alt_ttest = "greater"
#' )
#' results_power$table_out
#' }
#'
#' @seealso
#' \code{\link[stats]{power.t.test}}, \code{\link[knitr]{kable}}, \code{\link[kableExtra]{kable_styling}}
#' @importFrom stats power.t.test
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
#' @export
rcs_power2means_html <- function(solvefor = "n", n = NULL, delta = NULL, sd, sig.level = 0.05,
                                 power = NULL, alt_ttest = "two.sided", font_size = 18, nd = 1) {
  solvefor  <- match.arg(solvefor, c("n", "delta", "power"))
  alt_ttest <- match.arg(alt_ttest, c("two.sided", "less", "greater"))
  
  pointer <- switch(
    solvefor,
    n     = expand.grid(delta = delta, power = power, KEEP.OUT.ATTRS = FALSE),
    delta = expand.grid(n = n, power = power, KEEP.OUT.ATTRS = FALSE),
    power = expand.grid(n = n, delta = delta, KEEP.OUT.ATTRS = FALSE)
  )
  
  alternative <- if (alt_ttest == "two.sided") "two.sided" else "one.sided"
  n_rows <- nrow(pointer)
  
  # --- 1. COMPUTE POWER / SAMPLE SIZE / DELTA ---
  temp <- lapply(seq_len(n_rows), function(i) {
    n_i     <- if (solvefor == "n") NULL else pointer$n[i]
    delta_i <- if (solvefor == "delta") NULL else pointer$delta[i]
    power_i <- if (solvefor == "power") NULL else pointer$power[i]
    
    fit <- stats::power.t.test(
      n = n_i,
      delta = delta_i,
      sd = sd,
      sig.level = sig.level,
      power = power_i,
      type = "two.sample",
      alternative = alternative,
      strict = TRUE
    )
    
    ss_ceil <- ceiling(fit$n)
    
    if (solvefor == "n") {
      fittp <- stats::power.t.test(
        n = ss_ceil,
        delta = delta_i,
        sd = sd,
        sig.level = sig.level,
        power = NULL,
        type = "two.sample",
        alternative = alternative,
        strict = TRUE
      )
      actual_p <- ndformat(fittp$power, nd)
    } else {
      actual_p <- NA
    }
    
    data.frame(
      Diff = fit$delta,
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
  if (solvefor == "delta") dafra$Diff <- ndformat(dafra$Diff, nd)
  if (solvefor == "power") dafra$TargetP <- ndformat(dafra$TargetP, nd)
  
  if (alt_ttest == "two.sided") {
    dafra$Diff <- paste0("&plusmn;", dafra$Diff)
  } else if (alt_ttest == "less") {
    dafra$Diff <- paste0("-", dafra$Diff)
  }
  
  col_headers_html <- c("Difference", "Sample Size", "Target Power", "Actual Power")
  
  if (solvefor != "n") {
    dafra$ActualP <- NULL
    col_headers_html <- col_headers_html[1:3]
  }
  
  caption_html <- sprintf(
    "<p style='text-align: left; margin-left: 0; font-size: %spx; color: maroon; font-weight: bold;'>Results</p>",
    font_size + 2
  )
  
  fn2 <- switch(
    alt_ttest,
    greater   = "Testing &mu;<sub>1</sub> &le; &mu;<sub>2</sub> (versus &mu;<sub>1</sub> &gt; &mu;<sub>2</sub>)",
    less      = "Testing &mu;<sub>1</sub> &ge; &mu;<sub>2</sub> (versus &mu;<sub>1</sub> &lt; &mu;<sub>2</sub>)",
    two.sided = "Testing &mu;<sub>1</sub> = &mu;<sub>2</sub> (versus &mu;<sub>1</sub> &ne; &mu;<sub>2</sub>)"
  )
  
  fn3 <- switch(
    alt_ttest,
    greater   = "Calculating power for &mu;<sub>1</sub> = &mu;<sub>2</sub> + difference",
    less      = "Calculating power for &mu;<sub>1</sub> = &mu;<sub>2</sub> - difference",
    two.sided = "Calculating power for &mu;<sub>1</sub> = &mu;<sub>2</sub> &plusmn; difference"
  )
  
  footnotes_html <- sprintf(
    "<i>%s</i>",
    c(
      "<span style='color: purple; font-weight: bold;'>The sample size is for each group</span>",
      "Two-Sample t Test",
      fn2,
      fn3,
      paste0("&alpha; = ", sig.level),
      paste0("Assumed standard deviation = ", sd)
    )
  )
  
  pico <- switch(solvefor, delta = 1L, n = 2L, power = 3L)
  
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
  diff_num <- as.numeric(dframe$Diff)
  rangemin <- if (alt_ttest == "greater") rep(0, n_rows) else -diff_num
  rangemax <- if (alt_ttest == "less") rep(0, n_rows) else diff_num
  extra    <- (rangemax - rangemin) / 10
  
  if (alt_ttest %in% c("less", "two.sided")) rangemin <- rangemin - extra
  if (alt_ttest %in% c("greater", "two.sided")) rangemax <- rangemax + extra
  
  curve_list <- lapply(seq_len(n_rows), function(i) {
    delta_range <- seq(rangemin[i], rangemax[i], length.out = 300L)
    power_values <- vapply(delta_range, function(d) {
      stats::power.t.test(
        n = dframe$Ss[i],
        delta = abs(d),
        sd = sd,
        sig.level = sig.level,
        power = NULL,
        type = "two.sample",
        alternative = alternative,
        strict = TRUE
      )$power
    }, numeric(1L))
    
    tp <- if (solvefor == "n") dframe$ActualP[i] else dframe$TargetP[i]
    diff_label <- if (alt_ttest == "less") paste0("-", dframe$Diff[i]) else dframe$Diff[i]
    
    data.frame(
      Diff = diff_label,
      Ss = dframe$Ss[i],
      TargetP = dframe$TargetP[i],
      X = delta_range,
      Y = power_values,
      alt_ttest = alt_ttest,
      alpha = sig.level,
      sd = sd,
      ActualP = tp,
      stringsAsFactors = FALSE
    )
  })
  
  pocu <- do.call(rbind, curve_list)
  
  list(table_out = table_out, data_plot = pocu)
}