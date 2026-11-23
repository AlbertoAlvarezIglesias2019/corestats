#' @title Generate Minitab-Style 4-in-1 Diagnostic Plots for Linear Regression (Pure ggplot2)
#'
#' @description Fits a linear regression model and generates a Minitab-inspired 2x2
#' diagnostic plot layout (Normal Probability Plot, Versus Fits, Histogram, and
#' Versus Order) with individual x- and y-axis titles per panel using only `ggplot2`
#' and `data.table`, annotated with Shapiro-Wilk normality and studentized
#' Breusch-Pagan homoscedasticity test results.
#'
#' @param data A data frame or `data.table` containing the variables in the model.
#' @param modelFormula A formula object or a character string representing a valid R model formula
#'   (e.g., `gamble ~ sex + status + income + verbal` or `"mpg ~ wt + hp"`).
#'
#' @return A single `ggplot` object containing the 2x2 Minitab-style residual diagnostic
#'   plots with statistical test results annotated in the subtitle.
#'
#' @references
#' \itemize{
#'   \item Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). \emph{Biometrika}, 52(3/4), 591-611.
#'   \item Breusch, T. S., & Pagan, A. R. (1979). A simple test for heteroscedasticity and random coefficient variation. \emph{Econometrica}, 47(5), 1287-1294.
#'   \item Koenker, R. (1981). A note on studentizing a test for heteroscedasticity. \emph{Journal of Econometrics}, 17(1), 107-112.
#' }
#'
#' @seealso \code{\link[stats]{lm}}, \code{\link[stats]{shapiro.test}}
#'
#' @examples
#' reg_plot <- rcs_regression_residuals(
#'   data = mtcars,
#'   modelFormula = mpg ~ wt + hp
#' )
#' print(reg_plot)
#' @export
rcs_regression_residuals <- function(data, modelFormula) {
  
  # Ensure input is a data.table
  dt <- data.table::as.data.table(data)
  
  # Parse formula and extract response variable name for Minitab-style title
  formu <- stats::as.formula(modelFormula)
  response_name <- as.character(formu[[2]])
  
  # Fit linear model
  lm_object <- stats::lm(formu, data = dt)
  
  # Extract fitted values, raw residuals, and studentized residuals
  fitted_val <- stats::fitted(lm_object)
  raw_resid  <- stats::residuals(lm_object)
  stud_resid <- stats::rstudent(lm_object)
  n <- length(raw_resid)
  
  # 1. Shapiro-Wilk Test for Normality
  shapiro_test <- stats::shapiro.test(stud_resid)
  
  # 2. Studentized Breusch-Pagan Test (Koenker variant) for Homoscedasticity using base R
  X <- stats::model.matrix(lm_object)
  u_sq <- raw_resid^2
  w <- u_sq - mean(u_sq)
  bp_fit <- stats::lm.fit(x = X, y = w)
  bp_stat <- n * (1 - sum(bp_fit$residuals^2) / sum(w^2))
  bp_df <- ncol(X) - 1
  bp_pval_val <- stats::pchisq(bp_stat, df = bp_df, lower.tail = FALSE)
  
  # Interpretations matching your ANOVA convention
  interpretation_shapi <- ifelse(
    shapiro_test$p.value > 0.05,
    "(Residuals may be normal)",
    "(Residuals likely not normal)"
  )
  
  interpretation_bp <- ifelse(
    bp_pval_val > 0.05,
    "(Homoscedasticity likely holds)",
    "(Heteroscedasticity likely present)"
  )
  
  # Format p-values using your existing helper
  shapiro_pval <- pvformat(shapiro_test$p.value)
  bp_pval      <- pvformat(bp_pval_val)
  
  # Panel labels in Minitab 2x2 order
  panel_levels <- c(
    "Normal Probability Plot",
    "Versus Fits",
    "Histogram",
    "Versus Order"
  )
  
  # --- Prepare data for each panel ---
  
  # 1. Normal Probability Plot (Blom's plotting positions, Residual on X, Percent on Y)
  sorted_res <- sort(raw_resid)
  probs      <- (seq_len(n) - 0.375) / (n + 0.25)
  z_scores   <- stats::qnorm(probs)
  
  y_q <- stats::quantile(sorted_res, c(0.25, 0.75), names = FALSE)
  x_q <- stats::qnorm(c(0.25, 0.75))
  npp_slope     <- diff(y_q) / diff(x_q)
  npp_intercept <- y_q[1] - npp_slope * x_q[1]
  
  npp_dt <- data.table::data.table(
    panel = factor("Normal Probability Plot", levels = panel_levels),
    x     = sorted_res,
    y     = z_scores
  )
  
  pct_breaks <- c(0.01, 0.10, 0.50, 0.90, 0.99)
  z_breaks   <- stats::qnorm(pct_breaks)
  npp_anchor_dt <- data.table::data.table(
    panel = factor("Normal Probability Plot", levels = panel_levels),
    x     = rep(mean(sorted_res), length(z_breaks)),
    y     = z_breaks
  )
  
  npp_line_dt <- data.table::data.table(
    panel = factor("Normal Probability Plot", levels = panel_levels),
    x     = range(sorted_res),
    y     = (range(sorted_res) - npp_intercept) / npp_slope
  )
  
  # 2. Versus Fits
  fits_dt <- data.table::data.table(
    panel = factor("Versus Fits", levels = panel_levels),
    x     = fitted_val,
    y     = raw_resid
  )
  
  # 3. Histogram
  h_obj <- graphics::hist(raw_resid, breaks = 10, plot = FALSE)
  hist_dt <- data.table::data.table(
    panel = factor("Histogram", levels = panel_levels),
    xmin  = h_obj$breaks[-length(h_obj$breaks)],
    xmax  = h_obj$breaks[-1],
    ymin  = 0,
    ymax  = h_obj$counts
  )
  
  # 4. Versus Order
  order_dt <- data.table::data.table(
    panel = factor("Versus Order", levels = panel_levels),
    x     = seq_len(n),
    y     = raw_resid
  )
  
  # Zero horizontal reference lines for Versus Fits and Versus Order
  hline_dt <- data.table::data.table(
    panel = factor(c("Versus Fits", "Versus Order"), levels = panel_levels),
    yintercept = 0
  )
  
  # Combined point data
  points_dt <- data.table::rbindlist(list(npp_dt, fits_dt, order_dt))
  
  # Per-panel axis labels positioned outside each panel's axes
  axis_label_dt <- data.table::data.table(
    panel = factor(panel_levels, levels = panel_levels),
    xlab  = c("Residual", "Fitted Value", "Residual", "Observation Order"),
    ylab  = c("Percent", "Residual", "Frequency", "Residual")
  )
  
  minitab_blue <- "#164B9E"
  minitab_fill <- "#7DA2D6"
  
  # Build single pure-ggplot2 object
  p <- ggplot2::ggplot() +
    ggplot2::geom_blank(
      data = npp_anchor_dt,
      ggplot2::aes(x = x, y = y)
    ) +
    ggplot2::geom_hline(
      data = hline_dt,
      ggplot2::aes(yintercept = yintercept),
      linetype = "dashed",
      color = "#8C8C8C",
      linewidth = 0.5
    ) +
    ggplot2::geom_line(
      data = npp_line_dt,
      ggplot2::aes(x = x, y = y),
      color = "#8B1A1A",
      linewidth = 0.6
    ) +
    ggplot2::geom_rect(
      data = hist_dt,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      fill = minitab_fill,
      color = "#4D4D4D",
      linewidth = 0.4
    ) +
    ggplot2::geom_line(
      data = order_dt,
      ggplot2::aes(x = x, y = y),
      color = minitab_blue,
      linewidth = 0.5
    ) +
    ggplot2::geom_point(
      data = points_dt,
      ggplot2::aes(x = x, y = y),
      color = minitab_blue,
      size = 2.4
    ) +
    # Per-panel X-axis titles placed below each panel's x-axis ticks
    ggplot2::geom_text(
      data = axis_label_dt,
      ggplot2::aes(x = I(0.5), y = I(0), label = xlab),
      vjust = 3.3,
      size = 5.5,
      fontface = "bold",
      color = "black"
    ) +
    # Per-panel Y-axis titles placed to the left of each panel's y-axis ticks
    ggplot2::geom_text(
      data = axis_label_dt,
      ggplot2::aes(x = I(0), y = I(0.5), label = ylab),
      angle = 90,
      vjust = -3.3,
      size = 4.3,
      fontface = "bold",
      color = "black"
    ) +
    ggplot2::facet_wrap(~ panel, scales = "free", ncol = 2) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::scale_y_continuous(
      labels = function(breaks) {
        if (length(breaks) > 0 && all(abs(breaks) <= 3.5, na.rm = TRUE) && any(breaks < -1.2, na.rm = TRUE)) {
          pcts <- round(stats::pnorm(breaks) * 100)
          return(as.character(pcts))
        }
        return(as.character(breaks))
      }
    ) +
    ggplot2::labs(
      title = paste("Residual Plots for", response_name),
      subtitle = paste(
        "Normality (Shapiro-Wilk): p =", shapiro_pval, interpretation_shapi,
        "\nHomoscedasticity (Breusch-Pagan): p =", bp_pval, interpretation_bp
      ),
      x = NULL,
      y = NULL
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "#E5E5E5", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = "#7F7F7F", linewidth = 0.6),
      panel.grid.major = ggplot2::element_line(color = "#E0E0E0", linetype = "dashed", linewidth = 0.4),
      panel.grid.minor = ggplot2::element_blank(),
      strip.background = ggplot2::element_rect(fill = "#E5E5E5", color = NA),
      strip.text       = ggplot2::element_text(size = 16, face = "bold", color = "black"),
      plot.title       = ggplot2::element_text(size = 22, face = "bold", hjust = 0.5, margin = ggplot2::margin(t = 8, b = 5)),
      plot.subtitle    = ggplot2::element_text(size = 17, hjust = 0.5, margin = ggplot2::margin(b = 10)),
      axis.text        = ggplot2::element_text(size = 14, color = "black"),
      panel.spacing.x  = ggplot2::unit(3.2, "lines"),
      panel.spacing.y  = ggplot2::unit(2.9, "lines"),
      plot.margin      = ggplot2::margin(t = 12, r = 18, b = 34, l = 36)
    )
  
  return(p)
}

