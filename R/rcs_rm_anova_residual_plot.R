#' @title Generate Diagnostic Plots for Repeated-Measures ANOVA Assumptions
#'
#' @description This function performs diagnostic tests for a one-way or two-way
#'   repeated-measures ANOVA, checking for normality of within-subject studentized residuals
#'   (Shapiro-Wilk test) and homogeneity of error variances across conditions/groups
#'   (median-centered Brown-Forsythe Levene's test) using base R and `data.table` (no `car`
#'   package). It generates a combined plot featuring a histogram and a QQ plot of the
#'   studentized residuals, with the test results annotated in the subtitle.
#'
#' @param data A `data.frame` or `data.table` containing the variables.
#' @param variable A character string specifying the name of the dependent variable
#'   (the continuous variable).
#' @param by A character string specifying the name of the categorical within-subject
#'   variable (e.g., time point or condition).
#' @param subject_id A character string specifying the name of the subject/patient ID
#'   variable identifying repeated observations from the same individual.
#' @param group An optional character string specifying a between-subjects grouping
#'   variable (e.g., `"Treatment"` or `"Diet"`). Default is `NULL`.
#' @param bins An integer specifying the number of histogram bins. Defaults to `10`.
#'
#' @return A `patchwork` object containing the combined histogram and QQ plot of the
#'   within-subject studentized residuals, with statistical test results in the subtitle.
#'
#' @references
#' \itemize{
#'   \item Shapiro, S. S., & Wilk, M. B. (1965). An analysis of variance test for normality (complete samples). \emph{Biometrika}, 52(3/4), 591-611.
#'   \item Levene, H. (1960). Robust tests for equality of variances. In I. Olkin (Ed.), \emph{Contributions to Probability and Statistics}. Stanford University Press.
#'   \item Brown, M. B., & Forsythe, A. B. (1974). Robust tests for the equality of variances. \emph{Journal of the American Statistical Association}, 69(346), 364-367.
#' }
#'
#' @seealso \code{\link[stats]{aov}}, \code{\link[stats]{rstudent}}, \code{\link[stats]{shapiro.test}}
#' @importFrom stats aov rstudent resid shapiro.test anova lm median complete.cases
#' @importFrom data.table as.data.table
#' @importFrom ggplot2 ggplot aes geom_histogram geom_qq geom_qq_line labs theme_minimal theme_void theme element_text margin
#' @importFrom patchwork wrap_plots
#'
#' @examples
#' data(ChickWeight)
#' cw_sub <- subset(ChickWeight, Time %in% c(0, 4, 8, 12))
#' cw_sub$Time <- as.factor(cw_sub$Time)
#'
#' # 1. Diagnostic plots for one-way repeated-measures ANOVA (without groups)
#' rm_diag_1way <- rcs_rm_anova_residual_plot(
#'   data = cw_sub,
#'   variable = "weight",
#'   by = "Time",
#'   subject_id = "Chick"
#' )
#' print(rm_diag_1way)
#'
#' # 2. Diagnostic plots for two-way repeated-measures ANOVA (with Diet groups)
#' rm_diag_2way <- rcs_rm_anova_residual_plot(
#'   data = cw_sub,
#'   variable = "weight",
#'   by = "Time",
#'   subject_id = "Chick",
#'   group = "Diet"
#' )
#' print(rm_diag_2way)
#'
#' @export
rcs_rm_anova_residual_plot <- function(data, variable, by, subject_id, group = NULL, bins = 10) {
  
  # --- 1. PREPARE DATA AND CHECK SIZES ---
  if (is.null(data) ||
      is.null(variable)   || length(variable)   == 0 || !nzchar(as.character(variable[1])) ||
      is.null(by)         || length(by)         == 0 || !nzchar(as.character(by[1])) ||
      is.null(subject_id) || length(subject_id) == 0 || !nzchar(as.character(subject_id[1]))) {
    return(NULL)
  }
  
  variable   <- as.character(variable[1])
  by         <- as.character(by[1])
  subject_id <- as.character(subject_id[1])
  has_group  <- !is.null(group) && length(group) > 0 && nzchar(as.character(group[1]))
  if (has_group) group <- as.character(group[1])
  
  dt <- data.table::copy(data.table::as.data.table(data))
  
  req_cols <- c(variable, by, subject_id, if (has_group) group)
  if (!all(req_cols %in% names(dt))) return(NULL)
  
  # Ensure input is a data.table
  #dt <- data.table::as.data.table(data)
  
  has_group <- !is.null(group) && nzchar(as.character(group))
  
  var_vec  <- dt[[variable]]
  by_vec   <- factor(dt[[by]])
  subj_vec <- factor(dt[[subject_id]])
  
  if (!has_group) {
    valid_idx <- stats::complete.cases(var_vec, by_vec, subj_vec)
    if (sum(valid_idx) < 4) return(NULL)
    
    var_valid  <- var_vec[valid_idx]
    by_valid   <- droplevels(by_vec[valid_idx])
    subj_valid <- droplevels(subj_vec[valid_idx])
    
    if (nlevels(by_valid) < 2 || nlevels(subj_valid) < 2) return(NULL)
    
    # Fit within-subject fixed-effects projection to extract exact error residuals
    aov_object <- stats::aov(var_valid ~ by_valid + subj_valid)
    cell_vec   <- by_valid
    plot_title <- "Repeated-Measures ANOVA Diagnostic Plots"
  } else {
    grp_vec   <- factor(dt[[group]])
    valid_idx <- stats::complete.cases(var_vec, by_vec, subj_vec, grp_vec)
    if (sum(valid_idx) < 6) return(NULL)
    
    var_valid  <- var_vec[valid_idx]
    by_valid   <- droplevels(by_vec[valid_idx])
    subj_valid <- droplevels(subj_vec[valid_idx])
    grp_valid  <- droplevels(grp_vec[valid_idx])
    
    if (nlevels(by_valid) < 2 || nlevels(grp_valid) < 2 || nlevels(subj_valid) < 3) return(NULL)
    
    # Fixed-effects projection yields the exact within-subject error residuals
    # equivalent to Error(subj_valid / by_valid) while supporting rstudent()
    aov_object <- suppressWarnings(
      stats::aov(var_valid ~ grp_valid * by_valid + subj_valid)
    )
    cell_vec   <- droplevels(interaction(grp_valid, by_valid, sep = " : ", drop = TRUE))
    plot_title <- "Two-Way Repeated-Measures ANOVA Diagnostic Plots"
  }
  
  # Extract within-subject studentized residuals (guarding against leverage = 1 points)
  residuals_val <- stats::rstudent(aov_object)
  finite_idx    <- is.finite(residuals_val)
  residuals_val <- residuals_val[finite_idx]
  raw_resid     <- stats::resid(aov_object)[finite_idx]
  cell_valid    <- droplevels(cell_vec[finite_idx])
  
  if (length(residuals_val) < 3) return(NULL)
  
  # Perform Shapiro-Wilk Test for Normality (cap at 5000 per base R limit)
  shapiro_input <- if (length(residuals_val) > 5000) {
    residuals_val[seq.int(1, length(residuals_val), length.out = 5000)]
  } else {
    residuals_val
  }
  shapiro_test <- stats::shapiro.test(shapiro_input)
  
  # Perform Levene's Test (median-centered / Brown-Forsythe) on within-subject residuals
  cell_medians    <- tapply(raw_resid, cell_valid, stats::median, na.rm = TRUE)
  abs_devs        <- abs(raw_resid - cell_medians[as.character(cell_valid)])
  lev_fit         <- stats::anova(stats::lm(abs_devs ~ cell_valid))
  levene_pval_val <- lev_fit$`Pr(>F)`[1]
  
  interpretation_leven <- ifelse(
    levene_pval_val > 0.05,
    "(Variances may be equal)",
    "(Variances likely not equal)"
  )
  
  interpretation_shapi <- ifelse(
    shapiro_test$p.value > 0.05,
    "(Residuals may be normal)",
    "(Residuals likely not normal)"
  )
  
  # Format p-values for text annotation
  shapiro_pval <- pvformat(shapiro_test$p.value)
  levene_pval  <- pvformat(levene_pval_val)
  
  # Create a data.table for plotting
  residuals_dt <- data.table::data.table(residuals = residuals_val)
  
  # Create the histogram of studentized residuals
  hist_plot <- ggplot2::ggplot(residuals_dt, ggplot2::aes(x = residuals)) +
    ggplot2::geom_histogram(bins = bins, fill = "darkblue", color = "white", alpha = 0.7) +
    ggplot2::labs(
      title = "Histogram of Studentized Residuals",
      x = "Studentized Residuals",
      y = "Frequency"
    ) +
    ggplot2::theme_minimal()
  
  # Create the QQ plot of studentized residuals
  qq_plot <- ggplot2::ggplot(residuals_dt, ggplot2::aes(sample = residuals)) +
    ggplot2::geom_qq(color = "darkblue") +
    ggplot2::geom_qq_line(linetype = "dashed", color = "red") +
    ggplot2::labs(
      title = "QQ Plot of Studentized Residuals",
      x = "Theoretical Quantiles",
      y = "Sample Quantiles"
    ) +
    ggplot2::theme_minimal()
  
  # Build dedicated header plot so title/subtitle styling avoids patchwork S7 theme warnings
  header_plot <- ggplot2::ggplot() +
    ggplot2::theme_void() +
    ggplot2::labs(
      title = plot_title,
      subtitle = paste(
        "Normality (Shapiro-Wilk): p =", shapiro_pval, interpretation_shapi,
        "\nEqual Error Variances (Levene's): p =", levene_pval, interpretation_leven
      )
    ) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 16, face = "bold", hjust = 0.5),
      plot.subtitle = ggplot2::element_text(size = 12, hjust = 0.5),
      plot.margin = ggplot2::margin(t = 5, r = 5, b = 5, l = 5)
    )
  
  panels_plot <- patchwork::wrap_plots(hist_plot, qq_plot, ncol = 2)
  
  combined_plot <- patchwork::wrap_plots(
    header_plot,
    panels_plot,
    ncol = 1,
    heights = c(0.22, 1)
  )
  
  return(combined_plot)
}