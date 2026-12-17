#' @title Generate Minitab-Style 4-in-1 Diagnostic Plots for Cox PH Regression (Pure ggplot2)
#'
#' @description Fits a Cox proportional hazards model (`survival::coxph`) for time-to-event
#'   data specified via `time` and `status` outcome arguments, and generates a Minitab-inspired
#'   2x2 diagnostic plot layout (Cox-Snell Goodness-of-Fit, Martingale vs. Linear Predictor,
#'   Deviance Residuals Histogram, and Deviance vs. Order) with individual x- and y-axis titles
#'   per panel using only `ggplot2`, `data.table`, and `survival`. Annotated in the subtitle with
#'   the Grambsch-Therneau proportional hazards test (`cox.zph`) and overall Likelihood Ratio
#'   test results.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the variables in the model.
#' @param time Character string naming the time-to-event column in `data`.
#' @param status Character string naming the event/censoring indicator column in `data`
#'   (numeric `1`/`0` or `2`/`1` as in `survival::Surv`, logical, or factor).
#' @param rhs A formula object (e.g., `~ age + ph.ecog + sex`), one-sided formula string,
#'   or character string of predictor terms (e.g., `"age + ph.ecog + sex"`).
#' @param event_val Optional value in `status` indicating an event (`1` by default when
#'   `status` is numeric `0`/`1`, or `2` when `status` is `1`/`2` like `survival::lung$status`).
#'   If `NULL`, inferred automatically (`1`, `TRUE`, or second/non-reference factor level).
#' @param ties Character string passed to `survival::coxph` (`"efron"` by default).
#'
#' @return A single `ggplot` object containing the 2x2 Minitab-style Cox PH residual
#'   diagnostic plots with statistical test results annotated in the subtitle.
#'
#' @references
#' \itemize{
#'   \item Cox, D. R. (1972). Regression models and life-tables. \emph{Journal of the Royal Statistical Society: Series B}, 34(2), 187-202.
#'   \item Grambsch, P. M., & Therneau, T. M. (1994). Proportional hazards tests and diagnostics based on weighted residuals. \emph{Biometrika}, 81(3), 515-526.
#'   \item Therneau, T. M., Grambsch, P. M., & Fleming, T. R. (1990). Martingale-based residuals for survival models. \emph{Biometrika}, 77(1), 147-160.
#' }
#'
#' @seealso \code{\link[survival]{coxph}}, \code{\link[survival]{cox.zph}}
#'
#' @examples
#' library(survival)
#' lung_dt <- data.table::as.data.table(lung)
#' lung_dt[, sex := factor(sex, levels = c(1, 2), labels = c("Male", "Female"))]
#'
#' cox_diag_plot <- rcs_coxph_residuals(
#'   data = lung_dt,
#'   time = "time",
#'   status = "status",
#'   rhs = ~ age + sex + ph.ecog,
#'   event_val = 2
#' )
#' print(cox_diag_plot)
#' @export
rcs_coxph_residuals <- function(data, time, status, rhs, event_val = NULL, ties = "efron") {
  
  safe_pv <- function(p) {
    vapply(p, function(val) {
      if (is.na(val)) return("NA")
      if (exists("pvformat", mode = "function")) {
        res <- tryCatch(pvformat(val), error = function(e) NULL)
        if (!is.null(res) && length(res) >= 1L && nzchar(as.character(res[1]))) {
          return(as.character(res[1]))
        }
      }
      if (val < 0.0001) "<0.0001" else sprintf("%.4f", val)
    }, character(1))
  }
  
  # Ensure input is a copied data.table
  dt <- data.table::copy(data.table::as.data.table(data))
  if (!is.character(time) || length(time) != 1L || !(time %in% names(dt))) {
    stop("`time` must be a single column name present in `data`.")
  }
  if (!is.character(status) || length(status) != 1L || !(status %in% names(dt))) {
    stop("`status` must be a single column name present in `data`.")
  }
  
  raw_status <- dt[[status]]
  if (!is.null(event_val)) {
    ev_vec <- as.numeric(raw_status == event_val)
    ev_vec[is.na(raw_status)] <- NA_real_
  } else if (is.logical(raw_status)) {
    ev_vec <- as.numeric(raw_status)
  } else if (is.factor(raw_status)) {
    lvls <- levels(raw_status)
    if (length(lvls) < 2L) stop("`status` factor must have at least 2 levels.")
    ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == lvls[2L]))
  } else {
    u_st <- sort(unique(raw_status[!is.na(raw_status)]))
    if (length(u_st) == 2L && identical(as.numeric(u_st), c(1, 2))) {
      ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == 2))
    } else if (length(u_st) == 2L && identical(as.numeric(u_st), c(0, 1))) {
      ev_vec <- as.numeric(raw_status)
    } else if (length(u_st) >= 2L) {
      ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == u_st[length(u_st)]))
    } else {
      stop("`status` must contain at least 2 distinct non-missing values.")
    }
  }
  
  data.table::set(dt, j = ".cox_time_var", value = as.numeric(dt[[time]]))
  data.table::set(dt, j = ".cox_ev_var", value = ev_vec)
  
  if (inherits(rhs, "formula")) {
    rhs_txt <- paste(
      deparse(rhs[[length(rhs)]], backtick = TRUE, width.cutoff = 500L),
      collapse = " "
    )
  } else {
    rhs_txt <- sub("^~\\s*", "", paste(as.character(rhs), collapse = " "))
  }
  fml <- stats::as.formula(paste0("survival::Surv(.cox_time_var, .cox_ev_var) ~ ", rhs_txt))
  
  vars_in_fml <- setdiff(all.vars(fml), c(".cox_time_var", ".cox_ev_var"))
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  # Fit Cox proportional hazards model
  cox_fit <- survival::coxph(fml, data = dt, ties = ties, model = TRUE, x = TRUE)
  summ    <- summary(cox_fit)
  
  # Extract linear predictor, martingale residuals, deviance residuals, and event indicator
  lp_val     <- as.numeric(stats::predict(cox_fit, type = "lp"))
  mart_resid <- as.numeric(stats::residuals(cox_fit, type = "martingale"))
  dev_resid  <- as.numeric(stats::residuals(cox_fit, type = "deviance"))
  y_surv     <- stats::model.response(stats::model.frame(cox_fit))
  ev_used    <- as.numeric(y_surv[, "status"])
  n          <- length(dev_resid)
  
  # 1. Grambsch-Therneau Proportional Hazards Test (cox.zph)
  zph_obj <- tryCatch(survival::cox.zph(cox_fit), error = function(e) NULL)
  zph_pval_val <- if (!is.null(zph_obj) && "GLOBAL" %in% rownames(zph_obj$table)) {
    as.numeric(zph_obj$table["GLOBAL", "p"])
  } else {
    NA_real_
  }
  
  # 2. Overall Likelihood Ratio Test & Concordance
  lr_pval_val <- if (!is.null(summ$logtest)) as.numeric(summ$logtest["pvalue"]) else NA_real_
  conc_val    <- if (!is.null(summ$concordance)) sprintf("%.3f", as.numeric(summ$concordance["C"])) else "NA"
  
  interpretation_ph <- if (is.na(zph_pval_val)) {
    "(PH test unavailable)"
  } else if (zph_pval_val > 0.05) {
    "(Proportional hazards likely holds)"
  } else {
    "(Non-proportional hazards likely present)"
  }
  
  interpretation_lr <- if (is.na(lr_pval_val)) {
    ""
  } else if (lr_pval_val <= 0.05) {
    paste0("(Significant overall fit; C = ", conc_val, ")")
  } else {
    paste0("(Non-significant overall fit; C = ", conc_val, ")")
  }
  
  zph_pval_str <- safe_pv(zph_pval_val)
  lr_pval_str  <- safe_pv(lr_pval_val)
  
  # Panel labels in Minitab 2x2 order
  panel_levels <- c(
    "Cox-Snell Goodness-of-Fit",
    "Martingale vs. Linear Predictor",
    "Deviance Residuals Histogram",
    "Deviance vs. Order"
  )
  
  # --- Prepare data for each panel ---
  
  # 1. Cox-Snell Goodness-of-Fit (Nelson-Aalen cumulative hazard of Cox-Snell residuals vs. Exp(1) 45-deg line)
  cs_resid <- pmax(ev_used - mart_resid, 1e-8)
  sf_cs    <- survival::survfit(survival::Surv(cs_resid, ev_used) ~ 1, type = "fleming-harrington")
  keep_cs  <- is.finite(sf_cs$time) & is.finite(sf_cs$cumhaz)
  cs_x     <- sf_cs$time[keep_cs]
  cs_y     <- sf_cs$cumhaz[keep_cs]
  
  cs_dt <- data.table::data.table(
    panel = factor("Cox-Snell Goodness-of-Fit", levels = panel_levels),
    x     = cs_x,
    y     = cs_y
  )
  
  cs_max <- max(cs_x, na.rm = TRUE)
  cs_line_dt <- data.table::data.table(
    panel = factor("Cox-Snell Goodness-of-Fit", levels = panel_levels),
    x     = c(0, cs_max),
    y     = c(0, cs_max)
  )
  
  # 2. Martingale vs. Linear Predictor
  mart_dt <- data.table::data.table(
    panel = factor("Martingale vs. Linear Predictor", levels = panel_levels),
    x     = lp_val,
    y     = mart_resid
  )
  
  # 3. Deviance Residuals Histogram
  h_obj <- graphics::hist(dev_resid, breaks = 10, plot = FALSE)
  hist_dt <- data.table::data.table(
    panel = factor("Deviance Residuals Histogram", levels = panel_levels),
    xmin  = h_obj$breaks[-length(h_obj$breaks)],
    xmax  = h_obj$breaks[-1],
    ymin  = 0,
    ymax  = h_obj$counts
  )
  
  # 4. Deviance vs. Observation Order
  order_dt <- data.table::data.table(
    panel = factor("Deviance vs. Order", levels = panel_levels),
    x     = seq_len(n),
    y     = dev_resid
  )
  
  # Zero horizontal reference lines for Martingale and Deviance vs. Order
  hline_dt <- data.table::data.table(
    panel = factor(c("Martingale vs. Linear Predictor", "Deviance vs. Order"), levels = panel_levels),
    yintercept = 0
  )
  
  # Combined point data
  points_dt <- data.table::rbindlist(list(cs_dt, mart_dt, order_dt))
  
  # Per-panel axis labels positioned outside each panel's axes
  axis_label_dt <- data.table::data.table(
    panel = factor(panel_levels, levels = panel_levels),
    xlab  = c("Cox-Snell Residual", "Linear Predictor", "Deviance Residual", "Observation Order"),
    ylab  = c("Cumulative Hazard", "Martingale Residual", "Frequency", "Deviance Residual")
  )
  
  minitab_blue <- "#164B9E"
  minitab_fill <- "#7DA2D6"
  
  # Build single pure-ggplot2 object
  p <- ggplot2::ggplot() +
    ggplot2::geom_hline(
      data = hline_dt,
      ggplot2::aes(yintercept = yintercept),
      linetype = "dashed",
      color = "#8C8C8C",
      linewidth = 0.5
    ) +
    ggplot2::geom_line(
      data = cs_line_dt,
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
    ggplot2::labs(
      title = paste0("Cox PH Diagnostic Plots for ", time, " / ", status),
      subtitle = paste(
        "Proportional Hazards (Grambsch-Therneau): p =", zph_pval_str, interpretation_ph,
        "\nOverall Model Fit (Likelihood Ratio): p =", lr_pval_str, interpretation_lr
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