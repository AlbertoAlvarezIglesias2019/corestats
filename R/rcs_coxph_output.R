#' @title Cox Proportional Hazards Regression Summary, LR Test, and Model Fit Tables
#' @description Fits a Cox proportional hazards model (`survival::coxph`) for time-to-event
#'   data specified via `time` and `status` outcome arguments, and generates formatted HTML
#'   tables for event/censoring summary, regression coefficients (Beta, SE, 95% CI, HR,
#'   95% CI for HR, z-statistic, and p-values), Likelihood Ratio tests (Type III marginal or
#'   Type I sequential), model fit statistics, linear predictor equations, and a Kaplan-Meier
#'   survival plot with median lines using base R, `survival`, `data.table`, `knitr`,
#'   `kableExtra`, and `ggplot2`.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the variables.
#' @param time Character string naming the time-to-event column in `data`.
#' @param status Character string naming the event/censoring indicator column in `data`
#'   (numeric `1`/`0` or `2`/`1` as in `survival::Surv`, logical, or factor where the
#'   specified `event_val` or non-reference/second level is treated as an event).
#' @param rhs A formula object (e.g., `~ age + ph.ecog + sex`), one-sided formula string,
#'   or character string of predictor terms (e.g., `"age + ph.ecog + sex"`).
#' @param event_val Optional value in `status` indicating an event (`1` by default when
#'   `status` is numeric `0`/`1`, or `2` when `status` is `1`/`2` like `survival::lung$status`).
#'   If `NULL`, inferred automatically (`1`, `TRUE`, or second/non-reference factor level).
#' @param nd_betas An integer specifying decimal places for Beta, SE, 95% CI (Beta), and
#'   linear predictor coefficients (default `2`).
#' @param nd_hr An integer specifying decimal places for Hazard Ratios (HR) and their 95% CIs
#'   (default `2`).
#' @param nd_expbetas Optional integer alias for `nd_hr` (decimal places for exponentiated
#'   coefficients / Hazard Ratios). Overrides `nd_hr` when supplied.
#' @param nd_cat An integer specifying decimal places for event/censoring percentages (default `1`).
#' @param nd_num Optional integer specifying general numeric decimal places (used for median
#'   survival display on `plot_km` when provided; default `NULL`).
#' @param font_size An integer specifying the font size for the output tables (default `14`).
#' @param miss_yn Logical (`FALSE` by default) to include missing observation counts.
#' @param miss_text Character string label for missing observations (default `"Mis"`).
#' @param ss_type Likelihood Ratio test type for global p-values and the test table:
#'   `"III"` (default, Type III marginal LR) or `"I"` (sequential Type I LR).
#' @param ci_type Confidence interval method: `"wald"` (default) or `"profile"`
#'   (profile partial likelihood confidence intervals via `survival::coxph.fit` and `stats::uniroot`).
#' @param ties Character string passed to `survival::coxph` (`"efron"` by default).
#' @param add_anova Logical (`TRUE` by default) to build `table_anova`.
#' @param add_eq Logical (`TRUE` by default) to build `table_eq`.
#' @param add_fit Logical (`TRUE` by default) to build `table_fit`.
#' @param add_km Logical (`TRUE` by default) to build `plot_km`.
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_summ}: A `kableExtra` HTML table with event, censored, and total counts/percentages.
#'     \item \strong{table_infe}: A `kableExtra` HTML table with Beta, SE, 95% CI (Beta), HR, 95% CI (HR), z, and p-values.
#'     \item \strong{table_anova}: A `kableExtra` HTML table with Type III or Type I Likelihood Ratio Chi-Square tests (or `NULL` if `add_anova = FALSE`).
#'     \item \strong{table_fit}: A `kableExtra` HTML table with N, Events, Censored, Concordance, Log-Lik, LR/Score/Wald statistics, AIC, and BIC (or `NULL` if `add_fit = FALSE`).
#'     \item \strong{table_eq}: A `kableExtra` HTML table with linear predictor equations for the log hazard ratio (or `NULL` if `add_eq = FALSE`).
#'     \item \strong{plot_km}: A `ggplot2` Kaplan-Meier survival curve for the response with 95% CI, censoring marks, and median survival lines (or `NULL` if `add_km = FALSE`).
#'     \item \strong{model_fit}: The underlying `survival::coxph` object.
#'   }
#' @export
rcs_coxph_output <- function(data, time, status, rhs, event_val = NULL,
                             nd_betas = 2, nd_hr = 2, nd_expbetas = NULL,
                             nd_cat = 1, nd_num = NULL,
                             font_size = 14, miss_yn = FALSE,
                             miss_text = "Mis", ss_type = c("III", "I"),
                             ci_type = c("wald", "profile"), ties = "efron",
                             add_anova = TRUE, add_eq = TRUE,
                             add_fit = TRUE, add_km = TRUE) {
  
  ss_type <- match.arg(ss_type)
  ci_type <- match.arg(ci_type)
  
  if (!is.null(nd_expbetas)) {
    nd_hr <- as.integer(nd_expbetas)
  }
  
  safe_nd <- function(x, nd, is_hr = FALSE) {
    vapply(x, function(val) {
      if (is.na(val)) return(NA_character_)
      if (is.infinite(val)) return(if (val > 0) "Inf" else "-Inf")
      if (is_hr && abs(val) > 1e6) return(">999999")
      if (exists("ndformat", mode = "function")) {
        res <- tryCatch(ndformat(val, nd), error = function(e) NULL)
        if (!is.null(res) && length(res) >= 1L && nzchar(as.character(res[1]))) {
          return(as.character(res[1]))
        }
      }
      sprintf(paste0("%.", nd, "f"), val)
    }, character(1))
  }
  
  safe_pv <- function(p) {
    vapply(p, function(val) {
      if (is.na(val)) return("")
      if (exists("pvformat", mode = "function")) {
        res <- tryCatch(pvformat(val), error = function(e) NULL)
        if (!is.null(res) && length(res) >= 1L && nzchar(as.character(res[1]))) {
          return(as.character(res[1]))
        }
      }
      if (val < 0.0001) "<0.0001" else sprintf("%.4f", val)
    }, character(1))
  }
  
  profile_ci_coxph <- function(fit, X, y, level = 0.95) {
    b_hat  <- stats::coef(fit)
    se_hat <- sqrt(diag(stats::vcov(fit)))
    ll_max <- as.numeric(stats::logLik(fit))
    crit   <- stats::qchisq(level, df = 1) / 2
    w      <- if (is.null(fit$weights)) rep(1, nrow(X)) else fit$weights
    off    <- if (is.null(fit$offset)) rep(0, nrow(X)) else fit$offset
    rn     <- as.character(seq_len(nrow(X)))
    m_ties <- fit$method
    z_crit <- stats::qnorm((1 + level) / 2)
    
    ci_mat <- stats::confint.default(fit, level = level)
    
    for (j in seq_along(b_hat)) {
      if (is.na(b_hat[j]) || is.na(se_hat[j]) || se_hat[j] <= 0) next
      X_nuis <- X[, -j, drop = FALSE]
      xj     <- X[, j]
      
      obj_fn <- function(b0) {
        off_j <- off + b0 * xj
        f_red <- survival::coxph.fit(
          x = X_nuis, y = y, strata = fit$strata, offset = off_j,
          control = survival::coxph.control(), weights = w,
          method = m_ties, rownames = rn
        )
        ll_b0 <- f_red$loglik[length(f_red$loglik)]
        (ll_max - ll_b0) - crit
      }
      
      # Lower bound
      step <- z_crit * se_hat[j]
      lo   <- b_hat[j] - step
      while (is.finite(lo) && isTRUE(tryCatch(obj_fn(lo) < 0, error = function(e) FALSE)) && step < 50 * se_hat[j]) {
        step <- step * 2
        lo   <- b_hat[j] - step
      }
      ci_mat[j, 1] <- tryCatch(
        stats::uniroot(obj_fn, interval = c(lo, b_hat[j]), tol = 1e-4)$root,
        error = function(e) ci_mat[j, 1]
      )
      
      # Upper bound
      step <- z_crit * se_hat[j]
      hi   <- b_hat[j] + step
      while (is.finite(hi) && isTRUE(tryCatch(obj_fn(hi) < 0, error = function(e) FALSE)) && step < 50 * se_hat[j]) {
        step <- step * 2
        hi   <- b_hat[j] + step
      }
      ci_mat[j, 2] <- tryCatch(
        stats::uniroot(obj_fn, interval = c(b_hat[j], hi), tol = 1e-4)$root,
        error = function(e) ci_mat[j, 2]
      )
    }
    
    ci_mat
  }
  
  # --- 1. PREPARE DATA (SUBSET ONLY NEEDED COLUMNS) AND FIT COX PH MODEL ---
  if (!is.character(time) || length(time) != 1L || !(time %in% names(data))) {
    stop("`time` must be a single column name present in `data`.")
  }
  if (!is.character(status) || length(status) != 1L || !(status %in% names(data))) {
    stop("`status` must be a single column name present in `data`.")
  }
  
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
  
  keep_cols <- unique(c(time, status, intersect(vars_in_fml, names(data))))
  dt <- data.table::as.data.table(as.data.frame(data)[, keep_cols, drop = FALSE])
  
  raw_status <- dt[[status]]
  if (!is.null(event_val)) {
    ev_vec <- as.numeric(raw_status == event_val)
    ev_vec[is.na(raw_status)] <- NA_real_
    event_label <- as.character(event_val)
    cens_label  <- "Censored"
  } else if (is.logical(raw_status)) {
    ev_vec <- as.numeric(raw_status)
    event_label <- "TRUE"
    cens_label  <- "FALSE"
  } else if (is.factor(raw_status)) {
    lvls <- levels(raw_status)
    if (length(lvls) < 2L) stop("`status` factor must have at least 2 levels.")
    event_label <- lvls[2L]
    cens_label  <- lvls[1L]
    ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == event_label))
  } else {
    u_st <- sort(unique(raw_status[!is.na(raw_status)]))
    if (length(u_st) == 2L && identical(as.numeric(u_st), c(1, 2))) {
      ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == 2))
      event_label <- "2"
      cens_label  <- "1"
    } else if (length(u_st) == 2L && identical(as.numeric(u_st), c(0, 1))) {
      ev_vec <- as.numeric(raw_status)
      event_label <- "1"
      cens_label  <- "0"
    } else if (length(u_st) >= 2L) {
      event_label <- as.character(u_st[length(u_st)])
      cens_label  <- as.character(u_st[1L])
      ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == u_st[length(u_st)]))
    } else {
      stop("`status` must contain at least 2 distinct non-missing values.")
    }
  }
  
  data.table::set(dt, j = ".cox_time_var", value = as.numeric(dt[[time]]))
  data.table::set(dt, j = ".cox_ev_var", value = ev_vec)
  
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  fit        <- survival::coxph(fml, data = dt, ties = ties, model = TRUE, x = TRUE)
  summ       <- summary(fit)
  coefs      <- summ$coefficients
  mf         <- stats::model.frame(fit)
  y_mf       <- stats::model.response(mf)
  X_fit      <- stats::model.matrix(fit)
  assign_idx <- attr(X_fit, "assign")
  
  ci_beta <- if (ci_type == "profile") {
    tryCatch(
      profile_ci_coxph(fit, X = X_fit, y = y_mf, level = 0.95),
      error = function(e) stats::confint.default(fit)
    )
  } else {
    stats::confint.default(fit)
  }
  
  term_labels <- attr(stats::terms(fit), "term.labels")
  coef_names  <- names(stats::coef(fit))
  xlevels     <- fit$xlevels
  
  # --- 1B. EVENT & CENSORING SUMMARY TABLE (table_summ) ---
  n_used        <- fit$n
  n_total_input <- nrow(dt)
  n_miss        <- max(0L, n_total_input - n_used)
  ev_used       <- as.numeric(y_mf[, "status"])
  n_events      <- sum(ev_used == 1, na.rm = TRUE)
  n_cens        <- sum(ev_used == 0, na.rm = TRUE)
  
  pct_ev  <- safe_nd(100 * n_events / n_used, nd_cat)
  pct_cen <- safe_nd(100 * n_cens / n_used, nd_cat)
  pct_tot <- safe_nd(100, nd_cat)
  
  if (miss_yn) {
    summ_dt <- data.table::data.table(
      Category = c(paste0(event_label, " (Event)"), paste0(cens_label, " (Censored)"), "Total", miss_text),
      n        = as.character(c(n_events, n_cens, n_used, n_miss)),
      Pct      = c(paste0(pct_ev, "%"), paste0(pct_cen, "%"), paste0(pct_tot, "%"), "")
    )
  } else {
    summ_dt <- data.table::data.table(
      Category = c(paste0(event_label, " (Event)"), paste0(cens_label, " (Censored)"), "Total"),
      n        = as.character(c(n_events, n_cens, n_used)),
      Pct      = paste0(c(pct_ev, pct_cen, pct_tot), "%")
    )
  }
  
  dframe_summ_df <- as.data.frame(summ_dt)
  row.names(dframe_summ_df) <- NULL
  
  caption_html_summ <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Event &amp; Censoring Summary: ",
    time, " / ", status,
    "</p>"
  )
  
  table_out_summ <- knitr::kable(
    dframe_summ_df,
    format = "html",
    align = "lcc",
    col.names = c("Status", "n", "%"),
    caption = caption_html_summ,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:3,
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(column = 1, bold = TRUE) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 3,
      bold = TRUE,
      extra_css = "border-top: 1px solid #ddd; border-bottom: 1.5px solid #666;"
    )
  
  if (miss_yn) {
    table_out_summ <- table_out_summ |>
      kableExtra::row_spec(
        row = nrow(dframe_summ_df),
        extra_css = "border-bottom: 1.5px solid #666;"
      )
  }
  
  # --- 2. LIKELIHOOD RATIO TEST TABLE (Type III Marginal vs Type I Sequential) ---
  if (ss_type == "III") {
    dt_t3 <- data.table::copy(dt)
    has_contr <- FALSE
    for (nm in vars_in_fml) {
      if (nm %in% names(dt_t3) && is.factor(dt_t3[[nm]])) {
        stats::contrasts(dt_t3[[nm]]) <- "contr.sum"
        has_contr <- TRUE
      }
    }
    
    fit_t3 <- if (has_contr) {
      survival::coxph(fml, data = dt_t3, ties = ties, model = TRUE, x = TRUE)
    } else {
      fit
    }
    
    X3      <- if (has_contr) stats::model.matrix(fit_t3) else X_fit
    assign3 <- attr(X3, "assign")
    ll_full <- as.numeric(stats::logLik(fit_t3))
    w_t3    <- if (is.null(fit_t3$weights)) rep(1, nrow(X3)) else fit_t3$weights
    off_t3  <- if (is.null(fit_t3$offset)) rep(0, nrow(X3)) else fit_t3$offset
    rn_t3   <- as.character(seq_len(nrow(X3)))
    
    anova_rows <- lapply(seq_along(term_labels), function(i) {
      cols_to_drop <- which(assign3 == i)
      X_red <- X3[, -cols_to_drop, drop = FALSE]
      df1 <- length(cols_to_drop)
      
      if (df1 == 0L) {
        lr_chisq <- NA_real_
        pval_str <- ""
      } else {
        if (ncol(X_red) == 0L) {
          ll_red <- fit_t3$loglik[1]
        } else {
          fit_red <- survival::coxph.fit(
            x = X_red, y = y_mf, strata = fit_t3$strata,
            offset = off_t3, control = survival::coxph.control(),
            weights = w_t3, method = ties, rownames = rn_t3
          )
          ll_red <- fit_red$loglik[2]
        }
        lr_chisq <- max(0, 2 * (ll_full - ll_red))
        pval_str <- safe_pv(stats::pchisq(lr_chisq, df = df1, lower.tail = FALSE))
      }
      
      data.table::data.table(
        raw_term = term_labels[i],
        term     = gsub("`", "", gsub(":", " * ", term_labels[i], fixed = TRUE), fixed = TRUE),
        df       = df1,
        chisq    = lr_chisq,
        p.value  = pval_str
      )
    })
    
    aov_dt <- data.table::rbindlist(anova_rows)
  } else {
    aov_tab <- stats::anova(fit, test = "Chisq")
    raw_names <- trimws(rownames(aov_tab))
    keep_idx <- which(raw_names != "NULL" & !is.na(aov_tab[, "Df"]))
    
    aov_dt <- data.table::data.table(
      raw_term = raw_names[keep_idx],
      term     = gsub("`", "", gsub(":", " * ", raw_names[keep_idx], fixed = TRUE), fixed = TRUE),
      df       = aov_tab[keep_idx, "Df"],
      chisq    = aov_tab[keep_idx, "Chisq"],
      p.value  = safe_pv(aov_tab[keep_idx, "P(>|Chi|)"])
    )
  }
  
  global_p_map <- stats::setNames(aov_dt$p.value, aov_dt$raw_term)
  
  # --- 3. COX REGRESSION COEFFICIENTS TABLE (table_infe) ---
  rows_list <- list()
  
  strip_var_prefix <- function(var_clean, coef_part) {
    if (startsWith(coef_part, var_clean)) {
      substring(coef_part, nchar(var_clean) + 1L)
    } else {
      coef_part
    }
  }
  
  format_coef_row <- function(label, cname, p_override = NULL, is_header = FALSE) {
    if (!is.na(cname) && cname %in% rownames(coefs)) {
      beta_val <- coefs[cname, "coef"]
      ci_low   <- ci_beta[cname, 1]
      ci_high  <- ci_beta[cname, 2]
      pval_str <- if (!is.null(p_override)) p_override else safe_pv(coefs[cname, "Pr(>|z|)"])
      
      data.table::data.table(
        Characteristic = label,
        Beta      = safe_nd(beta_val, nd_betas),
        SE        = safe_nd(coefs[cname, "se(coef)"], nd_betas),
        CI        = paste0(safe_nd(ci_low, nd_betas), ", ", safe_nd(ci_high, nd_betas)),
        HR        = safe_nd(exp(beta_val), nd_hr, is_hr = TRUE),
        HR_CI     = paste0(safe_nd(exp(ci_low), nd_hr, is_hr = TRUE), ", ", safe_nd(exp(ci_high), nd_hr, is_hr = TRUE)),
        z_stat    = safe_nd(coefs[cname, "z"], 2),
        Pval      = if (length(pval_str) == 0L) "" else as.character(pval_str[1]),
        is_header = is_header
      )
    } else {
      data.table::data.table(
        Characteristic = label,
        Beta      = "—",
        SE        = "—",
        CI        = "—",
        HR        = "—",
        HR_CI     = "—",
        z_stat    = "—",
        Pval      = if (!is.null(p_override)) p_override else "",
        is_header = is_header
      )
    }
  }
  
  for (i in seq_along(term_labels)) {
    t_name <- term_labels[i]
    idx <- which(assign_idx == i)
    glob_p <- if (t_name %in% names(global_p_map)) global_p_map[[t_name]] else ""
    
    if (grepl(":", t_name, fixed = TRUE)) {
      header_label <- gsub("`", "", gsub(":", " * ", t_name, fixed = TRUE), fixed = TRUE)
      
      rows_list[[length(rows_list) + 1L]] <- data.table::data.table(
        Characteristic = header_label,
        Beta = "", SE = "", CI = "", HR = "", HR_CI = "", z_stat = "",
        Pval = glob_p, is_header = TRUE
      )
      
      term_parts <- strsplit(t_name, ":", fixed = TRUE)[[1]]
      for (c_idx in idx) {
        cname <- coef_names[c_idx]
        c_parts <- strsplit(cname, ":", fixed = TRUE)[[1]]
        clean_parts <- mapply(function(tp, cp) {
          tp_clean <- gsub("`", "", tp, fixed = TRUE)
          cp_clean <- gsub("`", "", cp, fixed = TRUE)
          if (tp_clean %in% names(xlevels)) strip_var_prefix(tp_clean, cp_clean) else cp_clean
        }, term_parts, c_parts, SIMPLIFY = TRUE)
        
        rows_list[[length(rows_list) + 1L]] <- format_coef_row(
          label = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", paste(clean_parts, collapse = " * ")),
          cname = cname,
          is_header = FALSE
        )
      }
    } else if (gsub("`", "", t_name, fixed = TRUE) %in% names(xlevels)) {
      t_clean <- gsub("`", "", t_name, fixed = TRUE)
      lvls <- xlevels[[t_clean]]
      
      rows_list[[length(rows_list) + 1L]] <- data.table::data.table(
        Characteristic = t_clean,
        Beta = "", SE = "", CI = "", HR = "", HR_CI = "", z_stat = "",
        Pval = glob_p, is_header = TRUE
      )
      
      rows_list[[length(rows_list) + 1L]] <- data.table::data.table(
        Characteristic = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", lvls[1]),
        Beta = "—", SE = "—", CI = "—",
        HR = safe_nd(1, nd_hr),
        HR_CI = "—", z_stat = "—", Pval = "",
        is_header = FALSE
      )
      
      for (k in seq_along(idx)) {
        c_idx <- idx[k]
        cname <- coef_names[c_idx]
        cname_clean <- gsub("`", "", cname, fixed = TRUE)
        lvl_label <- if (k + 1L <= length(lvls)) lvls[k + 1L] else strip_var_prefix(t_clean, cname_clean)
        
        rows_list[[length(rows_list) + 1L]] <- format_coef_row(
          label = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", lvl_label),
          cname = cname,
          is_header = FALSE
        )
      }
    } else {
      for (c_idx in idx) {
        cname <- coef_names[c_idx]
        c_label <- gsub("`", "", if (length(idx) == 1L) t_name else cname, fixed = TRUE)
        c_pval  <- if (length(idx) == 1L && nzchar(glob_p)) glob_p else NULL
        rows_list[[length(rows_list) + 1L]] <- format_coef_row(
          label = c_label,
          cname = cname,
          p_override = c_pval,
          is_header = TRUE
        )
      }
    }
  }
  
  if (length(rows_list) == 0L) {
    res_dt <- data.table::data.table(
      Characteristic = "(Null model — no predictors)",
      Beta = "—", SE = "—", CI = "—", HR = "—",
      HR_CI = "—", z_stat = "—", Pval = "",
      is_header = FALSE
    )
  } else {
    res_dt <- data.table::rbindlist(rows_list)
  }
  
  header_rows <- which(res_dt$is_header)
  data.table::set(res_dt, j = "is_header", value = NULL)
  
  dframe_infe_df <- as.data.frame(res_dt)
  row.names(dframe_infe_df) <- NULL
  
  caption_html_infe <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Cox Proportional Hazards Regression: ",
    time, " / ", status, " (Event = ", event_label, ")</p>"
  )
  
  table_out_infe <- knitr::kable(
    dframe_infe_df,
    format = "html",
    align = "lccccccc",
    col.names = c(
      "Characteristic", "Beta", "SE", "95% CI<sup>1</sup>",
      "HR<sup>2</sup>", "95% CI (HR)<sup>1</sup>", "z", "P-value<sup>3</sup>"
    ),
    caption = caption_html_infe,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:8,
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
      row = nrow(dframe_infe_df),
      extra_css = "border-bottom: 1.5px solid #666;"
    ) |>
    kableExtra::footnote(
      number = c(
        paste0("CI = Confidence Interval (", ifelse(ci_type == "wald", "Wald", "Profile Partial Likelihood"), ")"),
        "HR = Hazard Ratio",
        paste0("Global p-values based on Type ", ss_type, " Likelihood Ratio Chi-Square tests")
      ),
      escape = FALSE
    )
  
  if (length(header_rows) > 0L) {
    table_out_infe <- table_out_infe |>
      kableExtra::row_spec(row = header_rows, bold = TRUE)
  }
  
  # --- 4. FORMAT LIKELIHOOD RATIO TEST TABLE (table_anova) ---
  table_out_anova <- NULL
  if (isTRUE(add_anova)) {
    if (nrow(aov_dt) == 0L) {
      aov_dt <- data.table::data.table(
        term    = "(Null model — no predictors)",
        df      = "—",
        chisq   = "—",
        p.value = ""
      )
    } else {
      data.table::set(aov_dt, j = "raw_term", value = NULL)
      data.table::set(aov_dt, j = "df", value = as.character(aov_dt$df))
      data.table::set(aov_dt, j = "chisq", value = safe_nd(aov_dt$chisq, 2))
      aov_dt[is.na(aov_dt)] <- ""
    }
    
    dframe_anova_df <- as.data.frame(aov_dt)
    row.names(dframe_anova_df) <- NULL
    
    caption_html_anova <- paste0(
      "<p style='text-align: left; margin-left: 0; font-size: ",
      font_size + 2,
      "px; color: maroon; font-weight: bold;'>Analysis of Deviance / LR Test (Type ",
      ss_type,
      " Likelihood Ratio)</p>"
    )
    
    table_out_anova <- knitr::kable(
      dframe_anova_df,
      format = "html",
      align = "lccc",
      col.names = c("Source", "df", "LR &chi;<sup>2</sup>", "P-value"),
      caption = caption_html_anova,
      escape = FALSE
    ) |>
      kableExtra::kable_styling(
        full_width = FALSE,
        position = "left",
        font_size = font_size
      ) |>
      kableExtra::column_spec(
        column = 1:4,
        border_left = "0.5px solid #ddd",
        border_right = "0.5px solid #ddd",
        extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
      ) |>
      kableExtra::column_spec(column = 1, bold = TRUE) |>
      kableExtra::row_spec(
        row = 0,
        bold = TRUE,
        extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
      ) |>
      kableExtra::row_spec(
        row = nrow(dframe_anova_df),
        extra_css = "border-bottom: 1.5px solid #666;"
      )
  }
  
  # --- 5. MODEL FIT STATISTICS TABLE (table_fit) ---
  table_out_fit <- NULL
  if (isTRUE(add_fit)) {
    conc_est <- if (!is.null(summ$concordance)) as.numeric(summ$concordance["C"]) else NA_real_
    lr_stat  <- if (!is.null(summ$logtest)) as.numeric(summ$logtest["test"]) else NA_real_
    sc_stat  <- if (!is.null(summ$sctest)) as.numeric(summ$sctest["test"]) else NA_real_
    wd_stat  <- if (!is.null(summ$waldtest)) as.numeric(summ$waldtest["test"]) else NA_real_
    ll_val   <- as.numeric(stats::logLik(fit))
    
    if (miss_yn) {
      fit_dt <- data.table::data.table(
        N           = as.character(n_used),
        Miss        = as.character(n_miss),
        Events      = paste0(n_events, " (", pct_ev, "%)"),
        Censored    = paste0(n_cens, " (", pct_cen, "%)"),
        Concordance = safe_nd(conc_est, 3),
        LogLik      = safe_nd(ll_val, 2),
        LR_Chisq    = safe_nd(lr_stat, 2),
        Score_Chisq = safe_nd(sc_stat, 2),
        Wald_Chisq  = safe_nd(wd_stat, 2),
        AIC         = safe_nd(stats::AIC(fit), 1),
        BIC         = safe_nd(stats::BIC(fit), 1)
      )
      fit_headers <- c(
        "N", miss_text, paste0("Events (", event_label, ")"), "Censored",
        "Concordance", "Log-Lik", "LR &chi;<sup>2</sup>",
        "Score &chi;<sup>2</sup>", "Wald &chi;<sup>2</sup>", "AIC", "BIC"
      )
      fit_align <- paste(rep("c", 11), collapse = "")
    } else {
      fit_dt <- data.table::data.table(
        N           = as.character(n_used),
        Events      = paste0(n_events, " (", pct_ev, "%)"),
        Censored    = paste0(n_cens, " (", pct_cen, "%)"),
        Concordance = safe_nd(conc_est, 3),
        LogLik      = safe_nd(ll_val, 2),
        LR_Chisq    = safe_nd(lr_stat, 2),
        Score_Chisq = safe_nd(sc_stat, 2),
        Wald_Chisq  = safe_nd(wd_stat, 2),
        AIC         = safe_nd(stats::AIC(fit), 1),
        BIC         = safe_nd(stats::BIC(fit), 1)
      )
      fit_headers <- c(
        "N", paste0("Events (", event_label, ")"), "Censored",
        "Concordance", "Log-Lik", "LR &chi;<sup>2</sup>",
        "Score &chi;<sup>2</sup>", "Wald &chi;<sup>2</sup>", "AIC", "BIC"
      )
      fit_align <- paste(rep("c", 10), collapse = "")
    }
    
    dframe_fit_df <- as.data.frame(fit_dt)
    row.names(dframe_fit_df) <- NULL
    
    caption_html_fit <- paste0(
      "<p style='text-align: left; margin-left: 0; font-size: ",
      font_size + 2,
      "px; color: maroon; font-weight: bold;'>Model Fit Statistics</p>"
    )
    
    table_out_fit <- knitr::kable(
      dframe_fit_df,
      format = "html",
      align = fit_align,
      col.names = fit_headers,
      caption = caption_html_fit,
      escape = FALSE
    ) |>
      kableExtra::kable_styling(
        full_width = FALSE,
        position = "left",
        font_size = font_size
      ) |>
      kableExtra::column_spec(
        column = 1:ncol(dframe_fit_df),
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
        extra_css = "border-bottom: 1.5px solid #666;"
      )
  }
  
  # --- 6. LINEAR PREDICTOR EQUATION TABLE (table_eq) ---
  table_out_eq <- NULL
  if (isTRUE(add_eq)) {
    pred_vars <- vars_in_fml
    cat_vars  <- names(xlevels)
    cont_vars <- setdiff(pred_vars, cat_vars)
    
    cont_terms <- Filter(function(tl) {
      parts <- gsub("^`|`$", "", strsplit(tl, ":", fixed = TRUE)[[1]])
      all(parts %in% cont_vars)
    }, term_labels)
    
    if (length(cat_vars) > 0L) {
      grid_levels <- expand.grid(xlevels, stringsAsFactors = FALSE)
    } else {
      grid_levels <- data.frame(.dummy = 1L)
    }
    
    lhs_label <- "LP [ln h(t) / h0(t)]"
    rhs_terms_obj <- stats::delete.response(stats::terms(fit))
    
    eq_rows <- lapply(seq_len(nrow(grid_levels)), function(r_idx) {
      base_nd <- as.list(stats::setNames(rep(0, length(cont_vars)), cont_vars))
      if (length(cat_vars) > 0L) {
        for (cv in cat_vars) {
          base_nd[[cv]] <- factor(grid_levels[r_idx, cv], levels = xlevels[[cv]])
        }
      }
      base_df <- as.data.frame(base_nd, check.names = FALSE)
      
      b0 <- as.numeric(stats::predict(fit, newdata = base_df, type = "lp", reference = "zero"))
      eq_parts <- character(0)
      
      if (abs(b0) > 1e-12) {
        eq_parts <- c(eq_parts, safe_nd(b0, nd_betas))
      }
      
      for (ct in cont_terms) {
        parts <- gsub("^`|`$", "", strsplit(ct, ":", fixed = TRUE)[[1]])
        step_df <- base_df
        for (p in parts) step_df[[p]] <- 1
        
        if (length(parts) == 1L) {
          slope_val <- as.numeric(stats::predict(fit, newdata = step_df, type = "lp", reference = "zero")) - b0
        } else {
          mm_step <- stats::model.matrix(rhs_terms_obj, data = step_df, xlev = xlevels)
          mm_base <- stats::model.matrix(rhs_terms_obj, data = base_df, xlev = xlevels)
          b_vec <- stats::coef(fit)
          b_vec[is.na(b_vec)] <- 0
          slope_val <- as.numeric((mm_step - mm_base) %*% b_vec)
          for (sub_k in seq_len(length(parts) - 1L)) {
            sub_combs <- utils::combn(parts, sub_k, simplify = FALSE)
            for (sc in sub_combs) {
              sub_df <- base_df
              for (sp in sc) sub_df[[sp]] <- 1
              mm_sub <- stats::model.matrix(rhs_terms_obj, data = sub_df, xlev = xlevels)
              slope_val <- slope_val - as.numeric((mm_sub - mm_base) %*% b_vec)
            }
          }
        }
        
        if (!is.na(slope_val) && abs(slope_val) > 1e-12) {
          sign_str <- if (length(eq_parts) == 0L) {
            if (slope_val < 0) "-" else ""
          } else {
            if (slope_val < 0) " - " else " + "
          }
          term_display <- gsub("`", "", gsub(":", "*", ct, fixed = TRUE), fixed = TRUE)
          eq_parts <- c(eq_parts, paste0(sign_str, safe_nd(abs(slope_val), nd_betas), " ", term_display))
        }
      }
      
      rhs_str <- if (length(eq_parts) > 0L) paste(eq_parts, collapse = "") else safe_nd(0, nd_betas)
      
      row_dt <- data.table::data.table(
        Outcome = lhs_label,
        EqSign  = "=",
        RHS     = rhs_str
      )
      
      if (length(cat_vars) > 0L) {
        cat_dt <- data.table::as.data.table(grid_levels[r_idx, , drop = FALSE])
        row_dt <- cbind(cat_dt, row_dt)
      }
      row_dt
    })
    
    eq_dt <- data.table::rbindlist(eq_rows)
    dframe_eq_df <- as.data.frame(eq_dt)
    row.names(dframe_eq_df) <- NULL
    
    caption_html_eq <- paste0(
      "<p style='text-align: left; margin-left: 0; font-size: ",
      font_size + 2,
      "px; color: maroon; font-weight: bold;'>Cox Linear Predictor Equation (Log-Hazard Link)</p>"
    )
    
    eq_col_names <- if (length(cat_vars) > 0L) c(cat_vars, "", "", "") else c("", "", "")
    eq_align     <- paste0(paste(rep("l", length(cat_vars)), collapse = ""), "rcl")
    
    table_out_eq <- knitr::kable(
      dframe_eq_df,
      format = "html",
      align = eq_align,
      col.names = eq_col_names,
      caption = caption_html_eq,
      escape = FALSE
    ) |>
      kableExtra::kable_styling(
        full_width = FALSE,
        position = "left",
        font_size = font_size
      ) |>
      kableExtra::column_spec(
        column = 1:ncol(dframe_eq_df),
        extra_css = "white-space: nowrap; padding-top: 4px; padding-bottom: 4px; padding-left: 8px; padding-right: 8px;"
      ) |>
      kableExtra::row_spec(
        row = 0,
        bold = TRUE,
        extra_css = "white-space: nowrap; border-bottom: 1.5px solid #333; padding-left: 8px; padding-right: 8px;"
      ) |>
      kableExtra::row_spec(
        row = nrow(dframe_eq_df),
        extra_css = "border-bottom: 1.5px solid #666;"
      ) |>
      kableExtra::footnote(
        general = "Hazard ratio relative to baseline (LP = 0): HR = exp(LP).",
        general_title = "",
        escape = FALSE
      )
    
    if (length(cat_vars) > 0L) {
      table_out_eq <- table_out_eq |>
        kableExtra::column_spec(column = 1:length(cat_vars), bold = TRUE)
    }
  }
  
  # --- 7. KAPLAN-MEIER SURVIVAL PLOT WITH MEDIAN LINES (plot_km) ---
  plot_km <- NULL
  if (isTRUE(add_km)) {
    km_fit <- survival::survfit(y_mf ~ 1, conf.type = "log-log")
    km_sum <- summary(km_fit)
    
    km_df <- data.frame(
      time     = c(0, km_fit$time),
      surv     = c(1, km_fit$surv),
      lower    = c(1, km_fit$lower),
      upper    = c(1, km_fit$upper),
      n.censor = c(0, km_fit$n.censor)
    )
    
    n_km <- nrow(km_df)
    if (n_km > 1L) {
      ci_step_df <- data.frame(
        xmin = km_df$time[-n_km],
        xmax = km_df$time[-1L],
        ymin = pmax(0, km_df$lower[-n_km]),
        ymax = pmin(1, km_df$upper[-n_km])
      )
    } else {
      ci_step_df <- data.frame(xmin = numeric(0), xmax = numeric(0), ymin = numeric(0), ymax = numeric(0))
    }
    
    cens_df <- km_df[km_df$n.censor > 0, , drop = FALSE]
    
    med_surv <- as.numeric(km_sum$table["median"])
    nd_med   <- if (!is.null(nd_num)) as.integer(nd_num) else as.integer(nd_betas)
    base_pt  <- max(10, font_size - 4)
    
    plot_km <- ggplot2::ggplot(km_df, ggplot2::aes(x = .data$time, y = .data$surv)) +
      ggplot2::geom_rect(
        data = ci_step_df,
        ggplot2::aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax),
        inherit.aes = FALSE,
        fill = "#2b5c8f",
        alpha = 0.18
      ) +
      ggplot2::geom_step(color = "#1f4e78", linewidth = 1) +
      ggplot2::scale_y_continuous(limits = c(0, 1), expand = ggplot2::expansion(mult = c(0.02, 0.04))) +
      ggplot2::scale_x_continuous(limits = c(0, NA), expand = ggplot2::expansion(mult = c(0.01, 0.05))) +
      ggplot2::labs(
        x = time,
        y = "Survival Probability"
      ) +
      ggplot2::theme_classic(base_size = base_pt) +
      ggplot2::theme(
        plot.title    = ggplot2::element_text(face = "bold", color = "maroon"),
        plot.subtitle = ggplot2::element_text(color = "#444444")
      )
    
    if (nrow(cens_df) > 0L) {
      plot_km <- plot_km +
        ggplot2::geom_point(
          data = cens_df,
          ggplot2::aes(x = .data$time, y = .data$surv),
          shape = 3,
          size = 2.4,
          color = "#1f4e78"
        )
    }
    
    if (!is.na(med_surv) && is.finite(med_surv)) {
      med_label <- paste0("Median = ", safe_nd(med_surv, nd_med))
      plot_km <- plot_km +
        ggplot2::geom_segment(
          ggplot2::aes(x = 0, xend = med_surv, y = 0.5, yend = 0.5),
          inherit.aes = FALSE,
          linetype = "dashed",
          color = "#b22222",
          linewidth = 0.75
        ) +
        ggplot2::geom_segment(
          ggplot2::aes(x = med_surv, xend = med_surv, y = 0, yend = 0.5),
          inherit.aes = FALSE,
          linetype = "dashed",
          color = "#b22222",
          linewidth = 0.75
        ) +
        ggplot2::annotate(
          "text",
          x = med_surv,
          y = 0.53,
          label = med_label,
          hjust = -0.08,
          vjust = 0,
          color = "#b22222",
          fontface = "bold",
          size = base_pt / 3.2
        )
    }
  }
  
  list(
    table_summ  = table_out_summ,
    table_infe  = table_out_infe,
    table_anova = table_out_anova,
    table_fit   = table_out_fit,
    table_eq    = table_out_eq,
    plot_km     = plot_km,
    model_fit   = fit
  )
}