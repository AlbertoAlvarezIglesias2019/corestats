#' @title Binary Logistic Regression Summary, Analysis of Deviance, Model Fit, and Logit Equation Tables
#' @description Fits a binary logistic regression model (`glm` with `binomial(link = "logit")`)
#'   and generates formatted HTML tables for outcome summary counts/percentages, regression
#'   coefficients (Beta, SE, 95% CI, OR, 95% CI for OR, z-statistic, and p-values), Analysis of
#'   Deviance (Type III SAS/SPSS/Minitab style or Type I sequential Likelihood Ratio tests), model
#'   fit statistics, and Minitab-style logit regression equations using only base R, `data.table`,
#'   `knitr`, and `kableExtra`.
#'   When the response variable is already a `factor`, its first (reference) level is treated
#'   as the event of interest; otherwise, R's default event coding (`1`, `TRUE`, or second level)
#'   is preserved.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the variables.
#' @param modelFormula A formula object or character string specifying the model
#'   (e.g., `"am ~ mpg + vs"` or `am ~ mpg + vs`).
#' @param nd_betas An integer specifying the number of decimal places for Beta, SE, 95% CI (Beta),
#'   and logit equation coefficients.
#' @param nd_or An integer specifying the number of decimal places for Odds Ratios (OR) and their 95% CIs.
#' @param nd_cat An integer specifying the number of decimal places for outcome category percentages
#'   in the outcome summary and model fit statistics tables (default `1`).
#' @param font_size An integer specifying the font size for the output tables.
#' @param miss_yn A logical value (`FALSE` by default) to include missing count in the outcome summary
#'   and model fit tables.
#' @param miss_text A character string label for missing observations (default `"Mis"`).
#' @param show_intercept A logical value (`FALSE` by default, matching `tbl_regression`) to
#'   include the `(Intercept)` row in the regression table.
#' @param ss_type A character string specifying the Likelihood Ratio test type for global p-values
#'   and the Analysis of Deviance table: `"III"` (default, Type III marginal LR) or `"I"` (sequential Type I LR).
#' @param ci_type A character string specifying the confidence interval method: `"wald"` (default,
#'   fast normal-approximation CIs matching SE and z-tests) or `"profile"` (profile likelihood CIs).
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_summ}: A `kableExtra` HTML table with outcome category counts and percentages.
#'     \item \strong{table_infe}: A `kableExtra` HTML table with Beta, SE, 95% CI (Beta), OR, 95% CI (OR), z-statistics, and p-values.
#'     \item \strong{table_anova}: A `kableExtra` HTML table with the Analysis of Deviance (Likelihood Ratio Chi-Square) decomposition.
#'     \item \strong{table_fit}: A `kableExtra` HTML table with N, Events, Log-Likelihood, McFadden's R-squared, Nagelkerke R-squared, AUC, AIC, and BIC.
#'     \item \strong{table_eq}: A `kableExtra` HTML table with Minitab-style logit regression equation(s).
#'     \item \strong{model_fit}: The underlying `glm` object.
#'   }
#' @examples
#' mtcars_dt <- data.table::as.data.table(mtcars)
#' mtcars_dt[, vs := factor(vs, labels = c("V-shaped", "Straight"))]
#' mtcars_dt[, am := factor(am, labels = c("Automatic", "Manual"))]
#' # Set the event of interest ("Manual") as the reference level:
#' mtcars_dt[, am := relevel(am, ref = "Manual")]
#'
#' logit_res <- rcs_blogistic_output(
#'   data = mtcars_dt,
#'   modelFormula = am ~ mpg + vs,
#'   nd_betas = 3,
#'   nd_or = 2,
#'   nd_cat = 1,
#'   font_size = 14,
#'   ss_type = "III",
#'   miss_yn=TRUE
#' )
#'
#' logit_res$table_summ
#' logit_res$table_infe
#' logit_res$table_anova
#' logit_res$table_fit
#' logit_res$table_eq
#'
#' @export
rcs_blogistic_output <- function(data, modelFormula, nd_betas = 2, nd_or = 2,
                                 nd_cat = 1, font_size = 14, miss_yn = FALSE,
                                 miss_text = "Mis", show_intercept = FALSE,
                                 ss_type = c("III", "I"),
                                 ci_type = c("wald", "profile")) {
  
  ss_type <- match.arg(ss_type)
  ci_type <- match.arg(ci_type)
  
  safe_nd <- function(x, nd, is_or = FALSE) {
    vapply(x, function(val) {
      if (is.na(val)) return(NA_character_)
      if (is.infinite(val)) return(if (val > 0) "Inf" else "-Inf")
      if (is_or && abs(val) > 1e6) return(">999999")
      res <- tryCatch(ndformat(val, nd), error = function(e) NULL)
      if (is.null(res) || length(res) == 0L || !nzchar(as.character(res[1]))) {
        sprintf(paste0("%.", nd, "f"), val)
      } else {
        as.character(res[1])
      }
    }, character(1))
  }
  
  # --- 1. PREPARE DATA AND FIT PRIMARY MODEL (Treatment Contrasts for Beta/OR/CI) ---
  dt <- data.table::copy(data.table::as.data.table(data))
  fml <- stats::as.formula(modelFormula)
  outcome_var <- as.character(fml)[2]
  
  # If the response is already a factor, treat its reference (first) level as the event of interest
  if (outcome_var %in% names(dt) && is.factor(dt[[outcome_var]]) && nlevels(dt[[outcome_var]]) >= 2L) {
    non_event_lvl <- levels(dt[[outcome_var]])[2L]
    data.table::set(dt, j = outcome_var, value = stats::relevel(dt[[outcome_var]], ref = non_event_lvl))
  }
  
  # Convert any remaining character variables in the formula to factors
  vars_in_fml <- all.vars(fml)
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  fit <- stats::glm(fml, data = dt, family = stats::binomial(link = "logit"))
  summ <- summary(fit)
  coefs <- summ$coefficients
  
  ci <- if (ci_type == "profile") {
    tryCatch(
      suppressMessages(stats::confint(fit)),
      error = function(e) stats::confint.default(fit)
    )
  } else {
    stats::confint.default(fit)
  }
  
  resp_col <- stats::model.response(stats::model.frame(fit))
  if (is.factor(resp_col)) {
    non_event_level <- levels(resp_col)[1]
    event_level     <- levels(resp_col)[2]
  } else if (is.logical(resp_col)) {
    non_event_level <- "FALSE"
    event_level     <- "TRUE"
  } else {
    u_resp          <- sort(unique(resp_col))
    non_event_level <- as.character(u_resp[1])
    event_level     <- as.character(u_resp[2])
  }
  
  term_labels <- attr(stats::terms(fit), "term.labels")
  assign_idx  <- attr(stats::model.matrix(fit), "assign")
  coef_names  <- names(stats::coef(fit))
  xlevels     <- fit$xlevels
  
  # --- 1B. BUILD OUTCOME SUMMARY TABLE (table_summ) ---
  n_used   <- stats::nobs(fit)
  n_miss   <- if (!is.null(fit$na.action)) length(fit$na.action) else 0L
  y_bin    <- as.numeric(fit$y)
  n_events <- sum(y_bin == 1, na.rm = TRUE)
  n_nonev  <- sum(y_bin == 0, na.rm = TRUE)
  pct_ev   <- safe_nd(100 * n_events / n_used, nd_cat)
  pct_no   <- safe_nd(100 * n_nonev / n_used, nd_cat)
  pct_tot  <- safe_nd(100, nd_cat)
  
  if (miss_yn) {
    summ_dt <- data.table::data.table(
      Category = c(paste0(event_level, " (Event)"), non_event_level, "Total", miss_text),
      n        = as.character(c(n_events, n_nonev, n_used, n_miss)),
      Pct      = c(paste0(pct_ev, "%"), paste0(pct_no, "%"), paste0(pct_tot, "%"), "")
    )
  } else {
    summ_dt <- data.table::data.table(
      Category = c(paste0(event_level, " (Event)"), non_event_level, "Total"),
      n        = as.character(c(n_events, n_nonev, n_used)),
      Pct      = paste0(c(pct_ev, pct_no, pct_tot), "%")
    )
  }
  
  dframe_summ_df <- as.data.frame(summ_dt)
  row.names(dframe_summ_df) <- NULL
  
  caption_html_summ <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Outcome Summary: ",
    outcome_var,
    "</p>"
  )
  
  table_out_summ <- knitr::kable(
    dframe_summ_df,
    format = "html",
    align = "lcc",
    col.names = c(outcome_var, "n", "%"),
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
  
  # --- 2. COMPUTE ANALYSIS OF DEVIANCE TABLE (Type III Marginal LR vs Type I Sequential LR) ---
  if (ss_type == "III") {
    mf <- stats::model.frame(fit)
    pred_names <- names(mf)[-1]
    contrast_list <- list()
    for (nm in pred_names) {
      if (is.factor(mf[[nm]])) {
        contrast_list[[nm]] <- "contr.sum"
      }
    }
    
    fit_t3 <- if (length(contrast_list) > 0) {
      stats::glm(fml, data = mf, family = stats::binomial(link = "logit"), contrasts = contrast_list)
    } else {
      fit
    }
    
    X3 <- stats::model.matrix(fit_t3)
    y3 <- fit_t3$y
    w3 <- fit_t3$prior.weights
    off3 <- fit_t3$offset
    assign3 <- attr(X3, "assign")
    dev_full <- fit_t3$deviance
    df_res   <- fit_t3$df.residual
    
    anova_rows <- lapply(seq_along(term_labels), function(i) {
      cols_to_drop <- which(assign3 == i)
      X_red <- X3[, -cols_to_drop, drop = FALSE]
      fit_red <- stats::glm.fit(
        x = X_red, y = y3, weights = w3, offset = off3,
        family = stats::binomial(link = "logit")
      )
      
      dev_red <- fit_red$deviance
      df1     <- abs(df_res - fit_red$df.residual)
      
      if (df1 == 0) {
        lr_chisq <- NA_real_
        pval_str <- ""
      } else {
        lr_chisq <- max(0, dev_red - dev_full)
        pval_str <- pvformat(stats::pchisq(lr_chisq, df = df1, lower.tail = FALSE))
      }
      
      data.table::data.table(
        raw_term  = term_labels[i],
        term      = gsub("`", "", gsub(":", " * ", term_labels[i], fixed = TRUE), fixed = TRUE),
        df        = df1,
        deviance  = lr_chisq,
        p.value   = pval_str
      )
    })
    
    aov_dt <- data.table::rbindlist(anova_rows)
    res_row <- data.table::data.table(
      raw_term  = "Residual Deviance",
      term      = "Residual Deviance",
      df        = df_res,
      deviance  = dev_full,
      p.value   = ""
    )
    aov_dt <- rbind(aov_dt, res_row, fill = TRUE)
    
  } else {
    aov_tab <- stats::anova(fit, test = "Chisq")
    raw_names <- trimws(rownames(aov_tab))
    keep_idx <- which(raw_names != "NULL")
    
    aov_dt <- data.table::data.table(
      raw_term  = raw_names[keep_idx],
      term      = gsub("`", "", gsub(":", " * ", raw_names[keep_idx], fixed = TRUE), fixed = TRUE),
      df        = aov_tab[keep_idx, "Df"],
      deviance  = aov_tab[keep_idx, "Deviance"],
      p.value   = pvformat(aov_tab[keep_idx, "Pr(>Chi)"])
    )
    
    res_row <- data.table::data.table(
      raw_term  = "Residual Deviance",
      term      = "Residual Deviance",
      df        = fit$df.residual,
      deviance  = fit$deviance,
      p.value   = ""
    )
    aov_dt <- rbind(aov_dt, res_row, fill = TRUE)
  }
  
  global_p_map <- setNames(aov_dt$p.value, aov_dt$raw_term)
  
  # --- 3. BUILD LOGISTIC REGRESSION COEFFICIENTS TABLE (table_infe) ---
  rows_list <- list()
  
  format_coef_row <- function(label, cname, p_override = NULL, is_header = FALSE) {
    if (!is.na(cname) && cname %in% rownames(coefs)) {
      beta_val <- coefs[cname, "Estimate"]
      ci_low   <- ci[cname, 1]
      ci_high  <- ci[cname, 2]
      pval_str <- if (!is.null(p_override)) p_override else pvformat(coefs[cname, "Pr(>|z|)"])
      
      data.table::data.table(
        Characteristic = label,
        Beta   = safe_nd(beta_val, nd_betas),
        SE     = safe_nd(coefs[cname, "Std. Error"], nd_betas),
        CI     = paste0(safe_nd(ci_low, nd_betas), ", ", safe_nd(ci_high, nd_betas)),
        OR     = safe_nd(exp(beta_val), nd_or, is_or = TRUE),
        OR_CI  = paste0(safe_nd(exp(ci_low), nd_or, is_or = TRUE), ", ", safe_nd(exp(ci_high), nd_or, is_or = TRUE)),
        z_stat = safe_nd(coefs[cname, "z value"], 2),
        Pval   = if (length(pval_str) == 0L) "" else as.character(pval_str[1]),
        is_header = is_header
      )
    } else {
      data.table::data.table(
        Characteristic = label,
        Beta   = "—",
        SE     = "—",
        CI     = "—",
        OR     = "—",
        OR_CI  = "—",
        z_stat = "—",
        Pval   = if (!is.null(p_override)) p_override else "",
        is_header = is_header
      )
    }
  }
  
  if (show_intercept && "(Intercept)" %in% coef_names) {
    rows_list[[length(rows_list) + 1]] <- format_coef_row("(Intercept)", "(Intercept)", is_header = TRUE)
  }
  
  for (i in seq_along(term_labels)) {
    t_name <- term_labels[i]
    idx <- which(assign_idx == i)
    glob_p <- if (t_name %in% names(global_p_map)) global_p_map[[t_name]] else ""
    
    # Case A: Interaction Term
    if (grepl(":", t_name, fixed = TRUE)) {
      header_label <- gsub("`", "", gsub(":", " * ", t_name, fixed = TRUE), fixed = TRUE)
      
      rows_list[[length(rows_list) + 1]] <- data.table::data.table(
        Characteristic = header_label,
        Beta   = "",
        SE     = "",
        CI     = "",
        OR     = "",
        OR_CI  = "",
        z_stat = "",
        Pval   = glob_p,
        is_header = TRUE
      )
      
      term_parts <- strsplit(t_name, ":", fixed = TRUE)[[1]]
      
      for (c_idx in idx) {
        cname <- coef_names[c_idx]
        c_parts <- strsplit(cname, ":", fixed = TRUE)[[1]]
        clean_parts <- mapply(function(tp, cp) {
          tp_clean <- gsub("`", "", tp, fixed = TRUE)
          cp_clean <- gsub("`", "", cp, fixed = TRUE)
          if (tp_clean %in% names(xlevels)) sub(paste0("^", tp_clean), "", cp_clean) else cp_clean
        }, term_parts, c_parts, SIMPLIFY = TRUE)
        
        rows_list[[length(rows_list) + 1]] <- format_coef_row(
          label = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", paste(clean_parts, collapse = " * ")),
          cname = cname,
          is_header = FALSE
        )
      }
      
      # Case B: Categorical / Factor Main Effect
    } else if (gsub("`", "", t_name, fixed = TRUE) %in% names(xlevels)) {
      t_clean <- gsub("`", "", t_name, fixed = TRUE)
      lvls <- xlevels[[t_clean]]
      
      rows_list[[length(rows_list) + 1]] <- data.table::data.table(
        Characteristic = t_clean,
        Beta   = "",
        SE     = "",
        CI     = "",
        OR     = "",
        OR_CI  = "",
        z_stat = "",
        Pval   = glob_p,
        is_header = TRUE
      )
      
      rows_list[[length(rows_list) + 1]] <- data.table::data.table(
        Characteristic = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", lvls[1]),
        Beta   = "—",
        SE     = "—",
        CI     = "—",
        OR     = safe_nd(1, nd_or),
        OR_CI  = "—",
        z_stat = "—",
        Pval   = "",
        is_header = FALSE
      )
      
      for (k in seq_along(idx)) {
        c_idx <- idx[k]
        cname <- coef_names[c_idx]
        lvl_label <- if (k + 1 <= length(lvls)) lvls[k + 1] else sub(paste0("^", t_name), "", cname)
        
        rows_list[[length(rows_list) + 1]] <- format_coef_row(
          label = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", lvl_label),
          cname = cname,
          is_header = FALSE
        )
      }
      
      # Case C: Continuous Main Effect
    } else {
      for (c_idx in idx) {
        cname <- coef_names[c_idx]
        c_label <- gsub("`", "", if (length(idx) == 1) t_name else cname, fixed = TRUE)
        c_pval  <- if (length(idx) == 1 && nzchar(glob_p)) glob_p else NULL
        rows_list[[length(rows_list) + 1]] <- format_coef_row(
          label = c_label,
          cname = cname,
          p_override = c_pval,
          is_header = TRUE
        )
      }
    }
  }
  
  res_dt <- data.table::rbindlist(rows_list)
  header_rows <- which(res_dt$is_header)
  data.table::set(res_dt, j = "is_header", value = NULL)
  
  dframe_infe_df <- as.data.frame(res_dt)
  row.names(dframe_infe_df) <- NULL
  
  caption_html_infe <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Binary Logistic Regression: ",
    outcome_var, " (Event = ", event_level, ")",
    "</p>"
  )
  
  table_out_infe <- knitr::kable(
    dframe_infe_df,
    format = "html",
    align = "lccccccc",
    col.names = c(
      "Characteristic", "Beta", "SE", "95% CI<sup>1</sup>",
      "OR<sup>2</sup>", "95% CI (OR)<sup>1</sup>", "z", "P-value<sup>3</sup>"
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
        paste0("CI = Confidence Interval (", ifelse(ci_type == "wald", "Wald", "Profile Likelihood"), ")"),
        "OR = Odds Ratio",
        paste0("Global p-values based on Type ", ss_type, " Likelihood Ratio Chi-Square tests")
      ),
      escape = FALSE
    )
  
  if (length(header_rows) > 0) {
    table_out_infe <- table_out_infe |>
      kableExtra::row_spec(row = header_rows, bold = TRUE)
  }
  
  # --- 4. FORMAT ANALYSIS OF DEVIANCE TABLE (table_anova) ---
  data.table::set(aov_dt, j = "raw_term", value = NULL)
  data.table::set(aov_dt, j = "df", value = as.character(aov_dt$df))
  data.table::set(aov_dt, j = "deviance", value = safe_nd(aov_dt$deviance, 2))
  aov_dt[is.na(aov_dt)] <- ""
  
  dframe_anova_df <- as.data.frame(aov_dt)
  row.names(dframe_anova_df) <- NULL
  n_anova_rows <- nrow(dframe_anova_df)
  
  caption_html_anova <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Analysis of Deviance (Type ",
    ss_type,
    " Likelihood Ratio Test)</p>"
  )
  
  table_out_anova <- knitr::kable(
    dframe_anova_df,
    format = "html",
    align = "lccc",
    col.names = c("Source", "df", "Deviance<br>(LR &chi;<sup>2</sup>)", "P-value"),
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
      row = n_anova_rows,
      extra_css = "border-bottom: 1.5px solid #666; border-top: 1px solid #ddd;"
    )
  
  # --- 5. BUILD MODEL FIT STATISTICS TABLE (table_fit) ---
  dev_res  <- fit$deviance
  dev_null <- fit$null.deviance
  mcfadden_r2   <- 1 - (dev_res / dev_null)
  cox_snell_r2  <- 1 - exp((dev_res - dev_null) / n_used)
  nagelkerke_r2 <- cox_snell_r2 / (1 - exp(-dev_null / n_used))
  
  p_hat <- stats::fitted(fit)
  auc_val <- if (n_events > 0 && n_nonev > 0) {
    (sum(rank(p_hat)[y_bin == 1]) - n_events * (n_events + 1) / 2) / (n_events * n_nonev)
  } else {
    NA_real_
  }
  
  loglik_val <- as.numeric(stats::logLik(fit))
  
  if (miss_yn) {
    fit_dt <- data.table::data.table(
      N          = as.character(n_used),
      Miss       = as.character(n_miss),
      Events     = paste0(n_events, " (", pct_ev, "%)"),
      LogLik     = safe_nd(loglik_val, 2),
      McFadden   = safe_nd(mcfadden_r2, 3),
      Nagelkerke = safe_nd(nagelkerke_r2, 3),
      AUC        = safe_nd(auc_val, 3),
      AIC        = safe_nd(stats::AIC(fit), 1),
      BIC        = safe_nd(stats::BIC(fit), 1)
    )
    fit_headers <- c(
      "N", miss_text, paste0("Events (", event_level, ")"),
      "Log-Lik", "McFadden R<sup>2</sup>", "Nagelkerke R<sup>2</sup>",
      "AUC", "AIC", "BIC"
    )
    fit_align <- "ccccccccc"
  } else {
    fit_dt <- data.table::data.table(
      N          = as.character(n_used),
      Events     = paste0(n_events, " (", pct_ev, "%)"),
      LogLik     = safe_nd(loglik_val, 2),
      McFadden   = safe_nd(mcfadden_r2, 3),
      Nagelkerke = safe_nd(nagelkerke_r2, 3),
      AUC        = safe_nd(auc_val, 3),
      AIC        = safe_nd(stats::AIC(fit), 1),
      BIC        = safe_nd(stats::BIC(fit), 1)
    )
    fit_headers <- c(
      "N", paste0("Events (", event_level, ")"),
      "Log-Lik", "McFadden R<sup>2</sup>", "Nagelkerke R<sup>2</sup>",
      "AUC", "AIC", "BIC"
    )
    fit_align <- "cccccccc"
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
  
  # --- 6. BUILD MINITAB-STYLE LOGIT REGRESSION EQUATION TABLE (table_eq) ---
  mf_eq <- stats::model.frame(fit)
  pred_vars <- names(mf_eq)[-1]
  cat_vars  <- names(xlevels)
  cont_vars <- setdiff(pred_vars, cat_vars)
  
  cont_terms <- Filter(function(tl) {
    parts <- gsub("^`|`$", "", strsplit(tl, ":", fixed = TRUE)[[1]])
    all(parts %in% cont_vars)
  }, term_labels)
  
  if (length(cat_vars) > 0) {
    grid_levels <- expand.grid(xlevels, stringsAsFactors = FALSE)
  } else {
    grid_levels <- data.frame(.dummy = 1L)
  }
  
  lhs_label <- paste0("Y' [logit P(", outcome_var, " = ", event_level, ")]")
  
  eq_rows <- lapply(seq_len(nrow(grid_levels)), function(r_idx) {
    base_nd <- as.list(setNames(rep(0, length(cont_vars)), cont_vars))
    if (length(cat_vars) > 0) {
      for (cv in cat_vars) {
        base_nd[[cv]] <- factor(grid_levels[r_idx, cv], levels = xlevels[[cv]])
      }
    }
    base_df <- as.data.frame(base_nd, check.names = FALSE)
    
    b0 <- as.numeric(stats::predict(fit, newdata = base_df, type = "link"))
    eq_parts <- character(0)
    
    has_intercept <- attr(stats::terms(fit), "intercept") == 1
    if (has_intercept) {
      eq_parts <- c(eq_parts, safe_nd(b0, nd_betas))
    }
    
    for (ct in cont_terms) {
      parts <- gsub("^`|`$", "", strsplit(ct, ":", fixed = TRUE)[[1]])
      step_df <- base_df
      for (p in parts) {
        step_df[[p]] <- 1
      }
      
      if (length(parts) == 1) {
        slope_val <- as.numeric(stats::predict(fit, newdata = step_df, type = "link")) - b0
      } else {
        mm_step <- stats::model.matrix(stats::delete.response(stats::terms(fit)), data = step_df, xlev = xlevels)
        mm_base <- stats::model.matrix(stats::delete.response(stats::terms(fit)), data = base_df, xlev = xlevels)
        b_vec <- stats::coef(fit)
        b_vec[is.na(b_vec)] <- 0
        slope_val <- as.numeric((mm_step - mm_base) %*% b_vec)
        if (length(parts) > 1) {
          for (sub_k in seq_len(length(parts) - 1)) {
            sub_combs <- utils::combn(parts, sub_k, simplify = FALSE)
            for (sc in sub_combs) {
              sub_df <- base_df
              for (sp in sc) sub_df[[sp]] <- 1
              mm_sub <- stats::model.matrix(stats::delete.response(stats::terms(fit)), data = sub_df, xlev = xlevels)
              slope_val <- slope_val - as.numeric((mm_sub - mm_base) %*% b_vec)
            }
          }
        }
      }
      
      if (!is.na(slope_val) && abs(slope_val) > 1e-12) {
        sign_str <- if (length(eq_parts) == 0) {
          if (slope_val < 0) "-" else ""
        } else {
          if (slope_val < 0) " - " else " + "
        }
        term_display <- gsub("`", "", gsub(":", "*", ct, fixed = TRUE), fixed = TRUE)
        eq_parts <- c(eq_parts, paste0(sign_str, safe_nd(abs(slope_val), nd_betas), " ", term_display))
      }
    }
    
    rhs_str <- if (length(eq_parts) > 0) paste(eq_parts, collapse = "") else safe_nd(0, nd_betas)
    
    row_dt <- data.table::data.table(
      Outcome = lhs_label,
      EqSign  = "=",
      RHS     = rhs_str
    )
    
    if (length(cat_vars) > 0) {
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
    "px; color: maroon; font-weight: bold;'>Logistic Regression Equation (Logit Link)</p>"
  )
  
  eq_col_names <- if (length(cat_vars) > 0) c(cat_vars, "", "", "") else c("", "", "")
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
      general = paste0("Probability of event: P(", outcome_var, " = ", event_level, ") = exp(Y') / [1 + exp(Y')]"),
      general_title = "",
      escape = FALSE
    )
  
  if (length(cat_vars) > 0) {
    table_out_eq <- table_out_eq |>
      kableExtra::column_spec(column = 1:length(cat_vars), bold = TRUE)
  }
  
  list(
    table_summ  = table_out_summ,
    table_infe  = table_out_infe,
    table_anova = table_out_anova,
    table_fit   = table_out_fit,
    table_eq    = table_out_eq,
    model_fit   = fit
  )
}