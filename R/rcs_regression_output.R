#' @title Linear Regression Summary, ANOVA, Model Fit, and Regression Equation Tables
#' @description Fits a linear model (`lm`) and generates formatted HTML tables for
#'   outcome summary statistics, regression coefficients (with SE, 95% CI, t-statistic,
#'   and p-values), ANOVA (Type III SAS/SPSS style or Type I sequential), model fit
#'   statistics, and Minitab-style regression equations using only base R, `data.table`,
#'   `knitr`, and `kableExtra`.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the variables.
#' @param modelFormula A formula object or character string specifying the model
#'   (e.g., `"Sepal.Length ~ Sepal.Width * Species"` or `Sepal.Length ~ Sepal.Width * Species`).
#' @param nd_betas An integer specifying the number of decimal places for outcome summary
#'   statistics, Beta, SE, 95% CI, S, and equation coefficients.
#' @param font_size An integer specifying the font size for the output tables.
#' @param miss_yn A logical value (`FALSE` by default) to include missing count in the
#'   outcome summary and model fit tables.
#' @param miss_text A character string label for missing observations (default `"Mis"`).
#' @param show_intercept A logical value (`FALSE` by default, matching `tbl_regression`) to
#'   include the `(Intercept)` row in the regression table.
#' @param ss_type A character string specifying the Sums of Squares type for global p-values
#'   and the ANOVA table: `"III"` (default, SAS/SPSS Type III) or `"I"` (sequential Type I).
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_summ}: A `kableExtra` HTML table with summary statistics (N, Mean, SD, Median, IQR, Min, Max) of the outcome variable.
#'     \item \strong{table_infe}: A `kableExtra` HTML table with regression coefficients, SEs, 95% CIs, t-statistics, and p-values.
#'     \item \strong{table_anova}: A `kableExtra` HTML table with the ANOVA decomposition.
#'     \item \strong{table_fit}: A `kableExtra` HTML table with N, S, R-squared, Adjusted R-squared, AIC, and BIC.
#'     \item \strong{table_eq}: A `kableExtra` HTML table with Minitab-style regression equation(s).
#'     \item \strong{model_fit}: The underlying `lm` object.
#'   }
#' @examples
#' # Example 1: Interaction model producing one regression equation per Species
#' reg_res <- rcs_regression_output(
#'   data = iris,
#'   modelFormula = Sepal.Length ~ Sepal.Width * Species,
#'   nd_betas = 3,
#'   font_size = 14,
#'   ss_type = "III"
#' )
#'
#' reg_res$table_summ
#' reg_res$table_infe
#' reg_res$table_anova
#' reg_res$table_fit
#' reg_res$table_eq
#'
#' # Example 2: 3-way interaction model (continuous x factor1 x factor2)
#' mtcars_dt <- data.table::as.data.table(mtcars)
#' mtcars_dt[, cyl := factor(cyl)]
#' mtcars_dt[, am := factor(am, labels = c("Automatic", "Manual"))]
#'
#' reg_3way <- rcs_regression_output(
#'   data = mtcars_dt,
#'   modelFormula = mpg ~ wt * cyl * am,
#'   nd_betas = 2,
#'   font_size = 14
#' )
#'
#' reg_3way$table_summ
#' reg_3way$table_infe
#'
#' @export
rcs_regression_output <- function(data, modelFormula, nd_num = 1, nd_betas = 1, font_size = 14,
                                  miss_yn = FALSE, miss_text = "Mis",
                                  show_intercept = FALSE, ss_type = c("III", "I")) {
  
  ss_type <- match.arg(ss_type)
  
  # --- 1. PREPARE DATA AND FIT PRIMARY MODEL (Treatment Contrasts for Beta/CI) ---
  dt <- data.table::as.data.table(data)
  fml <- stats::as.formula(modelFormula)
  
  # Convert character predictors in the formula to factors so xlevels are captured cleanly
  vars_in_fml <- all.vars(fml)
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  fit <- stats::lm(fml, data = dt)
  summ <- summary(fit)
  coefs <- summ$coefficients
  ci <- stats::confint(fit)
  
  outcome_var <- as.character(fml)[2]
  term_labels <- attr(stats::terms(fit), "term.labels")
  assign_idx  <- fit$assign
  coef_names  <- names(stats::coef(fit)) # Matches fit$assign & rownames(ci) 1-to-1
  xlevels     <- fit$xlevels
  
  # --- 1B. BUILD OUTCOME SUMMARY TABLE (table_summ) ---
  y_vec  <- as.numeric(stats::model.response(stats::model.frame(fit)))
  n_used <- stats::nobs(fit)
  n_miss <- if (!is.null(fit$na.action)) length(fit$na.action) else 0L
  
  if (miss_yn) {
    summ_dt <- data.table::data.table(
      Variable = outcome_var,
      N        = as.character(n_used),
      Miss     = as.character(n_miss),
      Mean     = ndformat(mean(y_vec, na.rm = TRUE), nd_num),
      SD       = ndformat(stats::sd(y_vec, na.rm = TRUE), nd_num),
      Median   = ndformat(stats::median(y_vec, na.rm = TRUE), nd_num),
      IQR      = ndformat(stats::IQR(y_vec, na.rm = TRUE), nd_num),
      Min      = ndformat(min(y_vec, na.rm = TRUE), nd_num),
      Max      = ndformat(max(y_vec, na.rm = TRUE), nd_num)
    )
    summ_headers <- c("Outcome", "N", miss_text, "Mean", "SD", "Median", "IQR", "Min", "Max")
    summ_align   <- "lcccccccc"
  } else {
    summ_dt <- data.table::data.table(
      Variable = outcome_var,
      N        = as.character(n_used),
      Mean     = ndformat(mean(y_vec, na.rm = TRUE), nd_num),
      SD       = ndformat(stats::sd(y_vec, na.rm = TRUE), nd_num),
      Median   = ndformat(stats::median(y_vec, na.rm = TRUE), nd_num),
      IQR      = ndformat(stats::IQR(y_vec, na.rm = TRUE), nd_num),
      Min      = ndformat(min(y_vec, na.rm = TRUE), nd_num),
      Max      = ndformat(max(y_vec, na.rm = TRUE), nd_num)
    )
    summ_headers <- c("Outcome", "N", "Mean", "SD", "Median", "IQR", "Min", "Max")
    summ_align   <- "lccccccc"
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
    align = summ_align,
    col.names = summ_headers,
    caption = caption_html_summ,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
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
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 1.5px solid #666;"
    )
  
  # --- 2. COMPUTE ANOVA TABLE DATA (Type III SAS/SPSS vs Type I Sequential) ---
  if (ss_type == "III") {
    mf <- stats::model.frame(fit)
    contrast_list <- list()
    for (nm in names(mf)) {
      if (is.factor(mf[[nm]])) {
        contrast_list[[nm]] <- "contr.sum"
      }
    }
    
    fit_t3 <- if (length(contrast_list) > 0) {
      stats::lm(fml, data = mf, contrasts = contrast_list)
    } else {
      fit
    }
    
    X3 <- stats::model.matrix(fit_t3)
    y3 <- stats::model.response(stats::model.frame(fit_t3))
    w3 <- stats::weights(fit_t3)
    assign3 <- fit_t3$assign
    rss_full <- sum(fit_t3$residuals^2)
    df_res   <- fit_t3$df.residual
    ms_res   <- rss_full / df_res
    
    anova_rows <- lapply(seq_along(term_labels), function(i) {
      cols_to_drop <- which(assign3 == i)
      X_red <- X3[, -cols_to_drop, drop = FALSE]
      fit_red <- if (is.null(w3)) stats::lm.fit(X_red, y3) else stats::lm.wfit(X_red, y3, w3)
      
      rss_red <- sum(fit_red$residuals^2)
      df1     <- abs(df_res - fit_red$df.residual)
      
      if (df1 == 0) {
        ss       <- 0
        ms       <- NA_real_
        f_val    <- NA_real_
        pval_str <- ""
      } else {
        ss       <- rss_red - rss_full
        ms       <- ss / df1
        f_val    <- ms / ms_res
        pval_str <- pvformat(stats::pf(f_val, df1, df_res, lower.tail = FALSE))
      }
      
      data.table::data.table(
        raw_term  = term_labels[i],
        term      = gsub("`", "", gsub(":", " * ", term_labels[i], fixed = TRUE), fixed = TRUE),
        df        = df1,
        sumsq     = ss,
        meansq    = ms,
        statistic = f_val,
        p.value   = pval_str
      )
    })
    
    aov_dt <- data.table::rbindlist(anova_rows)
    res_row <- data.table::data.table(
      raw_term  = "Residuals",
      term      = "Residuals",
      df        = df_res,
      sumsq     = rss_full,
      meansq    = ms_res,
      statistic = NA_real_,
      p.value   = ""
    )
    aov_dt <- rbind(aov_dt, res_row, fill = TRUE)
    
  } else {
    aov_tab <- stats::anova(fit)
    raw_names <- trimws(rownames(aov_tab))
    
    aov_dt <- data.table::data.table(
      raw_term  = raw_names,
      term      = gsub("`", "", gsub(":", " * ", raw_names, fixed = TRUE), fixed = TRUE),
      df        = aov_tab[, "Df"],
      sumsq     = aov_tab[, "Sum Sq"],
      meansq    = aov_tab[, "Mean Sq"],
      statistic = aov_tab[, "F value"],
      p.value   = pvformat(aov_tab[, "Pr(>F)"])
    )
    
    total_row <- data.table::data.table(
      raw_term  = "Total",
      term      = "Total",
      df        = sum(aov_dt$df, na.rm = TRUE),
      sumsq     = sum(aov_dt$sumsq, na.rm = TRUE),
      meansq    = NA_real_,
      statistic = NA_real_,
      p.value   = ""
    )
    aov_dt <- rbind(aov_dt, total_row, fill = TRUE)
  }
  
  global_p_map <- setNames(aov_dt$p.value, aov_dt$raw_term)
  
  # --- 3. BUILD REGRESSION COEFFICIENTS TABLE (table_infe) ---
  rows_list <- list()
  
  format_coef_row <- function(label, cname, p_override = NULL, is_header = FALSE) {
    if (!is.na(cname) && cname %in% rownames(coefs)) {
      pval_str <- if (!is.null(p_override)) p_override else pvformat(coefs[cname, "Pr(>|t|)"])
      data.table::data.table(
        Characteristic = label,
        Beta   = ndformat(coefs[cname, "Estimate"], nd_betas),
        SE     = ndformat(coefs[cname, "Std. Error"], nd_betas),
        CI     = paste0(ndformat(ci[cname, 1], nd_betas), ", ", ndformat(ci[cname, 2], nd_betas)),
        t_stat = ndformat(coefs[cname, "t value"], 2),
        Pval   = pval_str,
        is_header = is_header
      )
    } else {
      # Aliased / rank-deficient term dropped by summary.lm()
      data.table::data.table(
        Characteristic = label,
        Beta   = "—",
        SE     = "—",
        CI     = "—",
        t_stat = "—",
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
        t_stat = "",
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
        t_stat = "",
        Pval   = glob_p,
        is_header = TRUE
      )
      
      rows_list[[length(rows_list) + 1]] <- data.table::data.table(
        Characteristic = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", lvls[1]),
        Beta   = "—",
        SE     = "—",
        CI     = "—",
        t_stat = "—",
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
    "px; color: maroon; font-weight: bold;'>Linear Regression: ",
    outcome_var,
    "</p>"
  )
  
  table_out_infe <- knitr::kable(
    dframe_infe_df,
    format = "html",
    align = "lccccc",
    col.names = c("Characteristic", "Beta", "SE", "95% CI<sup>1</sup>", "t", "P-value<sup>2</sup>"),
    caption = caption_html_infe,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:6,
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
        "CI = Confidence Interval",
        paste0("Global p-values based on Type ", ss_type, " Sums of Squares")
      ),
      escape = FALSE
    )
  
  if (length(header_rows) > 0) {
    table_out_infe <- table_out_infe |>
      kableExtra::row_spec(row = header_rows, bold = TRUE)
  }
  
  # --- 4. FORMAT ANOVA HTML TABLE (table_anova) ---
  data.table::set(aov_dt, j = "raw_term", value = NULL)
  data.table::set(aov_dt, j = "df", value = as.character(aov_dt$df))
  data.table::set(aov_dt, j = "sumsq", value = ndformat(aov_dt$sumsq, 1))
  data.table::set(aov_dt, j = "meansq", value = ndformat(aov_dt$meansq, 1))
  data.table::set(aov_dt, j = "statistic", value = ndformat(aov_dt$statistic, 2))
  aov_dt[is.na(aov_dt)] <- ""
  
  dframe_anova_df <- as.data.frame(aov_dt)
  row.names(dframe_anova_df) <- NULL
  n_anova_rows <- nrow(dframe_anova_df)
  
  caption_html_anova <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Analysis of Variance (Type ",
    ss_type,
    " SS)</p>"
  )
  
  border_rows <- if (ss_type == "I") c(n_anova_rows - 1, n_anova_rows) else n_anova_rows
  
  table_out_anova <- knitr::kable(
    dframe_anova_df,
    format = "html",
    align = "lccccc",
    col.names = c("Source", "df", "Sum of<br>Squares", "Mean Square", "F", "P-value"),
    caption = caption_html_anova,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:6,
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
      row = border_rows,
      extra_css = "border-bottom: 1.5px solid #666; border-top: 1px solid #ddd;"
    )
  
  # --- 5. BUILD MODEL FIT STATISTICS TABLE (table_fit) ---
  if (miss_yn) {
    fit_dt <- data.table::data.table(
      N       = as.character(n_used),
      Miss    = as.character(n_miss),
      S       = ndformat(summ$sigma, nd_betas),
      R2      = ndformat(summ$r.squared, 3),
      Adj_R2  = ndformat(summ$adj.r.squared, 3),
      AIC     = ndformat(stats::AIC(fit), 1),
      BIC     = ndformat(stats::BIC(fit), 1)
    )
    fit_headers <- c("N", miss_text, "S", "R<sup>2</sup>", "Adjusted R<sup>2</sup>", "AIC", "BIC")
    fit_align   <- "ccccccc"
  } else {
    fit_dt <- data.table::data.table(
      N       = as.character(n_used),
      S       = ndformat(summ$sigma, nd_betas),
      R2      = ndformat(summ$r.squared, 3),
      Adj_R2  = ndformat(summ$adj.r.squared, 3),
      AIC     = ndformat(stats::AIC(fit), 1),
      BIC     = ndformat(stats::BIC(fit), 1)
    )
    fit_headers <- c("N", "S", "R<sup>2</sup>", "Adjusted R<sup>2</sup>", "AIC", "BIC")
    fit_align   <- "cccccc"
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
  
  # --- 6. BUILD MINITAB-STYLE REGRESSION EQUATION TABLE (table_eq) ---
  mf_eq <- stats::model.frame(fit)
  pred_vars <- names(mf_eq)[-1]
  cat_vars  <- names(xlevels)
  cont_vars <- setdiff(pred_vars, cat_vars)
  
  # Identify all continuous terms (including continuous main effects and continuous-by-continuous interactions)
  cont_terms <- Filter(function(tl) {
    parts <- gsub("^`|`$", "", strsplit(tl, ":", fixed = TRUE)[[1]])
    all(parts %in% cont_vars)
  }, term_labels)
  
  # Enumerate all combinations of categorical levels (1 row if no categorical variables)
  if (length(cat_vars) > 0) {
    grid_levels <- expand.grid(xlevels, stringsAsFactors = FALSE)
  } else {
    grid_levels <- data.frame(.dummy = 1L)
  }
  
  eq_rows <- lapply(seq_len(nrow(grid_levels)), function(r_idx) {
    # Construct base prediction data.frame with all continuous variables set to 0
    base_nd <- as.list(setNames(rep(0, length(cont_vars)), cont_vars))
    if (length(cat_vars) > 0) {
      for (cv in cat_vars) {
        base_nd[[cv]] <- factor(grid_levels[r_idx, cv], levels = xlevels[[cv]])
      }
    }
    base_df <- as.data.frame(base_nd, check.names = FALSE)
    
    # Intercept for this factor combination
    b0 <- as.numeric(stats::predict(fit, newdata = base_df))
    eq_parts <- character(0)
    
    has_intercept <- attr(stats::terms(fit), "intercept") == 1
    if (has_intercept) {
      eq_parts <- c(eq_parts, ndformat(b0, nd_betas))
    }
    
    # Compute exact slope for each continuous term under this factor combination
    for (ct in cont_terms) {
      parts <- gsub("^`|`$", "", strsplit(ct, ":", fixed = TRUE)[[1]])
      step_df <- base_df
      for (p in parts) {
        step_df[[p]] <- 1
      }
      
      # For continuous-by-continuous interactions (e.g. X1:X2), subtract single-variable main slopes
      if (length(parts) == 1) {
        slope_val <- as.numeric(stats::predict(fit, newdata = step_df)) - b0
      } else {
        # Evaluate f(1,1) - f(1,0) - f(0,1) + f(0,0) (generalized via inclusion-exclusion)
        mm_step <- stats::model.matrix(stats::delete.response(stats::terms(fit)), data = step_df, xlev = xlevels)
        mm_base <- stats::model.matrix(stats::delete.response(stats::terms(fit)), data = base_df, xlev = xlevels)
        b_vec <- stats::coef(fit)
        b_vec[is.na(b_vec)] <- 0
        slope_val <- as.numeric((mm_step - mm_base) %*% b_vec)
        # Subtract lower-order continuous subsets if present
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
        eq_parts <- c(eq_parts, paste0(sign_str, ndformat(abs(slope_val), nd_betas), " ", term_display))
      }
    }
    
    rhs_str <- if (length(eq_parts) > 0) paste(eq_parts, collapse = "") else ndformat(0, nd_betas)
    
    row_dt <- data.table::data.table(
      Outcome = outcome_var,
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
    "px; color: maroon; font-weight: bold;'>Regression Equation</p>"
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

