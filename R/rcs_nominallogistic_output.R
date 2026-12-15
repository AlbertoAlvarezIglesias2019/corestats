#' @title Nominal (Multinomial) Logistic Regression Summary, Analysis of Deviance, Model Fit, and Logit Equation Tables
#' @description Fits a nominal/multinomial baseline-category logistic regression model using
#'   pure base R maximum likelihood estimation (Newton-Raphson / Fisher scoring) and generates
#'   formatted HTML tables for outcome summary counts/percentages, regression coefficients
#'   (Beta, SE, 95% CI, OR, 95% CI for OR, z-statistic, and p-values), Analysis of Deviance
#'   (Type III SAS/SPSS/Minitab style or Type I sequential Likelihood Ratio tests), model fit
#'   statistics, and Minitab-style logit regression equations using only base R, `data.table`,
#'   `knitr`, and `kableExtra`.
#'   By default, the first level of the response variable is used as the reference (baseline)
#'   category unless overridden via `ref_level`.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the variables.
#' @param modelFormula A formula object or character string specifying the model
#'   (e.g., `"Species ~ Sepal.Length + Sepal.Width"` or `Species ~ Sepal.Length + Sepal.Width`).
#' @param ref_level An optional character string specifying the reference (baseline) level
#'   of the outcome variable. If `NULL` (default), the first factor level is used.
#' @param nd_betas An integer specifying the number of decimal places for Beta, SE, 95% CI (Beta),
#'   and logit equation coefficients.
#' @param nd_or An integer specifying the number of decimal places for Odds Ratios (OR) and their 95% CIs.
#' @param nd_cat An integer specifying the number of decimal places for category percentages
#'   displayed in the outcome summary and model fit statistics tables (default `1`).
#' @param font_size An integer specifying the font size for the output tables.
#' @param miss_yn A logical value (`FALSE` by default) to include missing count in the outcome summary
#'   and model fit tables.
#' @param miss_text A character string label for missing observations (default `"Mis"`).
#' @param show_intercept A logical value (`FALSE` by default, matching `tbl_regression`) to
#'   include the `(Intercept)` row in each outcome block of the regression table.
#' @param ss_type A character string specifying the Likelihood Ratio test type for global p-values
#'   and the Analysis of Deviance table: `"III"` (default, Type III marginal LR) or `"I"` (sequential Type I LR).
#' @param ci_type A character string specifying the confidence interval method: `"wald"` (default,
#'   normal-approximation CIs matching SE and z-tests) or `"profile"` (profile likelihood CIs).
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_summ}: A `kableExtra` HTML table with outcome category counts and percentages.
#'     \item \strong{table_infe}: A `kableExtra` HTML table with Beta, SE, 95% CI (Beta), OR, 95% CI (OR), z-statistics, and p-values grouped by outcome comparison.
#'     \item \strong{table_anova}: A `kableExtra` HTML table with the Analysis of Deviance (Likelihood Ratio Chi-Square) decomposition.
#'     \item \strong{table_fit}: A `kableExtra` HTML table with N, category counts, Log-Likelihood, McFadden's R-squared, Nagelkerke R-squared, Multiclass AUC, AIC, and BIC.
#'     \item \strong{table_eq}: A `kableExtra` HTML table with Minitab-style baseline logit regression equations.
#'     \item \strong{model_fit}: A list containing the fitted multinomial model components (`coefficients`, `vcov`, `fitted.values`, `deviance`, `logLik`, `edf`, `nobs`, `xlevels`, `terms`, `formula`, `converged`).
#'   }
#' @examples
#' iris_dt <- data.table::as.data.table(iris)
#'
#' nom_res <- rcs_nominallogistic_output(
#'   data = iris_dt,
#'   modelFormula = Species ~ Sepal.Length + Sepal.Width,
#'   ref_level = "setosa",
#'   nd_betas = 3,
#'   nd_or = 2,
#'   nd_cat = 1,
#'   font_size = 14,
#'   ss_type = "III",
#'   miss_yn=TRUE
#' )
#'
#' nom_res$table_summ
#' nom_res$table_infe
#' nom_res$table_anova
#' nom_res$table_fit
#' nom_res$table_eq
#'
#' @export
rcs_nominallogistic_output <- function(data, modelFormula, ref_level = NULL,
                                       nd_betas = 2, nd_or = 2,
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
  
  safe_pv <- function(p) {
    res <- tryCatch(pvformat(p), error = function(e) NULL)
    if (is.null(res) || length(res) != length(p)) {
      vapply(p, function(val) {
        if (is.na(val)) return("")
        if (val < 0.001) "<0.001" else sprintf("%.3f", val)
      }, character(1))
    } else {
      as.character(res)
    }
  }
  
  # --- INTERNAL PURE BASE R MULTINOMIAL LOGIT MLE SOLVER ---
  fit_multinom_base <- function(X, y_int, K, maxit = 100L, tol = 1e-10) {
    n <- length(y_int)
    p <- ncol(X)
    J <- K - 1L
    
    if (p == 0L) {
      probs <- matrix(1 / K, nrow = n, ncol = K)
      ll <- -n * log(K)
      return(list(
        coef_mat      = matrix(numeric(0), nrow = J, ncol = 0L),
        vcov          = matrix(numeric(0), nrow = 0L, ncol = 0L),
        fitted.values = probs,
        logLik        = ll,
        deviance      = -2 * ll,
        edf           = 0L,
        nobs          = n,
        converged     = TRUE
      ))
    }
    
    Y_ind <- matrix(0, nrow = n, ncol = J)
    for (j in seq_len(J)) {
      Y_ind[, j] <- as.numeric(y_int == (j + 1L))
    }
    
    calc_probs_ll <- function(B_mat) {
      eta_sub <- X %*% B_mat
      eta_all <- cbind(0, eta_sub)
      row_max <- do.call(pmax, as.data.frame(eta_all))
      exp_eta <- exp(eta_all - row_max)
      sum_exp <- rowSums(exp_eta)
      lse     <- row_max + log(sum_exp)
      probs   <- exp_eta / sum_exp
      ll      <- sum(eta_all[cbind(seq_len(n), y_int)] - lse)
      list(probs = probs, ll = ll)
    }
    
    calc_grad_hess <- function(probs) {
      P_sub <- probs[, -1L, drop = FALSE]
      grad  <- as.vector(crossprod(X, Y_ind - P_sub))
      H     <- matrix(0, nrow = p * J, ncol = p * J)
      for (j in seq_len(J)) {
        idx_j <- ((j - 1L) * p + 1L):(j * p)
        pj <- P_sub[, j]
        w_jj <- pj * (1 - pj)
        H[idx_j, idx_j] <- crossprod(X, X * w_jj)
        if (j < J) {
          for (m in (j + 1L):J) {
            idx_m <- ((m - 1L) * p + 1L):(m * p)
            w_jm <- -pj * P_sub[, m]
            H_jm <- crossprod(X, X * w_jm)
            H[idx_j, idx_m] <- H_jm
            H[idx_m, idx_j] <- t(H_jm)
          }
        }
      }
      list(grad = grad, H = H)
    }
    
    # Initialize at marginal log-odds for intercept if present, else 0
    beta <- rep(0, p * J)
    if (all(X[, 1L] == 1)) {
      n1 <- max(1L, sum(y_int == 1L))
      for (j in seq_len(J)) {
        nj <- max(1L, sum(y_int == (j + 1L)))
        beta[(j - 1L) * p + 1L] <- log(nj / n1)
      }
    }
    
    cur <- calc_probs_ll(matrix(beta, nrow = p, ncol = J))
    converged <- FALSE
    
    for (iter in seq_len(maxit)) {
      gh <- calc_grad_hess(cur$probs)
      if (max(abs(gh$grad)) < tol) {
        converged <- TRUE
        break
      }
      step <- tryCatch(
        solve(gh$H, gh$grad),
        error = function(e) {
          solve(gh$H + diag(1e-6, nrow(gh$H)), gh$grad)
        }
      )
      alpha <- 1.0
      accepted <- FALSE
      while (alpha >= 1e-8) {
        beta_try <- beta + alpha * step
        try_res  <- calc_probs_ll(matrix(beta_try, nrow = p, ncol = J))
        if (is.finite(try_res$ll) && try_res$ll >= cur$ll - 1e-12) {
          beta <- beta_try
          cur  <- try_res
          accepted <- TRUE
          break
        }
        alpha <- alpha * 0.5
      }
      if (!accepted || max(abs(alpha * step)) < tol) {
        converged <- TRUE
        break
      }
    }
    
    # BFGS polish fallback if Newton line search did not converge
    if (!converged) {
      opt <- stats::optim(
        par = beta,
        fn = function(b) -calc_probs_ll(matrix(b, nrow = p, ncol = J))$ll,
        gr = function(b) {
          pr <- calc_probs_ll(matrix(b, nrow = p, ncol = J))$probs
          -as.vector(crossprod(X, Y_ind - pr[, -1L, drop = FALSE]))
        },
        method = "BFGS",
        control = list(maxit = 500L, reltol = tol)
      )
      beta <- opt$par
      cur  <- calc_probs_ll(matrix(beta, nrow = p, ncol = J))
      converged <- (opt$convergence == 0L)
    }
    
    gh_final <- calc_grad_hess(cur$probs)
    vcov_mat <- tryCatch(
      solve(gh_final$H),
      error = function(e) {
        eig <- eigen(gh_final$H, symmetric = TRUE)
        pos <- eig$values > 1e-10
        if (!any(pos)) return(matrix(NA_real_, nrow(gh_final$H), ncol(gh_final$H)))
        eig$vectors[, pos, drop = FALSE] %*%
          diag(1 / eig$values[pos], nrow = sum(pos)) %*%
          t(eig$vectors[, pos, drop = FALSE])
      }
    )
    
    # Transpose to (K-1) x p to match standard multinomial coefficient layout
    coef_mat <- t(matrix(beta, nrow = p, ncol = J))
    
    list(
      coef_mat      = coef_mat,
      vcov          = vcov_mat,
      fitted.values = cur$probs,
      logLik        = cur$ll,
      deviance      = -2 * cur$ll,
      edf           = p * J,
      nobs          = n,
      converged     = converged
    )
  }
  
  # --- 1. PREPARE DATA AND FIT PRIMARY MODEL ---
  dt <- data.table::copy(data.table::as.data.table(data))
  fml <- stats::as.formula(modelFormula)
  outcome_var <- as.character(fml)[2]
  
  # Convert character variables in the formula to factors
  vars_in_fml <- all.vars(fml)
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  if (outcome_var %in% names(dt)) {
    if (!is.factor(dt[[outcome_var]])) {
      data.table::set(dt, j = outcome_var, value = as.factor(dt[[outcome_var]]))
    }
    if (!is.null(ref_level)) {
      if (!ref_level %in% levels(dt[[outcome_var]])) {
        stop(sprintf("Specified 'ref_level' (%s) is not a valid level of '%s'.", ref_level, outcome_var))
      }
      data.table::set(dt, j = outcome_var, value = stats::relevel(dt[[outcome_var]], ref = ref_level))
    }
  }
  
  # Build clean complete-case model frame so null/reduced models share identical rows
  mf_full <- stats::model.frame(fml, data = dt, na.action = stats::na.omit)
  n_miss  <- nrow(dt) - nrow(mf_full)
  n_used  <- nrow(mf_full)
  
  resp_col   <- stats::model.response(mf_full)
  out_levels <- levels(resp_col)
  K_levels   <- length(out_levels)
  if (K_levels < 2L) {
    stop("Outcome variable must have at least 2 levels.")
  }
  ref_cat   <- out_levels[1L]
  comp_cats <- out_levels[-1L]
  y_int     <- as.integer(resp_col)
  
  # --- 1B. BUILD OUTCOME SUMMARY TABLE (table_summ) ---
  cat_counts <- table(resp_col)
  cat_labels <- vapply(out_levels, function(lv) {
    if (identical(lv, ref_cat)) paste0(lv, " (Reference)") else lv
  }, character(1))
  cat_n_vec <- vapply(out_levels, function(lv) as.integer(cat_counts[[lv]]), integer(1))
  cat_pct_vec <- paste0(safe_nd(100 * cat_n_vec / n_used, nd_cat), "%")
  pct_tot <- paste0(safe_nd(100, nd_cat), "%")
  
  if (miss_yn) {
    summ_dt <- data.table::data.table(
      Category = c(cat_labels, "Total", miss_text),
      n        = as.character(c(cat_n_vec, n_used, n_miss)),
      Pct      = c(cat_pct_vec, pct_tot, "")
    )
  } else {
    summ_dt <- data.table::data.table(
      Category = c(cat_labels, "Total"),
      n        = as.character(c(cat_n_vec, n_used)),
      Pct      = c(cat_pct_vec, pct_tot)
    )
  }
  
  dframe_summ_df <- as.data.frame(summ_dt)
  row.names(dframe_summ_df) <- NULL
  total_row_idx <- K_levels + 1L
  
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
      row = total_row_idx,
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
  
  terms_obj  <- stats::terms(fml, data = mf_full)
  X_full     <- stats::model.matrix(terms_obj, data = mf_full)
  coef_names <- colnames(X_full)
  xlevels    <- stats::.getXlevels(terms_obj, mf_full)
  
  fit_raw <- fit_multinom_base(X_full, y_int, K_levels)
  
  coef_mat <- fit_raw$coef_mat
  rownames(coef_mat) <- comp_cats
  colnames(coef_mat) <- coef_names
  
  vcov_mat <- fit_raw$vcov
  full_par_names <- as.vector(outer(coef_names, comp_cats, paste, sep = ":"))
  dimnames(vcov_mat) <- list(full_par_names, full_par_names)
  
  se_vec <- sqrt(diag(vcov_mat))
  se_mat <- matrix(
    se_vec,
    nrow = length(comp_cats),
    ncol = length(coef_names),
    byrow = TRUE,
    dimnames = list(comp_cats, coef_names)
  )
  
  colnames(fit_raw$fitted.values) <- out_levels
  
  # Confidence intervals per outcome comparison
  z_crit <- stats::qnorm(0.975)
  ci_list <- lapply(comp_cats, function(cat_name) {
    b_row  <- coef_mat[cat_name, ]
    se_row <- se_mat[cat_name, ]
    mat <- cbind(b_row - z_crit * se_row, b_row + z_crit * se_row)
    rownames(mat) <- coef_names
    mat
  })
  names(ci_list) <- comp_cats
  
  # Optional pure base R profile likelihood CIs
  if (ci_type == "profile") {
    p_cols <- ncol(X_full)
    J_cats <- length(comp_cats)
    beta_hat_vec <- as.vector(t(coef_mat))
    target_dev <- fit_raw$deviance + stats::qchisq(0.95, df = 1L)
    
    Y_ind_prof <- matrix(0, nrow = n_used, ncol = J_cats)
    for (j in seq_len(J_cats)) Y_ind_prof[, j] <- as.numeric(y_int == (j + 1L))
    
    prof_dev_fn <- function(par_idx, val) {
      free_idx <- setdiff(seq_along(beta_hat_vec), par_idx)
      if (length(free_idx) == 0L) {
        b_full <- val
        eta_all <- cbind(0, X_full %*% matrix(b_full, nrow = p_cols, ncol = J_cats))
        rmax <- do.call(pmax, as.data.frame(eta_all))
        lse  <- rmax + log(rowSums(exp(eta_all - rmax)))
        return(-2 * sum(eta_all[cbind(seq_len(n_used), y_int)] - lse))
      }
      opt_sub <- stats::optim(
        par = beta_hat_vec[free_idx],
        fn = function(b_free) {
          b_all <- beta_hat_vec
          b_all[par_idx]  <- val
          b_all[free_idx] <- b_free
          eta_all <- cbind(0, X_full %*% matrix(b_all, nrow = p_cols, ncol = J_cats))
          rmax <- do.call(pmax, as.data.frame(eta_all))
          lse  <- rmax + log(rowSums(exp(eta_all - rmax)))
          -2 * sum(eta_all[cbind(seq_len(n_used), y_int)] - lse)
        },
        method = "BFGS",
        control = list(maxit = 200L)
      )
      opt_sub$value
    }
    
    for (j in seq_len(J_cats)) {
      cat_name <- comp_cats[j]
      for (c_i in seq_len(p_cols)) {
        par_idx <- (j - 1L) * p_cols + c_i
        b0_val  <- beta_hat_vec[par_idx]
        se0_val <- se_vec[par_idx]
        if (!is.finite(se0_val) || se0_val <= 0) next
        
        low_bound <- tryCatch({
          stats::uniroot(
            function(v) prof_dev_fn(par_idx, v) - target_dev,
            interval = c(b0_val - 6 * se0_val, b0_val),
            tol = 1e-4
          )$root
        }, error = function(e) ci_list[[cat_name]][c_i, 1L])
        
        high_bound <- tryCatch({
          stats::uniroot(
            function(v) prof_dev_fn(par_idx, v) - target_dev,
            interval = c(b0_val, b0_val + 6 * se0_val),
            tol = 1e-4
          )$root
        }, error = function(e) ci_list[[cat_name]][c_i, 2L])
        
        ci_list[[cat_name]][c_i, ] <- c(low_bound, high_bound)
      }
    }
  }
  
  term_labels <- attr(terms_obj, "term.labels")
  assign_idx  <- attr(X_full, "assign")
  
  # --- 2. COMPUTE ANALYSIS OF DEVIANCE TABLE (Type III Marginal LR vs Type I Sequential LR) ---
  dev_full <- fit_raw$deviance
  edf_full <- fit_raw$edf
  df_res   <- n_used * length(comp_cats) - edf_full
  
  if (ss_type == "III") {
    pred_names <- names(mf_full)[-1L]
    contrast_list <- list()
    for (nm in pred_names) {
      if (is.factor(mf_full[[nm]])) {
        contrast_list[[nm]] <- "contr.sum"
      }
    }
    
    X3 <- if (length(contrast_list) > 0L) {
      stats::model.matrix(terms_obj, data = mf_full, contrasts.arg = contrast_list)
    } else {
      X_full
    }
    fit_t3  <- if (length(contrast_list) > 0L) fit_multinom_base(X3, y_int, K_levels) else fit_raw
    assign3 <- attr(X3, "assign")
    dev_t3  <- fit_t3$deviance
    edf_t3  <- fit_t3$edf
    
    anova_rows <- lapply(seq_along(term_labels), function(i) {
      cols_to_drop <- which(assign3 == i)
      X_red   <- X3[, -cols_to_drop, drop = FALSE]
      fit_red <- fit_multinom_base(X_red, y_int, K_levels)
      
      dev_red <- fit_red$deviance
      df1     <- abs(edf_t3 - fit_red$edf)
      
      if (df1 == 0L) {
        lr_chisq <- NA_real_
        pval_str <- ""
      } else {
        lr_chisq <- max(0, dev_red - dev_t3)
        pval_str <- safe_pv(stats::pchisq(lr_chisq, df = df1, lower.tail = FALSE))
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
    # Sequential Type I Likelihood Ratio tests
    has_int <- attr(terms_obj, "intercept") == 1L
    X_init  <- if (has_int) matrix(1, nrow = n_used, ncol = 1L) else matrix(0, nrow = n_used, ncol = 0L)
    fit_prev <- fit_multinom_base(X_init, y_int, K_levels)
    
    anova_rows <- lapply(seq_along(term_labels), function(i) {
      keep_cols <- which(assign_idx <= i)
      X_curr    <- X_full[, keep_cols, drop = FALSE]
      fit_curr  <- fit_multinom_base(X_curr, y_int, K_levels)
      df1       <- abs(fit_curr$edf - fit_prev$edf)
      
      if (df1 == 0L) {
        lr_chisq <- NA_real_
        pval_str <- ""
      } else {
        lr_chisq <- max(0, fit_prev$deviance - fit_curr$deviance)
        pval_str <- safe_pv(stats::pchisq(lr_chisq, df = df1, lower.tail = FALSE))
      }
      
      fit_prev <<- fit_curr
      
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
  }
  
  global_p_map <- setNames(aov_dt$p.value, aov_dt$raw_term)
  
  # --- 3. BUILD NOMINAL LOGISTIC REGRESSION COEFFICIENTS TABLE (table_infe) ---
  all_rows_list <- list()
  pack_ranges   <- list()
  
  for (cat_name in comp_cats) {
    start_row <- length(all_rows_list) + 1L
    b_vec  <- coef_mat[cat_name, ]
    se_vec_cat <- se_mat[cat_name, ]
    ci_mat <- ci_list[[cat_name]]
    
    format_coef_row <- function(label, cname, p_override = NULL, is_header = FALSE) {
      if (!is.na(cname) && cname %in% names(b_vec)) {
        beta_val <- b_vec[[cname]]
        se_val   <- se_vec_cat[[cname]]
        ci_low   <- ci_mat[cname, 1L]
        ci_high  <- ci_mat[cname, 2L]
        z_val    <- beta_val / se_val
        wald_p   <- 2 * stats::pnorm(abs(z_val), lower.tail = FALSE)
        pval_str <- if (!is.null(p_override)) p_override else safe_pv(wald_p)
        
        data.table::data.table(
          Characteristic = label,
          Beta   = safe_nd(beta_val, nd_betas),
          SE     = safe_nd(se_val, nd_betas),
          CI     = paste0(safe_nd(ci_low, nd_betas), ", ", safe_nd(ci_high, nd_betas)),
          OR     = safe_nd(exp(beta_val), nd_or, is_or = TRUE),
          OR_CI  = paste0(safe_nd(exp(ci_low), nd_or, is_or = TRUE), ", ", safe_nd(exp(ci_high), nd_or, is_or = TRUE)),
          z_stat = safe_nd(z_val, 2),
          Pval   = if (length(pval_str) == 0L) "" else as.character(pval_str[1L]),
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
      all_rows_list[[length(all_rows_list) + 1L]] <- format_coef_row("(Intercept)", "(Intercept)", is_header = TRUE)
    }
    
    for (i in seq_along(term_labels)) {
      t_name <- term_labels[i]
      idx <- which(assign_idx == i)
      glob_p <- if (t_name %in% names(global_p_map)) global_p_map[[t_name]] else ""
      
      # Case A: Interaction Term
      if (grepl(":", t_name, fixed = TRUE)) {
        header_label <- gsub("`", "", gsub(":", " * ", t_name, fixed = TRUE), fixed = TRUE)
        
        all_rows_list[[length(all_rows_list) + 1L]] <- data.table::data.table(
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
        
        term_parts <- strsplit(t_name, ":", fixed = TRUE)[[1L]]
        
        for (c_idx in idx) {
          cname <- coef_names[c_idx]
          c_parts <- strsplit(cname, ":", fixed = TRUE)[[1L]]
          clean_parts <- mapply(function(tp, cp) {
            tp_clean <- gsub("`", "", tp, fixed = TRUE)
            cp_clean <- gsub("`", "", cp, fixed = TRUE)
            if (tp_clean %in% names(xlevels)) sub(paste0("^", tp_clean), "", cp_clean) else cp_clean
          }, term_parts, c_parts, SIMPLIFY = TRUE)
          
          all_rows_list[[length(all_rows_list) + 1L]] <- format_coef_row(
            label = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", paste(clean_parts, collapse = " * ")),
            cname = cname,
            is_header = FALSE
          )
        }
        
        # Case B: Categorical / Factor Main Effect
      } else if (gsub("`", "", t_name, fixed = TRUE) %in% names(xlevels)) {
        t_clean <- gsub("`", "", t_name, fixed = TRUE)
        lvls <- xlevels[[t_clean]]
        
        all_rows_list[[length(all_rows_list) + 1L]] <- data.table::data.table(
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
        
        all_rows_list[[length(all_rows_list) + 1L]] <- data.table::data.table(
          Characteristic = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", lvls[1L]),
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
          lvl_label <- if (k + 1L <= length(lvls)) lvls[k + 1L] else sub(paste0("^", t_name), "", cname)
          
          all_rows_list[[length(all_rows_list) + 1L]] <- format_coef_row(
            label = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", lvl_label),
            cname = cname,
            is_header = FALSE
          )
        }
        
        # Case C: Continuous Main Effect
      } else {
        for (c_idx in idx) {
          cname <- coef_names[c_idx]
          c_label <- gsub("`", "", if (length(idx) == 1L) t_name else cname, fixed = TRUE)
          c_pval  <- if (length(idx) == 1L && nzchar(glob_p)) glob_p else NULL
          all_rows_list[[length(all_rows_list) + 1L]] <- format_coef_row(
            label = c_label,
            cname = cname,
            p_override = c_pval,
            is_header = TRUE
          )
        }
      }
    }
    
    end_row <- length(all_rows_list)
    pack_ranges[[paste0(outcome_var, " = ", cat_name, " (vs. ", ref_cat, ")")]] <- c(start_row, end_row)
  }
  
  res_dt <- data.table::rbindlist(all_rows_list)
  header_rows <- which(res_dt$is_header)
  data.table::set(res_dt, j = "is_header", value = NULL)
  
  dframe_infe_df <- as.data.frame(res_dt)
  row.names(dframe_infe_df) <- NULL
  
  caption_html_infe <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Nominal Logistic Regression: ",
    outcome_var, " (Reference = ", ref_cat, ")",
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
        "OR = Odds Ratio / Relative Risk Ratio vs. reference outcome category",
        paste0("Global p-values based on Type ", ss_type, " Likelihood Ratio Chi-Square tests across all outcome categories")
      ),
      escape = FALSE
    )
  
  if (length(header_rows) > 0L) {
    table_out_infe <- table_out_infe |>
      kableExtra::row_spec(row = header_rows, bold = TRUE)
  }
  
  for (grp_label in names(pack_ranges)) {
    rng <- pack_ranges[[grp_label]]
    table_out_infe <- table_out_infe |>
      kableExtra::pack_rows(
        group_label = grp_label,
        start_row = rng[1L],
        end_row = rng[2L],
        label_row_css = "background-color: #f7f7f7; color: #333; font-weight: bold; border-top: 1.5px solid #999; border-bottom: 1px solid #ccc; padding-left: 8px;"
      )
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
  fit_null <- fit_multinom_base(matrix(1, nrow = n_used, ncol = 1L), y_int, K_levels)
  dev_res  <- fit_raw$deviance
  dev_null <- fit_null$deviance
  
  mcfadden_r2   <- 1 - (dev_res / dev_null)
  cox_snell_r2  <- 1 - exp((dev_res - dev_null) / n_used)
  nagelkerke_r2 <- cox_snell_r2 / (1 - exp(-dev_null / n_used))
  
  # Hand & Till (2001) macro-averaged multiclass AUC
  prob_mat <- fit_raw$fitted.values
  pair_combs <- utils::combn(out_levels, 2L, simplify = FALSE)
  pair_aucs <- vapply(pair_combs, function(pr) {
    c1 <- pr[1L]
    c2 <- pr[2L]
    idx_sub <- which(resp_col %in% c(c1, c2))
    y_sub <- resp_col[idx_sub]
    n1 <- sum(y_sub == c1)
    n2 <- sum(y_sub == c2)
    if (n1 == 0L || n2 == 0L) return(NA_real_)
    
    p_c1 <- prob_mat[idx_sub, c1]
    a_12 <- (sum(rank(p_c1)[y_sub == c1]) - n1 * (n1 + 1) / 2) / (n1 * n2)
    
    p_c2 <- prob_mat[idx_sub, c2]
    a_21 <- (sum(rank(p_c2)[y_sub == c2]) - n2 * (n2 + 1) / 2) / (n2 * n1)
    
    0.5 * (a_12 + a_21)
  }, numeric(1))
  auc_val <- mean(pair_aucs, na.rm = TRUE)
  
  loglik_val <- fit_raw$logLik
  aic_val    <- -2 * loglik_val + 2 * fit_raw$edf
  bic_val    <- -2 * loglik_val + log(n_used) * fit_raw$edf
  
  # Category counts summary
  cat_summary <- paste(
    vapply(out_levels, function(lv) {
      cnt <- as.integer(cat_counts[[lv]])
      pct <- safe_nd(100 * cnt / n_used, nd_cat)
      paste0(lv, ": ", cnt, " (", pct, "%)")
    }, character(1)),
    collapse = "<br>"
  )
  
  if (miss_yn) {
    fit_dt <- data.table::data.table(
      N          = as.character(n_used),
      Miss       = as.character(n_miss),
      Categories = cat_summary,
      LogLik     = safe_nd(loglik_val, 2),
      McFadden   = safe_nd(mcfadden_r2, 3),
      Nagelkerke = safe_nd(nagelkerke_r2, 3),
      AUC        = safe_nd(auc_val, 3),
      AIC        = safe_nd(aic_val, 1),
      BIC        = safe_nd(bic_val, 1)
    )
    fit_headers <- c(
      "N", miss_text, paste0(outcome_var, " Distribution"),
      "Log-Lik", "McFadden R<sup>2</sup>", "Nagelkerke R<sup>2</sup>",
      "Multiclass AUC", "AIC", "BIC"
    )
    fit_align <- "cclcccccc"
  } else {
    fit_dt <- data.table::data.table(
      N          = as.character(n_used),
      Categories = cat_summary,
      LogLik     = safe_nd(loglik_val, 2),
      McFadden   = safe_nd(mcfadden_r2, 3),
      Nagelkerke = safe_nd(nagelkerke_r2, 3),
      AUC        = safe_nd(auc_val, 3),
      AIC        = safe_nd(aic_val, 1),
      BIC        = safe_nd(bic_val, 1)
    )
    fit_headers <- c(
      "N", paste0(outcome_var, " Distribution"),
      "Log-Lik", "McFadden R<sup>2</sup>", "Nagelkerke R<sup>2</sup>",
      "Multiclass AUC", "AIC", "BIC"
    )
    fit_align <- "clcccccc"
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
  pred_vars <- names(mf_full)[-1L]
  cat_vars  <- names(xlevels)
  cont_vars <- setdiff(pred_vars, cat_vars)
  
  cont_terms <- Filter(function(tl) {
    parts <- gsub("^`|`$", "", strsplit(tl, ":", fixed = TRUE)[[1L]])
    all(parts %in% cont_vars)
  }, term_labels)
  
  if (length(cat_vars) > 0L) {
    grid_levels <- expand.grid(xlevels, stringsAsFactors = FALSE)
  } else {
    grid_levels <- data.frame(.dummy = 1L)
  }
  
  rhs_terms_only <- stats::delete.response(terms_obj)
  has_intercept  <- attr(rhs_terms_only, "intercept") == 1L
  
  eq_rows <- list()
  for (cat_idx in seq_along(comp_cats)) {
    cat_name  <- comp_cats[cat_idx]
    b_vec     <- coef_mat[cat_name, ]
    b_vec[is.na(b_vec)] <- 0
    lhs_label <- paste0("Y'<sub>", cat_idx, "</sub> [logit P(", outcome_var, " = ", cat_name, " / ", ref_cat, ")]")
    
    for (r_idx in seq_len(nrow(grid_levels))) {
      base_nd <- as.list(setNames(rep(0, length(cont_vars)), cont_vars))
      if (length(cat_vars) > 0L) {
        for (cv in cat_vars) {
          base_nd[[cv]] <- factor(grid_levels[r_idx, cv], levels = xlevels[[cv]])
        }
      }
      base_df <- as.data.frame(base_nd, check.names = FALSE)
      mm_base <- stats::model.matrix(rhs_terms_only, data = base_df, xlev = xlevels)
      
      b0 <- as.numeric(mm_base %*% b_vec)
      eq_parts <- character(0)
      
      if (has_intercept) {
        eq_parts <- c(eq_parts, safe_nd(b0, nd_betas))
      }
      
      for (ct in cont_terms) {
        parts <- gsub("^`|`$", "", strsplit(ct, ":", fixed = TRUE)[[1L]])
        step_df <- base_df
        for (p in parts) {
          step_df[[p]] <- 1
        }
        
        mm_step <- stats::model.matrix(rhs_terms_only, data = step_df, xlev = xlevels)
        slope_val <- as.numeric((mm_step - mm_base) %*% b_vec)
        
        if (length(parts) > 1L) {
          for (sub_k in seq_len(length(parts) - 1L)) {
            sub_combs <- utils::combn(parts, sub_k, simplify = FALSE)
            for (sc in sub_combs) {
              sub_df <- base_df
              for (sp in sc) sub_df[[sp]] <- 1
              mm_sub <- stats::model.matrix(rhs_terms_only, data = sub_df, xlev = xlevels)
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
      eq_rows[[length(eq_rows) + 1L]] <- row_dt
    }
  }
  
  eq_dt <- data.table::rbindlist(eq_rows)
  dframe_eq_df <- as.data.frame(eq_dt)
  row.names(dframe_eq_df) <- NULL
  
  caption_html_eq <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Nominal Logistic Regression Equations (Baseline Logit Link)</p>"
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
      general = paste0(
        "Category probabilities: P(", outcome_var, " = ", ref_cat, ") = 1 / [1 + &Sigma; exp(Y'<sub>j</sub>)]; ",
        "P(", outcome_var, " = j) = exp(Y'<sub>j</sub>) / [1 + &Sigma; exp(Y'<sub>m</sub>)]"
      ),
      general_title = "",
      escape = FALSE
    )
  
  if (length(cat_vars) > 0L) {
    table_out_eq <- table_out_eq |>
      kableExtra::column_spec(column = 1:length(cat_vars), bold = TRUE)
  }
  
  model_fit_obj <- list(
    coefficients  = coef_mat,
    vcov          = vcov_mat,
    fitted.values = fit_raw$fitted.values,
    deviance      = fit_raw$deviance,
    logLik        = fit_raw$logLik,
    edf           = fit_raw$edf,
    nobs          = n_used,
    xlevels       = xlevels,
    terms         = terms_obj,
    formula       = fml,
    converged     = fit_raw$converged
  )
  
  list(
    table_summ  = table_out_summ,
    table_infe  = table_out_infe,
    table_anova = table_out_anova,
    table_fit   = table_out_fit,
    table_eq    = table_out_eq,
    model_fit   = model_fit_obj
  )
}