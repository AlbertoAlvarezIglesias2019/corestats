#' @title Ordinal (Proportional Odds) Logistic Regression Summary, Analysis of Deviance, Model Fit, and Logit Equation Tables (Minitab Parameterization)
#' @description Fits a proportional odds (cumulative logit) ordinal logistic regression model using
#'   pure base R maximum likelihood estimation (BFGS + Newton-Raphson polishing) under Minitab's
#'   cumulative logit parameterization \eqn{\text{logit}[P(Y \le j \mid \mathbf{X})] = \zeta_j + \mathbf{X}\boldsymbol{\beta}},
#'   and generates formatted HTML tables for outcome summary counts/percentages, regression coefficients
#'   (Beta, SE, 95% CI, OR, 95% CI for OR, z-statistic, and p-values), Analysis of Deviance
#'   (Type III SAS/SPSS/Minitab style or Type I sequential Likelihood Ratio tests), model fit
#'   statistics, and Minitab-style cumulative logit regression equations using only base R,
#'   `data.table`, `knitr`, and `kableExtra`.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the variables.
#' @param modelFormula A formula object or character string specifying the model.
#' @param ordered_levels An optional character vector specifying the exact ordering of the
#'   outcome variable levels from lowest to highest. If `NULL` (default), existing factor
#'   level ordering is preserved.
#' @param nd_betas An integer specifying the number of decimal places for Beta, SE, 95% CI (Beta),
#'   and cumulative logit equation coefficients.
#' @param nd_or An integer specifying the number of decimal places for Odds Ratios (OR) and their 95% CIs.
#' @param nd_cat An integer specifying the number of decimal places for category percentages
#'   displayed in the outcome summary and model fit statistics tables (default `1`).
#' @param font_size An integer specifying the font size for the output tables.
#' @param miss_yn A logical value (`FALSE` by default) to include missing count in the outcome summary
#'   and model fit tables.
#' @param miss_text A character string label for missing observations (default `"Mis"`).
#' @param show_intercept A logical value (`FALSE` by default) to include the cumulative threshold
#'   (`level_j|level_{j+1}`) rows in the regression table.
#' @param ss_type A character string specifying the Likelihood Ratio test type: `"III"` (default) or `"I"`.
#' @param ci_type A character string specifying the confidence interval method: `"wald"` (default) or `"profile"`.
#' @param info_type A character string specifying the information matrix used to compute standard errors
#'   and Wald intervals: `"expected"` (default, Fisher information matching Minitab/SAS/SPSS) or
#'   `"observed"` (negative observed Hessian).
#'
#' @return A `list` containing `table_summ`, `table_infe`, `table_anova`, `table_fit`, `table_eq`, and `model_fit`.
#' @export
rcs_ordinallogistic_output <- function(data, modelFormula, ordered_levels = NULL,
                                       nd_betas = 2, nd_or = 2,
                                       nd_cat = 1, font_size = 14, miss_yn = FALSE,
                                       miss_text = "Mis", show_intercept = FALSE,
                                       ss_type = c("III", "I"),
                                       ci_type = c("wald", "profile"),
                                       info_type = c("expected", "observed")) {
  
  ss_type   <- match.arg(ss_type)
  ci_type   <- match.arg(ci_type)
  info_type <- match.arg(info_type)
  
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
  
  # --- INTERNAL PURE BASE R PROPORTIONAL ODDS (CUMULATIVE LOGIT) MLE SOLVER ---
  # Minitab Parameterization: logit[P(Y <= j | x)] = zeta_j + x' * beta, j = 1, ..., K - 1
  fit_polr_base <- function(X, y_int, K, info = "expected", maxit = 200L, tol = 1e-10) {
    n <- length(y_int)
    p <- ncol(X)
    J <- K - 1L
    
    gamma_to_zeta <- function(gamma) {
      if (J == 1L) return(gamma[1L])
      c(gamma[1L], gamma[1L] + cumsum(exp(pmin(gamma[-1L], 20))))
    }
    
    zeta_to_gamma <- function(zeta) {
      if (J == 1L) return(zeta[1L])
      diffs <- pmax(diff(zeta), 1e-6)
      c(zeta[1L], log(diffs))
    }
    
    calc_probs_ll <- function(zeta, beta) {
      if (any(!is.finite(zeta)) || any(diff(zeta) <= 0)) {
        return(list(probs = NULL, ll = -Inf))
      }
      eta <- if (p > 0L) as.vector(X %*% beta) else rep(0, n)
      cum_probs <- matrix(0, nrow = n, ncol = K + 1L)
      cum_probs[, K + 1L] <- 1
      for (j in seq_len(J)) {
        cum_probs[, j + 1L] <- stats::plogis(zeta[j] + eta)
      }
      probs <- cum_probs[, 2:(K + 1L), drop = FALSE] - cum_probs[, 1:K, drop = FALSE]
      probs <- pmax(probs, 1e-15)
      ll    <- sum(log(probs[cbind(seq_len(n), y_int)]))
      list(probs = probs, ll = ll)
    }
    
    # Observed gradient & observed Hessian wrt theta = (zeta_1..zeta_J, beta_1..beta_p)
    calc_grad_hess_theta <- function(zeta, beta) {
      eta <- if (p > 0L) as.vector(X %*% beta) else rep(0, n)
      C_mat <- matrix(0, nrow = n, ncol = K + 1L)
      D_mat <- matrix(0, nrow = n, ncol = K + 1L)
      E_mat <- matrix(0, nrow = n, ncol = K + 1L)
      C_mat[, K + 1L] <- 1
      
      for (j in seq_len(J)) {
        cj <- stats::plogis(zeta[j] + eta)
        dj <- cj * (1 - cj)
        ej <- dj * (1 - 2 * cj)
        C_mat[, j + 1L] <- cj
        D_mat[, j + 1L] <- dj
        E_mat[, j + 1L] <- ej
      }
      
      idx_hi <- cbind(seq_len(n), y_int + 1L)
      idx_lo <- cbind(seq_len(n), y_int)
      
      pk   <- pmax(C_mat[idx_hi] - C_mat[idx_lo], 1e-15)
      d_hi <- D_mat[idx_hi]
      d_lo <- D_mat[idx_lo]
      e_hi <- E_mat[idx_hi]
      e_lo <- E_mat[idx_lo]
      
      g_eta <- (d_hi - d_lo) / pk
      h_eta <- ((d_hi - d_lo)^2) / (pk^2) - (e_hi - e_lo) / pk
      
      grad_zeta <- numeric(J)
      H_zz <- matrix(0, nrow = J, ncol = J)
      H_zb <- matrix(0, nrow = J, ncol = p)
      
      for (j in seq_len(J)) {
        is_hi <- (y_int == j)
        is_lo <- (y_int == (j + 1L))
        
        g_zj <- ifelse(is_hi, d_hi / pk, ifelse(is_lo, -d_lo / pk, 0))
        grad_zeta[j] <- sum(g_zj)
        
        h_zjj <- ifelse(
          is_hi,
          (d_hi^2) / (pk^2) - e_hi / pk,
          ifelse(is_lo, (d_lo^2) / (pk^2) + e_lo / pk, 0)
        )
        H_zz[j, j] <- sum(h_zjj)
        
        if (j < J) {
          is_adj <- (y_int == (j + 1L))
          h_adj  <- sum(ifelse(is_adj, -(d_hi * d_lo) / (pk^2), 0))
          H_zz[j, j + 1L] <- h_adj
          H_zz[j + 1L, j] <- h_adj
        }
        
        if (p > 0L) {
          h_zji_eta <- ifelse(
            is_hi,
            (d_hi * (d_hi - d_lo)) / (pk^2) - e_hi / pk,
            ifelse(is_lo, -(d_lo * (d_hi - d_lo)) / (pk^2) + e_lo / pk, 0)
          )
          H_zb[j, ] <- as.vector(crossprod(X, h_zji_eta))
        }
      }
      
      if (p > 0L) {
        grad_beta <- as.vector(crossprod(X, g_eta))
        H_bb      <- crossprod(X, X * h_eta)
        grad      <- c(grad_zeta, grad_beta)
        H         <- rbind(cbind(H_zz, H_zb), cbind(t(H_zb), H_bb))
      } else {
        grad <- grad_zeta
        H    <- H_zz
      }
      
      list(grad = grad, H = H)
    }
    
    # Expected (Fisher) Information Matrix E[-d^2 ell / d theta^2] (matches Minitab/SAS/SPSS)
    calc_fisher_info_theta <- function(zeta, beta) {
      eta <- if (p > 0L) as.vector(X %*% beta) else rep(0, n)
      C_mat <- matrix(0, nrow = n, ncol = K + 1L)
      D_mat <- matrix(0, nrow = n, ncol = K + 1L)
      C_mat[, K + 1L] <- 1
      
      for (j in seq_len(J)) {
        cj <- stats::plogis(zeta[j] + eta)
        C_mat[, j + 1L] <- cj
        D_mat[, j + 1L] <- cj * (1 - cj)
      }
      
      P_mat <- pmax(C_mat[, 2:(K + 1L), drop = FALSE] - C_mat[, 1:K, drop = FALSE], 1e-15)
      
      I_zz <- matrix(0, nrow = J, ncol = J)
      I_zb <- matrix(0, nrow = J, ncol = p)
      
      for (j in seq_len(J)) {
        dj <- D_mat[, j + 1L]
        I_zz[j, j] <- sum((dj^2) * (1 / P_mat[, j] + 1 / P_mat[, j + 1L]))
        
        if (j < J) {
          dj1 <- D_mat[, j + 2L]
          off_val <- -sum((dj * dj1) / P_mat[, j + 1L])
          I_zz[j, j + 1L] <- off_val
          I_zz[j + 1L, j] <- off_val
        }
        
        if (p > 0L) {
          w_zb <- dj * (
            (dj - D_mat[, j]) / P_mat[, j] -
              (D_mat[, j + 2L] - dj) / P_mat[, j + 1L]
          )
          I_zb[j, ] <- as.vector(crossprod(X, w_zb))
        }
      }
      
      if (p > 0L) {
        w_bb <- rep(0, n)
        for (k in seq_len(K)) {
          diff_d <- D_mat[, k + 1L] - D_mat[, k]
          w_bb <- w_bb + (diff_d^2) / P_mat[, k]
        }
        I_bb <- crossprod(X, X * w_bb)
        rbind(cbind(I_zz, I_zb), cbind(t(I_zb), I_bb))
      } else {
        I_zz
      }
    }
    
    invert_info <- function(I_mat) {
      tryCatch(
        solve(I_mat),
        error = function(e) {
          eig <- eigen(I_mat, symmetric = TRUE)
          pos <- eig$values > 1e-10
          if (!any(pos)) return(matrix(NA_real_, nrow(I_mat), ncol(I_mat)))
          eig$vectors[, pos, drop = FALSE] %*%
            diag(1 / eig$values[pos], nrow = sum(pos)) %*%
            t(eig$vectors[, pos, drop = FALSE])
        }
      )
    }
    
    cum_emp <- cumsum(tabulate(y_int, nbins = K))[seq_len(J)] / n
    cum_emp <- pmin(pmax(cum_emp, 0.01), 0.99)
    zeta_init <- stats::qlogis(cum_emp)
    if (J > 1L) {
      for (j in 2:J) {
        if (zeta_init[j] <= zeta_init[j - 1L]) {
          zeta_init[j] <- zeta_init[j - 1L] + 0.25
        }
      }
    }
    
    if (p == 0L) {
      res0  <- calc_probs_ll(zeta_init, numeric(0))
      info0 <- if (info == "expected") calc_fisher_info_theta(zeta_init, numeric(0)) else calc_grad_hess_theta(zeta_init, numeric(0))$H
      vcov0 <- invert_info(info0)
      return(list(
        zeta          = zeta_init,
        beta          = numeric(0),
        vcov          = vcov0,
        fitted.values = res0$probs,
        logLik        = res0$ll,
        deviance      = -2 * res0$ll,
        edf           = J,
        nobs          = n,
        converged     = TRUE
      ))
    }
    
    par_init <- c(zeta_to_gamma(zeta_init), rep(0, p))
    
    opt <- stats::optim(
      par = par_init,
      fn = function(par) {
        z <- gamma_to_zeta(par[seq_len(J)])
        b <- par[(J + 1L):(J + p)]
        val <- -calc_probs_ll(z, b)$ll
        if (!is.finite(val)) 1e12 else val
      },
      method = "BFGS",
      control = list(maxit = maxit, reltol = tol)
    )
    
    zeta <- gamma_to_zeta(opt$par[seq_len(J)])
    beta <- opt$par[(J + 1L):(J + p)]
    cur  <- calc_probs_ll(zeta, beta)
    converged <- (opt$convergence == 0L)
    
    for (iter in seq_len(25L)) {
      gh <- calc_grad_hess_theta(zeta, beta)
      if (any(!is.finite(gh$grad)) || max(abs(gh$grad)) < tol) {
        converged <- TRUE
        break
      }
      step <- tryCatch(solve(gh$H, gh$grad), error = function(e) NULL)
      if (is.null(step)) break
      
      alpha <- 1.0
      accepted <- FALSE
      while (alpha >= 1e-8) {
        theta_try <- c(zeta, beta) + alpha * step
        z_try <- theta_try[seq_len(J)]
        b_try <- theta_try[(J + 1L):(J + p)]
        if (all(diff(z_try) > 1e-8)) {
          try_res <- calc_probs_ll(z_try, b_try)
          if (is.finite(try_res$ll) && try_res$ll >= cur$ll - 1e-12) {
            zeta <- z_try
            beta <- b_try
            cur  <- try_res
            accepted <- TRUE
            break
          }
        }
        alpha <- alpha * 0.5
      }
      if (!accepted || max(abs(alpha * step)) < tol) {
        converged <- TRUE
        break
      }
    }
    
    info_final <- if (info == "expected") {
      calc_fisher_info_theta(zeta, beta)
    } else {
      calc_grad_hess_theta(zeta, beta)$H
    }
    vcov_mat <- invert_info(info_final)
    
    list(
      zeta          = zeta,
      beta          = beta,
      vcov          = vcov_mat,
      fitted.values = cur$probs,
      logLik        = cur$ll,
      deviance      = -2 * cur$ll,
      edf           = J + p,
      nobs          = n,
      converged     = converged
    )
  }
  
  # --- 1. PREPARE DATA AND FIT PRIMARY MODEL ---
  dt <- data.table::copy(data.table::as.data.table(data))
  fml <- stats::as.formula(modelFormula)
  outcome_var <- as.character(fml)[2]
  
  vars_in_fml <- all.vars(fml)
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  if (outcome_var %in% names(dt)) {
    if (!is.null(ordered_levels)) {
      if (!all(ordered_levels %in% unique(as.character(stats::na.omit(dt[[outcome_var]]))))) {
        stop(sprintf("Specified 'ordered_levels' do not match the observed levels of '%s'.", outcome_var))
      }
      data.table::set(dt, j = outcome_var, value = factor(dt[[outcome_var]], levels = ordered_levels, ordered = TRUE))
    } else if (!is.factor(dt[[outcome_var]])) {
      data.table::set(dt, j = outcome_var, value = factor(dt[[outcome_var]], ordered = TRUE))
    } else if (!is.ordered(dt[[outcome_var]])) {
      data.table::set(dt, j = outcome_var, value = factor(dt[[outcome_var]], levels = levels(dt[[outcome_var]]), ordered = TRUE))
    }
  }
  
  pred_vars_raw <- setdiff(vars_in_fml, outcome_var)
  for (pv in pred_vars_raw) {
    if (pv %in% names(dt) && is.ordered(dt[[pv]])) {
      data.table::set(dt, j = pv, value = factor(dt[[pv]], levels = levels(dt[[pv]]), ordered = FALSE))
    }
  }
  
  mf_full <- stats::model.frame(fml, data = dt, na.action = stats::na.omit)
  n_miss  <- nrow(dt) - nrow(mf_full)
  n_used  <- nrow(mf_full)
  
  resp_col   <- stats::model.response(mf_full)
  out_levels <- levels(resp_col)
  K_levels   <- length(out_levels)
  if (K_levels < 2L) {
    stop("Outcome variable must have at least 2 levels.")
  }
  J_thresh     <- K_levels - 1L
  thresh_names <- paste0(out_levels[seq_len(J_thresh)], "|", out_levels[2:K_levels])
  y_int        <- as.integer(resp_col)
  
  # --- 1B. BUILD OUTCOME SUMMARY TABLE (table_summ) ---
  cat_counts <- table(resp_col)
  cat_labels <- vapply(seq_along(out_levels), function(idx) {
    lv <- out_levels[idx]
    if (idx == 1L) {
      paste0(lv, " (Lowest)")
    } else if (idx == K_levels) {
      paste0(lv, " (Highest)")
    } else {
      lv
    }
  }, character(1))
  cat_n_vec   <- vapply(out_levels, function(lv) as.integer(cat_counts[[lv]]), integer(1))
  cat_pct_vec <- paste0(safe_nd(100 * cat_n_vec / n_used, nd_cat), "%")
  pct_tot     <- paste0(safe_nd(100, nd_cat), "%")
  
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
    "px; color: maroon; font-weight: bold;'>Ordered Outcome Summary: ",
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
  
  terms_obj     <- stats::terms(fml, data = mf_full)
  X_with_int    <- stats::model.matrix(terms_obj, data = mf_full)
  assign_with   <- attr(X_with_int, "assign")
  keep_pred_idx <- which(assign_with > 0L)
  X_full        <- X_with_int[, keep_pred_idx, drop = FALSE]
  assign_idx    <- assign_with[keep_pred_idx]
  coef_names    <- colnames(X_full)
  xlevels       <- stats::.getXlevels(terms_obj, mf_full)
  
  fit_raw <- fit_polr_base(X_full, y_int, K_levels, info = info_type)
  
  zeta_vec <- fit_raw$zeta
  names(zeta_vec) <- thresh_names
  
  beta_vec <- fit_raw$beta
  names(beta_vec) <- coef_names
  
  all_par_names <- c(thresh_names, coef_names)
  vcov_mat <- fit_raw$vcov
  dimnames(vcov_mat) <- list(all_par_names, all_par_names)
  
  se_all  <- sqrt(diag(vcov_mat))
  se_zeta <- se_all[seq_len(J_thresh)]
  se_beta <- if (length(coef_names) > 0L) se_all[(J_thresh + 1L):(J_thresh + length(coef_names))] else numeric(0)
  names(se_zeta) <- thresh_names
  names(se_beta) <- coef_names
  
  colnames(fit_raw$fitted.values) <- out_levels
  
  z_crit  <- stats::qnorm(0.975)
  ci_zeta <- cbind(zeta_vec - z_crit * se_zeta, zeta_vec + z_crit * se_zeta)
  rownames(ci_zeta) <- thresh_names
  
  ci_beta <- if (length(coef_names) > 0L) {
    m <- cbind(beta_vec - z_crit * se_beta, beta_vec + z_crit * se_beta)
    rownames(m) <- coef_names
    m
  } else {
    matrix(numeric(0), nrow = 0L, ncol = 2L)
  }
  
  if (ci_type == "profile") {
    p_cols     <- length(coef_names)
    target_dev <- fit_raw$deviance + stats::qchisq(0.95, df = 1L)
    
    gamma_to_zeta_prof <- function(gamma) {
      if (J_thresh == 1L) return(gamma[1L])
      c(gamma[1L], gamma[1L] + cumsum(exp(pmin(gamma[-1L], 20))))
    }
    zeta_to_gamma_prof <- function(z) {
      if (J_thresh == 1L) return(z[1L])
      c(z[1L], log(pmax(diff(z), 1e-6)))
    }
    
    prof_dev_beta <- function(b_idx, val) {
      free_b_idx <- setdiff(seq_len(p_cols), b_idx)
      par0 <- c(zeta_to_gamma_prof(zeta_vec), beta_vec[free_b_idx])
      opt_sub <- stats::optim(
        par = par0,
        fn = function(par) {
          z_cur <- gamma_to_zeta_prof(par[seq_len(J_thresh)])
          b_cur <- beta_vec
          b_cur[b_idx] <- val
          if (length(free_b_idx) > 0L) {
            b_cur[free_b_idx] <- par[(J_thresh + 1L):length(par)]
          }
          eta <- as.vector(X_full %*% b_cur)
          c_mat <- matrix(0, nrow = n_used, ncol = K_levels + 1L)
          c_mat[, K_levels + 1L] <- 1
          for (j in seq_len(J_thresh)) c_mat[, j + 1L] <- stats::plogis(z_cur[j] + eta)
          pr <- pmax(c_mat[, 2:(K_levels + 1L), drop = FALSE] - c_mat[, 1:K_levels, drop = FALSE], 1e-15)
          -2 * sum(log(pr[cbind(seq_len(n_used), y_int)]))
        },
        method = "BFGS",
        control = list(maxit = 200L)
      )
      opt_sub$value
    }
    
    for (b_i in seq_len(p_cols)) {
      b0_val  <- beta_vec[b_i]
      se0_val <- se_beta[b_i]
      if (!is.finite(se0_val) || se0_val <= 0) next
      
      low_b <- tryCatch({
        stats::uniroot(
          function(v) prof_dev_beta(b_i, v) - target_dev,
          interval = c(b0_val - 6 * se0_val, b0_val),
          tol = 1e-4
        )$root
      }, error = function(e) ci_beta[b_i, 1L])
      
      high_b <- tryCatch({
        stats::uniroot(
          function(v) prof_dev_beta(b_i, v) - target_dev,
          interval = c(b0_val, b0_val + 6 * se0_val),
          tol = 1e-4
        )$root
      }, error = function(e) ci_beta[b_i, 2L])
      
      ci_beta[b_i, ] <- c(low_b, high_b)
    }
  }
  
  term_labels <- attr(terms_obj, "term.labels")
  
  # --- 2. COMPUTE ANALYSIS OF DEVIANCE TABLE ---
  dev_full <- fit_raw$deviance
  edf_full <- fit_raw$edf
  df_res   <- n_used * J_thresh - edf_full
  
  if (ss_type == "III") {
    pred_names <- names(mf_full)[-1L]
    contrast_list <- list()
    for (nm in pred_names) {
      if (is.factor(mf_full[[nm]])) {
        contrast_list[[nm]] <- "contr.sum"
      }
    }
    
    X3_full <- if (length(contrast_list) > 0L) {
      stats::model.matrix(terms_obj, data = mf_full, contrasts.arg = contrast_list)
    } else {
      X_with_int
    }
    assign3_all <- attr(X3_full, "assign")
    keep3       <- which(assign3_all > 0L)
    X3          <- X3_full[, keep3, drop = FALSE]
    assign3     <- assign3_all[keep3]
    
    fit_t3 <- if (length(contrast_list) > 0L) fit_polr_base(X3, y_int, K_levels, info = info_type) else fit_raw
    dev_t3 <- fit_t3$deviance
    edf_t3 <- fit_t3$edf
    
    anova_rows <- lapply(seq_along(term_labels), function(i) {
      cols_to_drop <- which(assign3 == i)
      X_red   <- X3[, -cols_to_drop, drop = FALSE]
      fit_red <- fit_polr_base(X_red, y_int, K_levels, info = info_type)
      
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
    fit_prev <- fit_polr_base(matrix(0, nrow = n_used, ncol = 0L), y_int, K_levels, info = info_type)
    
    anova_rows <- lapply(seq_along(term_labels), function(i) {
      keep_cols <- which(assign_idx <= i)
      X_curr    <- X_full[, keep_cols, drop = FALSE]
      fit_curr  <- fit_polr_base(X_curr, y_int, K_levels, info = info_type)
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
  
  # --- 3. BUILD ORDINAL LOGISTIC REGRESSION COEFFICIENTS TABLE (table_infe) ---
  rows_list <- list()
  
  format_coef_row <- function(label, cname, p_override = NULL, is_header = FALSE) {
    if (!is.na(cname) && cname %in% names(beta_vec)) {
      b_val    <- beta_vec[[cname]]
      s_val    <- se_beta[[cname]]
      ci_low   <- ci_beta[cname, 1L]
      ci_high  <- ci_beta[cname, 2L]
      z_val    <- b_val / s_val
      wald_p   <- 2 * stats::pnorm(abs(z_val), lower.tail = FALSE)
      pval_str <- if (!is.null(p_override)) p_override else safe_pv(wald_p)
      
      data.table::data.table(
        Characteristic = label,
        Beta   = safe_nd(b_val, nd_betas),
        SE     = safe_nd(s_val, nd_betas),
        CI     = paste0(safe_nd(ci_low, nd_betas), ", ", safe_nd(ci_high, nd_betas)),
        OR     = safe_nd(exp(b_val), nd_or, is_or = TRUE),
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
  
  if (show_intercept) {
    rows_list[[length(rows_list) + 1L]] <- data.table::data.table(
      Characteristic = "Thresholds (Intercepts)",
      Beta   = "",
      SE     = "",
      CI     = "",
      OR     = "",
      OR_CI  = "",
      z_stat = "",
      Pval   = "",
      is_header = TRUE
    )
    for (t_nm in thresh_names) {
      z_val  <- zeta_vec[[t_nm]] / se_zeta[[t_nm]]
      wald_p <- 2 * stats::pnorm(abs(z_val), lower.tail = FALSE)
      rows_list[[length(rows_list) + 1L]] <- data.table::data.table(
        Characteristic = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", t_nm),
        Beta   = safe_nd(zeta_vec[[t_nm]], nd_betas),
        SE     = safe_nd(se_zeta[[t_nm]], nd_betas),
        CI     = paste0(safe_nd(ci_zeta[t_nm, 1L], nd_betas), ", ", safe_nd(ci_zeta[t_nm, 2L], nd_betas)),
        OR     = "—",
        OR_CI  = "—",
        z_stat = safe_nd(z_val, 2),
        Pval   = safe_pv(wald_p),
        is_header = FALSE
      )
    }
  }
  
  for (i in seq_along(term_labels)) {
    t_name <- term_labels[i]
    idx    <- which(assign_idx == i)
    glob_p <- if (t_name %in% names(global_p_map)) global_p_map[[t_name]] else ""
    
    if (grepl(":", t_name, fixed = TRUE)) {
      header_label <- gsub("`", "", gsub(":", " * ", t_name, fixed = TRUE), fixed = TRUE)
      
      rows_list[[length(rows_list) + 1L]] <- data.table::data.table(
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
        
        rows_list[[length(rows_list) + 1L]] <- format_coef_row(
          label = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", paste(clean_parts, collapse = " * ")),
          cname = cname,
          is_header = FALSE
        )
      }
      
    } else if (gsub("`", "", t_name, fixed = TRUE) %in% names(xlevels)) {
      t_clean <- gsub("`", "", t_name, fixed = TRUE)
      lvls    <- xlevels[[t_clean]]
      
      rows_list[[length(rows_list) + 1L]] <- data.table::data.table(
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
      
      rows_list[[length(rows_list) + 1L]] <- data.table::data.table(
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
        c_idx     <- idx[k]
        cname     <- coef_names[c_idx]
        lvl_label <- if (k + 1L <= length(lvls)) lvls[k + 1L] else sub(paste0("^", t_name), "", cname)
        
        rows_list[[length(rows_list) + 1L]] <- format_coef_row(
          label = paste0("&nbsp;&nbsp;&nbsp;&nbsp;", lvl_label),
          cname = cname,
          is_header = FALSE
        )
      }
      
    } else {
      for (c_idx in idx) {
        cname   <- coef_names[c_idx]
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
  
  res_dt <- data.table::rbindlist(rows_list)
  header_rows <- which(res_dt$is_header)
  data.table::set(res_dt, j = "is_header", value = NULL)
  
  dframe_infe_df <- as.data.frame(res_dt)
  row.names(dframe_infe_df) <- NULL
  
  caption_html_infe <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Ordinal Logistic Regression (Proportional Odds): ",
    outcome_var, " (", paste(out_levels, collapse = " &lt; "), ")",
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
        "OR = Cumulative Odds Ratio for lower/same outcome category (Y &le; j vs. Y &gt; j) under logit[P(Y &le; j)] = Threshold<sub>j</sub> + X&beta;",
        paste0("Global p-values based on Type ", ss_type, " Likelihood Ratio Chi-Square tests")
      ),
      escape = FALSE
    )
  
  if (length(header_rows) > 0L) {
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
  fit_null <- fit_polr_base(matrix(0, nrow = n_used, ncol = 0L), y_int, K_levels, info = info_type)
  dev_res  <- fit_raw$deviance
  dev_null <- fit_null$deviance
  
  mcfadden_r2   <- 1 - (dev_res / dev_null)
  cox_snell_r2  <- 1 - exp((dev_res - dev_null) / n_used)
  nagelkerke_r2 <- cox_snell_r2 / (1 - exp(-dev_null / n_used))
  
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
  
  # --- 6. BUILD MINITAB-STYLE CUMULATIVE LOGIT REGRESSION EQUATION TABLE (table_eq) ---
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
  b_vec_safe <- beta_vec
  b_vec_safe[is.na(b_vec_safe)] <- 0
  
  eq_rows <- list()
  for (t_idx in seq_len(J_thresh)) {
    cum_lvl   <- out_levels[t_idx]
    zeta_j    <- zeta_vec[t_idx]
    lhs_label <- paste0("Y'<sub>", t_idx, "</sub> [logit P(", outcome_var, " &le; ", cum_lvl, ")]")
    
    for (r_idx in seq_len(nrow(grid_levels))) {
      base_nd <- as.list(setNames(rep(0, length(cont_vars)), cont_vars))
      if (length(cat_vars) > 0L) {
        for (cv in cat_vars) {
          base_nd[[cv]] <- factor(grid_levels[r_idx, cv], levels = xlevels[[cv]])
        }
      }
      base_df     <- as.data.frame(base_nd, check.names = FALSE)
      mm_base_all <- stats::model.matrix(rhs_terms_only, data = base_df, xlev = xlevels)
      mm_base     <- mm_base_all[, keep_pred_idx, drop = FALSE]
      
      b0 <- zeta_j + (if (length(b_vec_safe) > 0L) as.numeric(mm_base %*% b_vec_safe) else 0)
      eq_parts <- c(safe_nd(b0, nd_betas))
      
      for (ct in cont_terms) {
        parts <- gsub("^`|`$", "", strsplit(ct, ":", fixed = TRUE)[[1L]])
        step_df <- base_df
        for (p in parts) {
          step_df[[p]] <- 1
        }
        
        mm_step_all <- stats::model.matrix(rhs_terms_only, data = step_df, xlev = xlevels)
        mm_step     <- mm_step_all[, keep_pred_idx, drop = FALSE]
        slope_val   <- as.numeric((mm_step - mm_base) %*% b_vec_safe)
        
        if (length(parts) > 1L) {
          for (sub_k in seq_len(length(parts) - 1L)) {
            sub_combs <- utils::combn(parts, sub_k, simplify = FALSE)
            for (sc in sub_combs) {
              sub_df <- base_df
              for (sp in sc) sub_df[[sp]] <- 1
              mm_sub_all <- stats::model.matrix(rhs_terms_only, data = sub_df, xlev = xlevels)
              mm_sub     <- mm_sub_all[, keep_pred_idx, drop = FALSE]
              slope_val  <- slope_val - as.numeric((mm_sub - mm_base) %*% b_vec_safe)
            }
          }
        }
        
        if (!is.na(slope_val) && abs(slope_val) > 1e-12) {
          sign_str <- if (slope_val < 0) " - " else " + "
          term_display <- gsub("`", "", gsub(":", "*", ct, fixed = TRUE), fixed = TRUE)
          eq_parts <- c(eq_parts, paste0(sign_str, safe_nd(abs(slope_val), nd_betas), " ", term_display))
        }
      }
      
      rhs_str <- paste(eq_parts, collapse = "")
      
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
    "px; color: maroon; font-weight: bold;'>Ordinal Logistic Regression Equations (Cumulative Logit Link)</p>"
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
        "Cumulative probabilities: P(", outcome_var, " &le; j) = exp(Y'<sub>j</sub>) / [1 + exp(Y'<sub>j</sub>)]; ",
        "Category probabilities: P(", outcome_var, " = ", out_levels[1L], ") = P(", outcome_var, " &le; ", out_levels[1L], "), ",
        "P(", outcome_var, " = j) = P(", outcome_var, " &le; j) &minus; P(", outcome_var, " &le; j&minus;1), ",
        "P(", outcome_var, " = ", out_levels[K_levels], ") = 1 &minus; P(", outcome_var, " &le; ", out_levels[J_thresh], ")"
      ),
      general_title = "",
      escape = FALSE
    )
  
  if (length(cat_vars) > 0L) {
    table_out_eq <- table_out_eq |>
      kableExtra::column_spec(column = 1:length(cat_vars), bold = TRUE)
  }
  
  model_fit_obj <- list(
    coefficients     = beta_vec,
    zeta             = zeta_vec,
    vcov             = vcov_mat,
    fitted.values    = fit_raw$fitted.values,
    deviance         = fit_raw$deviance,
    logLik           = fit_raw$logLik,
    edf              = fit_raw$edf,
    nobs             = n_used,
    xlevels          = xlevels,
    terms            = terms_obj,
    formula          = fml,
    converged        = fit_raw$converged,
    info_type        = info_type,
    parameterization = "minitab"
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