#' @title Nominal (Multinomial) Logistic Regression Predictions Table with Wald or Profile Likelihood CIs
#' @description Fits a nominal/multinomial baseline-category logistic regression model using
#'   pure base R maximum likelihood estimation from `modelFormula` and `data`, builds a
#'   prediction grid from `predSpecs` (falling back to dataset mean/mode for unspecified
#'   predictors), and generates a formatted `kableExtra` HTML table displaying predicted
#'   category probabilities (in %) alongside optional 95% Wald or Profile Likelihood
#'   confidence intervals.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param modelFormula A formula object or character string specifying the model
#'   (e.g., `"Species ~ Sepal.Length + Sepal.Width"` or `Species ~ Sepal.Length + Sepal.Width`).
#' @param predSpecs A named `list` (e.g., from `jsonlite::fromJSON(predictionSpecs, simplifyVector = TRUE)`),
#'   a JSON character string, or `NULL` specifying predictor values/levels. Unspecified
#'   predictors default to their sample mean (continuous) or mode (categorical).
#' @param ref_level An optional character string specifying the reference (baseline) level
#'   of the outcome variable. If `NULL` (default), the first factor level is used.
#' @param nd_cat An integer specifying the number of decimal places for predicted probabilities (%)
#'   and confidence interval bounds (default `1`).
#' @param nd_num An integer specifying the number of decimal places for continuous predictor values
#'   displayed in the table and auto-filled baseline footnote (default `1`).
#' @param font_size An integer specifying the font size for the output table (default `14`).
#' @param interval_type A character string specifying whether to display 95% confidence intervals:
#'   `"confidence"` (default, 95% CI for each predicted category probability) or `"none"` (point predictions only).
#' @param ci_type A character string specifying the confidence interval method:
#'   `"wald"` (default, delta-method normal-approximation CIs transformed from the logit scale) or
#'   `"profile"` (exact profile likelihood CIs for each predicted category probability).
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_pred}: A `kableExtra` HTML table with predictor combinations, predicted category probabilities (%), and optional 95% CIs.
#'     \item \strong{pred_data}: A `data.frame` containing the unformatted prediction grid and numeric probability estimates (%) and CI bounds for each outcome level.
#'     \item \strong{model_fit}: A list containing the fitted multinomial model components (`coefficients`, `vcov`, `fitted.values`, `deviance`, `logLik`, `edf`, `nobs`, `xlevels`, `terms`, `formula`, `converged`).
#'   }
#'
#' @examples
#' iris_dt <- data.table::as.data.table(iris)
#'
#' # Example 1: Predict across Sepal.Length values with 95% Wald CIs
#' specs1 <- list(
#'   Sepal.Length = "5.0, 6.0, 7.0",
#'   Sepal.Width  = "3.0"
#' )
#' res_wald <- rcs_nominallogistic_prediction(
#'   data = iris_dt,
#'   modelFormula = Species ~ Sepal.Length + Sepal.Width,
#'   predSpecs = specs1,
#'   nd_cat = 1,
#'   nd_num = 1,
#'   font_size = 14,
#'   ci_type = "wald"
#' )
#' res_wald$table_pred
#'
#' # Example 2: Exact 95% Profile Likelihood CIs
#' res_profile <- rcs_nominallogistic_prediction(
#'   data = iris_dt,
#'   modelFormula = Species ~ Sepal.Length + Sepal.Width,
#'   predSpecs = specs1,
#'   nd_cat = 1,
#'   nd_num = 1,
#'   font_size = 14,
#'   ci_type = "profile"
#' )
#' res_profile$table_pred
#'
#' # Example 3: Point probabilities only, holding omitted predictor (Sepal.Width) at its sample mean
#' specs3 <- list(Sepal.Length = c(4.8, 5.8, 6.8))
#' res_point <- rcs_nominallogistic_prediction(
#'   data = iris_dt,
#'   modelFormula = Species ~ Sepal.Length + Sepal.Width,
#'   predSpecs = specs3,
#'   nd_cat = 1,
#'   interval_type = "none"
#' )
#' res_point$table_pred
#'
#' @export
rcs_nominallogistic_prediction <- function(data,
                                           modelFormula,
                                           predSpecs = list(),
                                           ref_level = NULL,
                                           nd_cat = 1,
                                           nd_num = 1,
                                           font_size = 14,
                                           interval_type = c("confidence", "none"),
                                           ci_type = c("wald", "profile")) {
  
  interval_type <- match.arg(interval_type)
  ci_type <- match.arg(ci_type)
  
  safe_nd <- function(x, nd) {
    vapply(x, function(val) {
      if (is.na(val)) return(NA_character_)
      res <- tryCatch(ndformat(val, nd), error = function(e) NULL)
      if (is.null(res) || length(res) == 0L || !nzchar(as.character(res[1]))) {
        sprintf(paste0("%.", nd, "f"), val)
      } else {
        as.character(res[1])
      }
    }, character(1))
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
  
  # --- DELTA-METHOD WALD PROBABILITY & CI HELPER ---
  wald_prob_ci <- function(B_mat, vcov_mat, X_new, out_levels, level = 0.95) {
    n_new <- nrow(X_new)
    K <- length(out_levels)
    J <- K - 1L
    p <- ncol(X_new)
    z_crit <- stats::qnorm(1 - (1 - level) / 2)
    
    fit_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, out_levels))
    lwr_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, out_levels))
    upr_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, out_levels))
    
    for (i in seq_len(n_new)) {
      x0 <- as.numeric(X_new[i, ])
      eta_sub <- if (p > 0L) as.numeric(B_mat %*% x0) else rep(0, J)
      eta_all <- c(0, eta_sub)
      m_max   <- max(eta_all)
      exp_e   <- exp(eta_all - m_max)
      probs   <- exp_e / sum(exp_e)
      fit_mat[i, ] <- probs * 100
      
      if (p == 0L || all(abs(x0) < 1e-12)) {
        lwr_mat[i, ] <- probs * 100
        upr_mat[i, ] <- probs * 100
        next
      }
      
      for (k in seq_len(K)) {
        pk <- probs[k]
        # Gradient of p_k with respect to theta = (beta_2, ..., beta_K)
        grad_pk <- numeric(p * J)
        for (m in seq_len(J)) {
          cat_idx <- m + 1L
          dp_deta <- pk * ((if (k == cat_idx) 1 else 0) - probs[cat_idx])
          grad_pk[((m - 1L) * p + 1L):(m * p)] <- dp_deta * x0
        }
        var_pk <- as.numeric(t(grad_pk) %*% vcov_mat %*% grad_pk)
        se_pk  <- sqrt(max(0, var_pk))
        
        if (pk <= 1e-12 || pk >= 1 - 1e-12 || !is.finite(se_pk) || se_pk == 0) {
          lwr_mat[i, k] <- max(0, pk - z_crit * se_pk) * 100
          upr_mat[i, k] <- min(1, pk + z_crit * se_pk) * 100
        } else {
          psi_k    <- stats::qlogis(pk)
          se_psi_k <- se_pk / (pk * (1 - pk))
          lwr_mat[i, k] <- stats::plogis(psi_k - z_crit * se_psi_k) * 100
          upr_mat[i, k] <- stats::plogis(psi_k + z_crit * se_psi_k) * 100
        }
      }
    }
    
    list(fit = fit_mat, lwr = lwr_mat, upr = upr_mat)
  }
  
  # --- EXACT PROFILE LIKELIHOOD PROBABILITY CI HELPER ---
  profile_prob_ci <- function(X, y_int, B_mat, vcov_mat, X_new, out_levels, dev_mle, level = 0.95) {
    wald_res <- wald_prob_ci(B_mat, vcov_mat, X_new, out_levels, level = level)
    fit_mat  <- wald_res$fit
    lwr_mat  <- wald_res$lwr
    upr_mat  <- wald_res$upr
    
    n_obs <- nrow(X)
    p     <- ncol(X)
    K     <- length(out_levels)
    J     <- K - 1L
    if (p == 0L) return(wald_res)
    
    target_dev <- dev_mle + stats::qchisq(level, df = 1L)
    Y_ind <- matrix(0, nrow = n_obs, ncol = J)
    for (j in seq_len(J)) Y_ind[, j] <- as.numeric(y_int == (j + 1L))
    
    for (i in seq_len(nrow(X_new))) {
      x0 <- as.numeric(X_new[i, ])
      if (all(abs(x0) < 1e-12)) next
      
      # Build invertible A with row 1 = x0', so M = A^-1 gives x0' %*% M = (1, 0, ..., 0)
      pivot <- which.max(abs(x0))
      A <- rbind(x0, diag(p)[-pivot, , drop = FALSE])
      M <- tryCatch(solve(A), error = function(e) NULL)
      if (is.null(M)) next
      
      X_star <- X %*% M
      # Transform MLE coefficients: Gamma_mle (p x J) = M^-1 %*% t(B_mat) = A %*% t(B_mat)
      Gamma_mle <- A %*% t(B_mat)
      gamma1_mle <- Gamma_mle[1L, ]
      Gamma_rest_mle <- if (p > 1L) as.vector(Gamma_mle[-1L, , drop = FALSE]) else numeric(0)
      
      for (k in seq_len(K)) {
        p_hat <- fit_mat[i, k] / 100
        if (!is.finite(p_hat) || p_hat <= 1e-6 || p_hat >= 1 - 1e-6) next
        
        # Construct constrained gamma1 (length J) from target prob c and free nuisance u (length J-1)
        build_gamma1 <- function(c_prob, u_vec) {
          if (k == 1L) {
            odds_other <- (1 - c_prob) / c_prob
            if (J == 1L) return(log(odds_other))
            e_u <- exp(c(0, u_vec) - max(c(0, u_vec)))
            w   <- e_u / sum(e_u)
            log(odds_other * w)
          } else {
            k_sub <- k - 1L
            g1 <- numeric(J)
            if (J > 1L) g1[-k_sub] <- u_vec
            sum_other_exp <- if (J > 1L) sum(exp(g1[-k_sub])) else 0
            g1[k_sub] <- log(c_prob / (1 - c_prob)) + log(1 + sum_other_exp)
            g1
          }
        }
        
        # Initial nuisance parameters u_init from gamma1_mle
        u_init <- if (k == 1L) {
          if (J == 1L) numeric(0) else gamma1_mle[-1L] - gamma1_mle[1L]
        } else {
          if (J == 1L) numeric(0) else gamma1_mle[-(k - 1L)]
        }
        par_init <- c(u_init, Gamma_rest_mle)
        
        prof_dev <- function(c_prob) {
          if (length(par_init) == 0L) {
            g1 <- build_gamma1(c_prob, numeric(0))
            eta_all <- cbind(0, X_star %*% matrix(g1, nrow = 1L, ncol = J))
            rmax <- do.call(pmax, as.data.frame(eta_all))
            lse  <- rmax + log(rowSums(exp(eta_all - rmax)))
            return(-2 * sum(eta_all[cbind(seq_len(n_obs), y_int)] - lse))
          }
          
          opt <- stats::optim(
            par = par_init,
            fn = function(par) {
              u_v <- if (J > 1L) par[seq_len(J - 1L)] else numeric(0)
              g_r <- if (p > 1L) par[J:length(par)] else numeric(0)
              g1  <- build_gamma1(c_prob, u_v)
              G_m <- rbind(g1, matrix(g_r, nrow = p - 1L, ncol = J))
              eta_all <- cbind(0, X_star %*% G_m)
              rmax <- do.call(pmax, as.data.frame(eta_all))
              lse  <- rmax + log(rowSums(exp(eta_all - rmax)))
              -2 * sum(eta_all[cbind(seq_len(n_obs), y_int)] - lse)
            },
            method = "BFGS",
            control = list(maxit = 150L, reltol = 1e-7)
          )
          opt$value
        }
        
        low_p <- tryCatch({
          f_lo <- prof_dev(1e-6) - target_dev
          if (!is.finite(f_lo) || f_lo <= 0) {
            1e-6
          } else {
            stats::uniroot(
              function(cp) prof_dev(cp) - target_dev,
              interval = c(1e-6, p_hat),
              tol = 1e-4
            )$root
          }
        }, error = function(e) lwr_mat[i, k] / 100)
        
        high_p <- tryCatch({
          f_hi <- prof_dev(1 - 1e-6) - target_dev
          if (!is.finite(f_hi) || f_hi <= 0) {
            1 - 1e-6
          } else {
            stats::uniroot(
              function(cp) prof_dev(cp) - target_dev,
              interval = c(p_hat, 1 - 1e-6),
              tol = 1e-4
            )$root
          }
        }, error = function(e) upr_mat[i, k] / 100)
        
        lwr_mat[i, k] <- low_p * 100
        upr_mat[i, k] <- high_p * 100
      }
    }
    
    list(fit = fit_mat, lwr = lwr_mat, upr = upr_mat)
  }
  
  # --- 1. PREPARE DATA AND FIT NOMINAL LOGISTIC MODEL ---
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
  
  mf <- stats::model.frame(fml, data = dt, na.action = stats::na.omit)
  predictor_vars <- setdiff(names(mf), outcome_var)
  
  resp_col   <- stats::model.response(mf)
  out_levels <- levels(resp_col)
  K_levels   <- length(out_levels)
  if (K_levels < 2L) {
    stop("Outcome variable must have at least 2 levels.")
  }
  y_int <- as.integer(resp_col)
  
  terms_obj  <- stats::terms(fml, data = mf)
  X_full     <- stats::model.matrix(terms_obj, data = mf)
  coef_names <- colnames(X_full)
  xlevels    <- stats::.getXlevels(terms_obj, mf)
  
  fit_raw <- fit_multinom_base(X_full, y_int, K_levels)
  coef_mat <- fit_raw$coef_mat
  rownames(coef_mat) <- out_levels[-1L]
  colnames(coef_mat) <- coef_names
  colnames(fit_raw$fitted.values) <- out_levels
  
  # --- 2. PARSE predSpecs SAFELY ---
  if (is.null(predSpecs)) {
    predSpecs <- list()
  } else if (is.character(predSpecs)) {
    if (nzchar(trimws(predSpecs))) {
      predSpecs <- tryCatch(
        jsonlite::fromJSON(predSpecs, simplifyVector = TRUE),
        error = function(e) list()
      )
    } else {
      predSpecs <- list()
    }
  }
  if (!is.list(predSpecs)) {
    predSpecs <- list()
  }
  
  # --- 3. BUILD PREDICTION GRID ---
  gridList <- list()
  auto_filled_vars <- character(0)
  
  for (v in predictor_vars) {
    if (!(v %in% names(mf))) next
    colData <- mf[[v]]
    userVal <- predSpecs[[v]]
    
    if (is.factor(colData)) {
      validLvls <- if (!is.null(userVal)) {
        as.character(userVal[as.character(userVal) %in% levels(colData)])
      } else {
        character(0)
      }
      
      if (length(validLvls) > 0) {
        chosenLvls <- validLvls
      } else {
        freqTable <- table(colData)
        chosenLvls <- names(freqTable)[which.max(freqTable)]
        auto_filled_vars <- c(auto_filled_vars, paste0(v, " = ", chosenLvls, " (mode)"))
      }
      
      gridList[[v]] <- factor(chosenLvls, levels = levels(colData))
      
    } else {
      rawTokens <- if (!is.null(userVal)) {
        unlist(strsplit(as.character(userVal), "[,;[:space:]]+"))
      } else {
        character(0)
      }
      rawTokens <- rawTokens[nzchar(rawTokens)]
      numVals <- suppressWarnings(as.numeric(rawTokens))
      numVals <- numVals[!is.na(numVals)]
      
      if (length(numVals) > 0) {
        chosenNums <- numVals
      } else {
        chosenNums <- mean(colData, na.rm = TRUE)
        auto_filled_vars <- c(auto_filled_vars, paste0(v, " = ", safe_nd(chosenNums, nd_num), " (mean)"))
      }
      
      gridList[[v]] <- chosenNums
    }
  }
  
  if (length(gridList) > 0) {
    newdata <- expand.grid(gridList, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  } else {
    newdata <- data.frame(.intercept_only = 1L)
  }
  
  rhs_terms <- stats::delete.response(terms_obj)
  X_new <- stats::model.matrix(rhs_terms, data = newdata, xlev = xlevels)
  
  # --- 4. COMPUTE PREDICTED PROBABILITIES (%) & 95% CONFIDENCE INTERVALS ---
  raw_pred_df <- if (length(gridList) > 0) newdata else data.frame(row.names = 1L)
  
  if (interval_type == "confidence") {
    pred_res <- if (ci_type == "profile") {
      profile_prob_ci(
        X = X_full,
        y_int = y_int,
        B_mat = coef_mat,
        vcov_mat = fit_raw$vcov,
        X_new = X_new,
        out_levels = out_levels,
        dev_mle = fit_raw$deviance,
        level = 0.95
      )
    } else {
      wald_prob_ci(
        B_mat = coef_mat,
        vcov_mat = fit_raw$vcov,
        X_new = X_new,
        out_levels = out_levels,
        level = 0.95
      )
    }
    
    for (lv in out_levels) {
      raw_pred_df[[paste0(lv, "_Prob_Pct")]] <- pred_res$fit[, lv]
      raw_pred_df[[paste0(lv, "_CI_Lower")]] <- pred_res$lwr[, lv]
      raw_pred_df[[paste0(lv, "_CI_Upper")]] <- pred_res$upr[, lv]
    }
  } else {
    pred_res <- wald_prob_ci(
      B_mat = coef_mat,
      vcov_mat = fit_raw$vcov,
      X_new = X_new,
      out_levels = out_levels,
      level = 0.95
    )
    for (lv in out_levels) {
      raw_pred_df[[paste0(lv, "_Prob_Pct")]] <- pred_res$fit[, lv]
    }
  }
  
  # --- 5. FORMAT DISPLAY TABLE ---
  disp_list <- list()
  
  if (length(gridList) > 0) {
    for (v in names(gridList)) {
      vals <- newdata[[v]]
      if (is.numeric(vals)) {
        disp_list[[v]] <- safe_nd(vals, nd_num)
      } else {
        disp_list[[v]] <- as.character(vals)
      }
    }
  } else {
    disp_list[["Model"]] <- "(Intercept only)"
  }
  
  n_pred_cols <- length(disp_list)
  pred_headers <- names(disp_list)
  
  footnote_notes <- character(0)
  ci_fn_idx <- NA_integer_
  if (interval_type == "confidence") {
    ci_fn_idx <- 1L
    ci_label <- if (ci_type == "profile") "Profile Likelihood" else "Wald (Delta-Method)"
    footnote_notes <- c(
      footnote_notes,
      paste0("CI = 95% ", ci_label, " Confidence Interval transformed from the logit scale to probability (%)")
    )
  }
  
  if (length(auto_filled_vars) > 0) {
    footnote_notes <- c(
      footnote_notes,
      paste0("Unspecified predictors held at baseline: ", paste(auto_filled_vars, collapse = "; "))
    )
  }
  
  cat_col_headers <- character(0)
  for (lv in out_levels) {
    prob_col_key <- paste0(lv, "_Prob")
    disp_list[[prob_col_key]] <- paste0(safe_nd(pred_res$fit[, lv], nd_cat), "%")
    
    if (interval_type == "confidence") {
      ci_col_key <- paste0(lv, "_CI")
      disp_list[[ci_col_key]] <- paste0(
        safe_nd(pred_res$lwr[, lv], nd_cat), "%, ",
        safe_nd(pred_res$upr[, lv], nd_cat), "%"
      )
      cat_col_headers <- c(cat_col_headers, "Prob (%)", paste0("95% CI<sup>", ci_fn_idx, "</sup>"))
    } else {
      cat_col_headers <- c(cat_col_headers, paste0("P(", outcome_var, " = ", lv, ")"))
    }
  }
  
  col_headers <- c(pred_headers, cat_col_headers)
  
  dframe_pred_df <- as.data.frame(disp_list, stringsAsFactors = FALSE, check.names = FALSE)
  row.names(dframe_pred_df) <- NULL
  
  caption_html_pred <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Predicted Category Probabilities: ",
    outcome_var,
    "</p>"
  )
  
  table_out_pred <- knitr::kable(
    dframe_pred_df,
    format = "html",
    align = paste(rep("c", ncol(dframe_pred_df)), collapse = ""),
    col.names = col_headers,
    caption = caption_html_pred,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:ncol(dframe_pred_df),
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(
      column = 1:n_pred_cols,
      bold = TRUE
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = nrow(dframe_pred_df),
      extra_css = "border-bottom: 1.5px solid #666;"
    )
  
  if (interval_type == "confidence") {
    above_vec <- c(
      stats::setNames(n_pred_cols, " "),
      stats::setNames(rep(2L, K_levels), paste0(outcome_var, " = ", out_levels))
    )
    table_out_pred <- table_out_pred |>
      kableExtra::add_header_above(header = above_vec, bold = TRUE)
  }
  
  if (length(footnote_notes) > 0) {
    table_out_pred <- table_out_pred |>
      kableExtra::footnote(
        number = footnote_notes,
        escape = FALSE
      )
  }
  
  model_fit_obj <- list(
    coefficients  = coef_mat,
    vcov          = fit_raw$vcov,
    fitted.values = fit_raw$fitted.values,
    deviance      = fit_raw$deviance,
    logLik        = fit_raw$logLik,
    edf           = fit_raw$edf,
    nobs          = nrow(mf),
    xlevels       = xlevels,
    terms         = terms_obj,
    formula       = fml,
    converged     = fit_raw$converged
  )
  
  list(
    table_pred = table_out_pred,
    pred_data  = raw_pred_df,
    model_fit  = model_fit_obj
  )
}