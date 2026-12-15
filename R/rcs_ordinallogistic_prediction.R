#' @title Ordinal (Proportional Odds) Logistic Regression Predictions Table with Wald or Profile Likelihood CIs (Minitab Parameterization)
#' @description Fits a proportional odds (cumulative logit) ordinal logistic regression model
#'   using pure base R maximum likelihood estimation from `modelFormula` and `data` under
#'   Minitab's cumulative logit parameterization \eqn{\text{logit}[P(Y \le j \mid \mathbf{X})] = \zeta_j + \mathbf{X}\boldsymbol{\beta}},
#'   builds a prediction grid from `predSpecs` (falling back to dataset mean/mode for unspecified
#'   predictors), and generates a formatted `kableExtra` HTML table displaying predicted
#'   category probabilities (in %) alongside optional 95% Wald or Profile Likelihood
#'   confidence intervals.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param modelFormula A formula object or character string specifying the model
#'   (e.g., `"cyl_ord ~ mpg + am"` or `cyl_ord ~ mpg + am`).
#' @param predSpecs A named `list` (e.g., from `jsonlite::fromJSON(predictionSpecs, simplifyVector = TRUE)`),
#'   a JSON character string, or `NULL` specifying predictor values/levels. Unspecified
#'   predictors default to their sample mean (continuous) or mode (categorical).
#' @param ordered_levels An optional character vector specifying the exact ordering of the
#'   outcome variable levels from lowest to highest. If `NULL` (default), existing factor
#'   level ordering is preserved.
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
#' @param info_type A character string specifying the information matrix used to compute the
#'   parameter covariance matrix and Wald confidence intervals: `"expected"` (default, Fisher
#'   information matching Minitab/SAS/SPSS) or `"observed"` (negative observed Hessian).
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_pred}: A `kableExtra` HTML table with predictor combinations, predicted category probabilities (%), and optional 95% CIs.
#'     \item \strong{pred_data}: A `data.frame` containing the unformatted prediction grid and numeric probability estimates (%) and CI bounds for each outcome level.
#'     \item \strong{model_fit}: A list containing the fitted ordinal model components (`coefficients`, `zeta`, `vcov`, `fitted.values`, `deviance`, `logLik`, `edf`, `nobs`, `xlevels`, `terms`, `formula`, `converged`, `info_type`, `parameterization`).
#'   }
#'
#' @examples
#' mtcars_dt <- data.table::as.data.table(mtcars)
#' mtcars_dt[, cyl_ord := factor(cyl, levels = c(4, 6, 8), ordered = TRUE)]
#' mtcars_dt[, am := factor(am, labels = c("Automatic", "Manual"))]
#'
#' # Example 1: Predict across mpg and am values with 95% Wald CIs (Expected Fisher Info)
#' specs1 <- list(
#'   mpg = "15, 20, 25",
#'   am  = c("Automatic", "Manual")
#' )
#' res_wald <- rcs_ordinallogistic_prediction(
#'   data = mtcars_dt,
#'   modelFormula = cyl_ord ~ mpg + am,
#'   predSpecs = specs1,
#'   nd_cat = 1,
#'   nd_num = 1,
#'   font_size = 14,
#'   ci_type = "wald",
#'   info_type = "expected"
#' )
#' res_wald$table_pred
#'
#' # Example 2: Exact 95% Profile Likelihood CIs
#' res_profile <- rcs_ordinallogistic_prediction(
#'   data = mtcars_dt,
#'   modelFormula = cyl_ord ~ mpg + am,
#'   predSpecs = specs1,
#'   nd_cat = 1,
#'   nd_num = 1,
#'   font_size = 14,
#'   ci_type = "profile"
#' )
#' res_profile$table_pred
#'
#' # Example 3: Point probabilities only, holding omitted predictor (am) at its sample mode
#' specs3 <- list(mpg = c(15, 22, 30))
#' res_point <- rcs_ordinallogistic_prediction(
#'   data = mtcars_dt,
#'   modelFormula = cyl_ord ~ mpg + am,
#'   predSpecs = specs3,
#'   nd_cat = 1,
#'   interval_type = "none"
#' )
#' res_point$table_pred
#'
#' @export
rcs_ordinallogistic_prediction <- function(data,
                                           modelFormula,
                                           predSpecs = list(),
                                           ordered_levels = NULL,
                                           nd_cat = 1,
                                           nd_num = 1,
                                           font_size = 14,
                                           interval_type = c("confidence", "none"),
                                           ci_type = c("wald", "profile"),
                                           info_type = c("expected", "observed")) {
  
  interval_type <- match.arg(interval_type)
  ci_type       <- match.arg(ci_type)
  info_type     <- match.arg(info_type)
  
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
      info0 <- if (info == "expected") {
        calc_fisher_info_theta(zeta_init, numeric(0))
      } else {
        calc_grad_hess_theta(zeta_init, numeric(0))$H
      }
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
  
  # --- DELTA-METHOD WALD PROBABILITY & CI HELPER ---
  wald_prob_ci <- function(zeta_vec, beta_vec, vcov_mat, X_new, out_levels, level = 0.95) {
    n_new  <- nrow(X_new)
    K      <- length(out_levels)
    J      <- K - 1L
    p      <- ncol(X_new)
    z_crit <- stats::qnorm(1 - (1 - level) / 2)
    
    fit_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, out_levels))
    lwr_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, out_levels))
    upr_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, out_levels))
    
    for (i in seq_len(n_new)) {
      x0  <- if (p > 0L) as.numeric(X_new[i, ]) else numeric(0)
      eta <- if (p > 0L) sum(x0 * beta_vec) else 0
      
      cum_p <- c(0, stats::plogis(zeta_vec + eta), 1)
      probs <- cum_p[2:(K + 1L)] - cum_p[1:K]
      fit_mat[i, ] <- probs * 100
      
      f_vec <- numeric(K + 1L)
      for (j in seq_len(J)) {
        cj <- cum_p[j + 1L]
        f_vec[j + 1L] <- cj * (1 - cj)
      }
      
      for (k in seq_len(K)) {
        pk <- probs[k]
        grad_zeta <- numeric(J)
        if (k <= J) grad_zeta[k] <- f_vec[k + 1L]
        if (k > 1L) grad_zeta[k - 1L] <- -f_vec[k]
        
        grad_beta <- if (p > 0L) (f_vec[k + 1L] - f_vec[k]) * x0 else numeric(0)
        grad_pk   <- c(grad_zeta, grad_beta)
        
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
  profile_prob_ci <- function(X, y_int, zeta_vec, beta_vec, vcov_mat, X_new, out_levels, dev_mle, level = 0.95) {
    wald_res <- wald_prob_ci(zeta_vec, beta_vec, vcov_mat, X_new, out_levels, level = level)
    fit_mat  <- wald_res$fit
    lwr_mat  <- wald_res$lwr
    upr_mat  <- wald_res$upr
    
    n_obs <- nrow(X)
    p     <- ncol(X)
    K     <- length(out_levels)
    J     <- K - 1L
    
    target_dev <- dev_mle + stats::qchisq(level, df = 1L)
    
    gamma_to_zeta <- function(gamma) {
      if (J == 1L) return(gamma[1L])
      c(gamma[1L], gamma[1L] + cumsum(exp(pmin(gamma[-1L], 20))))
    }
    zeta_to_gamma <- function(z) {
      if (J == 1L) return(z[1L])
      c(z[1L], log(pmax(diff(z), 1e-6)))
    }
    
    for (i in seq_len(nrow(X_new))) {
      x0 <- if (p > 0L) as.numeric(X_new[i, ]) else numeric(0)
      has_x <- (p > 0L && any(abs(x0) > 1e-12))
      
      if (has_x) {
        pivot <- which.max(abs(x0))
        A <- rbind(x0, diag(p)[-pivot, , drop = FALSE])
        M <- tryCatch(solve(A), error = function(e) NULL)
        if (is.null(M)) next
        X_star     <- X %*% M
        alpha_mle  <- as.numeric(A %*% beta_vec)
        alpha_rest <- if (p > 1L) alpha_mle[-1L] else numeric(0)
      } else {
        X_star     <- matrix(0, nrow = n_obs, ncol = 0L)
        alpha_rest <- numeric(0)
      }
      
      for (k in seq_len(K)) {
        p_hat <- fit_mat[i, k] / 100
        if (!is.finite(p_hat) || p_hat <= 1e-6 || p_hat >= 1 - 1e-6) next
        
        prof_dev <- function(c_prob) {
          if (k == 1L || k == K) {
            par0 <- c(zeta_to_gamma(zeta_vec), alpha_rest)
            
            eval_fn <- function(par) {
              z_cur <- gamma_to_zeta(par[seq_len(J)])
              if (has_x) {
                a1 <- if (k == 1L) {
                  stats::qlogis(c_prob) - z_cur[1L]
                } else {
                  -z_cur[J] - stats::qlogis(c_prob)
                }
                a_full <- c(a1, if (p > 1L) par[(J + 1L):length(par)] else numeric(0))
                eta <- as.vector(X_star %*% a_full)
              } else {
                if (k == 1L) {
                  shift <- stats::qlogis(c_prob) - z_cur[1L]
                  z_cur <- z_cur + shift
                } else {
                  shift <- -stats::qlogis(c_prob) - z_cur[J]
                  z_cur <- z_cur + shift
                }
                eta <- rep(0, n_obs)
              }
              c_mat <- matrix(0, nrow = n_obs, ncol = K + 1L)
              c_mat[, K + 1L] <- 1
              for (j in seq_len(J)) c_mat[, j + 1L] <- stats::plogis(z_cur[j] + eta)
              pr <- pmax(c_mat[, 2:(K + 1L), drop = FALSE] - c_mat[, 1:K, drop = FALSE], 1e-15)
              val <- -2 * sum(log(pr[cbind(seq_len(n_obs), y_int)]))
              if (!is.finite(val)) 1e12 else val
            }
            
            opt <- stats::optim(
              par = par0,
              fn = eval_fn,
              method = "BFGS",
              control = list(maxit = 150L, reltol = 1e-7)
            )
            return(opt$value)
          } else {
            delta_min <- 2 * log((1 + c_prob) / (1 - c_prob)) + 1e-6
            g_init <- zeta_to_gamma(zeta_vec)
            cur_gap <- max(zeta_vec[k] - zeta_vec[k - 1L] - delta_min, 1e-4)
            g_init[k] <- log(cur_gap)
            par0 <- c(g_init, alpha_rest)
            
            eval_fn <- function(par) {
              g_v <- par[seq_len(J)]
              z_cur <- numeric(J)
              z_cur[1L] <- g_v[1L]
              for (j in 2:J) {
                step_j <- if (j == k) {
                  delta_min + exp(min(g_v[j], 20))
                } else {
                  exp(min(g_v[j], 20))
                }
                z_cur[j] <- z_cur[j - 1L] + step_j
              }
              
              Delta <- z_cur[k] - z_cur[k - 1L]
              D     <- exp(Delta)
              b_q   <- c_prob * (D + 1) - (D - 1)
              disc  <- max(0, b_q^2 - 4 * (c_prob^2) * D)
              t_sol <- (-b_q + sqrt(disc)) / (2 * c_prob * D)
              u_sol <- log(max(t_sol, 1e-15))
              
              if (has_x) {
                a1 <- u_sol - z_cur[k - 1L]
                a_full <- c(a1, if (p > 1L) par[(J + 1L):length(par)] else numeric(0))
                eta <- as.vector(X_star %*% a_full)
              } else {
                shift <- u_sol - z_cur[k - 1L]
                z_cur <- z_cur + shift
                eta <- rep(0, n_obs)
              }
              
              c_mat <- matrix(0, nrow = n_obs, ncol = K + 1L)
              c_mat[, K + 1L] <- 1
              for (j in seq_len(J)) c_mat[, j + 1L] <- stats::plogis(z_cur[j] + eta)
              pr <- pmax(c_mat[, 2:(K + 1L), drop = FALSE] - c_mat[, 1:K, drop = FALSE], 1e-15)
              val <- -2 * sum(log(pr[cbind(seq_len(n_obs), y_int)]))
              if (!is.finite(val)) 1e12 else val
            }
            
            opt <- stats::optim(
              par = par0,
              fn = eval_fn,
              method = "BFGS",
              control = list(maxit = 150L, reltol = 1e-7)
            )
            return(opt$value)
          }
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
  
  # --- 1. PREPARE DATA AND FIT ORDINAL LOGISTIC MODEL ---
  dt <- data.table::copy(data.table::as.data.table(data))
  fml <- stats::as.formula(modelFormula)
  vars_in_fml <- all.vars(fml)
  
  # Strip outer backticks so names with spaces (e.g., `Outcome 36 wks`) match data columns cleanly
  raw_lhs <- gsub("^`|`$", "", trimws(as.character(fml)[2L]))
  outcome_var <- if (raw_lhs %in% names(dt)) raw_lhs else vars_in_fml[1L]
  
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  # Set ordered outcome levels (lowest -> highest)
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
  
  # Ensure predictor factors use standard treatment contrasts (rather than contr.poly if ordered)
  pred_vars_raw <- setdiff(vars_in_fml, outcome_var)
  for (pv in pred_vars_raw) {
    if (pv %in% names(dt) && is.ordered(dt[[pv]])) {
      data.table::set(dt, j = pv, value = factor(dt[[pv]], levels = levels(dt[[pv]]), ordered = FALSE))
    }
  }
  
  mf <- stats::model.frame(fml, data = dt, na.action = stats::na.omit)
  terms_obj <- stats::terms(fml, data = mf)
  resp_idx  <- attr(terms_obj, "response")
  
  if (!is.null(resp_idx) && resp_idx > 0L) {
    outcome_var    <- names(mf)[resp_idx]
    predictor_vars <- names(mf)[-resp_idx]
  } else {
    predictor_vars <- setdiff(names(mf), outcome_var)
  }
  
  resp_col   <- stats::model.response(mf)
  out_levels <- levels(resp_col)
  K_levels   <- length(out_levels)
  if (K_levels < 2L) {
    stop("Outcome variable must have at least 2 levels.")
  }
  J_thresh     <- K_levels - 1L
  thresh_names <- paste0(out_levels[seq_len(J_thresh)], "|", out_levels[2:K_levels])
  y_int        <- as.integer(resp_col)
  
  # Model matrix WITHOUT intercept column (thresholds serve as intercepts)
  X_with_int    <- stats::model.matrix(terms_obj, data = mf)
  assign_with   <- attr(X_with_int, "assign")
  keep_pred_idx <- which(assign_with > 0L)
  X_full        <- X_with_int[, keep_pred_idx, drop = FALSE]
  coef_names    <- colnames(X_full)
  xlevels       <- stats::.getXlevels(terms_obj, mf)
  
  fit_raw <- fit_polr_base(X_full, y_int, K_levels, info = info_type)
  
  zeta_vec <- fit_raw$zeta
  names(zeta_vec) <- thresh_names
  
  beta_vec <- fit_raw$beta
  names(beta_vec) <- coef_names
  
  all_par_names <- c(thresh_names, coef_names)
  vcov_mat <- fit_raw$vcov
  dimnames(vcov_mat) <- list(all_par_names, all_par_names)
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
  } else if (!is.null(names(predSpecs))) {
    names(predSpecs) <- gsub("^`|`$", "", names(predSpecs))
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
  
  rhs_terms  <- stats::delete.response(terms_obj)
  X_new_with <- stats::model.matrix(rhs_terms, data = newdata, xlev = xlevels)
  X_new      <- X_new_with[, keep_pred_idx, drop = FALSE]
  
  # --- 4. COMPUTE PREDICTED PROBABILITIES (%) & 95% CONFIDENCE INTERVALS ---
  raw_pred_df <- if (length(gridList) > 0) newdata else data.frame(row.names = 1L)
  
  if (interval_type == "confidence") {
    pred_res <- if (ci_type == "profile") {
      profile_prob_ci(
        X          = X_full,
        y_int      = y_int,
        zeta_vec   = zeta_vec,
        beta_vec   = beta_vec,
        vcov_mat   = vcov_mat,
        X_new      = X_new,
        out_levels = out_levels,
        dev_mle    = fit_raw$deviance,
        level      = 0.95
      )
    } else {
      wald_prob_ci(
        zeta_vec   = zeta_vec,
        beta_vec   = beta_vec,
        vcov_mat   = vcov_mat,
        X_new      = X_new,
        out_levels = out_levels,
        level      = 0.95
      )
    }
    
    for (lv in out_levels) {
      raw_pred_df[[paste0(lv, "_Prob_Pct")]] <- pred_res$fit[, lv]
      raw_pred_df[[paste0(lv, "_CI_Lower")]] <- pred_res$lwr[, lv]
      raw_pred_df[[paste0(lv, "_CI_Upper")]] <- pred_res$upr[, lv]
    }
  } else {
    pred_res <- wald_prob_ci(
      zeta_vec   = zeta_vec,
      beta_vec   = beta_vec,
      vcov_mat   = vcov_mat,
      X_new      = X_new,
      out_levels = out_levels,
      level      = 0.95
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
    disp_list[["Model"]] <- "(Thresholds only)"
  }
  
  n_pred_cols  <- length(disp_list)
  pred_headers <- names(disp_list)
  
  footnote_notes <- character(0)
  ci_fn_idx <- NA_integer_
  if (interval_type == "confidence") {
    ci_fn_idx <- 1L
    ci_label <- if (ci_type == "profile") {
      "Profile Likelihood"
    } else {
      paste0("Wald (Delta-Method, ", ifelse(info_type == "expected", "Expected Fisher", "Observed"), " Information)")
    }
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
    "px; color: maroon; font-weight: bold;'>Predicted Ordered Category Probabilities: ",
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
    coefficients     = beta_vec,
    zeta             = zeta_vec,
    vcov             = vcov_mat,
    fitted.values    = fit_raw$fitted.values,
    deviance         = fit_raw$deviance,
    logLik           = fit_raw$logLik,
    edf              = fit_raw$edf,
    nobs             = nrow(mf),
    xlevels          = xlevels,
    terms            = terms_obj,
    formula          = fml,
    converged        = fit_raw$converged,
    info_type        = info_type,
    parameterization = "minitab"
  )
  
  list(
    table_pred = table_out_pred,
    pred_data  = raw_pred_df,
    model_fit  = model_fit_obj
  )
}