#' @title Generate a Nominal (Multinomial) Logistic Regression Prediction Plot with Customization Options
#'
#' @description Generates a standalone `ggplot2` predicted probability visualization from a
#'   fitted nominal/multinomial logistic regression model (such as `model_fit` returned by
#'   `rcs_nominallogistic_output()` or `rcs_nominallogistic_prediction()`, or an `nnet::multinom`
#'   object), raw data, and a specification list (such as the output of
#'   `jsonlite::fromJSON(..., simplifyVector = FALSE)`).
#'   Styled to match Jamovi's clean default plot theme (white background, no gridlines, L-shaped
#'   axis borders, and Jamovi's discrete color palette). Displays predicted category probabilities
#'   in percent (`0%`–`100%`), optional 95% Wald or Profile Likelihood confidence interval ribbons
#'   with dashed boundary lines, observed category markers, and optional collapsed single-panel
#'   trajectories with direct inline labels.
#'
#' @param model A fitted nominal/multinomial model object (`model_fit` from `rcs_nominallogistic_output()`
#'   or `rcs_nominallogistic_prediction()`, or an `nnet::multinom` object).
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param specs A named `list` (e.g., from `jsonlite::fromJSON(plotSpecs, simplifyVector = FALSE)`)
#'   or a JSON character string containing `xVar` (character), optional `xRange` (character),
#'   and optional `splitVars` (named list of grouping/conditioning variables and values).
#' @param outcome_levels An optional character vector specifying a subset of outcome categories
#'   to display. If `NULL` (default), all outcome categories are plotted.
#' @param x_axis_text An optional character string for the custom x-axis label. If `NULL`, `specs$xVar` is used. Default is `NULL`.
#' @param y_axis_text An optional character string for the custom y-axis label. If `NULL`, `P(<outcome>) (%)` is used. Default is `NULL`.
#' @param font_size A character string or numeric value controlling the plot text font size. Default is `"20"`.
#' @param point_size A character string or numeric value controlling the observed point size. Default is `"4"`.
#' @param line_size A character string or numeric value controlling the prediction line thickness. Default is `"2"`.
#' @param x_inc An optional character string or numeric value for custom X-axis step increments. Default is `NULL`.
#' @param y_inc An optional character string or numeric value for custom Y-axis step increments (in percentage points, e.g., `"20"`). Default is `NULL`.
#' @param fit_int_yn A logical value. If `TRUE`, adds 95% confidence interval ribbons (with dashed lighter boundary lines) around the predicted probability curves. Default is `FALSE`.
#' @param ci_type A character string specifying the confidence interval method when `fit_int_yn = TRUE`:
#'   `"wald"` (default, delta-method normal-approximation CIs transformed from the logit scale) or
#'   `"profile"` (exact profile likelihood CIs interpolated smoothly across the curve).
#' @param obs_points_yn A logical value. If `TRUE`, plots the observed category markers at `100%` (or `0%`/`100%` when a single outcome level is selected). Default is `TRUE`.
#' @param collapseyn A logical value. If `TRUE`, collapses all curves into a single plot panel without `facet_wrap` or a legend, attaching direct text labels to the end of each curve. Default is `FALSE`.
#' @param main_title An optional character string for the main plot title. Default is `NULL`.
#' @param main_subtitle An optional character string for the plot subtitle. Default is `NULL`.
#' @param legend_title An optional character string for the legend title. If `NULL`, the outcome variable name is used. Default is `NULL`.
#' @param legend_pos A character string for the legend position (e.g., `"right"`, `"left"`, `"top"`, `"bottom"`, `"none"`). Ignored when `collapseyn = TRUE`. Default is `"right"`.
#'
#' @return A `ggplot` object, or `NULL` if required inputs are missing or invalid.
#'
#' @examples
#' nom_fit <- rcs_nominallogistic_output(
#'   data = iris,
#'   modelFormula = Species ~ Sepal.Length + Sepal.Width,
#'   ref_level = "setosa"
#' )$model_fit
#'
#' # Example 1: Predicted category probabilities across Sepal.Length with 95% Wald CIs
#' specs1 <- list(xVar = "Sepal.Length")
#' rcs_nominallogistic_visualise(
#'   model = nom_fit,
#'   data = iris,
#'   specs = specs1,
#'   fit_int_yn = TRUE,
#'   ci_type = "wald",
#'   main_title = "Predicted Iris Species Probabilities",
#'   legend_title = "Species"
#' )
#'
#' # Example 2: Exact 95% Profile Likelihood CIs
#' rcs_nominallogistic_visualise(
#'   model = nom_fit,
#'   data = iris,
#'   specs = specs1,
#'   fit_int_yn = TRUE,
#'   ci_type = "profile",
#'   main_title = "Predicted Probabilities (95% Profile Likelihood CI)"
#' )
#'
#' # Example 3: Split by Sepal.Width slices (faceted) and collapsed single-panel view
#' specs2 <- list(
#'   xVar = "Sepal.Length",
#'   splitVars = list(Sepal.Width = "2.5, 3.5")
#' )
#' rcs_nominallogistic_visualise(
#'   model = nom_fit,
#'   data = iris,
#'   specs = specs2,
#'   fit_int_yn = FALSE,
#'   collapseyn = FALSE
#' )
#'
#' rcs_nominallogistic_visualise(
#'   model = nom_fit,
#'   data = iris,
#'   specs = specs2,
#'   fit_int_yn = FALSE,
#'   collapseyn = TRUE,
#'   font_size = "18",
#'   line_size = "1.5"
#' )
#'
#' @export
rcs_nominallogistic_visualise <- function(model,
                                          data,
                                          specs,
                                          outcome_levels = NULL,
                                          x_axis_text = NULL,
                                          y_axis_text = NULL,
                                          font_size = "20",
                                          point_size = "4",
                                          line_size = "2",
                                          x_inc = NULL,
                                          y_inc = NULL,
                                          fit_int_yn = FALSE,
                                          ci_type = c("wald", "profile"),
                                          obs_points_yn = TRUE,
                                          collapseyn = FALSE,
                                          main_title = NULL,
                                          main_subtitle = NULL,
                                          legend_title = NULL,
                                          legend_pos = "right") {
  
  ci_type <- match.arg(ci_type)
  
  # Helper inline functions to handle safe conversion
  honest_numeric <- function(val, default) {
    if (is.null(val)) return(default)
    num <- suppressWarnings(as.numeric(val))
    if (is.na(num) || num <= 0) return(default)
    return(num)
  }
  
  honest_text <- function(val, default) {
    if (is.null(val)) return(default)
    tex <- as.character(val)
    if (length(tex) == 0 || is.na(tex[1]) || tex[1] == "") return(default)
    return(tex[1])
  }
  
  # Allow specs to be passed either as a parsed list or as a JSON string
  if (is.character(specs)) {
    specs <- tryCatch(
      jsonlite::fromJSON(specs, simplifyVector = FALSE),
      error = function(e) list()
    )
  }
  
  if (is.null(model) || is.null(data) || !is.list(specs)) {
    message("Cannot create plot: 'model', 'data', and 'specs' must be provided.")
    return(NULL)
  }
  
  df <- as.data.frame(data)
  
  # Extract terms, formula, coefficients, vcov, and xlevels from model
  modelTerms <- tryCatch(stats::terms(model), error = function(e) model$terms)
  if (is.null(modelTerms) && !is.null(model$formula)) {
    modelTerms <- stats::terms(stats::as.formula(model$formula), data = df)
  }
  if (is.null(modelTerms)) {
    message("Cannot create plot: unable to extract model terms.")
    return(NULL)
  }
  
  allModelVars <- all.vars(modelTerms)
  respIdx <- attr(modelTerms, "response")
  dep <- if (!is.null(respIdx) && respIdx > 0L) allModelVars[respIdx] else allModelVars[1L]
  modelPredictors <- setdiff(allModelVars, dep)
  
  xVar <- specs$xVar
  if (is.null(xVar) || !nzchar(xVar) || !(xVar %in% names(df)) || !(dep %in% names(df))) {
    message("Cannot create plot: valid 'xVar' in specs and response variable must exist in 'data'.")
    return(NULL)
  }
  
  # Ensure character predictors in data match factor levels if model treated them as factors
  xlevels <- model$xlevels
  for (v in names(xlevels)) {
    if (v %in% names(df) && !is.factor(df[[v]])) {
      df[[v]] <- factor(df[[v]], levels = xlevels[[v]])
    }
  }
  for (v in modelPredictors) {
    if (v %in% names(df) && is.character(df[[v]])) {
      df[[v]] <- as.factor(df[[v]])
    }
  }
  
  # Extract coefficient matrix ((K - 1) x p) and variance-covariance matrix
  raw_coef <- if (!is.null(model$coefficients)) model$coefficients else stats::coef(model)
  vcov_mat <- if (!is.null(model$vcov)) model$vcov else stats::vcov(model)
  
  if (!is.factor(df[[dep]])) {
    df[[dep]] <- as.factor(df[[dep]])
  }
  
  # Align outcome levels with the fitted model's comparison rows
  if (!is.null(dim(raw_coef)) && !is.null(rownames(raw_coef))) {
    comp_cats <- rownames(raw_coef)
    ref_cat <- setdiff(levels(df[[dep]]), comp_cats)[1L]
    if (is.na(ref_cat)) ref_cat <- levels(df[[dep]])[1L]
    out_levels <- c(ref_cat, comp_cats)
    df[[dep]] <- factor(df[[dep]], levels = out_levels)
    coef_mat <- raw_coef
  } else {
    out_levels <- levels(df[[dep]])
    ref_cat <- out_levels[1L]
    comp_cats <- out_levels[-1L]
    coef_mat <- matrix(
      raw_coef,
      nrow = length(comp_cats),
      dimnames = list(comp_cats, names(raw_coef))
    )
  }
  
  K_levels <- length(out_levels)
  if (K_levels < 2L) {
    message("Cannot create plot: outcome variable must have at least 2 levels.")
    return(NULL)
  }
  
  # Validate optional subset of outcome_levels to plot
  plot_levels <- if (!is.null(outcome_levels)) {
    valid_ol <- as.character(outcome_levels[as.character(outcome_levels) %in% out_levels])
    if (length(valid_ol) > 0L) valid_ol else out_levels
  } else {
    out_levels
  }
  
  # --- DELTA-METHOD WALD PROBABILITY & CI HELPER ---
  wald_prob_ci <- function(B_mat, vcov_m, X_new, all_lvls, level = 0.95) {
    n_new <- nrow(X_new)
    K <- length(all_lvls)
    J <- K - 1L
    p <- ncol(X_new)
    z_crit <- stats::qnorm(1 - (1 - level) / 2)
    
    fit_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, all_lvls))
    lwr_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, all_lvls))
    upr_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, all_lvls))
    
    for (i in seq_len(n_new)) {
      x0 <- as.numeric(X_new[i, ])
      eta_sub <- if (p > 0L) as.numeric(B_mat %*% x0) else rep(0, J)
      eta_all <- c(0, eta_sub)
      m_max   <- max(eta_all)
      exp_e   <- exp(eta_all - m_max)
      probs   <- exp_e / sum(exp_e)
      fit_mat[i, ] <- probs * 100
      
      if (p == 0L || all(abs(x0) < 1e-12) || is.null(vcov_m) || nrow(vcov_m) == 0L) {
        lwr_mat[i, ] <- probs * 100
        upr_mat[i, ] <- probs * 100
        next
      }
      
      for (k in seq_len(K)) {
        pk <- probs[k]
        grad_pk <- numeric(p * J)
        for (m in seq_len(J)) {
          cat_idx <- m + 1L
          dp_deta <- pk * ((if (k == cat_idx) 1 else 0) - probs[cat_idx])
          grad_pk[((m - 1L) * p + 1L):(m * p)] <- dp_deta * x0
        }
        var_pk <- as.numeric(t(grad_pk) %*% vcov_m %*% grad_pk)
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
  profile_prob_ci <- function(X, y_int, B_mat, vcov_m, X_new, all_lvls, dev_mle, level = 0.95) {
    wald_res <- wald_prob_ci(B_mat, vcov_m, X_new, all_lvls, level = level)
    fit_mat  <- wald_res$fit
    lwr_mat  <- wald_res$lwr
    upr_mat  <- wald_res$upr
    
    n_obs <- nrow(X)
    p     <- ncol(X)
    K     <- length(all_lvls)
    J     <- K - 1L
    if (p == 0L) return(wald_res)
    
    target_dev <- dev_mle + stats::qchisq(level, df = 1L)
    
    for (i in seq_len(nrow(X_new))) {
      x0 <- as.numeric(X_new[i, ])
      if (all(abs(x0) < 1e-12)) next
      
      pivot <- which.max(abs(x0))
      A <- rbind(x0, diag(p)[-pivot, , drop = FALSE])
      M <- tryCatch(solve(A), error = function(e) NULL)
      if (is.null(M)) next
      
      X_star <- X %*% M
      Gamma_mle <- A %*% t(B_mat)
      gamma1_mle <- Gamma_mle[1L, ]
      Gamma_rest_mle <- if (p > 1L) as.vector(Gamma_mle[-1L, , drop = FALSE]) else numeric(0)
      
      for (k in seq_len(K)) {
        if (!(all_lvls[k] %in% plot_levels)) next
        p_hat <- fit_mat[i, k] / 100
        if (!is.finite(p_hat) || p_hat <= 1e-6 || p_hat >= 1 - 1e-6) next
        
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
            control = list(maxit = 120L, reltol = 1e-6)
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
  
  # Sizes conversion & safety fallbacks
  font_size_num  <- honest_numeric(font_size, default = 14)
  point_size_num <- honest_numeric(point_size, default = 2.5)
  line_size_num  <- honest_numeric(line_size, default = 1.2)
  x_inc_num      <- honest_numeric(x_inc, default = NULL)
  y_inc_num      <- honest_numeric(y_inc, default = NULL)
  
  ci_bound_size <- max(0.4, line_size_num * 0.45)
  
  splitVars <- names(specs$splitVars)
  splitVars <- splitVars[splitVars %in% names(df) & splitVars != xVar]
  
  # Set text labels
  main_title_txt    <- honest_text(main_title, "")
  main_subtitle_txt <- honest_text(main_subtitle, "")
  x_label_txt       <- honest_text(x_axis_text, xVar)
  default_y_lab     <- if (length(plot_levels) == 1L) {
    paste0("P(", dep, " = ", plot_levels[1L], ") (%)")
  } else {
    paste0("P(", dep, ") (%)")
  }
  y_label_txt       <- honest_text(y_axis_text, default_y_lab)
  leg_title_txt     <- honest_text(legend_title, dep)
  
  gridList <- list()
  
  # 1. X-Axis sequence (100 smooth points across custom xRange or observed min..max)
  xVals <- df[[xVar]]
  xMin <- min(xVals, na.rm = TRUE)
  xMax <- max(xVals, na.rm = TRUE)
  
  if (!is.null(specs$xRange) && nzchar(trimws(as.character(specs$xRange)))) {
    rngTokens <- unlist(strsplit(as.character(specs$xRange), "[,;[:space:]]+"))
    rngNums <- suppressWarnings(as.numeric(rngTokens[nzchar(rngTokens)]))
    rngNums <- rngNums[!is.na(rngNums)]
    if (length(rngNums) >= 2 && rngNums[1] < rngNums[2]) {
      xMin <- rngNums[1]
      xMax <- rngNums[2]
    }
  }
  gridList[[xVar]] <- seq(xMin, xMax, length.out = 100)
  
  # 2. Split / Grouping Variables
  for (sv in splitVars) {
    colData <- df[[sv]]
    customRaw <- specs$splitVars[[sv]]
    
    if (is.factor(colData)) {
      gridList[[sv]] <- factor(levels(colData), levels = levels(colData))
    } else {
      rawTokens <- if (!is.null(customRaw)) unlist(strsplit(as.character(customRaw), "[,;[:space:]]+")) else character(0)
      numVals <- suppressWarnings(as.numeric(rawTokens[nzchar(rawTokens)]))
      numVals <- numVals[!is.na(numVals)]
      
      if (length(numVals) > 0) {
        gridList[[sv]] <- numVals
      } else {
        qs <- as.numeric(stats::quantile(colData, probs = c(0.25, 0.50, 0.75), na.rm = TRUE))
        gridList[[sv]] <- unique(round(qs, 4))
      }
    }
  }
  
  # 3. Remaining predictors held at Mean (continuous) or Mode (categorical)
  otherVars <- setdiff(modelPredictors, c(xVar, splitVars))
  for (ov in otherVars) {
    if (!(ov %in% names(df))) next
    colData <- df[[ov]]
    if (is.factor(colData)) {
      freqTable <- table(colData)
      modeLvl <- names(freqTable)[which.max(freqTable)]
      gridList[[ov]] <- factor(modeLvl, levels = levels(colData))
    } else {
      gridList[[ov]] <- mean(colData, na.rm = TRUE)
    }
  }
  
  baseGrid <- expand.grid(gridList, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  rhs_terms <- stats::delete.response(modelTerms)
  X_new_full <- stats::model.matrix(rhs_terms, data = baseGrid, xlev = xlevels)
  
  # 4. Compute predicted probabilities (%) and optional 95% confidence bounds
  if (isTRUE(fit_int_yn)) {
    if (ci_type == "profile") {
      # Reconstruct complete-case model matrix and response from df
      mf_fit <- stats::model.frame(modelTerms, data = df, na.action = stats::na.omit)
      X_fit  <- stats::model.matrix(modelTerms, data = mf_fit)
      y_fit  <- as.integer(stats::model.response(mf_fit))
      dev_mle <- if (!is.null(model$deviance)) model$deviance else {
        eta_f <- cbind(0, X_fit %*% t(coef_mat))
        rmax_f <- do.call(pmax, as.data.frame(eta_f))
        lse_f  <- rmax_f + log(rowSums(exp(eta_f - rmax_f)))
        -2 * sum(eta_f[cbind(seq_len(nrow(X_fit)), y_fit)] - lse_f)
      }
      
      # Evaluate profile likelihood bounds on a 25-point x-grid per group and spline-interpolate
      coarseGrid <- gridList
      coarseGrid[[xVar]] <- seq(xMin, xMax, length.out = 25)
      coarseData <- expand.grid(coarseGrid, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
      X_new_coarse <- stats::model.matrix(rhs_terms, data = coarseData, xlev = xlevels)
      
      wald_full <- wald_prob_ci(coef_mat, vcov_mat, X_new_full, out_levels, level = 0.95)
      prof_coarse <- profile_prob_ci(
        X = X_fit,
        y_int = y_fit,
        B_mat = coef_mat,
        vcov_m = vcov_mat,
        X_new = X_new_coarse,
        all_lvls = out_levels,
        dev_mle = dev_mle,
        level = 0.95
      )
      
      fit_mat <- wald_full$fit
      lwr_mat <- wald_full$lwr
      upr_mat <- wald_full$upr
      
      if (length(splitVars) > 0L) {
        grp_plot <- do.call(paste, c(baseGrid[splitVars], sep = "\r"))
        grp_coarse <- do.call(paste, c(coarseData[splitVars], sep = "\r"))
        for (g in unique(grp_plot)) {
          idx_p <- which(grp_plot == g)
          idx_c <- which(grp_coarse == g)
          for (lv in plot_levels) {
            lwr_psi <- stats::spline(
              coarseData[[xVar]][idx_c],
              stats::qlogis(pmin(1 - 1e-6, pmax(1e-6, prof_coarse$lwr[idx_c, lv] / 100))),
              xout = baseGrid[[xVar]][idx_p]
            )$y
            upr_psi <- stats::spline(
              coarseData[[xVar]][idx_c],
              stats::qlogis(pmin(1 - 1e-6, pmax(1e-6, prof_coarse$upr[idx_c, lv] / 100))),
              xout = baseGrid[[xVar]][idx_p]
            )$y
            lwr_mat[idx_p, lv] <- stats::plogis(lwr_psi) * 100
            upr_mat[idx_p, lv] <- stats::plogis(upr_psi) * 100
          }
        }
      } else {
        for (lv in plot_levels) {
          lwr_psi <- stats::spline(
            coarseData[[xVar]],
            stats::qlogis(pmin(1 - 1e-6, pmax(1e-6, prof_coarse$lwr[, lv] / 100))),
            xout = baseGrid[[xVar]]
          )$y
          upr_psi <- stats::spline(
            coarseData[[xVar]],
            stats::qlogis(pmin(1 - 1e-6, pmax(1e-6, prof_coarse$upr[, lv] / 100))),
            xout = baseGrid[[xVar]]
          )$y
          lwr_mat[, lv] <- stats::plogis(lwr_psi) * 100
          upr_mat[, lv] <- stats::plogis(upr_psi) * 100
        }
      }
      pred_res <- list(fit = fit_mat, lwr = lwr_mat, upr = upr_mat)
    } else {
      pred_res <- wald_prob_ci(coef_mat, vcov_mat, X_new_full, out_levels, level = 0.95)
    }
  } else {
    pred_res <- wald_prob_ci(coef_mat, vcov_mat, X_new_full, out_levels, level = 0.95)
  }
  
  # Stack category predictions into long plotting data frame
  long_list <- lapply(plot_levels, function(lv) {
    sub_df <- baseGrid
    sub_df$.outcome_cat <- factor(lv, levels = plot_levels)
    sub_df$fit <- pred_res$fit[, lv]
    if (isTRUE(fit_int_yn)) {
      sub_df$lwr <- pred_res$lwr[, lv]
      sub_df$upr <- pred_res$upr[, lv]
    }
    sub_df
  })
  plotData <- do.call(rbind, long_list)
  row.names(plotData) <- NULL
  
  # Prepare observed points data
  keepCols <- unique(c(xVar, dep, splitVars))
  obsData <- df[stats::complete.cases(df[, keepCols, drop = FALSE]), , drop = FALSE]
  
  if (length(plot_levels) == 1L) {
    obsData$.outcome_cat <- factor(plot_levels[1L], levels = plot_levels)
    obsData$.y_pct <- ifelse(as.character(obsData[[dep]]) == plot_levels[1L], 100, 0)
  } else {
    obsData <- obsData[as.character(obsData[[dep]]) %in% plot_levels, , drop = FALSE]
    obsData$.outcome_cat <- factor(as.character(obsData[[dep]]), levels = plot_levels)
    obsData$.y_pct <- 100
  }
  
  if (length(splitVars) >= 1L && !isTRUE(collapseyn)) {
    for (fv in splitVars) {
      if (!is.factor(obsData[[fv]])) {
        slices <- gridList[[fv]]
        obsData[[fv]] <- vapply(obsData[[fv]], function(val) {
          slices[which.min(abs(slices - val))]
        }, numeric(1))
      }
    }
  }
  
  # Jamovi default discrete palette
  jamovi_palette <- c("#729ECE", "#E1B34E", "#67BF5C", "#ED665D", "#AD8BC9", "#A8786E", "#ED97CA", "#A6A6A6")
  use_collapse <- isTRUE(collapseyn)
  
  # 5. Build ggplot
  if (use_collapse) {
    if (length(splitVars) > 0L) {
      make_combo_label <- function(dframe) {
        split_parts <- lapply(splitVars, function(sv) {
          paste0(sv, " = ", as.character(dframe[[sv]]))
        })
        split_str <- do.call(paste, c(split_parts, list(sep = " & ")))
        paste0(as.character(dframe$.outcome_cat), " (", split_str, ")")
      }
      grid_combo <- expand.grid(
        c(list(.outcome_cat = plot_levels), gridList[splitVars]),
        KEEP.OUT.ATTRS = FALSE,
        stringsAsFactors = FALSE
      )
      combo_levels <- make_combo_label(grid_combo)
    } else {
      make_combo_label <- function(dframe) {
        as.character(dframe$.outcome_cat)
      }
      combo_levels <- plot_levels
    }
    
    plotData$.combo_lbl <- factor(make_combo_label(plotData), levels = combo_levels)
    allSplitsFactor <- length(splitVars) == 0L || all(vapply(splitVars, function(sv) is.factor(obsData[[sv]]), logical(1)))
    
    p <- ggplot2::ggplot(
      plotData,
      ggplot2::aes(x = .data[[xVar]], y = fit, color = .combo_lbl, fill = .combo_lbl, group = .combo_lbl)
    )
    
    if (isTRUE(obs_points_yn) && nrow(obsData) > 0L) {
      if (allSplitsFactor) {
        obsData$.combo_lbl <- factor(make_combo_label(obsData), levels = combo_levels)
        p <- p + ggplot2::geom_point(
          data = obsData,
          ggplot2::aes(x = .data[[xVar]], y = .y_pct, color = .combo_lbl),
          alpha = 0.55, size = point_size_num, inherit.aes = FALSE
        )
      } else {
        p <- p + ggplot2::geom_point(
          data = obsData,
          ggplot2::aes(x = .data[[xVar]], y = .y_pct),
          color = "#555555", alpha = 0.55, size = point_size_num, inherit.aes = FALSE
        )
      }
    }
    
    if (isTRUE(fit_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.12, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE)
    }
    
    p <- p + ggplot2::geom_line(linewidth = line_size_num)
    
    # Endpoint labels attached directly to each probability curve
    labelData <- plotData[plotData[[xVar]] == max(plotData[[xVar]], na.rm = TRUE), , drop = FALSE]
    x_span <- xMax - xMin
    x_nudge <- if (is.finite(x_span) && x_span > 0) 0.015 * x_span else 0
    label_text_size <- max(3, font_size_num * 0.25)
    
    p <- p + ggplot2::geom_text(
      data = labelData,
      ggplot2::aes(x = .data[[xVar]] + x_nudge, y = fit, label = .combo_lbl, color = .combo_lbl),
      hjust = 0,
      size = label_text_size,
      fontface = "bold",
      show.legend = FALSE,
      inherit.aes = FALSE
    )
    
    n_groups <- nlevels(plotData$.combo_lbl)
    pal_vals <- rep_len(jamovi_palette, n_groups)
    p <- p +
      ggplot2::scale_color_manual(values = pal_vals) +
      ggplot2::scale_fill_manual(values = pal_vals)
    
  } else {
    p <- ggplot2::ggplot(
      plotData,
      ggplot2::aes(x = .data[[xVar]], y = fit, color = .outcome_cat, fill = .outcome_cat, group = .outcome_cat)
    )
    
    if (isTRUE(obs_points_yn) && nrow(obsData) > 0L) {
      p <- p + ggplot2::geom_point(
        data = obsData,
        ggplot2::aes(x = .data[[xVar]], y = .y_pct, color = .outcome_cat),
        alpha = 0.55, size = point_size_num, inherit.aes = FALSE
      )
    }
    
    if (isTRUE(fit_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.12, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE)
    }
    
    p <- p + ggplot2::geom_line(linewidth = line_size_num)
    
    n_groups <- nlevels(plotData$.outcome_cat)
    pal_vals <- rep_len(jamovi_palette, n_groups)
    p <- p +
      ggplot2::scale_color_manual(values = pal_vals) +
      ggplot2::scale_fill_manual(values = pal_vals)
    
    if (length(splitVars) >= 1L) {
      facetFormula <- stats::as.formula(paste("~", paste(splitVars, collapse = " + ")))
      p <- p + ggplot2::facet_wrap(facetFormula, labeller = ggplot2::label_both)
    }
  }
  
  # 6. Configure axis increments and 0%-100% probability Y-axis
  x_breaks <- ggplot2::waiver()
  if (!is.null(x_inc_num)) {
    x_breaks <- function(limits) {
      if (any(!is.finite(limits))) return(ggplot2::waiver())
      scales::breaks_width(x_inc_num)(limits)
    }
  }
  x_expand <- if (use_collapse) ggplot2::expansion(mult = c(0.05, 0.35)) else ggplot2::waiver()
  p <- p + ggplot2::scale_x_continuous(breaks = x_breaks, expand = x_expand)
  
  y_breaks <- if (!is.null(y_inc_num)) {
    seq(0, 100, by = y_inc_num)
  } else {
    c(0, 25, 50, 75, 100)
  }
  p <- p + ggplot2::scale_y_continuous(
    breaks = y_breaks,
    labels = function(x) paste0(x, "%")
  )
  
  if (use_collapse) {
    p <- p + ggplot2::coord_cartesian(ylim = c(0, 100), clip = "off")
  } else {
    p <- p + ggplot2::coord_cartesian(ylim = c(0, 100))
  }
  
  # 7. Apply labels and Jamovi Default clean white/classic theme
  effective_legend_pos <- if (use_collapse) "none" else legend_pos
  right_margin <- if (use_collapse) 40 else 10
  
  p <- p +
    ggplot2::labs(
      x = x_label_txt,
      y = y_label_txt,
      color = leg_title_txt,
      fill = leg_title_txt
    ) +
    ggplot2::theme_classic(base_size = font_size_num) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(t = 10, r = right_margin, b = 10, l = 10),
      axis.line = ggplot2::element_line(color = "#333333", linewidth = 0.6),
      axis.ticks = ggplot2::element_line(color = "#333333", linewidth = 0.6),
      axis.ticks.length = grid::unit(4, "pt"),
      axis.text = ggplot2::element_text(color = "#4D4D4D"),
      axis.title.x = ggplot2::element_text(color = "#333333", margin = ggplot2::margin(t = 10)),
      axis.title.y = ggplot2::element_text(color = "#333333", margin = ggplot2::margin(r = 10)),
      legend.background = ggplot2::element_rect(fill = "white", color = NA),
      legend.key = ggplot2::element_rect(fill = "white", color = NA),
      legend.title = ggplot2::element_text(color = "#333333"),
      legend.text = ggplot2::element_text(color = "#333333"),
      legend.position = effective_legend_pos,
      strip.background = ggplot2::element_rect(fill = "#F2F2F2", color = "#333333", linewidth = 0.5),
      strip.text = ggplot2::element_text(color = "#333333", face = "bold")
    )
  
  if (main_title_txt != "") {
    p <- p + ggplot2::ggtitle(main_title_txt, subtitle = main_subtitle_txt) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(hjust = 0.5, color = "#333333"),
        plot.subtitle = ggplot2::element_text(hjust = 0.5, color = "#4D4D4D")
      )
  }
  
  return(p)
}