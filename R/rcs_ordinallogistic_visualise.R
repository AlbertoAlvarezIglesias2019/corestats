#' @title Generate an Ordinal (Proportional Odds) Logistic Regression Prediction Plot with Customization Options
#'
#' @description Generates a standalone `ggplot2` predicted probability visualization from a
#'   fitted proportional odds (cumulative logit) ordinal logistic regression model (such as
#'   `model_fit` returned by `rcs_ordinallogistic_output()` or `rcs_ordinallogistic_prediction()`,
#'   or a `MASS::polr` object), raw data, and a specification list (such as the output of
#'   `jsonlite::fromJSON(..., simplifyVector = FALSE)`).
#'   Styled to match Jamovi's clean default plot theme (white background, no gridlines, L-shaped
#'   axis borders, and Jamovi's discrete color palette). Displays predicted ordered category
#'   probabilities in percent (`0%`–`100%`), optional 95% Wald or Profile Likelihood confidence
#'   interval ribbons with dashed boundary lines, observed category markers, and optional
#'   collapsed single-panel trajectories with direct inline labels.
#'
#' @param model A fitted ordinal proportional odds model object (`model_fit` from
#'   `rcs_ordinallogistic_output()` or `rcs_ordinallogistic_prediction()`, or a `MASS::polr` object).
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param specs A named `list` (e.g., from `jsonlite::fromJSON(plotSpecs, simplifyVector = FALSE)`)
#'   or a JSON character string containing `xVar` (character), optional `xRange` (character),
#'   and optional `splitVars` (named list of grouping/conditioning variables and values).
#' @param outcome_levels An optional character vector specifying a subset of ordered outcome
#'   categories to display (and/or their display order). If `NULL` (default), all outcome
#'   categories are plotted in their ordered factor sequence.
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
#' mtcars_dt <- data.table::as.data.table(mtcars)
#' mtcars_dt[, cyl_ord := factor(cyl, levels = c(4, 6, 8), ordered = TRUE)]
#' mtcars_dt[, am := factor(am, labels = c("Automatic", "Manual"))]
#'
#' ord_fit <- rcs_ordinallogistic_output(
#'   data = mtcars_dt,
#'   modelFormula = cyl_ord ~ mpg + am
#' )$model_fit
#'
#' # Example 1: Predicted ordered category probabilities across mpg with 95% Wald CIs
#' specs1 <- list(xVar = "mpg")
#' rcs_ordinallogistic_visualise(
#'   model = ord_fit,
#'   data = mtcars_dt,
#'   specs = specs1,
#'   fit_int_yn = TRUE,
#'   ci_type = "wald",
#'   main_title = "Predicted Cylinder Category Probabilities",
#'   legend_title = "Cylinders"
#' )
#'
#' # Example 2: Exact 95% Profile Likelihood CIs
#' rcs_ordinallogistic_visualise(
#'   model = ord_fit,
#'   data = mtcars_dt,
#'   specs = specs1,
#'   fit_int_yn = TRUE,
#'   ci_type = "profile",
#'   main_title = "Predicted Probabilities (95% Profile Likelihood CI)"
#' )
#'
#' # Example 3: Split by transmission (am) slices (faceted) and collapsed single-panel view
#' specs2 <- list(
#'   xVar = "mpg",
#'   splitVars = list(am = c("Automatic", "Manual"))
#' )
#' rcs_ordinallogistic_visualise(
#'   model = ord_fit,
#'   data = mtcars_dt,
#'   specs = specs2,
#'   fit_int_yn = FALSE,
#'   collapseyn = FALSE
#' )
#'
#' rcs_ordinallogistic_visualise(
#'   model = ord_fit,
#'   data = mtcars_dt,
#'   specs = specs2,
#'   fit_int_yn = FALSE,
#'   collapseyn = TRUE,
#'   font_size = "18",
#'   line_size = "1.5"
#' )
#'
#' @export
rcs_ordinallogistic_visualise <- function(model,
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
  
  df <- as.data.frame(data, check.names = FALSE)
  
  # Extract terms, formula, thresholds, slopes, vcov, and xlevels from model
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
  
  xVar <- if (!is.null(specs$xVar)) gsub("^`|`$", "", as.character(specs$xVar)[1L]) else NULL
  if (is.null(xVar) || !nzchar(xVar) || !(xVar %in% names(df)) || !(dep %in% names(df))) {
    message("Cannot create plot: valid 'xVar' in specs and response variable must exist in 'data'.")
    return(NULL)
  }
  
  # Ensure predictor factors match model xlevels and use standard treatment contrasts
  xlevels <- model$xlevels
  for (v in names(xlevels)) {
    if (v %in% names(df)) {
      df[[v]] <- factor(as.character(df[[v]]), levels = xlevels[[v]], ordered = FALSE)
    }
  }
  for (v in modelPredictors) {
    if (v %in% names(df)) {
      if (is.character(df[[v]])) {
        df[[v]] <- as.factor(df[[v]])
      } else if (is.ordered(df[[v]])) {
        df[[v]] <- factor(df[[v]], levels = levels(df[[v]]), ordered = FALSE)
      }
    }
  }
  
  # Extract thresholds (zeta), slope coefficients (beta), and variance-covariance matrix
  zeta_vec <- if (!is.null(model$zeta)) model$zeta else model$alpha
  if (is.null(zeta_vec)) {
    message("Cannot create plot: unable to extract threshold parameters ('zeta') from model.")
    return(NULL)
  }
  beta_vec <- if (!is.null(model$coefficients)) model$coefficients else model$beta
  if (is.null(beta_vec)) beta_vec <- numeric(0)
  
  vcov_mat <- if (!is.null(model$vcov)) model$vcov else tryCatch(stats::vcov(model), error = function(e) NULL)
  
  # Support Minitab parameterization (zeta + X*beta) and MASS::polr parameterization (zeta - X*beta)
  sign_eta <- if (identical(model$parameterization, "minitab")) 1 else -1
  
  # Infer ordered outcome levels from threshold names ("level_1|level_2") or data factor levels
  if (!is.null(names(zeta_vec)) && all(grepl("\\|", names(zeta_vec)))) {
    split_t <- strsplit(names(zeta_vec), "\\|")
    out_levels <- c(vapply(split_t, `[`, character(1), 1L), split_t[[length(split_t)]][2L])
  } else {
    if (!is.factor(df[[dep]])) {
      df[[dep]] <- factor(df[[dep]], ordered = TRUE)
    }
    out_levels <- levels(df[[dep]])
  }
  
  dep_chr <- as.character(df[[dep]])
  if (!any(dep_chr %in% out_levels) && is.numeric(df[[dep]])) {
    dep_int <- as.integer(df[[dep]])
    valid_int <- !is.na(dep_int) & dep_int >= 1L & dep_int <= length(out_levels)
    dep_chr <- ifelse(valid_int, out_levels[dep_int], NA_character_)
  }
  df[[dep]] <- factor(dep_chr, levels = out_levels, ordered = TRUE)
  
  K_levels <- length(out_levels)
  if (K_levels < 2L) {
    message("Cannot create plot: outcome variable must have at least 2 levels.")
    return(NULL)
  }
  J_thresh     <- K_levels - 1L
  thresh_names <- paste0(out_levels[seq_len(J_thresh)], "|", out_levels[2:K_levels])
  names(zeta_vec) <- thresh_names
  
  # Ensure vcov columns/rows are ordered as c(thresh_names, names(beta_vec))
  all_par_names <- c(thresh_names, names(beta_vec))
  if (!is.null(vcov_mat) && !is.null(colnames(vcov_mat)) && all(all_par_names %in% colnames(vcov_mat))) {
    vcov_mat <- vcov_mat[all_par_names, all_par_names, drop = FALSE]
  }
  
  # Validate optional subset of outcome_levels to plot
  plot_levels <- if (!is.null(outcome_levels)) {
    valid_ol <- as.character(outcome_levels[as.character(outcome_levels) %in% out_levels])
    if (length(valid_ol) > 0L) valid_ol else out_levels
  } else {
    out_levels
  }
  
  # --- DELTA-METHOD WALD PROBABILITY & CI HELPER ---
  wald_prob_ci <- function(z_vec, b_vec, vcov_m, X_new, all_lvls, level = 0.95) {
    n_new  <- nrow(X_new)
    K      <- length(all_lvls)
    J      <- K - 1L
    p      <- ncol(X_new)
    z_crit <- stats::qnorm(1 - (1 - level) / 2)
    
    fit_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, all_lvls))
    lwr_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, all_lvls))
    upr_mat <- matrix(NA_real_, nrow = n_new, ncol = K, dimnames = list(NULL, all_lvls))
    
    has_vcov <- (!is.null(vcov_m) && nrow(vcov_m) == (J + p))
    
    for (i in seq_len(n_new)) {
      x0  <- if (p > 0L) as.numeric(X_new[i, ]) else numeric(0)
      eta <- if (p > 0L) sum(x0 * b_vec) else 0
      
      cum_p <- c(0, stats::plogis(z_vec + sign_eta * eta), 1)
      probs <- cum_p[2:(K + 1L)] - cum_p[1:K]
      fit_mat[i, ] <- probs * 100
      
      if (!has_vcov) {
        lwr_mat[i, ] <- probs * 100
        upr_mat[i, ] <- probs * 100
        next
      }
      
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
        
        grad_beta <- if (p > 0L) sign_eta * (f_vec[k + 1L] - f_vec[k]) * x0 else numeric(0)
        grad_pk   <- c(grad_zeta, grad_beta)
        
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
  profile_prob_ci <- function(X, y_int, z_vec, b_vec, vcov_m, X_new, all_lvls, dev_mle, level = 0.95) {
    wald_res <- wald_prob_ci(z_vec, b_vec, vcov_m, X_new, all_lvls, level = level)
    fit_mat  <- wald_res$fit
    lwr_mat  <- wald_res$lwr
    upr_mat  <- wald_res$upr
    
    n_obs <- nrow(X)
    p     <- ncol(X)
    K     <- length(all_lvls)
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
        alpha_mle  <- as.numeric(A %*% b_vec)
        alpha_rest <- if (p > 1L) alpha_mle[-1L] else numeric(0)
      } else {
        X_star     <- matrix(0, nrow = n_obs, ncol = 0L)
        alpha_rest <- numeric(0)
      }
      
      for (k in seq_len(K)) {
        if (!(all_lvls[k] %in% plot_levels)) next
        p_hat <- fit_mat[i, k] / 100
        if (!is.finite(p_hat) || p_hat <= 1e-6 || p_hat >= 1 - 1e-6) next
        
        prof_dev <- function(c_prob) {
          if (k == 1L || k == K) {
            par0 <- c(zeta_to_gamma(z_vec), alpha_rest)
            
            eval_fn <- function(par) {
              z_cur <- gamma_to_zeta(par[seq_len(J)])
              if (has_x) {
                a1 <- if (k == 1L) {
                  sign_eta * (stats::qlogis(c_prob) - z_cur[1L])
                } else {
                  sign_eta * (-z_cur[J] - stats::qlogis(c_prob))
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
              for (j in seq_len(J)) c_mat[, j + 1L] <- stats::plogis(z_cur[j] + sign_eta * eta)
              pr <- pmax(c_mat[, 2:(K + 1L), drop = FALSE] - c_mat[, 1:K, drop = FALSE], 1e-15)
              val <- -2 * sum(log(pr[cbind(seq_len(n_obs), y_int)]))
              if (!is.finite(val)) 1e12 else val
            }
            
            opt <- stats::optim(
              par = par0,
              fn = eval_fn,
              method = "BFGS",
              control = list(maxit = 120L, reltol = 1e-6)
            )
            return(opt$value)
          } else {
            delta_min <- 2 * log((1 + c_prob) / (1 - c_prob)) + 1e-6
            g_init <- zeta_to_gamma(z_vec)
            cur_gap <- max(z_vec[k] - z_vec[k - 1L] - delta_min, 1e-4)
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
                a1 <- sign_eta * (u_sol - z_cur[k - 1L])
                a_full <- c(a1, if (p > 1L) par[(J + 1L):length(par)] else numeric(0))
                eta <- as.vector(X_star %*% a_full)
              } else {
                shift <- u_sol - z_cur[k - 1L]
                z_cur <- z_cur + shift
                eta <- rep(0, n_obs)
              }
              
              c_mat <- matrix(0, nrow = n_obs, ncol = K + 1L)
              c_mat[, K + 1L] <- 1
              for (j in seq_len(J)) c_mat[, j + 1L] <- stats::plogis(z_cur[j] + sign_eta * eta)
              pr <- pmax(c_mat[, 2:(K + 1L), drop = FALSE] - c_mat[, 1:K, drop = FALSE], 1e-15)
              val <- -2 * sum(log(pr[cbind(seq_len(n_obs), y_int)]))
              if (!is.finite(val)) 1e12 else val
            }
            
            opt <- stats::optim(
              par = par0,
              fn = eval_fn,
              method = "BFGS",
              control = list(maxit = 120L, reltol = 1e-6)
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
  
  # Sizes conversion & safety fallbacks
  font_size_num  <- honest_numeric(font_size, default = 14)
  point_size_num <- honest_numeric(point_size, default = 2.5)
  line_size_num  <- honest_numeric(line_size, default = 1.2)
  x_inc_num      <- honest_numeric(x_inc, default = NULL)
  y_inc_num      <- honest_numeric(y_inc, default = NULL)
  
  ci_bound_size <- max(0.4, line_size_num * 0.45)
  
  if (!is.null(specs$splitVars) && is.list(specs$splitVars) && !is.null(names(specs$splitVars))) {
    names(specs$splitVars) <- gsub("^`|`$", "", names(specs$splitVars))
  }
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
  
  # Construct design matrix WITHOUT intercept column (thresholds serve as intercepts)
  X_new_with <- stats::model.matrix(rhs_terms, data = baseGrid, xlev = xlevels)
  keep_pred_idx <- which(attr(X_new_with, "assign") > 0L)
  X_new_full <- X_new_with[, keep_pred_idx, drop = FALSE]
  
  # 4. Compute predicted probabilities (%) and optional 95% confidence bounds
  if (isTRUE(fit_int_yn)) {
    if (ci_type == "profile") {
      # Reconstruct complete-case model matrix (without intercept) and response from df
      mf_fit <- stats::model.frame(modelTerms, data = df, na.action = stats::na.omit)
      X_fit_with <- stats::model.matrix(modelTerms, data = mf_fit)
      X_fit <- X_fit_with[, which(attr(X_fit_with, "assign") > 0L), drop = FALSE]
      y_fit <- as.integer(stats::model.response(mf_fit))
      
      dev_mle <- if (!is.null(model$deviance)) model$deviance else {
        eta_f <- if (ncol(X_fit) > 0L) as.vector(X_fit %*% beta_vec) else rep(0, nrow(X_fit))
        c_mat <- matrix(0, nrow = nrow(X_fit), ncol = K_levels + 1L)
        c_mat[, K_levels + 1L] <- 1
        for (j in seq_len(J_thresh)) c_mat[, j + 1L] <- stats::plogis(zeta_vec[j] + sign_eta * eta_f)
        pr_f <- pmax(c_mat[, 2:(K_levels + 1L), drop = FALSE] - c_mat[, 1:K_levels, drop = FALSE], 1e-15)
        -2 * sum(log(pr_f[cbind(seq_len(nrow(X_fit)), y_fit)]))
      }
      
      # Evaluate profile likelihood bounds on a 25-point x-grid per group and spline-interpolate
      coarseGrid <- gridList
      coarseGrid[[xVar]] <- seq(xMin, xMax, length.out = 25)
      coarseData <- expand.grid(coarseGrid, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
      X_coarse_with <- stats::model.matrix(rhs_terms, data = coarseData, xlev = xlevels)
      X_new_coarse  <- X_coarse_with[, keep_pred_idx, drop = FALSE]
      
      wald_full <- wald_prob_ci(zeta_vec, beta_vec, vcov_mat, X_new_full, out_levels, level = 0.95)
      prof_coarse <- profile_prob_ci(
        X = X_fit,
        y_int = y_fit,
        z_vec = zeta_vec,
        b_vec = beta_vec,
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
      pred_res <- wald_prob_ci(zeta_vec, beta_vec, vcov_mat, X_new_full, out_levels, level = 0.95)
    }
  } else {
    pred_res <- wald_prob_ci(zeta_vec, beta_vec, vcov_mat, X_new_full, out_levels, level = 0.95)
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
      facetFormula <- stats::as.formula(
        paste("~", paste(sprintf("`%s`", gsub("^`|`$", "", splitVars)), collapse = " + "))
      )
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