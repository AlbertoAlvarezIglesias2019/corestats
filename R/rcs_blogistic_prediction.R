#' @title Binary Logistic Regression Predictions Table with Wald or Profile Likelihood CIs
#' @description Fits a binary logistic regression model (`glm` with `binomial(link = "logit")`)
#'   from `modelFormula` and `data`, builds a prediction grid from `predSpecs` (falling back
#'   to dataset mean/mode for unspecified predictors), and generates a formatted `kableExtra`
#'   HTML table displaying predicted event probabilities (in %) alongside optional 95%
#'   Wald or Profile Likelihood confidence intervals.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param modelFormula A formula object or character string specifying the model
#'   (e.g., `"am ~ mpg + vs"` or `am ~ mpg + vs`).
#' @param predSpecs A named `list` (e.g., from `jsonlite::fromJSON(predictionSpecs, simplifyVector = TRUE)`),
#'   a JSON character string, or `NULL` specifying predictor values/levels. Unspecified
#'   predictors default to their sample mean (continuous) or mode (categorical).
#' @param nd_cat An integer specifying the number of decimal places for predicted probabilities (%)
#'   and confidence interval bounds (default `1`).
#' @param nd_num An integer specifying the number of decimal places for continuous predictor values
#'   displayed in the table and auto-filled baseline footnote (default `1`).
#' @param font_size An integer specifying the font size for the output table (default `14`).
#' @param interval_type A character string specifying whether to display 95% confidence intervals:
#'   `"confidence"` (default, 95% CI for the predicted probability) or `"none"` (point predictions only).
#' @param ci_type A character string specifying the confidence interval method:
#'   `"wald"` (default, fast normal-approximation CIs transformed from the logit scale) or
#'   `"profile"` (exact profile likelihood CIs for each predicted probability).
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_pred}: A `kableExtra` HTML table with predictor combinations, predicted probabilities (%), and 95% CIs.
#'     \item \strong{pred_data}: A `data.frame` containing the unformatted prediction grid and numeric probability estimates (%).
#'     \item \strong{model_fit}: The underlying `glm` object.
#'   }
#'
#' @examples
#' mtcars_dt <- data.table::as.data.table(mtcars)
#' mtcars_dt[, vs := factor(vs, labels = c("V-shaped", "Straight"))]
#' mtcars_dt[, am := factor(am, labels = c("Automatic", "Manual"))]
#'
#' # Example 1: Predict across vs levels and mpg values with 95% Wald CI
#' specs1 <- list(
#'   vs = c("V-shaped", "Straight"),
#'   mpg = "15, 20, 25, 30"
#' )
#' res_wald <- rcs_blogistic_prediction(
#'   data = mtcars_dt,
#'   modelFormula = am ~ mpg + vs,
#'   predSpecs = specs1,
#'   nd_cat = 1,
#'   nd_num = 1,
#'   font_size = 14,
#'   ci_type = "wald"
#' )
#' res_wald$table_pred
#'
#' # Example 2: Exact 95% Profile Likelihood CIs (capturing binomial likelihood asymmetry)
#' res_profile <- rcs_blogistic_prediction(
#'   data = mtcars_dt,
#'   modelFormula = am ~ mpg + vs,
#'   predSpecs = specs1,
#'   nd_cat = 1,
#'   nd_num = 1,
#'   font_size = 14,
#'   ci_type = "profile"
#' )
#' res_profile$table_pred
#'
#' # Example 3: Point probabilities only, holding omitted predictor (mpg) at its sample mean
#' specs3 <- list(vs = c("V-shaped", "Straight"))
#' res_point <- rcs_blogistic_prediction(
#'   data = mtcars_dt,
#'   modelFormula = am ~ mpg + vs,
#'   predSpecs = specs3,
#'   nd_cat = 1,
#'   interval_type = "none"
#' )
#' res_point$table_pred
#'
#' @export
#' 
rcs_blogistic_prediction <- function(data,
                                     modelFormula,
                                     predSpecs = list(),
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
  
  # Exact profile likelihood CI for predicted probabilities via design-matrix reparameterization
  profile_prob_ci <- function(fit_obj, nd_df, level = 0.95) {
    X_full <- stats::model.matrix(fit_obj)
    keep_cols <- !is.na(stats::coef(fit_obj))
    X <- X_full[, keep_cols, drop = FALSE]
    y <- fit_obj$y
    w <- fit_obj$prior.weights
    off <- if (is.null(fit_obj$offset)) rep(0, length(y)) else fit_obj$offset
    
    tt <- stats::delete.response(stats::terms(fit_obj))
    X_new_full <- stats::model.matrix(tt, data = nd_df, xlev = fit_obj$xlevels)
    X_new <- X_new_full[, keep_cols, drop = FALSE]
    
    # Account for any offset evaluated on newdata
    off_new <- if (!is.null(attr(tt, "offset"))) {
      eval(attr(tt, "variables")[[attr(tt, "offset") + 1L]], envir = nd_df)
    } else {
      rep(0, nrow(nd_df))
    }
    
    z_crit <- stats::qnorm(1 - (1 - level) / 2)
    link_wald <- stats::predict(fit_obj, newdata = nd_df, type = "link", se.fit = TRUE)
    p <- ncol(X)
    
    res_mat <- t(vapply(seq_len(nrow(X_new)), function(i) {
      x0 <- as.numeric(X_new[i, ])
      eta_hat <- as.numeric(link_wald$fit[i])
      se_hat  <- as.numeric(link_wald$se.fit[i])
      wald_ci <- c(eta_hat - z_crit * se_hat, eta_hat + z_crit * se_hat)
      
      if (all(abs(x0) < 1e-12)) {
        return(stats::plogis(c(eta_hat, off_new[i], off_new[i])) * 100)
      }
      
      # Build invertible A with row 1 = x0', so M = A^-1 gives x0' %*% M = (1, 0, ..., 0)
      pivot <- which.max(abs(x0))
      A <- rbind(x0, diag(p)[-pivot, , drop = FALSE])
      M <- tryCatch(solve(A), error = function(e) NULL)
      if (is.null(M)) return(stats::plogis(c(eta_hat, wald_ci)) * 100)
      
      X_star <- X %*% M
      ci_eta <- tryCatch({
        fit_star <- stats::glm(
          y ~ X_star - 1,
          family = stats::binomial(link = "logit"),
          weights = w,
          offset = off
        )
        suppressMessages(as.numeric(stats::confint(fit_star, parm = 1L, level = level))) + off_new[i]
      }, error = function(e) wald_ci)
      
      if (length(ci_eta) != 2L) ci_eta <- wald_ci
      if (is.na(ci_eta[1])) ci_eta[1] <- wald_ci[1]
      if (is.na(ci_eta[2])) ci_eta[2] <- wald_ci[2]
      
      stats::plogis(c(eta_hat, ci_eta[1], ci_eta[2])) * 100
    }, numeric(3)))
    
    colnames(res_mat) <- c("fit", "lwr", "upr")
    res_mat
  }
  
  # --- 1. PREPARE DATA AND FIT BINARY LOGISTIC MODEL ---
  dt <- data.table::as.data.table(data)
  fml <- stats::as.formula(modelFormula)
  
  vars_in_fml <- all.vars(fml)
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  fit <- stats::glm(fml, data = dt, family = stats::binomial(link = "logit"))
  mf <- stats::model.frame(fit)
  outcome_var <- as.character(fml)[2]
  predictor_vars <- setdiff(names(mf), outcome_var)
  
  resp_col <- stats::model.response(mf)
  event_level <- if (is.factor(resp_col)) {
    levels(resp_col)[2]
  } else if (is.logical(resp_col)) {
    "TRUE"
  } else {
    as.character(sort(unique(resp_col))[2])
  }
  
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
  
  # --- 4. COMPUTE PREDICTED PROBABILITIES (%) & 95% CONFIDENCE INTERVALS ---
  raw_pred_df <- if (length(gridList) > 0) newdata else data.frame(row.names = 1L)
  z_crit <- stats::qnorm(0.975)
  
  if (interval_type == "confidence") {
    if (ci_type == "profile") {
      prof_mat <- profile_prob_ci(fit, newdata, level = 0.95)
      raw_pred_df$Prob_Pct <- prof_mat[, "fit"]
      raw_pred_df$CI_Lower <- prof_mat[, "lwr"]
      raw_pred_df$CI_Upper <- prof_mat[, "upr"]
    } else {
      link_pred <- stats::predict(fit, newdata = newdata, type = "link", se.fit = TRUE)
      eta <- as.numeric(link_pred$fit)
      se_eta <- as.numeric(link_pred$se.fit)
      
      raw_pred_df$Prob_Pct <- stats::plogis(eta) * 100
      raw_pred_df$CI_Lower <- stats::plogis(eta - z_crit * se_eta) * 100
      raw_pred_df$CI_Upper <- stats::plogis(eta + z_crit * se_eta) * 100
    }
  } else {
    prob_hat <- as.numeric(stats::predict(fit, newdata = newdata, type = "response"))
    raw_pred_df$Prob_Pct <- prob_hat * 100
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
  
  disp_list[["Predicted"]] <- paste0(safe_nd(raw_pred_df$Prob_Pct, nd_cat), "%")
  
  col_headers <- c(
    names(disp_list)[-length(disp_list)],
    paste0("Predicted Probability<br>P(", outcome_var, " = ", event_level, ")")
  )
  footnote_notes <- character(0)
  
  if (interval_type == "confidence") {
    disp_list[["CI"]] <- paste0(
      safe_nd(raw_pred_df$CI_Lower, nd_cat), "%, ",
      safe_nd(raw_pred_df$CI_Upper, nd_cat), "%"
    )
    fn_idx <- length(footnote_notes) + 1L
    col_headers <- c(col_headers, paste0("95% CI<sup>", fn_idx, "</sup>"))
    ci_label <- if (ci_type == "profile") "Profile Likelihood" else "Wald"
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
  
  dframe_pred_df <- as.data.frame(disp_list, stringsAsFactors = FALSE, check.names = FALSE)
  row.names(dframe_pred_df) <- NULL
  n_pred_cols <- if (length(gridList) > 0) length(gridList) else 1L
  
  caption_html_pred <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Predicted Event Probabilities: ",
    outcome_var, " = ", event_level,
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
  
  if (length(footnote_notes) > 0) {
    table_out_pred <- table_out_pred |>
      kableExtra::footnote(
        number = footnote_notes,
        escape = FALSE
      )
  }
  
  list(
    table_pred = table_out_pred,
    pred_data  = raw_pred_df,
    model_fit  = fit
  )
}