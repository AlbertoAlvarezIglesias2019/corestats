#' @title Cox Proportional Hazards Predictions Table with 95% Confidence Intervals
#' @description Uses a fitted Cox proportional hazards model (`survival::coxph`)—or fits
#'   one from `data`, `time`, `status`, and `rhs`—builds a prediction grid from `predSpecs`
#'   (including evaluation `time` points and falling back to dataset mean/mode/KM median for
#'   unspecified inputs), and generates a formatted `kableExtra` HTML table displaying
#'   predicted survival or event probabilities (in %) alongside optional 95% confidence intervals.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param time Character string naming the time-to-event column in `data`.
#' @param status Character string naming the event/censoring indicator column in `data`
#'   (numeric `1`/`0` or `2`/`1` as in `survival::Surv`, logical, or factor).
#' @param rhs A formula object (e.g., `~ age + ph.ecog + sex`), one-sided formula string,
#'   or character string of predictor terms (e.g., `"age + ph.ecog + sex"`).
#' @param event_val Optional value in `status` indicating an event (`1` by default when
#'   `status` is numeric `0`/`1`, or `2` when `status` is `1`/`2` like `survival::lung$status`).
#'   If `NULL`, inferred automatically (`1`, `TRUE`, or second/non-reference factor level).
#' @param predSpecs A named `list` (e.g., from `jsonlite::fromJSON(predictionSpecs, simplifyVector = TRUE)`),
#'   a JSON character string, or `NULL` specifying predictor values/levels and evaluation `time`
#'   (e.g., `list(time = "180, 365", sex = c("Male", "Female"), age = "60")`). Unspecified
#'   predictors default to their sample mean (continuous) or mode (categorical), and an
#'   unspecified `time` defaults to the Kaplan-Meier median survival time (falling back to
#'   the raw median time if the KM median is not reached).
#' @param pred_type Character string specifying whether to display predicted survival
#'   probabilities `"survival"` ($S(t)$, default) or cumulative event probabilities `"event"` ($1 - S(t)$).
#' @param nd_cat An integer specifying decimal places for predicted probabilities (%)
#'   and confidence interval bounds (default `1`).
#' @param nd_num An integer specifying decimal places for evaluation times and continuous
#'   predictor values displayed in the table and baseline footnote (default `1`).
#' @param font_size An integer specifying the font size for the output table (default `14`).
#' @param interval_type Character string specifying whether to display 95% confidence intervals:
#'   `"confidence"` (default) or `"none"` (point predictions only).
#' @param ci_type Character string passed to `survival::survfit(..., conf.type = ci_type)`
#'   for confidence interval transformation on the survival scale: `"log-log"` (default),
#'   `"log"`, or `"plain"`.
#' @param ties Character string passed to `survival::coxph` (`"efron"` by default).
#' @param fit Optional pre-fitted `survival::coxph` object (e.g., from
#'   `rcs_coxph_output()$model_fit`) to avoid refitting the model.
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_pred}: A `kableExtra` HTML table with predictor/time combinations, predicted probabilities (%), and 95% CIs.
#'     \item \strong{pred_data}: A `data.frame` containing the unformatted prediction grid and numeric probability estimates (%).
#'     \item \strong{model_fit}: The underlying `survival::coxph` object.
#'   }
#'
#' @export
rcs_coxph_prediction <- function(data,
                                 time,
                                 status,
                                 rhs,
                                 event_val = NULL,
                                 predSpecs = list(),
                                 pred_type = c("survival", "event"),
                                 nd_cat = 1,
                                 nd_num = 1,
                                 font_size = 14,
                                 interval_type = c("confidence", "none"),
                                 ci_type = c("log-log", "log", "plain"),
                                 ties = "efron",
                                 fit = NULL) {
  
  pred_type     <- match.arg(pred_type)
  interval_type <- match.arg(interval_type)
  ci_type       <- match.arg(ci_type)
  
  has_ndformat <- exists("ndformat", mode = "function")
  safe_nd <- function(x, nd) {
    vapply(x, function(val) {
      if (is.na(val)) return(NA_character_)
      if (has_ndformat) {
        res <- tryCatch(ndformat(val, nd), error = function(e) NULL)
        if (!is.null(res) && length(res) >= 1L && nzchar(as.character(res[1]))) {
          return(as.character(res[1]))
        }
      }
      sprintf(paste0("%.", nd, "f"), val)
    }, character(1))
  }
  
  infer_event_label <- function(raw_status, event_val) {
    if (!is.null(event_val)) return(as.character(event_val))
    if (is.logical(raw_status)) return("TRUE")
    if (is.factor(raw_status)) {
      lvls <- levels(raw_status)
      if (length(lvls) < 2L) stop("`status` factor must have at least 2 levels.")
      return(lvls[2L])
    }
    u_st <- sort(unique(raw_status[!is.na(raw_status)]))
    if (length(u_st) == 2L && identical(as.numeric(u_st), c(1, 2))) return("2")
    if (length(u_st) == 2L && identical(as.numeric(u_st), c(0, 1))) return("1")
    if (length(u_st) >= 2L) return(as.character(u_st[length(u_st)]))
    stop("`status` must contain at least 2 distinct non-missing values.")
  }
  
  # --- 1. REUSE OR FIT COX PH MODEL ---
  if (!is.null(fit) && inherits(fit, "coxph")) {
    event_label <- if (!is.null(event_val)) {
      as.character(event_val)
    } else if (!is.null(data) && is.character(status) && status %in% names(data)) {
      infer_event_label(data[[status]], event_val = NULL)
    } else {
      "1"
    }
  } else {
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
    
    raw_status  <- dt[[status]]
    event_label <- infer_event_label(raw_status, event_val)
    if (!is.null(event_val)) {
      ev_vec <- as.numeric(raw_status == event_val)
      ev_vec[is.na(raw_status)] <- NA_real_
    } else if (is.logical(raw_status)) {
      ev_vec <- as.numeric(raw_status)
    } else if (is.factor(raw_status)) {
      ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == event_label))
    } else {
      u_st <- sort(unique(raw_status[!is.na(raw_status)]))
      if (length(u_st) == 2L && identical(as.numeric(u_st), c(1, 2))) {
        ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == 2))
      } else if (length(u_st) == 2L && identical(as.numeric(u_st), c(0, 1))) {
        ev_vec <- as.numeric(raw_status)
      } else {
        ev_vec <- ifelse(is.na(raw_status), NA_real_, as.numeric(raw_status == u_st[length(u_st)]))
      }
    }
    
    data.table::set(dt, j = ".cox_time_var", value = as.numeric(dt[[time]]))
    data.table::set(dt, j = ".cox_ev_var", value = ev_vec)
    
    for (v in vars_in_fml) {
      if (v %in% names(dt) && is.character(dt[[v]])) {
        data.table::set(dt, j = v, value = as.factor(dt[[v]]))
      }
    }
    
    fit <- survival::coxph(fml, data = dt, ties = ties, model = TRUE, x = TRUE)
  }
  
  mf <- stats::model.frame(fit)
  predictor_vars <- setdiff(names(mf), names(mf)[1])
  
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
  
  parse_num_tokens <- function(userVal) {
    if (is.null(userVal)) return(numeric(0))
    rawTokens <- unlist(strsplit(as.character(userVal), "[,;[:space:]]+"))
    rawTokens <- rawTokens[nzchar(rawTokens)]
    numVals <- suppressWarnings(as.numeric(rawTokens))
    numVals[!is.na(numVals)]
  }
  
  # --- 3. BUILD PREDICTION GRID (PREDICTORS + EVALUATION TIME) ---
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
      
      if (length(validLvls) > 0L) {
        chosenLvls <- validLvls
      } else {
        freqTable <- table(colData)
        chosenLvls <- names(freqTable)[which.max(freqTable)]
        auto_filled_vars <- c(auto_filled_vars, paste0(v, " = ", chosenLvls, " (mode)"))
      }
      
      gridList[[v]] <- factor(chosenLvls, levels = levels(colData))
      
    } else {
      numVals <- parse_num_tokens(userVal)
      
      if (length(numVals) > 0L) {
        chosenNums <- numVals
      } else {
        chosenNums <- mean(colData, na.rm = TRUE)
        auto_filled_vars <- c(auto_filled_vars, paste0(v, " = ", safe_nd(chosenNums, nd_num), " (mean)"))
      }
      
      gridList[[v]] <- chosenNums
    }
  }
  
  # Parse evaluation time(s) from predSpecs[["time"]] (or predSpecs[[time]] fallback)
  raw_time_spec <- if (!is.null(predSpecs[["time"]])) predSpecs[["time"]] else predSpecs[[time]]
  eval_times <- parse_num_tokens(raw_time_spec)
  eval_times <- eval_times[eval_times >= 0]
  
  if (length(eval_times) == 0L) {
    y_surv <- stats::model.response(mf)
    km_fit <- survival::survfit(y_surv ~ 1)
    km_med <- unname(summary(km_fit)$table["median"])
    
    if (!is.na(km_med) && is.finite(km_med)) {
      eval_times <- km_med
      auto_filled_vars <- c(
        auto_filled_vars,
        paste0(time, " = ", safe_nd(eval_times, nd_num), " (KM median)")
      )
    } else {
      eval_times <- stats::median(as.numeric(y_surv[, "time"]), na.rm = TRUE)
      auto_filled_vars <- c(
        auto_filled_vars,
        paste0(time, " = ", safe_nd(eval_times, nd_num), " (raw median; KM median not reached)")
      )
    }
  }
  
  if (length(gridList) > 0L) {
    cov_grid <- expand.grid(gridList, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  } else {
    cov_grid <- data.frame(.null_model = 1L)
  }
  
  # Combine covariate profiles with evaluation times
  n_cov <- nrow(cov_grid)
  n_t   <- length(eval_times)
  combo_idx <- expand.grid(cov_id = seq_len(n_cov), time_id = seq_len(n_t), KEEP.OUT.ATTRS = FALSE)
  
  full_grid <- cov_grid[combo_idx$cov_id, , drop = FALSE]
  rownames(full_grid) <- NULL
  full_grid[[time]] <- eval_times[combo_idx$time_id]
  
  # --- 4. COMPUTE PREDICTED PROBABILITIES (%) & OPTIONAL 95% CIs ---
  eff_ci_type <- if (interval_type == "confidence") ci_type else "none"
  sf <- if (length(gridList) > 0L) {
    survival::survfit(fit, newdata = cov_grid, conf.type = eff_ci_type)
  } else {
    survival::survfit(fit, conf.type = eff_ci_type)
  }
  unique_t <- sort(unique(eval_times))
  sf_summ  <- summary(sf, times = unique_t, extend = TRUE)
  
  # Ensure matrix dimensions [length(unique_t) x n_cov] even when n_cov == 1 or length(unique_t) == 1
  surv_mat    <- matrix(sf_summ$surv, nrow = length(unique_t), ncol = n_cov)
  t_match_idx <- match(full_grid[[time]], unique_t)
  c_match_idx <- combo_idx$cov_id
  lin_idx     <- cbind(t_match_idx, c_match_idx)
  s_hat       <- surv_mat[lin_idx]
  
  raw_pred_df <- if (length(gridList) > 0L) {
    full_grid[, c(names(gridList), time), drop = FALSE]
  } else {
    full_grid[, time, drop = FALSE]
  }
  
  if (interval_type == "confidence") {
    low_mat  <- matrix(sf_summ$lower, nrow = length(unique_t), ncol = n_cov)
    high_mat <- matrix(sf_summ$upper, nrow = length(unique_t), ncol = n_cov)
    s_lwr    <- low_mat[lin_idx]
    s_upr    <- high_mat[lin_idx]
    
    if (pred_type == "survival") {
      raw_pred_df$Prob_Pct <- s_hat * 100
      raw_pred_df$CI_Lower <- s_lwr * 100
      raw_pred_df$CI_Upper <- s_upr * 100
    } else {
      raw_pred_df$Prob_Pct <- (1 - s_hat) * 100
      raw_pred_df$CI_Lower <- (1 - s_upr) * 100
      raw_pred_df$CI_Upper <- (1 - s_lwr) * 100
    }
  } else {
    raw_pred_df$Prob_Pct <- if (pred_type == "survival") s_hat * 100 else (1 - s_hat) * 100
  }
  
  # --- 5. FORMAT DISPLAY TABLE ---
  disp_list <- list()
  
  if (length(gridList) > 0L) {
    for (v in names(gridList)) {
      vals <- raw_pred_df[[v]]
      disp_list[[v]] <- if (is.numeric(vals)) safe_nd(vals, nd_num) else as.character(vals)
    }
  }
  disp_list[[time]] <- safe_nd(raw_pred_df[[time]], nd_num)
  disp_list[["Predicted"]] <- paste0(safe_nd(raw_pred_df$Prob_Pct, nd_cat), "%")
  
  pred_col_header <- if (pred_type == "survival") {
    paste0("Predicted Survival<br>S(", time, ")")
  } else {
    paste0("Predicted Event Risk<br>1 &minus; S(", time, ") [", status, " = ", event_label, "]")
  }
  
  col_headers <- c(
    names(disp_list)[-length(disp_list)],
    pred_col_header
  )
  footnote_notes <- character(0)
  
  if (interval_type == "confidence") {
    disp_list[["CI"]] <- paste0(
      safe_nd(raw_pred_df$CI_Lower, nd_cat), "%, ",
      safe_nd(raw_pred_df$CI_Upper, nd_cat), "%"
    )
    fn_idx <- length(footnote_notes) + 1L
    col_headers <- c(col_headers, paste0("95% CI<sup>", fn_idx, "</sup>"))
    footnote_notes <- c(
      footnote_notes,
      paste0("CI = 95% Confidence Interval (", ci_type, " transformation on the survival scale) in %")
    )
  }
  
  if (length(auto_filled_vars) > 0L) {
    footnote_notes <- c(
      footnote_notes,
      paste0("Unspecified inputs held at baseline: ", paste(auto_filled_vars, collapse = "; "))
    )
  }
  
  dframe_pred_df <- as.data.frame(disp_list, stringsAsFactors = FALSE, check.names = FALSE)
  row.names(dframe_pred_df) <- NULL
  n_pred_cols <- length(gridList) + 1L
  
  caption_title <- if (pred_type == "survival") {
    paste0("Predicted Survival Probabilities: ", time, " / ", status)
  } else {
    paste0("Predicted Cumulative Event Probabilities: ", status, " = ", event_label)
  }
  
  caption_html_pred <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>",
    caption_title,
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
  
  if (length(footnote_notes) > 0L) {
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