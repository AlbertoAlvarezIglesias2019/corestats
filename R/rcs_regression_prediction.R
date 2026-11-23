#' @title Linear Regression Predictions Table with Confidence and Prediction Intervals
#' @description Fits a linear model (`lm`) from `modelFormula` and `data`, builds a
#'   prediction grid from `predSpecs` (falling back to dataset mean/mode for
#'   unspecified predictors), and generates a formatted `kableExtra` HTML table
#'   displaying predicted values alongside optional 95% confidence and/or
#'   prediction intervals.
#'
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param modelFormula A formula object or character string specifying the model
#'   (e.g., `"Sepal.Length ~ Sepal.Width * Species"` or `Sepal.Length ~ Sepal.Width * Species`).
#' @param predSpecs A named `list` (e.g., from `jsonlite::fromJSON(predictionSpecs, simplifyVector = TRUE)`),
#'   a JSON character string, or `NULL` specifying predictor values/levels. Unspecified
#'   predictors default to their sample mean (continuous) or mode (categorical).
#' @param nd_num An integer specifying the number of decimal places for predicted values
#'   and interval bounds (default `1`).
#' @param font_size An integer specifying the font size for the output table (default `14`).
#' @param interval_type A character string specifying which intervals to display:
#'   `"both"` (default, 95% CI and 95% PI), `"confidence"` (95% CI only),
#'   `"prediction"` (95% PI only), or `"none"` (point predictions only).
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_pred}: A `kableExtra` HTML table with predictor combinations, predicted values, and intervals.
#'     \item \strong{pred_data}: A `data.frame` containing the unformatted prediction grid and numeric estimates.
#'     \item \strong{model_fit}: The underlying `lm` object.
#'   }
#'
#' @examples
#' # Example 1: Predict across multiple Species and Sepal.Width values (both CI & PI)
#' specs1 <- list(
#'   Species = c("setosa", "virginica"),
#'   Sepal.Width = "2.5, 3.0, 3.5"
#' )
#' res1 <- rcs_regression_prediction(
#'   data = iris,
#'   modelFormula = Sepal.Length ~ Sepal.Width * Species,
#'   predSpecs = specs1,
#'   nd_num = 2,
#'   font_size = 14
#' )
#' res1$table_pred
#'
#' # Example 2: Confidence interval only, holding omitted predictor (Petal.Length) at its mean
#' specs2 <- list(Species = c("setosa", "versicolor", "virginica"))
#' res2 <- rcs_regression_prediction(
#'   data = iris,
#'   modelFormula = Sepal.Length ~ Sepal.Width + Petal.Length + Species,
#'   predSpecs = specs2,
#'   nd_num = 2,
#'   interval_type = "confidence"
#' )
#' res2$table_pred
#'
#' @export
rcs_regression_prediction <- function(data,
                                      modelFormula,
                                      predSpecs = list(),
                                      nd_num = 1,
                                      font_size = 20,
                                      interval_type = c("both", "confidence", "prediction", "none")) {
  
  interval_type <- match.arg(interval_type)
  
  # --- 1. PREPARE DATA AND FIT MODEL ---
  dt <- data.table::as.data.table(data)
  fml <- stats::as.formula(modelFormula)
  
  # Convert character variables in formula to factors so levels() are preserved
  vars_in_fml <- all.vars(fml)
  for (v in vars_in_fml) {
    if (v %in% names(dt) && is.character(dt[[v]])) {
      data.table::set(dt, j = v, value = as.factor(dt[[v]]))
    }
  }
  
  fit <- stats::lm(fml, data = dt)
  mf <- stats::model.frame(fit)
  outcome_var <- as.character(fml)[2]
  predictor_vars <- setdiff(names(mf), outcome_var)
  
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
  
  # --- 3. BUILD PREDICTION GRID (SUPPORTS MULTI-SELECT & AUTO-BASELINE) ---
  gridList <- list()
  auto_filled_vars <- character(0)
  
  for (v in predictor_vars) {
    if (!(v %in% names(mf))) next
    colData <- mf[[v]]
    userVal <- predSpecs[[v]]
    
    if (is.factor(colData)) {
      # --- CATEGORICAL PREDICTOR ---
      validLvls <- if (!is.null(userVal)) {
        as.character(userVal[as.character(userVal) %in% levels(colData)])
      } else {
        character(0)
      }
      
      if (length(validLvls) > 0) {
        chosenLvls <- validLvls
      } else {
        # Auto-baseline: Mode (most frequent category in model frame)
        freqTable <- table(colData)
        chosenLvls <- names(freqTable)[which.max(freqTable)]
        auto_filled_vars <- c(auto_filled_vars, paste0(v, " = ", chosenLvls, " (mode)"))
      }
      
      gridList[[v]] <- factor(chosenLvls, levels = levels(colData))
      
    } else {
      # --- CONTINUOUS PREDICTOR ---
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
        # Auto-baseline: Mean of the column in model frame
        chosenNums <- mean(colData, na.rm = TRUE)
        auto_filled_vars <- c(auto_filled_vars, paste0(v, " = ", ndformat(chosenNums, nd_num), " (mean)"))
      }
      
      gridList[[v]] <- chosenNums
    }
  }
  
  if (length(gridList) > 0) {
    newdata <- expand.grid(gridList, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  } else {
    # Intercept-only model fallback
    newdata <- data.frame(.intercept_only = 1L)
  }
  
  # --- 4. COMPUTE PREDICTIONS & INTERVALS ---
  raw_pred_df <- if (length(gridList) > 0) newdata else data.frame(row.names = 1L)
  
  if (interval_type %in% c("both", "confidence")) {
    ci_mat <- stats::predict(fit, newdata = newdata, interval = "confidence")
    raw_pred_df$Fit <- as.numeric(ci_mat[, "fit"])
    raw_pred_df$CI_Lower <- as.numeric(ci_mat[, "lwr"])
    raw_pred_df$CI_Upper <- as.numeric(ci_mat[, "upr"])
  }
  
  if (interval_type %in% c("both", "prediction")) {
    pi_mat <- stats::predict(fit, newdata = newdata, interval = "prediction")
    if (!("Fit" %in% names(raw_pred_df))) {
      raw_pred_df$Fit <- as.numeric(pi_mat[, "fit"])
    }
    raw_pred_df$PI_Lower <- as.numeric(pi_mat[, "lwr"])
    raw_pred_df$PI_Upper <- as.numeric(pi_mat[, "upr"])
  }
  
  if (interval_type == "none") {
    raw_pred_df$Fit <- as.numeric(stats::predict(fit, newdata = newdata))
  }
  
  # --- 5. FORMAT DISPLAY TABLE ---
  disp_list <- list()
  
  if (length(gridList) > 0) {
    for (v in names(gridList)) {
      vals <- newdata[[v]]
      if (is.numeric(vals)) {
        disp_list[[v]] <- ndformat(vals, nd_num)
      } else {
        disp_list[[v]] <- as.character(vals)
      }
    }
  } else {
    disp_list[["Model"]] <- "(Intercept only)"
  }
  
  disp_list[["Predicted"]] <- ndformat(raw_pred_df$Fit, nd_num)
  
  col_headers <- c(names(disp_list)[-length(disp_list)], paste0("Predicted<br>", outcome_var))
  footnote_notes <- character(0)
  
  if (interval_type %in% c("both", "confidence")) {
    disp_list[["CI"]] <- paste0(
      ndformat(raw_pred_df$CI_Lower, nd_num), ", ",
      ndformat(raw_pred_df$CI_Upper, nd_num)
    )
    fn_idx <- length(footnote_notes) + 1L
    col_headers <- c(col_headers, paste0("95% CI<sup>", fn_idx, "</sup>"))
    footnote_notes <- c(footnote_notes, "CI = Confidence Interval for the mean response")
  }
  
  if (interval_type %in% c("both", "prediction")) {
    disp_list[["PI"]] <- paste0(
      ndformat(raw_pred_df$PI_Lower, nd_num), ", ",
      ndformat(raw_pred_df$PI_Upper, nd_num)
    )
    fn_idx <- length(footnote_notes) + 1L
    col_headers <- c(col_headers, paste0("95% PI<sup>", fn_idx, "</sup>"))
    footnote_notes <- c(footnote_notes, "PI = Prediction Interval for a new individual observation")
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
    "px; color: maroon; font-weight: bold;'>Predicted Values: ",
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