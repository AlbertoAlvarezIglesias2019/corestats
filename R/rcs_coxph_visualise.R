#' @title Generate a Cox Proportional Hazards Survival Curve Plot with Customization Options
#'
#' @description Generates a standalone `ggplot2` predicted survival (or cumulative event)
#'   curve visualization from a fitted Cox proportional hazards model (`survival::coxph`),
#'   raw data, and a specification list (such as the output of
#'   `jsonlite::fromJSON(..., simplifyVector = FALSE)`). Styled with a clean white background,
#'   L-shaped axis borders, light gray major gridlines, and Jamovi's discrete color palette.
#'   The x-axis always displays follow-up time, while curves show predicted probabilities
#'   (`0%`–`100%`) across combinations of `splitVars` (holding unspecified model predictors at
#'   their sample mean or mode), with optional 95% confidence interval step ribbons, censored
#'   observation tick marks, and collapsed single-panel trajectories with direct inline endpoint labels.
#'
#' @param model A fitted `survival::coxph` object.
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param specs A named `list` (e.g., from `jsonlite::fromJSON(plotSpecs, simplifyVector = FALSE)`)
#'   or a JSON character string containing optional `xRange` (character, e.g., `"0, 730"`)
#'   and optional `splitVars` (named list of grouping/conditioning predictors and values).
#' @param pred_type A character string specifying whether to plot predicted survival
#'   probabilities `"survival"` ($S(t)$, default) or cumulative event probabilities
#'   `"event"` ($1 - S(t)$).
#' @param x_axis_text An optional character string for the custom x-axis label. If `NULL`,
#'   the time variable name (or `"Time"`) is used. Default is `NULL`.
#' @param y_axis_text An optional character string for the custom y-axis label. If `NULL`,
#'   `Predicted Survival S(t) (%)` or `Cumulative Event Probability 1 - S(t) (%)` is used. Default is `NULL`.
#' @param font_size A character string or numeric value controlling the plot text font size. Default is `"20"`.
#' @param point_size A character string or numeric value controlling the censored tick-mark size. Default is `"4"`.
#' @param line_size A character string or numeric value controlling the survival curve thickness. Default is `"2"`.
#' @param x_inc An optional character string or numeric value for custom X-axis (time) step increments. Default is `NULL`.
#' @param y_inc An optional character string or numeric value for custom Y-axis step increments (in percentage points, e.g., `"20"`). Default is `NULL`.
#' @param fit_int_yn A logical value. If `TRUE`, adds 95% confidence interval step ribbons (with dashed lighter boundary lines) around the survival curves. Default is `FALSE`.
#' @param ci_type A character string passed to `survival::survfit(..., conf.type = ci_type)` when `fit_int_yn = TRUE`:
#'   `"log-log"` (default), `"log"`, or `"plain"`.
#' @param obs_points_yn A logical value. If `TRUE`, plots censored observation tick marks (`+`) along the survival curves. Default is `TRUE`.
#' @param grid_yn A logical value. If `TRUE`, draws light gray major gridlines aligned with the axis ticks. Default is `TRUE`.
#' @param collapseyn A logical value. If `TRUE`, collapses all `splitVars` combinations into a single plot panel without `facet_wrap` or a legend, attaching direct text labels (e.g., `"sex = Female"`) to the end of each curve. Default is `FALSE`.
#' @param main_title An optional character string for the main plot title. Default is `NULL`.
#' @param main_subtitle An optional character string for the plot subtitle. Default is `NULL`.
#' @param legend_title An optional character string for the legend title. If `NULL`, the first split variable name is used. Default is `NULL`.
#' @param legend_pos A character string for the legend position (e.g., `"right"`, `"left"`, `"top"`, `"bottom"`, `"none"`). Ignored when `collapseyn = TRUE` and split variables exist. Default is `"right"`.
#'
#' @return A `ggplot` object, or `NULL` if required inputs are missing or invalid.
#'
#' @examples
#' library(survival)
#' lung_df <- lung
#' lung_df$sex <- factor(lung_df$sex, levels = c(1, 2), labels = c("Male", "Female"))
#'
#' fit1 <- coxph(Surv(time, status == 2) ~ age + sex + ph.ecog, data = lung_df)
#' specs1 <- list(
#'   splitVars = list(sex = "")
#' )
#'
#' # Example 1: Predicted survival curves by sex with major gridlines and 95% log-log CI
#' rcs_coxph_visualise(
#'   model = fit1,
#'   data = lung_df,
#'   specs = specs1,
#'   fit_int_yn = TRUE,
#'   ci_type = "log-log",
#'   grid_yn = TRUE,
#'   x_axis_text = "Time (Days)",
#'   main_title = "Predicted Survival by Sex",
#'   legend_title = "Sex"
#' )
#'
#' # Example 2: Multi-variable split (sex + age slices) with faceting
#' specs2 <- list(
#'   xRange = "0, 800",
#'   splitVars = list(
#'     sex = "",
#'     age = "50, 70"
#'   )
#' )
#' rcs_coxph_visualise(
#'   model = fit1,
#'   data = lung_df,
#'   specs = specs2,
#'   fit_int_yn = TRUE,
#'   x_axis_text = "Time (Days)",
#'   main_title = "Predicted Survival by Sex and Age"
#' )
#'
#' # Example 3: Collapsed single-panel plot with direct inline endpoint labels
#' rcs_coxph_visualise(
#'   model = fit1,
#'   data = lung_df,
#'   specs = specs2,
#'   fit_int_yn = TRUE,
#'   collapseyn = TRUE,
#'   x_axis_text = "Time (Days)",
#'   font_size = "18",
#'   point_size = "3",
#'   line_size = "1.5"
#' )
#'
#' @export
rcs_coxph_visualise <- function(model,
                                data,
                                specs = list(),
                                pred_type = c("survival", "event"),
                                x_axis_text = NULL,
                                y_axis_text = NULL,
                                font_size = "20",
                                point_size = "4",
                                line_size = "2",
                                x_inc = NULL,
                                y_inc = NULL,
                                fit_int_yn = FALSE,
                                ci_type = c("log-log", "log", "plain"),
                                obs_points_yn = TRUE,
                                grid_yn = TRUE,
                                collapseyn = FALSE,
                                main_title = NULL,
                                main_subtitle = NULL,
                                legend_title = NULL,
                                legend_pos = "right") {
  
  pred_type <- match.arg(pred_type)
  ci_type   <- match.arg(ci_type)
  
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
  
  # Extract response and predictor names from fitted coxph model
  modelTerms <- stats::terms(model)
  allModelVars <- all.vars(modelTerms)
  respIdx <- attr(modelTerms, "response")
  respVars <- if (!is.null(respIdx) && respIdx > 0) all.vars(modelTerms[[2]]) else character(0)
  modelPredictors <- setdiff(allModelVars, respVars)
  
  # Identify time variable in data (fallback to "Time" if internal column name was used)
  timeColInData <- respVars[respVars %in% names(df)][1]
  x_default_lab <- if (!is.na(timeColInData) && nzchar(timeColInData)) timeColInData else "Time"
  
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
  
  # Sizes conversion & safety fallbacks
  font_size_num  <- honest_numeric(font_size, default = 14)
  point_size_num <- honest_numeric(point_size, default = 2.5)
  line_size_num  <- honest_numeric(line_size, default = 1.2)
  x_inc_num      <- honest_numeric(x_inc, default = NULL)
  y_inc_num      <- honest_numeric(y_inc, default = NULL)
  ci_bound_size  <- max(0.4, line_size_num * 0.45)
  
  splitVars <- names(specs$splitVars)
  splitVars <- splitVars[splitVars %in% names(df)]
  
  # Set text labels
  main_title_txt    <- honest_text(main_title, "")
  main_subtitle_txt <- honest_text(main_subtitle, "")
  x_label_txt       <- honest_text(x_axis_text, x_default_lab)
  default_y_lab     <- if (pred_type == "survival") {
    "Predicted Survival S(t) (%)"
  } else {
    "Cumulative Event Probability 1 - S(t) (%)"
  }
  y_label_txt       <- honest_text(y_axis_text, default_y_lab)
  leg_title_default <- if (length(splitVars) > 0) splitVars[1] else NULL
  leg_title_txt     <- honest_text(legend_title, leg_title_default)
  
  # Extract observed survival times & status from model$y
  y_surv <- if (!is.null(model$y)) model$y else stats::model.response(stats::model.frame(model))
  obs_time_vec   <- as.numeric(y_surv[, "time"])
  obs_status_vec <- as.numeric(y_surv[, "status"])
  
  xMin <- 0
  xMax <- max(obs_time_vec, na.rm = TRUE)
  
  if (!is.null(specs$xRange) && nzchar(trimws(as.character(specs$xRange)))) {
    rngTokens <- unlist(strsplit(as.character(specs$xRange), "[,;[:space:]]+"))
    rngNums <- suppressWarnings(as.numeric(rngTokens[nzchar(rngTokens)]))
    rngNums <- rngNums[!is.na(rngNums)]
    if (length(rngNums) >= 2 && rngNums[1] < rngNums[2]) {
      xMin <- max(0, rngNums[1])
      xMax <- rngNums[2]
    }
  }
  
  # 1. Build covariate grid from splitVars + mean/mode for remaining predictors
  gridList <- list()
  for (sv in splitVars) {
    colData <- df[[sv]]
    customRaw <- specs$splitVars[[sv]]
    
    if (is.factor(colData)) {
      validLvls <- if (!is.null(customRaw)) {
        rawChar <- unlist(strsplit(as.character(customRaw), "[,;]+"))
        rawChar <- trimws(rawChar[nzchar(trimws(rawChar))])
        rawChar[rawChar %in% levels(colData)]
      } else {
        character(0)
      }
      chosenLvls <- if (length(validLvls) > 0) validLvls else levels(colData)
      gridList[[sv]] <- factor(chosenLvls, levels = levels(colData))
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
  
  otherVars <- setdiff(modelPredictors, splitVars)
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
  
  if (length(gridList) > 0) {
    covGrid <- expand.grid(gridList, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  } else {
    covGrid <- data.frame(.baseline = 1L)
  }
  
  # 2. Compute Cox survival curves via survival::survfit
  sf <- survival::survfit(model, newdata = covGrid, conf.type = ci_type)
  n_curves <- nrow(covGrid)
  t_raw <- as.numeric(sf$time)
  
  surv_mat <- matrix(sf$surv,  nrow = length(t_raw), ncol = n_curves)
  lwr_mat  <- if (!is.null(sf$lower)) matrix(sf$lower, nrow = length(t_raw), ncol = n_curves) else surv_mat
  upr_mat  <- if (!is.null(sf$upper)) matrix(sf$upper, nrow = length(t_raw), ncol = n_curves) else surv_mat
  
  # Helper to expand right-continuous step coordinates on [xMin, xMax]
  expand_step_curve <- function(t_vec, s_vec, lo_vec, hi_vec, t_start, t_end) {
    if (length(t_vec) == 0L || t_vec[1] > 0) {
      t_vec  <- c(0, t_vec)
      s_vec  <- c(1, s_vec)
      lo_vec <- c(1, lo_vec)
      hi_vec <- c(1, hi_vec)
    }
    idx_start <- max(which(t_vec <= t_start))
    keep_in   <- which(t_vec > t_start & t_vec < t_end)
    
    t_knots  <- c(t_start, t_vec[keep_in], t_end)
    s_knots  <- c(s_vec[idx_start], s_vec[keep_in], s_vec[max(c(idx_start, keep_in))])
    lo_knots <- c(lo_vec[idx_start], lo_vec[keep_in], lo_vec[max(c(idx_start, keep_in))])
    hi_knots <- c(hi_vec[idx_start], hi_vec[keep_in], hi_vec[max(c(idx_start, keep_in))])
    
    m <- length(t_knots)
    if (m == 1L) {
      return(data.frame(time = t_knots, surv = s_knots, lower = lo_knots, upper = hi_knots))
    }
    step_t  <- c(t_knots[1], rep(t_knots[2:(m - 1)], each = 2L), t_knots[m])
    step_s  <- rep(s_knots[1:(m - 1)], each = 2L)
    step_lo <- rep(lo_knots[1:(m - 1)], each = 2L)
    step_hi <- rep(hi_knots[1:(m - 1)], each = 2L)
    
    data.frame(
      time  = c(step_t, t_knots[m]),
      surv  = c(step_s, s_knots[m]),
      lower = c(step_lo, lo_knots[m]),
      upper = c(step_hi, hi_knots[m])
    )
  }
  
  curve_list <- lapply(seq_len(n_curves), function(j) {
    st_df <- expand_step_curve(t_raw, surv_mat[, j], lwr_mat[, j], upr_mat[, j], xMin, xMax)
    st_df$.curve_id <- j
    if (pred_type == "survival") {
      st_df$fit <- st_df$surv * 100
      st_df$lwr <- st_df$lower * 100
      st_df$upr <- st_df$upper * 100
    } else {
      st_df$fit <- (1 - st_df$surv) * 100
      st_df$lwr <- (1 - st_df$upper) * 100
      st_df$upr <- (1 - st_df$lower) * 100
    }
    if (length(splitVars) > 0) {
      for (sv in splitVars) {
        st_df[[sv]] <- covGrid[[sv]][j]
      }
    }
    st_df
  })
  
  plotData <- do.call(rbind, curve_list)
  rownames(plotData) <- NULL
  
  # 3. Prepare censored observation tick-marks along curves if requested
  censData <- NULL
  if (isTRUE(obs_points_yn) && !is.na(timeColInData)) {
    mf_rows <- as.integer(rownames(stats::model.frame(model)))
    if (length(mf_rows) == length(obs_time_vec) && all(mf_rows %in% seq_len(nrow(df)))) {
      obsSub <- df[mf_rows, , drop = FALSE]
      obsSub$.obs_time   <- obs_time_vec
      obsSub$.obs_status <- obs_status_vec
      censSub <- obsSub[obsSub$.obs_status == 0 & obsSub$.obs_time >= xMin & obsSub$.obs_time <= xMax, , drop = FALSE]
      
      if (nrow(censSub) > 0) {
        if (length(splitVars) >= 2 && !isTRUE(collapseyn)) {
          for (fv in splitVars[-1]) {
            if (!is.factor(censSub[[fv]])) {
              slices <- gridList[[fv]]
              censSub[[fv]] <- sapply(censSub[[fv]], function(val) slices[which.min(abs(slices - val))])
            }
          }
        }
        
        eval_step_at <- function(t_vec, s_vec, t_q) {
          if (length(t_vec) == 0L || t_vec[1] > 0) {
            t_vec <- c(0, t_vec)
            s_vec <- c(1, s_vec)
          }
          idx <- vapply(t_q, function(tq) max(which(t_vec <= tq)), integer(1))
          s_vec[idx]
        }
        
        if (length(splitVars) == 0) {
          s_c <- eval_step_at(t_raw, surv_mat[, 1], censSub$.obs_time)
          censSub$.y_cens <- if (pred_type == "survival") s_c * 100 else (1 - s_c) * 100
          censData <- censSub
        } else {
          match_curve <- vapply(seq_len(nrow(censSub)), function(r) {
            dists <- rep(0, n_curves)
            for (sv in splitVars) {
              if (is.factor(covGrid[[sv]])) {
                mismatch <- as.character(covGrid[[sv]]) != as.character(censSub[[sv]][r])
                dists[mismatch] <- Inf
              } else {
                dists <- dists + abs(as.numeric(covGrid[[sv]]) - as.numeric(censSub[[sv]][r]))
              }
            }
            if (all(is.infinite(dists))) NA_integer_ else which.min(dists)
          }, integer(1))
          
          valid_c <- !is.na(match_curve)
          if (any(valid_c)) {
            censSub <- censSub[valid_c, , drop = FALSE]
            match_curve <- match_curve[valid_c]
            s_c <- vapply(seq_len(nrow(censSub)), function(r) {
              eval_step_at(t_raw, surv_mat[, match_curve[r]], censSub$.obs_time[r])
            }, numeric(1))
            censSub$.y_cens <- if (pred_type == "survival") s_c * 100 else (1 - s_c) * 100
            for (sv in splitVars) {
              if (!is.factor(covGrid[[sv]])) {
                censSub[[sv]] <- covGrid[[sv]][match_curve]
              }
            }
            censData <- censSub
          }
        }
      }
    }
  }
  
  # Jamovi default discrete palette
  jamovi_palette <- c("#729ECE", "#A6A6A6", "#E1B34E", "#67BF5C", "#ED665D", "#AD8BC9", "#A8786E", "#ED97CA")
  use_collapse <- isTRUE(collapseyn) && length(splitVars) > 0
  
  # 4. Build ggplot
  if (length(splitVars) == 0) {
    p <- ggplot2::ggplot(plotData, ggplot2::aes(x = time, y = fit))
    
    if (isTRUE(fit_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.14, fill = "#729ECE") +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", color = "#729ECE", alpha = 0.65, linewidth = ci_bound_size) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", color = "#729ECE", alpha = 0.65, linewidth = ci_bound_size)
    }
    
    p <- p + ggplot2::geom_line(color = "#729ECE", linewidth = line_size_num)
    
    if (!is.null(censData) && nrow(censData) > 0) {
      p <- p + ggplot2::geom_point(
        data = censData,
        ggplot2::aes(x = .obs_time, y = .y_cens),
        shape = 3, stroke = 1.1, color = "#333333", alpha = 0.75, size = point_size_num, inherit.aes = FALSE
      )
    }
    
  } else if (use_collapse) {
    make_combo_label <- function(dframe) {
      parts <- lapply(splitVars, function(sv) {
        paste0(sv, " = ", as.character(dframe[[sv]]))
      })
      do.call(paste, c(parts, list(sep = " & ")))
    }
    
    combo_levels <- make_combo_label(covGrid)
    plotData$.combo_lbl <- factor(make_combo_label(plotData), levels = combo_levels)
    
    p <- ggplot2::ggplot(
      plotData,
      ggplot2::aes(x = time, y = fit, color = .combo_lbl, fill = .combo_lbl, group = .combo_lbl)
    )
    
    if (isTRUE(fit_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.12, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE)
    }
    
    p <- p + ggplot2::geom_line(linewidth = line_size_num)
    
    if (!is.null(censData) && nrow(censData) > 0) {
      censData$.combo_lbl <- factor(make_combo_label(censData), levels = combo_levels)
      p <- p + ggplot2::geom_point(
        data = censData,
        ggplot2::aes(x = .obs_time, y = .y_cens, color = .combo_lbl),
        shape = 3, stroke = 1.1, alpha = 0.85, size = point_size_num, inherit.aes = FALSE, show.legend = FALSE
      )
    }
    
    labelData <- do.call(rbind, lapply(split(plotData, plotData$.combo_lbl), function(sub_df) {
      sub_df[nrow(sub_df), , drop = FALSE]
    }))
    x_span <- xMax - xMin
    x_nudge <- if (is.finite(x_span) && x_span > 0) 0.015 * x_span else 0
    label_text_size <- max(3, font_size_num * 0.25)
    
    p <- p + ggplot2::geom_text(
      data = labelData,
      ggplot2::aes(x = time + x_nudge, y = fit, label = .combo_lbl, color = .combo_lbl),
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
    g1 <- splitVars[1]
    plotData[[g1]] <- factor(plotData[[g1]])
    
    p <- ggplot2::ggplot(
      plotData,
      ggplot2::aes(x = time, y = fit, color = .data[[g1]], fill = .data[[g1]], group = .curve_id)
    )
    
    if (isTRUE(fit_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.12, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE)
    }
    
    p <- p + ggplot2::geom_line(linewidth = line_size_num)
    
    if (!is.null(censData) && nrow(censData) > 0) {
      censData[[g1]] <- factor(censData[[g1]], levels = levels(plotData[[g1]]))
      p <- p + ggplot2::geom_point(
        data = censData,
        ggplot2::aes(x = .obs_time, y = .y_cens, color = .data[[g1]]),
        shape = 3, stroke = 1.1, alpha = 0.85, size = point_size_num, inherit.aes = FALSE, show.legend = FALSE
      )
    }
    
    n_groups <- nlevels(plotData[[g1]])
    pal_vals <- rep_len(jamovi_palette, n_groups)
    p <- p +
      ggplot2::scale_color_manual(values = pal_vals) +
      ggplot2::scale_fill_manual(values = pal_vals)
    
    if (length(splitVars) >= 2) {
      facetFormula <- stats::as.formula(paste("~", paste(splitVars[-1], collapse = " + ")))
      p <- p + ggplot2::facet_wrap(facetFormula, labeller = ggplot2::label_both)
    }
  }
  
  # 5. Configure axis increments and 0%-100% probability Y-axis
  x_breaks <- ggplot2::waiver()
  if (!is.null(x_inc_num)) {
    x_breaks <- function(limits) {
      if (any(!is.finite(limits))) return(ggplot2::waiver())
      scales::breaks_width(x_inc_num)(limits)
    }
  }
  x_expand <- if (use_collapse) ggplot2::expansion(mult = c(0.02, 0.35)) else ggplot2::expansion(mult = c(0.02, 0.05))
  p <- p + ggplot2::scale_x_continuous(breaks = x_breaks, expand = x_expand)
  
  y_breaks <- if (!is.null(y_inc_num)) {
    seq(0, 100, by = y_inc_num)
  } else {
    c(0, 20, 40, 60, 80, 100)
  }
  p <- p + ggplot2::scale_y_continuous(
    breaks = y_breaks,
    labels = function(x) paste0(x, "%")
  )
  
  if (use_collapse) {
    p <- p + ggplot2::coord_cartesian(xlim = c(xMin, xMax), ylim = c(0, 100), clip = "off")
  } else {
    p <- p + ggplot2::coord_cartesian(xlim = c(xMin, xMax), ylim = c(0, 100))
  }
  
  # 6. Apply labels and clean white theme with major gridlines
  effective_legend_pos <- if (use_collapse) "none" else legend_pos
  right_margin <- if (use_collapse) 40 else 10
  major_grid <- if (isTRUE(grid_yn)) {
    ggplot2::element_line(color = "#EBEBEB", linewidth = 0.6)
  } else {
    ggplot2::element_blank()
  }
  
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
      panel.grid.major = major_grid,
      panel.grid.minor = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(t = 10, r = right_margin, b = 10, l = 10),
      axis.line = ggplot2::element_line(color = "#333333", linewidth = 0.6),
      axis.ticks = ggplot2::element_line(color = "#333333", linewidth = 0.6),
      axis.ticks.length = grid::unit(4, "pt"),
      axis.text = ggplot2::element_text(color = "#4D4D4D"),
      axis.title.x = ggplot2::element_text(color = "#333333", face = "bold", margin = ggplot2::margin(t = 10)),
      axis.title.y = ggplot2::element_text(color = "#333333", face = "bold", margin = ggplot2::margin(r = 10)),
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