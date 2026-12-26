#' @title Generate a Cox Proportional Hazards Survival Curve Plot with Customization Options
#'
#' @description Generates a standalone `ggplot2` predicted survival (or cumulative event)
#'   curve visualization from a fitted Cox proportional hazards model (`survival::coxph`),
#'   raw data, and a specification list (such as the output of
#'   `jsonlite::fromJSON(..., simplifyVector = FALSE)`). Styled with a clean white background,
#'   L-shaped axis borders, light gray major gridlines, and Jamovi's discrete color palette.
#'   The x-axis always displays follow-up time, while curves show predicted probabilities
#'   (`0%`–`100%`) across combinations of `splitVars` (holding unspecified model predictors at
#'   their sample mean or mode, documented in a plot footnote), with optional 95% confidence
#'   interval step ribbons, censored observation tick marks, and collapsed single-panel
#'   trajectories with direct inline endpoint labels.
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
    num
  }
  
  honest_text <- function(val, default) {
    if (is.null(val)) return(default)
    tex <- as.character(val)
    if (length(tex) == 0L || is.na(tex[1L]) || tex[1L] == "") return(default)
    tex[1L]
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
  
  # Extract response and predictor names from fitted coxph model
  modelTerms      <- stats::terms(model)
  allModelVars    <- all.vars(modelTerms)
  respIdx         <- attr(modelTerms, "response")
  respVars        <- if (!is.null(respIdx) && respIdx > 0L) all.vars(modelTerms[[2L]]) else character(0)
  modelPredictors <- setdiff(allModelVars, respVars)
  
  dataNames     <- names(data)
  timeColInData <- respVars[respVars %in% dataNames][1L]
  x_default_lab <- if (!is.na(timeColInData) && nzchar(timeColInData)) timeColInData else "Time"
  
  splitVars <- names(specs$splitVars)
  splitVars <- splitVars[splitVars %in% dataNames]
  
  # Subset data to only columns actually needed
  keepCols <- unique(c(if (!is.na(timeColInData)) timeColInData, modelPredictors, splitVars))
  keepCols <- keepCols[keepCols %in% dataNames]
  df <- as.data.frame(data)[, keepCols, drop = FALSE]
  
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
  leg_title_default <- if (length(splitVars) > 0L) splitVars[1L] else NULL
  leg_title_txt     <- honest_text(legend_title, leg_title_default)
  
  # Extract observed survival times & status (reuse model$y; compute model.frame at most once)
  mf <- NULL
  if (!is.null(model$y)) {
    y_surv <- model$y
  } else {
    mf     <- stats::model.frame(model)
    y_surv <- stats::model.response(mf)
  }
  obs_time_vec   <- as.numeric(y_surv[, "time"])
  obs_status_vec <- as.numeric(y_surv[, "status"])
  
  xMin <- 0
  xMax <- max(obs_time_vec, na.rm = TRUE)
  
  if (!is.null(specs$xRange) && nzchar(trimws(as.character(specs$xRange)))) {
    rngTokens <- unlist(strsplit(as.character(specs$xRange), "[,;[:space:]]+"))
    rngNums   <- suppressWarnings(as.numeric(rngTokens[nzchar(rngTokens)]))
    rngNums   <- rngNums[!is.na(rngNums)]
    if (length(rngNums) >= 2L && rngNums[1L] < rngNums[2L]) {
      xMin <- max(0, rngNums[1L])
      xMax <- rngNums[2L]
    }
  }
  
  # 1. Build covariate grid from splitVars + mean/mode for remaining predictors
  gridList <- list()
  for (sv in splitVars) {
    colData   <- df[[sv]]
    customRaw <- specs$splitVars[[sv]]
    
    if (is.factor(colData)) {
      validLvls <- if (!is.null(customRaw)) {
        rawChar <- unlist(strsplit(as.character(customRaw), "[,;]+"))
        rawChar <- trimws(rawChar[nzchar(trimws(rawChar))])
        rawChar[rawChar %in% levels(colData)]
      } else {
        character(0)
      }
      chosenLvls     <- if (length(validLvls) > 0L) validLvls else levels(colData)
      gridList[[sv]] <- factor(chosenLvls, levels = levels(colData))
    } else {
      rawTokens <- if (!is.null(customRaw)) unlist(strsplit(as.character(customRaw), "[,;[:space:]]+")) else character(0)
      numVals   <- suppressWarnings(as.numeric(rawTokens[nzchar(rawTokens)]))
      numVals   <- numVals[!is.na(numVals)]
      
      if (length(numVals) > 0L) {
        gridList[[sv]] <- numVals
      } else {
        qs <- as.numeric(stats::quantile(colData, probs = c(0.25, 0.50, 0.75), na.rm = TRUE))
        gridList[[sv]] <- unique(round(qs, 4))
      }
    }
  }
  
  auto_filled_vars <- character(0)
  otherVars <- setdiff(modelPredictors, splitVars)
  for (ov in otherVars) {
    if (!(ov %in% names(df))) next
    colData <- df[[ov]]
    if (is.factor(colData)) {
      freqTable        <- table(colData)
      modeLvl          <- names(freqTable)[which.max(freqTable)]
      gridList[[ov]]   <- factor(modeLvl, levels = levels(colData))
      auto_filled_vars <- c(auto_filled_vars, paste0(ov, " = ", modeLvl, " (mode)"))
    } else {
      meanVal          <- mean(colData, na.rm = TRUE)
      gridList[[ov]]   <- meanVal
      auto_filled_vars <- c(auto_filled_vars, paste0(ov, " = ", round(meanVal, 1), " (mean)"))
    }
  }
  
  covGrid <- if (length(gridList) > 0L) {
    expand.grid(gridList, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  } else {
    data.frame(.baseline = 1L)
  }
  
  # 2. Compute Cox survival curves via survival::survfit (skip CIs when not requested)
  show_ci     <- isTRUE(fit_int_yn)
  eff_ci_type <- if (show_ci) ci_type else "none"
  sf          <- survival::survfit(model, newdata = covGrid, conf.type = eff_ci_type)
  n_curves    <- nrow(covGrid)
  t_raw       <- as.numeric(sf$time)
  
  surv_mat <- matrix(sf$surv, nrow = length(t_raw), ncol = n_curves)
  if (show_ci) {
    lwr_mat <- if (!is.null(sf$lower)) matrix(sf$lower, nrow = length(t_raw), ncol = n_curves) else surv_mat
    upr_mat <- if (!is.null(sf$upper)) matrix(sf$upper, nrow = length(t_raw), ncol = n_curves) else surv_mat
  }
  
  # Helper to expand right-continuous step coordinates on [xMin, xMax]
  t_base <- if (length(t_raw) == 0L || t_raw[1L] > 0) c(0, t_raw) else t_raw
  prepend_zero <- length(t_raw) == 0L || t_raw[1L] > 0
  idx_start    <- max(which(t_base <= xMin))
  keep_in      <- which(t_base > xMin & t_base < xMax)
  idx_last     <- max(c(idx_start, keep_in))
  t_knots      <- c(xMin, t_base[keep_in], xMax)
  m_knots      <- length(t_knots)
  
  if (m_knots == 1L) {
    step_t <- t_knots
    knot_rep <- 1L
  } else {
    step_t   <- c(t_knots[1L], rep(t_knots[2:(m_knots - 1L)], each = 2L), t_knots[m_knots], t_knots[m_knots])
    knot_rep <- c(rep(seq_len(m_knots - 1L), each = 2L), m_knots)
  }
  
  knot_idx <- c(idx_start, keep_in, idx_last)
  is_surv  <- (pred_type == "survival")
  
  curve_list <- lapply(seq_len(n_curves), function(j) {
    s_vec   <- if (prepend_zero) c(1, surv_mat[, j]) else surv_mat[, j]
    s_step  <- s_vec[knot_idx][knot_rep]
    st_df   <- data.frame(
      time      = step_t,
      .curve_id = j,
      fit       = if (is_surv) s_step * 100 else (1 - s_step) * 100
    )
    if (show_ci) {
      lo_vec  <- if (prepend_zero) c(1, lwr_mat[, j]) else lwr_mat[, j]
      hi_vec  <- if (prepend_zero) c(1, upr_mat[, j]) else upr_mat[, j]
      lo_step <- lo_vec[knot_idx][knot_rep]
      hi_step <- hi_vec[knot_idx][knot_rep]
      if (is_surv) {
        st_df$lwr <- lo_step * 100
        st_df$upr <- hi_step * 100
      } else {
        st_df$lwr <- (1 - hi_step) * 100
        st_df$upr <- (1 - lo_step) * 100
      }
    }
    if (length(splitVars) > 0L) {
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
    if (is.null(mf)) mf <- stats::model.frame(model)
    mf_rows <- suppressWarnings(as.integer(rownames(mf)))
    
    if (length(mf_rows) == length(obs_time_vec) && !anyNA(mf_rows) && all(mf_rows %in% seq_len(nrow(df)))) {
      cens_mask <- (obs_status_vec == 0) & (obs_time_vec >= xMin) & (obs_time_vec <= xMax)
      if (any(cens_mask)) {
        censSub            <- df[mf_rows[cens_mask], , drop = FALSE]
        censSub$.obs_time  <- obs_time_vec[cens_mask]
        n_cens             <- nrow(censSub)
        
        if (length(splitVars) >= 2L && !isTRUE(collapseyn)) {
          for (fv in splitVars[-1L]) {
            if (!is.factor(censSub[[fv]])) {
              slices        <- sort(gridList[[fv]])
              vals          <- as.numeric(censSub[[fv]])
              # Nearest slice via outer abs diff
              censSub[[fv]] <- slices[max.col(-abs(outer(vals, slices, "-")))]
            }
          }
        }
        
        # Vectorized step-function evaluation using findInterval
        t_pos <- findInterval(censSub$.obs_time, t_base)
        t_pos[t_pos < 1L] <- 1L
        
        if (length(splitVars) == 0L) {
          s_vec           <- if (prepend_zero) c(1, surv_mat[, 1L]) else surv_mat[, 1L]
          s_c             <- s_vec[t_pos]
          censSub$.y_cens <- if (is_surv) s_c * 100 else (1 - s_c) * 100
          censData        <- censSub
        } else {
          # Vectorized distance matrix [n_cens x n_curves]
          dist_mat <- matrix(0, nrow = n_cens, ncol = n_curves)
          for (sv in splitVars) {
            if (is.factor(covGrid[[sv]])) {
              mismatch <- outer(as.character(censSub[[sv]]), as.character(covGrid[[sv]]), "!=")
              dist_mat[mismatch] <- Inf
            } else {
              dist_mat <- dist_mat + abs(outer(as.numeric(censSub[[sv]]), as.numeric(covGrid[[sv]]), "-"))
            }
          }
          
          row_min_inf <- apply(dist_mat, 1L, function(r) all(is.infinite(r)))
          valid_c     <- !row_min_inf
          if (any(valid_c)) {
            censSub     <- censSub[valid_c, , drop = FALSE]
            t_pos       <- t_pos[valid_c]
            match_curve <- max.col(-dist_mat[valid_c, , drop = FALSE], ties.method = "first")
            
            surv_lookup <- if (prepend_zero) rbind(rep(1, n_curves), surv_mat) else surv_mat
            s_c         <- surv_lookup[cbind(t_pos, match_curve)]
            censSub$.y_cens <- if (is_surv) s_c * 100 else (1 - s_c) * 100
            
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
  use_collapse   <- isTRUE(collapseyn) && length(splitVars) > 0L
  
  # 4. Build ggplot
  if (length(splitVars) == 0L) {
    p <- ggplot2::ggplot(plotData, ggplot2::aes(x = time, y = fit))
    
    if (show_ci) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.14, fill = "#729ECE") +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", color = "#729ECE", alpha = 0.65, linewidth = ci_bound_size) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", color = "#729ECE", alpha = 0.65, linewidth = ci_bound_size)
    }
    
    p <- p + ggplot2::geom_line(color = "#729ECE", linewidth = line_size_num)
    
    if (!is.null(censData) && nrow(censData) > 0L) {
      p <- p + ggplot2::geom_point(
        data = censData,
        ggplot2::aes(x = .obs_time, y = .y_cens),
        shape = 3, stroke = 1.1, color = "#333333", alpha = 0.75, size = point_size_num, inherit.aes = FALSE
      )
    }
    
  } else if (use_collapse) {
    make_combo_label <- function(dframe) {
      parts <- lapply(splitVars, function(sv) paste0(sv, " = ", as.character(dframe[[sv]])))
      do.call(paste, c(parts, list(sep = " & ")))
    }
    
    combo_levels       <- make_combo_label(covGrid)
    plotData$.combo_lbl <- factor(make_combo_label(plotData), levels = combo_levels)
    
    p <- ggplot2::ggplot(
      plotData,
      ggplot2::aes(x = time, y = fit, color = .combo_lbl, fill = .combo_lbl, group = .combo_lbl)
    )
    
    if (show_ci) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.12, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE)
    }
    
    p <- p + ggplot2::geom_line(linewidth = line_size_num)
    
    if (!is.null(censData) && nrow(censData) > 0L) {
      censData$.combo_lbl <- factor(make_combo_label(censData), levels = combo_levels)
      p <- p + ggplot2::geom_point(
        data = censData,
        ggplot2::aes(x = .obs_time, y = .y_cens, color = .combo_lbl),
        shape = 3, stroke = 1.1, alpha = 0.85, size = point_size_num, inherit.aes = FALSE, show.legend = FALSE
      )
    }
    
    # Endpoint row for each curve (last step point)
    end_idx   <- seq_len(n_curves) * length(step_t)
    labelData <- plotData[end_idx, , drop = FALSE]
    x_span    <- xMax - xMin
    x_nudge   <- if (is.finite(x_span) && x_span > 0) 0.015 * x_span else 0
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
    
    pal_vals <- rep_len(jamovi_palette, nlevels(plotData$.combo_lbl))
    p <- p +
      ggplot2::scale_color_manual(values = pal_vals) +
      ggplot2::scale_fill_manual(values = pal_vals)
    
  } else {
    g1 <- splitVars[1L]
    plotData[[g1]] <- factor(plotData[[g1]])
    
    p <- ggplot2::ggplot(
      plotData,
      ggplot2::aes(x = time, y = fit, color = .data[[g1]], fill = .data[[g1]], group = .curve_id)
    )
    
    if (show_ci) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.12, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE)
    }
    
    p <- p + ggplot2::geom_line(linewidth = line_size_num)
    
    if (!is.null(censData) && nrow(censData) > 0L) {
      censData[[g1]] <- factor(censData[[g1]], levels = levels(plotData[[g1]]))
      p <- p + ggplot2::geom_point(
        data = censData,
        ggplot2::aes(x = .obs_time, y = .y_cens, color = .data[[g1]]),
        shape = 3, stroke = 1.1, alpha = 0.85, size = point_size_num, inherit.aes = FALSE, show.legend = FALSE
      )
    }
    
    pal_vals <- rep_len(jamovi_palette, nlevels(plotData[[g1]]))
    p <- p +
      ggplot2::scale_color_manual(values = pal_vals) +
      ggplot2::scale_fill_manual(values = pal_vals)
    
    if (length(splitVars) >= 2L) {
      facetFormula <- stats::as.formula(paste("~", paste(splitVars[-1L], collapse = " + ")))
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
  
  y_breaks <- if (!is.null(y_inc_num)) seq(0, 100, by = y_inc_num) else c(0, 20, 40, 60, 80, 100)
  p <- p + ggplot2::scale_y_continuous(breaks = y_breaks, labels = function(x) paste0(x, "%"))
  
  p <- if (use_collapse) {
    p + ggplot2::coord_cartesian(xlim = c(xMin, xMax), ylim = c(0, 100), clip = "off")
  } else {
    p + ggplot2::coord_cartesian(xlim = c(xMin, xMax), ylim = c(0, 100))
  }
  
  # 6. Apply labels, baseline footnote, and clean white theme with major gridlines
  effective_legend_pos <- if (use_collapse) "none" else legend_pos
  right_margin         <- if (use_collapse) 40 else 10
  major_grid           <- if (isTRUE(grid_yn)) {
    ggplot2::element_line(color = "#EBEBEB", linewidth = 0.6)
  } else {
    ggplot2::element_blank()
  }
  
  footnote_txt <- if (length(auto_filled_vars) > 0L) {
    paste0("Note: Unspecified variables held at baseline: ", paste(auto_filled_vars, collapse = "; "))
  } else {
    NULL
  }
  
  p <- p +
    ggplot2::labs(
      x = x_label_txt,
      y = y_label_txt,
      color = leg_title_txt,
      fill = leg_title_txt,
      caption = footnote_txt
    ) +
    ggplot2::theme_classic(base_size = font_size_num) +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.grid.major = major_grid,
      panel.grid.minor = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(t = 10, r = right_margin, b = 10, l = 10),
      plot.caption = ggplot2::element_text(
        hjust = 0,
        size = font_size_num * 0.65,
        color = "#555555",
        face = "italic",
        margin = ggplot2::margin(t = 10)
      ),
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