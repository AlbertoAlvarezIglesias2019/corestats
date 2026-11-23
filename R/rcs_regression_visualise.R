#' @title Generate a Model Prediction Plot with Customization Options
#'
#' @description Generates a standalone `ggplot2` prediction visualization from a
#'   fitted regression model, raw data, and a specification list (such as the
#'   output of `jsonlite::fromJSON(..., simplifyVector = FALSE)`). Styled to
#'   match Jamovi's clean default plot theme (white background, no gridlines,
#'   L-shaped axis borders, and Jamovi's discrete color palette). Supports
#'   collapsing multi-variable splits into a single panel with direct inline
#'   text labels on each trajectory, as well as 95% confidence and prediction
#'   intervals outlined with dashed boundary lines.
#'
#' @param model A fitted model object supporting `stats::terms()` and `stats::predict()` (e.g., `lm`).
#' @param data A `data.frame`, `tibble`, or `data.table` containing the model variables.
#' @param specs A named `list` (e.g., from `jsonlite::fromJSON(plotSpecs, simplifyVector = FALSE)`)
#'   or a JSON character string containing `xVar` (character), optional `xRange` (character),
#'   and optional `splitVars` (named list of grouping/conditioning variables and values).
#' @param x_axis_text An optional character string for the custom x-axis label. If `NULL`, `specs$xVar` is used. Default is `NULL`.
#' @param y_axis_text An optional character string for the custom y-axis label. If `NULL`, the model response variable name is used. Default is `NULL`.
#' @param font_size A character string or numeric value controlling the plot text font size. Default is `"20"`.
#' @param point_size A character string or numeric value controlling the observed point size. Default is `"4"`.
#' @param line_size A character string or numeric value controlling the prediction line thickness. Default is `"2"`.
#' @param x_inc An optional character string or numeric value for custom X-axis step increments. Default is `NULL`.
#' @param y_inc An optional character string or numeric value for custom Y-axis step increments. Default is `NULL`.
#' @param fit_int_yn A logical value. If `TRUE`, adds 95% confidence interval ribbons (with dashed lighter boundary lines) around the predicted mean lines. Default is `FALSE`.
#' @param fit_pred_int_yn A logical value. If `TRUE`, adds 95% prediction interval ribbons (with dashed lighter boundary lines) for new observations. Default is `FALSE`.
#' @param collapseyn A logical value. If `TRUE`, collapses all `splitVars` combinations into a single plot panel without `facet_wrap` or a legend, attaching direct text labels (e.g., `"Sex = Male & Age = 7"`) to the end of each line. Default is `FALSE`.
#' @param main_title An optional character string for the main plot title. Default is `NULL`.
#' @param main_subtitle An optional character string for the plot subtitle. Default is `NULL`.
#' @param legend_title An optional character string for the legend title. If `NULL`, the first split variable name is used. Default is `NULL`.
#' @param legend_pos A character string for the legend position (e.g., `"right"`, `"left"`, `"top"`, `"bottom"`, `"none"`). Ignored when `collapseyn = TRUE` and split variables exist. Default is `"right"`.
#'
#' @return A `ggplot` object, or `NULL` if required inputs are missing or invalid.
#'
#' @examples
#' # Example 1: Standard split with both 95% confidence and prediction intervals
#' fit1 <- lm(Sepal.Length ~ Sepal.Width * Species, data = iris)
#' specs1 <- list(
#'   xVar = "Sepal.Width",
#'   splitVars = list(Species = "")
#' )
#' rcs_regression_visualise(
#'   model = fit1,
#'   data = iris,
#'   specs = specs1,
#'   fit_int_yn = TRUE,
#'   fit_pred_int_yn = TRUE,
#'   main_title = "Predicted Sepal Length by Width and Species",
#'   legend_title = "Species"
#' )
#'
#' fit <- lm(Sepal.Length ~ Sepal.Width, data = iris)
#' specs1 <- list(
#'   xVar = "Sepal.Width",
#'   splitVars = list(Species = "")
#' )
#' rcs_regression_visualise(
#'   model = fit,
#'   data = iris,
#'   specs = specs1,
#'   fit_int_yn = TRUE,
#'   fit_pred_int_yn = TRUE,
#'   main_title = "Predicted Sepal Length by Width and Species",
#'   legend_title = "Species"
#' )
#' 
#' # Example 2: Collapsed single-panel plot with direct inline labels
#' fit2 <- lm(Sepal.Length ~ Sepal.Width * Species * Petal.Length, data = iris)
#' specs2 <- list(
#'   xVar = "Sepal.Width",
#'   splitVars = list(
#'     Species = "",
#'     Petal.Length = "2, 5"
#'   )
#' )
#' rcs_regression_visualise(
#'   model = fit2,
#'   data = iris,
#'   specs = specs2,
#'   fit_int_yn = FALSE,
#'   fit_pred_int_yn = TRUE,
#'   collapseyn = TRUE,
#'   font_size = "20",
#'   point_size = "2.5",
#'   line_size = "1.2"
#' )
#'
#' @export
rcs_regression_visualise <- function(model,
                                     data,
                                     specs,
                                     x_axis_text = NULL,
                                     y_axis_text = NULL,
                                     font_size = "20",
                                     point_size = "4",
                                     line_size = "2",
                                     x_inc = NULL,
                                     y_inc = NULL,
                                     fit_int_yn = FALSE,
                                     fit_pred_int_yn = FALSE,
                                     collapseyn = FALSE,
                                     main_title = NULL,
                                     main_subtitle = NULL,
                                     legend_title = NULL,
                                     legend_pos = "right") {
  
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
  
  # Extract dependent variable and model predictors from the fitted model
  modelTerms <- stats::terms(model)
  allModelVars <- all.vars(modelTerms)
  respIdx <- attr(modelTerms, "response")
  dep <- if (!is.null(respIdx) && respIdx > 0) allModelVars[respIdx] else allModelVars[1]
  modelPredictors <- setdiff(allModelVars, dep)
  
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
  
  xVar <- specs$xVar
  if (is.null(xVar) || !nzchar(xVar) || !(xVar %in% names(df)) || !(dep %in% names(df))) {
    message("Cannot create plot: valid 'xVar' in specs and response variable must exist in 'data'.")
    return(NULL)
  }
  
  # Sizes conversion & safety fallbacks
  font_size_num  <- honest_numeric(font_size, default = 14)
  point_size_num <- honest_numeric(point_size, default = 2.5)
  line_size_num  <- honest_numeric(line_size, default = 1.2)
  x_inc_num      <- honest_numeric(x_inc, default = NULL)
  y_inc_num      <- honest_numeric(y_inc, default = NULL)
  
  # Thinner dashed line widths for interval bounds
  ci_bound_size <- max(0.4, line_size_num * 0.45)
  pi_bound_size <- max(0.35, line_size_num * 0.35)
  
  splitVars <- names(specs$splitVars)
  splitVars <- splitVars[splitVars %in% names(df) & splitVars != xVar]
  
  # Set text labels
  main_title_txt    <- honest_text(main_title, "")
  main_subtitle_txt <- honest_text(main_subtitle, "")
  x_label_txt       <- honest_text(x_axis_text, xVar)
  y_label_txt       <- honest_text(y_axis_text, dep)
  leg_title_default <- if (length(splitVars) > 0) splitVars[1] else NULL
  leg_title_txt     <- honest_text(legend_title, leg_title_default)
  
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
        # Default to Q1 (25%), Q2 (50%), Q3 (75%)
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
  
  plotData <- expand.grid(gridList, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  
  if (isTRUE(fit_int_yn)) {
    ci_preds <- stats::predict(model, newdata = plotData, interval = "confidence")
    plotData$fit <- ci_preds[, "fit"]
    plotData$lwr <- ci_preds[, "lwr"]
    plotData$upr <- ci_preds[, "upr"]
  }
  
  if (isTRUE(fit_pred_int_yn)) {
    pi_preds <- stats::predict(model, newdata = plotData, interval = "prediction")
    if (!isTRUE(fit_int_yn)) {
      plotData$fit <- pi_preds[, "fit"]
    }
    plotData$pred_lwr <- pi_preds[, "lwr"]
    plotData$pred_upr <- pi_preds[, "upr"]
  }
  
  if (!isTRUE(fit_int_yn) && !isTRUE(fit_pred_int_yn)) {
    plotData$fit <- as.numeric(stats::predict(model, newdata = plotData))
  }
  
  # Prepare observed points data (drop rows with NA on xVar, dep, or splitVars)
  keepCols <- unique(c(xVar, dep, splitVars))
  obsData <- df[stats::complete.cases(df[, keepCols, drop = FALSE]), , drop = FALSE]
  
  if (length(splitVars) >= 2 && !isTRUE(collapseyn)) {
    for (fv in splitVars[-1]) {
      if (!is.factor(obsData[[fv]])) {
        slices <- gridList[[fv]]
        obsData[[fv]] <- sapply(obsData[[fv]], function(val) {
          slices[which.min(abs(slices - val))]
        })
      }
    }
  }
  
  # Jamovi default discrete palette (blue, grey, gold, green, coral, purple)
  jamovi_palette <- c("#729ECE", "#A6A6A6", "#E1B34E", "#67BF5C", "#ED665D", "#AD8BC9", "#A8786E", "#ED97CA")
  use_collapse <- isTRUE(collapseyn) && length(splitVars) > 0
  
  # 4. Build ggplot
  if (length(splitVars) == 0) {
    p <- ggplot2::ggplot(plotData, ggplot2::aes(x = .data[[xVar]], y = fit)) +
      ggplot2::geom_point(
        data = obsData,
        ggplot2::aes(x = .data[[xVar]], y = .data[[dep]]),
        color = "#555555", alpha = 0.55, size = point_size_num, inherit.aes = FALSE
      )
    
    if (isTRUE(fit_pred_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = pred_lwr, ymax = pred_upr), alpha = 0.08, fill = "#729ECE") +
        ggplot2::geom_line(ggplot2::aes(y = pred_lwr), linetype = "dashed", color = "#729ECE", alpha = 0.45, linewidth = pi_bound_size) +
        ggplot2::geom_line(ggplot2::aes(y = pred_upr), linetype = "dashed", color = "#729ECE", alpha = 0.45, linewidth = pi_bound_size)
    }
    
    if (isTRUE(fit_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.14, fill = "#729ECE") +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", color = "#729ECE", alpha = 0.65, linewidth = ci_bound_size) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", color = "#729ECE", alpha = 0.65, linewidth = ci_bound_size)
    }
    
    p <- p + ggplot2::geom_line(color = "#729ECE", linewidth = line_size_num)
    
  } else if (use_collapse) {
    # Build combined label: "Var1 = Level1 & Var2 = Level2"
    make_combo_label <- function(dframe) {
      parts <- lapply(splitVars, function(sv) {
        paste0(sv, " = ", as.character(dframe[[sv]]))
      })
      do.call(paste, c(parts, list(sep = " & ")))
    }
    
    combo_levels <- make_combo_label(expand.grid(gridList[splitVars], KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE))
    plotData$.combo_lbl <- factor(make_combo_label(plotData), levels = combo_levels)
    
    allSplitsFactor <- all(vapply(splitVars, function(sv) is.factor(obsData[[sv]]), logical(1)))
    
    p <- ggplot2::ggplot(
      plotData,
      ggplot2::aes(x = .data[[xVar]], y = fit, color = .combo_lbl, fill = .combo_lbl, group = .combo_lbl)
    )
    
    if (allSplitsFactor) {
      obsData$.combo_lbl <- factor(make_combo_label(obsData), levels = combo_levels)
      p <- p + ggplot2::geom_point(
        data = obsData,
        ggplot2::aes(x = .data[[xVar]], y = .data[[dep]], color = .combo_lbl),
        alpha = 0.55, size = point_size_num, inherit.aes = FALSE
      )
    } else {
      p <- p + ggplot2::geom_point(
        data = obsData,
        ggplot2::aes(x = .data[[xVar]], y = .data[[dep]]),
        color = "#555555", alpha = 0.55, size = point_size_num, inherit.aes = FALSE
      )
    }
    
    if (isTRUE(fit_pred_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = pred_lwr, ymax = pred_upr), alpha = 0.07, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = pred_lwr), linetype = "dashed", alpha = 0.45, linewidth = pi_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = pred_upr), linetype = "dashed", alpha = 0.45, linewidth = pi_bound_size, show.legend = FALSE)
    }
    
    if (isTRUE(fit_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.12, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE)
    }
    
    p <- p + ggplot2::geom_line(linewidth = line_size_num)
    
    # Endpoint labels attached directly to each line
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
    g1 <- splitVars[1]
    g1IsFactor <- is.factor(obsData[[g1]])
    plotData[[g1]] <- factor(plotData[[g1]])
    if (g1IsFactor) {
      obsData[[g1]] <- factor(obsData[[g1]], levels = levels(plotData[[g1]]))
    }
    
    p <- ggplot2::ggplot(plotData, ggplot2::aes(x = .data[[xVar]], y = fit, color = .data[[g1]], fill = .data[[g1]]))
    
    if (g1IsFactor) {
      p <- p + ggplot2::geom_point(
        data = obsData,
        ggplot2::aes(x = .data[[xVar]], y = .data[[dep]], color = .data[[g1]]),
        alpha = 0.55, size = point_size_num, inherit.aes = FALSE
      )
    } else {
      p <- p + ggplot2::geom_point(
        data = obsData,
        ggplot2::aes(x = .data[[xVar]], y = .data[[dep]]),
        color = "#555555", alpha = 0.55, size = point_size_num, inherit.aes = FALSE
      )
    }
    
    if (isTRUE(fit_pred_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = pred_lwr, ymax = pred_upr), alpha = 0.07, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = pred_lwr), linetype = "dashed", alpha = 0.45, linewidth = pi_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = pred_upr), linetype = "dashed", alpha = 0.45, linewidth = pi_bound_size, show.legend = FALSE)
    }
    
    if (isTRUE(fit_int_yn)) {
      p <- p +
        ggplot2::geom_ribbon(ggplot2::aes(ymin = lwr, ymax = upr), alpha = 0.12, color = NA, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = lwr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE) +
        ggplot2::geom_line(ggplot2::aes(y = upr), linetype = "dashed", alpha = 0.65, linewidth = ci_bound_size, show.legend = FALSE)
    }
    
    p <- p + ggplot2::geom_line(linewidth = line_size_num)
    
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
  
  # 5. Configure axis increments (and right-hand padding when collapseyn = TRUE)
  x_breaks <- ggplot2::waiver()
  if (!is.null(x_inc_num)) {
    x_breaks <- function(limits) {
      if (any(!is.finite(limits))) return(ggplot2::waiver())
      scales::breaks_width(x_inc_num)(limits)
    }
  }
  x_expand <- if (use_collapse) ggplot2::expansion(mult = c(0.05, 0.35)) else ggplot2::waiver()
  p <- p + ggplot2::scale_x_continuous(breaks = x_breaks, expand = x_expand)
  
  y_breaks <- ggplot2::waiver()
  if (!is.null(y_inc_num)) {
    y_breaks <- function(limits) {
      if (any(!is.finite(limits))) return(ggplot2::waiver())
      scales::breaks_width(y_inc_num)(limits)
    }
  }
  p <- p + ggplot2::scale_y_continuous(breaks = y_breaks)
  
  if (use_collapse) {
    p <- p + ggplot2::coord_cartesian(clip = "off")
  }
  
  # 6. Apply labels and Jamovi Default clean white/classic theme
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