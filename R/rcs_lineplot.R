#' @title Generate a Longitudinal / Trajectory Line Plot with Average Line Option
#'
#' @description This function generates a customizable line plot for longitudinal,
#'    repeated-measures, or ordered data, adapted to the `corestats` package
#'    conventions. It supports individual subject trajectories (`subject_id`),
#'    group coloring (`color_by`), faceting (`panel_by`), and an optional group or
#'    overall average trend line (`avg_line_yn`) with uncertainty bands.
#'
#' @param data A data frame or data.table containing the variables to plot.
#' @param y_axis A character string specifying the name of the continuous dependent
#'    variable to be plotted on the y-axis.
#' @param x_axis A character string specifying the name of the time or ordered variable
#'    to be plotted on the x-axis (numeric, Date, or factor).
#' @param subject_id An optional character string specifying the subject/unit ID variable
#'    used to connect observations belonging to the same individual. Default is `NULL`.
#' @param color_by An optional character string specifying the variable used for grouping
#'    and coloring lines and points. Default is `NULL`.
#' @param panel_by An optional character string specifying the variable used for faceting
#'    the plot into panels. Default is `NULL`.
#' @param avg_line_yn A logical value. If TRUE, overlays an average line (overall or per
#'    `color_by` group) across time points and dims individual trajectories for readability,
#'    independently of `lines_yn` and `points_yn`. Default is `FALSE`.
#' @param avg_type A character string specifying the summary statistic for the average line
#'    when `avg_line_yn = TRUE`. Must be `"mean"` or `"median"`. Default is `"mean"`.
#' @param avg_int_yn A logical value. If TRUE (and `avg_line_yn = TRUE`), adds a shaded
#'    uncertainty band (+/- 1 SE for `"mean"`, or IQR 25th–75th percentile for `"median"`)
#'    around the average line. Default is `FALSE`.
#' @param avg_points_yn A logical value. If TRUE (and `avg_line_yn = TRUE`), displays points
#'    along the average trend line independently of `points_yn`. Default is `TRUE`.
#' @param lines_yn A logical value. If TRUE, displays individual/raw lines connecting
#'    observations. Default is `TRUE`.
#' @param points_yn A logical value. If TRUE, displays individual/raw points at each
#'    observation. Default is `TRUE`.
#' @param miss_yn A logical value. If TRUE, missing values in grouping variables are
#'    labeled with `miss_text`; otherwise, rows with missing values are omitted via
#'    `na.omit()`. Default is `FALSE`.
#' @param miss_text A character string specifying the label for missing values. Default is `"NA"`.
#' @param x_axis_text An optional character string for the custom x-axis label. If NULL,
#'    `x_axis` is used. Default is `NULL`.
#' @param y_axis_text An optional character string for the custom y-axis label. If NULL,
#'    `y_axis` is used. Default is `NULL`.
#' @param y_axis_logyn A logical value. If TRUE, the y-axis is log-transformed. Default is `FALSE`.
#' @param y_inc An optional character string or numeric value for custom Y-axis step increments. Default is `NULL`.
#' @param font_size A character string or numeric value controlling the plot text font size. Default is `"14"`.
#' @param point_size A character string or numeric value controlling the point size. Default is `"2.5"`.
#' @param line_size A character string or numeric value controlling the line thickness. Default is `"1"`.
#' @param line_alpha A character string or numeric value between 0 and 1 controlling the
#'    transparency of individual lines. Default is `"0.8"`.
#' @param main_title An optional character string for the main plot title. Default is `NULL`.
#' @param main_subtitle An optional character string for the plot subtitle. Default is `NULL`.
#' @param legend_title An optional character string for the legend title. Default is `NULL`.
#' @param panelby_text An optional character string providing a custom label prefix for
#'    the facet panels. Default is `NULL`.
#' @param legend_pos A character string for the legend position. Accepts standard ggplot2
#'    positions (e.g., `"right"`, `"left"`, `"top"`, `"bottom"`, `"none"`). Default is `"right"`.
#'
#' @return A `ggplot` object, which can be printed, modified, or saved.
#'
#' @details Uses `data.table` for fast internal aggregation and `ggplot2` for rendering.
#'    When both `subject_id` and `avg_line_yn = TRUE` are specified, individual trajectories
#'    are automatically rendered thinner and semi-transparent so the bold average trend line(s)
#'    stand out clearly.
#'
#' @examples
#' # Use the built-in ChickWeight longitudinal dataset
#' data(ChickWeight)
#' ChickWeight$Time[c(10,45,67,89)]<-NA
#'
#' # 1. Individual subject trajectories over time
#' rcs_lineplot(
#'   data = ChickWeight,
#'   y_axis = "weight",
#'   x_axis = "Time",
#'   subject_id = "Chick"
#' )
#'
#' # 2. Subject trajectories colored by Diet with group average lines
#' rcs_lineplot(
#'   data = ChickWeight,
#'   y_axis = "weight",
#'   x_axis = "Time",
#'   subject_id = "Chick",
#'   color_by = "Diet",
#'   avg_line_yn = TRUE,
#'   main_title = "Chick Growth Curves by Diet",
#'   legend_title = "Diet"
#' )
#'
#' # 3. Group median lines with IQR ribbons, faceted by Diet
#' rcs_lineplot(
#'   data = ChickWeight,
#'   y_axis = "weight",
#'   x_axis = "Time",
#'   subject_id = "Chick",
#'   color_by = "Diet",
#'   panel_by = "Diet",
#'   avg_line_yn = TRUE,
#'   avg_type = "median",
#'   avg_int_yn = TRUE,
#'   points_yn = FALSE,
#'   legend_pos = "none"
#' )
#'
#' # 4. Simple aggregated mean line with custom Y-axis step increments
#' rcs_lineplot(
#'   data = ChickWeight,
#'   y_axis = "weight",
#'   x_axis = "Time",
#'   color_by = "Diet",
#'   avg_line_yn = TRUE,
#'   avg_int_yn = TRUE,
#'   y_inc = 50,
#'   x_axis_text = "Days Since Birth",
#'   y_axis_text = "Body Weight (g)"
#' )
#'
#' # 5. Individual points only + group average line & points (no individual lines)
#' rcs_lineplot(
#'   data = ChickWeight,
#'   y_axis = "weight",
#'   x_axis = "Time",
#'   subject_id = "Chick",
#'   color_by = "Diet",
#'   lines_yn = FALSE,
#'   points_yn = TRUE,
#'   avg_line_yn = TRUE,
#'   avg_points_yn = TRUE
#' )
#'
#' @export
rcs_lineplot <- function(data,
                         y_axis,
                         x_axis,
                         subject_id = NULL,
                         color_by = NULL,
                         panel_by = NULL,
                         avg_line_yn = FALSE,
                         avg_type = "mean",
                         avg_int_yn = FALSE,
                         avg_points_yn = TRUE,
                         lines_yn = TRUE,
                         points_yn = TRUE,
                         miss_yn = FALSE,
                         miss_text = "NA",
                         x_axis_text = NULL,
                         y_axis_text = NULL,
                         y_axis_logyn = FALSE,
                         y_inc = NULL,
                         font_size = "14",
                         point_size = "2.5",
                         line_size = "1",
                         line_alpha = "0.8",
                         main_title = NULL,
                         main_subtitle = NULL,
                         legend_title = NULL,
                         panelby_text = NULL,
                         legend_pos = "right") {
  
  # Input validation
  if (is.null(y_axis) || is.null(x_axis)) {
    message("Cannot create line plot: 'y_axis' and 'x_axis' must be specified.")
    return(NULL)
  }
  
  if (!avg_type %in% c("mean", "median")) avg_type <- "mean"
  
  # Safe logical coercion
  avg_line_yn   <- isTRUE(as.logical(avg_line_yn))
  avg_int_yn    <- isTRUE(as.logical(avg_int_yn))
  avg_points_yn <- isTRUE(as.logical(avg_points_yn))
  lines_yn      <- isTRUE(as.logical(lines_yn))
  points_yn     <- isTRUE(as.logical(points_yn))
  miss_yn       <- isTRUE(as.logical(miss_yn))
  y_axis_logyn  <- isTRUE(as.logical(y_axis_logyn))
  
  # Helper inline functions (consistent with rcs_scatterplot & rcs_matrixplot)
  honest_numeric <- function(val, default) {
    if (is.null(val)) return(default)
    num <- suppressWarnings(as.numeric(val))
    if (is.na(num) || num <= 0) return(default)
    return(num)
  }
  
  honest_text <- function(val, default) {
    if (is.null(val)) return(default)
    tex <- as.character(val)
    if (is.na(tex) || tex == "") return(default)
    return(tex)
  }
  
  # Sizes conversion & safety fallbacks
  font_size  <- honest_numeric(font_size, default = 14)
  point_size <- honest_numeric(point_size, default = 2.5)
  line_size  <- honest_numeric(line_size, default = 1)
  line_alpha <- min(1, honest_numeric(line_alpha, default = 0.8))
  y_inc_num  <- honest_numeric(y_inc, default = NULL)
  
  # Text fallbacks
  main_title    <- honest_text(main_title, "")
  main_subtitle <- honest_text(main_subtitle, "")
  leg_title     <- honest_text(legend_title, color_by)
  panelbyt      <- honest_text(panelby_text, panel_by)
  x_axis_text   <- honest_text(x_axis_text, x_axis)
  y_axis_text   <- honest_text(y_axis_text, y_axis)
  miss_text     <- honest_text(miss_text, "(Unknown)")
  
  # Prepare data
  indat <- data.table::as.data.table(data)
  cols <- c(
    y_axis = y_axis,
    x_axis = x_axis,
    subject_id = subject_id,
    color_by = color_by,
    panel_by = panel_by
  )
  indat <- indat[, cols, with = FALSE]
  data.table::setnames(indat, names(cols))
  
  # Ensure y_axis is numeric
  indat[, y_axis := as.numeric(y_axis)]
  
  # Treat numeric color_by with discrete grouping appropriately
  isnum_color_by <- if (!is.null(color_by)) is.numeric(indat$color_by) else FALSE
  
  # Handle missing values
  if (!miss_yn) {
    indat <- stats::na.omit(indat)
  } else {
    indat <- indat[!is.na(x_axis) & !is.na(y_axis)]
    
    if (!is.null(subject_id)) {
      if (is.factor(indat$subject_id)) {
        levels(indat$subject_id) <- unique(c(levels(indat$subject_id), miss_text))
      }
      indat[is.na(subject_id), subject_id := miss_text]
    }
    
    if (!is.null(color_by) && !isnum_color_by) {
      if (is.factor(indat$color_by)) {
        levels(indat$color_by) <- unique(c(levels(indat$color_by), miss_text))
      }
      indat[is.na(color_by), color_by := miss_text]
    }
    
    if (!is.null(panel_by)) {
      if (is.factor(indat$panel_by)) {
        levels(indat$panel_by) <- unique(c(levels(indat$panel_by), miss_text))
      }
      indat[is.na(panel_by), panel_by := miss_text]
    }
  }
  
  # Sort chronologically/sequentially along x_axis so lines connect in order
  if (!is.null(subject_id)) {
    data.table::setorder(indat, subject_id, x_axis)
  } else {
    data.table::setorder(indat, x_axis)
  }
  
  # Determine effective styling for individual layers when average line is active
  has_indiv_layer <- !is.null(subject_id) || !avg_line_yn
  indiv_alpha <- if (avg_line_yn && !is.null(subject_id)) min(line_alpha, 0.35) else line_alpha
  indiv_width <- if (avg_line_yn && !is.null(subject_id)) line_size * 0.65 else line_size
  
  # Initialize base ggplot with geom_blank() so axes never fail if all layers are off
  fp <- ggplot2::ggplot(indat, ggplot2::aes(x = x_axis, y = y_axis)) +
    ggplot2::geom_blank()
  
  # 1. Individual / raw trajectories (controlled strictly by lines_yn and points_yn)
  if (has_indiv_layer) {
    if (!is.null(subject_id) && !is.null(color_by)) {
      if (lines_yn) {
        fp <- fp + ggplot2::geom_line(
          ggplot2::aes(group = subject_id, colour = color_by),
          linewidth = indiv_width,
          alpha = indiv_alpha
        )
      }
      if (points_yn) {
        fp <- fp + ggplot2::geom_point(
          ggplot2::aes(colour = color_by),
          size = if (avg_line_yn) point_size * 0.7 else point_size,
          alpha = indiv_alpha
        )
      }
    } else if (!is.null(subject_id)) {
      if (lines_yn) {
        fp <- fp + ggplot2::geom_line(
          ggplot2::aes(group = subject_id),
          colour = "#475569",
          linewidth = indiv_width,
          alpha = indiv_alpha
        )
      }
      if (points_yn) {
        fp <- fp + ggplot2::geom_point(
          colour = "#475569",
          size = if (avg_line_yn) point_size * 0.7 else point_size,
          alpha = indiv_alpha
        )
      }
    } else if (!is.null(color_by) && !isnum_color_by) {
      if (lines_yn) {
        fp <- fp + ggplot2::geom_line(
          ggplot2::aes(group = color_by, colour = color_by),
          linewidth = indiv_width,
          alpha = indiv_alpha
        )
      }
      if (points_yn) {
        fp <- fp + ggplot2::geom_point(
          ggplot2::aes(colour = color_by),
          size = point_size,
          alpha = indiv_alpha
        )
      }
    } else {
      if (lines_yn) {
        fp <- fp + ggplot2::geom_line(
          ggplot2::aes(group = 1),
          linewidth = indiv_width,
          alpha = indiv_alpha
        )
      }
      if (points_yn) {
        if (!is.null(color_by)) {
          fp <- fp + ggplot2::geom_point(ggplot2::aes(colour = color_by), size = point_size, alpha = indiv_alpha)
        } else {
          fp <- fp + ggplot2::geom_point(size = point_size, alpha = indiv_alpha)
        }
      }
    }
  }
  
  # 2. Average line & average points overlay (independent of lines_yn and points_yn)
  if (avg_line_yn && nrow(indat) > 0) {
    grp_cols <- c("x_axis")
    if (!is.null(color_by) && !isnum_color_by) grp_cols <- c(grp_cols, "color_by")
    if (!is.null(panel_by)) grp_cols <- c(grp_cols, "panel_by")
    
    if (avg_type == "mean") {
      avg_dt <- indat[, .(
        y_avg = mean(y_axis, na.rm = TRUE),
        y_se  = stats::sd(y_axis, na.rm = TRUE) / sqrt(.N)
      ), by = grp_cols]
      avg_dt[is.na(y_se), y_se := 0]
      avg_dt[, `:=`(y_low = y_avg - y_se, y_high = y_avg + y_se)]
    } else {
      avg_dt <- indat[, .(
        y_avg  = stats::median(y_axis, na.rm = TRUE),
        y_low  = stats::quantile(y_axis, probs = 0.25, na.rm = TRUE),
        y_high = stats::quantile(y_axis, probs = 0.75, na.rm = TRUE)
      ), by = grp_cols]
    }
    
    data.table::setorder(avg_dt, x_axis)
    avg_width <- line_size * 1.6
    
    if (!is.null(color_by) && !isnum_color_by) {
      if (avg_int_yn) {
        fp <- fp + ggplot2::geom_ribbon(
          data = avg_dt,
          ggplot2::aes(x = x_axis, ymin = y_low, ymax = y_high, fill = color_by, group = color_by),
          alpha = 0.2,
          inherit.aes = FALSE
        )
      }
      fp <- fp + ggplot2::geom_line(
        data = avg_dt,
        ggplot2::aes(x = x_axis, y = y_avg, colour = color_by, group = color_by),
        linewidth = avg_width,
        inherit.aes = FALSE
      )
      if (avg_points_yn) {
        fp <- fp + ggplot2::geom_point(
          data = avg_dt,
          ggplot2::aes(x = x_axis, y = y_avg, colour = color_by),
          size = point_size * 1.25,
          inherit.aes = FALSE
        )
      }
    } else {
      avg_col <- "#1D4ED8"
      if (avg_int_yn) {
        fp <- fp + ggplot2::geom_ribbon(
          data = avg_dt,
          ggplot2::aes(x = x_axis, ymin = y_low, ymax = y_high, group = 1),
          fill = avg_col,
          alpha = 0.2,
          inherit.aes = FALSE
        )
      }
      fp <- fp + ggplot2::geom_line(
        data = avg_dt,
        ggplot2::aes(x = x_axis, y = y_avg, group = 1),
        colour = avg_col,
        linewidth = avg_width,
        inherit.aes = FALSE
      )
      if (avg_points_yn) {
        fp <- fp + ggplot2::geom_point(
          data = avg_dt,
          ggplot2::aes(x = x_axis, y = y_avg),
          colour = avg_col,
          size = point_size * 1.25,
          inherit.aes = FALSE
        )
      }
    }
  }
  
  # Y-axis scale configuration (optional log transform & custom step increments)
  y_trans <- if (y_axis_logyn) "log" else "identity"
  
  y_breaks <- ggplot2::waiver()
  if (!is.null(y_inc_num)) {
    y_breaks <- function(limits) {
      if (any(!is.finite(limits))) return(ggplot2::waiver())
      scales::breaks_width(y_inc_num)(limits)
    }
  }
  
  fp <- fp + ggplot2::scale_y_continuous(trans = y_trans, breaks = y_breaks)
  
  # Labels and theme
  fp <- fp + ggplot2::labs(
    x = x_axis_text,
    y = y_axis_text,
    colour = leg_title,
    fill = leg_title
  )
  
  if (main_title != "") {
    fp <- fp + ggplot2::ggtitle(main_title, subtitle = main_subtitle)
  }
  
  fp <- fp + ggplot2::theme_bw(base_size = font_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = ggplot2::element_text(hjust = 0.5),
      legend.position = legend_pos
    )
  
  # Optional faceting
  if (!is.null(panel_by)) {
    fp <- fp + ggplot2::facet_wrap(~panel_by, labeller = function(labels) {
      names(labels) <- panelbyt
      ggplot2::label_both(labels)
    })
  }
  
  return(fp)
}