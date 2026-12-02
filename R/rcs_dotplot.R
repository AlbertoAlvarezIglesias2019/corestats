#' @title Create a Dot Plot for Continuous Data
#'
#' @description Generates simple, grouped, color-filled, flipped, and faceted dot plots
#'   using \code{ggplot2}. Designed to align with jamovi \code{.a.yaml} options, the
#'   function uses a base R data preparation layer to prevent non-standard evaluation
#'   (NSE) errors, safely coerces string/numeric inputs, dynamically scales dot
#'   binwidth, and supports log10 transformations and explicit missing-category handling.
#'
#' @param data A data frame containing the observations to plot.
#' @param y_axis Character string giving the column name of the continuous outcome
#'   variable to plot (maps to \emph{Outcome} in jamovi). Must be specified.
#' @param group_by Character string giving the column name of the optional categorical
#'   variable used to separate dot plots along the categorical axis (maps to
#'   \emph{Group by} in jamovi). Defaults to \code{NULL}.
#' @param color_by Character string giving the column name of the optional categorical
#'   variable used to color/fill the dots (maps to \emph{Color by} in jamovi).
#'   Defaults to \code{NULL}.
#' @param panel_by Character string giving the column name of the optional categorical
#'   variable used to split the chart into subplot panels via \code{facet_wrap()}
#'   (maps to \emph{Panel by} in jamovi). Defaults to \code{NULL}.
#' @param miss_yn Logical. If \code{TRUE}, \code{NA} values in \code{group_by},
#'   \code{color_by}, and \code{panel_by} are retained as an explicit factor level
#'   labeled by \code{miss_text} (rows with \code{NA} in the continuous \code{y_axis}
#'   variable are still omitted). If \code{FALSE} (default), rows with \code{NA} in
#'   any selected plotting variable are omitted.
#' @param log_yn Logical. If \code{TRUE}, filters out non-positive values
#'   (\code{y_axis <= 0}) and applies a \code{log10} transformation to the continuous
#'   axis. Defaults to \code{FALSE}.
#' @param flip_yn Logical. If \code{TRUE}, flips Cartesian coordinates via
#'   \code{coord_flip()} so the continuous outcome runs vertically. Defaults to
#'   \code{FALSE}.
#' @param dot_size Character string or positive number controlling dot binwidth
#'   relative to the data range. Supports jamovi codes \code{"ps"} / \code{"small"}
#'   (range / 40), \code{"pm"} / \code{"medium"} (range / 30, default), \code{"pl"} /
#'   \code{"large"} (range / 20), or a custom numeric divisor.
#' @param legend_pos Character string specifying legend placement when \code{color_by}
#'   is specified: \code{"right"} (default), \code{"left"}, \code{"top"},
#'   \code{"bottom"}, or \code{"none"}.
#' @param font_size Numeric or character string convertible to a positive number for
#'   the base theme font size in points. Defaults to \code{"20"}.
#' @param main_title Character string for the centered plot title. Defaults to \code{NULL}.
#' @param main_subtitle Character string for the centered plot subtitle. Defaults to
#'   \code{NULL}.
#' @param outcome_text Character string overriding the continuous axis label
#'   (prefixed with \code{"log (...)"} when \code{log_yn = TRUE}). Defaults to
#'   \code{y_axis}.
#' @param groupby_text Character string overriding the categorical axis label when
#'   \code{group_by} is specified. Defaults to \code{group_by}.
#' @param colorby_text Character string overriding the legend title when \code{color_by}
#'   is specified. Defaults to \code{color_by}.
#' @param panelby_text Character string overriding the variable name shown in the
#'   \code{"Paneled by: ..."} caption when \code{panel_by} is active. Defaults to
#'   \code{panel_by}.
#' @param miss_text Character string used to label missing values in categorical
#'   variables when \code{miss_yn = TRUE}. Defaults to \code{"(Unknown)"}.
#'
#' @return A \code{ggplot} object, or \code{NULL} (with a diagnostic message) if
#'   \code{y_axis} is missing, non-numeric, or no valid rows remain after filtering.
#'
#' @details
#' \itemize{
#'   \item \strong{Dependencies:} Relies solely on \code{ggplot2} and base R (no
#'     \code{dplyr} or \code{tidyverse} imports).
#'   \item \strong{Dot Binwidth Scaling:} Binwidth is dynamically calculated as
#'     \code{diff(range(y)) / divisor} after missing-value filtering and any
#'     \code{log10} transformation, ensuring dots remain legible on log scales.
#'   \item \strong{Categorical Stacking:} When \code{group_by} is specified,
#'     \code{geom_dotplot(binaxis = "x", stackdir = "up")} stacks dots cleanly
#'     along each group level.
#' }
#'
#' @seealso \code{\link{rcs_histogram}}, \code{\link{rcs_densityplot}}, \code{\link{rcs_barchart}}
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' set.seed(42)
#' data_sim <- data.frame(
#'   Value = rnorm(120, mean = 10, sd = 2),
#'   Group = factor(sample(c("Control", "Treatment"), 120, replace = TRUE)),
#'   Color = factor(sample(c("Low", "High"), 120, replace = TRUE)),
#'   Panel = factor(sample(c("Site 1", "Site 2"), 120, replace = TRUE))
#' )
#'
#' # 1. Simple Dot Plot
#' rcs_dotplot(
#'   data = data_sim,
#'   y_axis = "Value",
#'   main_title = "Distribution of Measured Values"
#' )
#'
#' # 2. Grouped and Colored Dot Plot (Flipped)
#' rcs_dotplot(
#'   data = data_sim,
#'   y_axis = "Value",
#'   group_by = "Group",
#'   color_by = "Color",
#'   flip_yn = TRUE,
#'   dot_size = "pm",
#'   outcome_text = "Measured Value",
#'   groupby_text = "Study Arm",
#'   colorby_text = "Dose Level",
#'   legend_pos = "bottom"
#' )
#'
#' # 3. Faceted Dot Plot with Missing Categories Retained
#' data_sim$Group[c(1, 5, 12)] <- NA
#' rcs_dotplot(
#'   data = data_sim,
#'   y_axis = "Value",
#'   group_by = "Group",
#'   panel_by = "Panel",
#'   miss_yn = TRUE,
#'   miss_text = "Not Recorded",
#'   panelby_text = "Study Site"
#' )
#'
#' # 4. Log10-Transformed Dot Plot
#' data_sim$Value_Pos <- exp(rnorm(120, mean = 2, sd = 0.8))
#' rcs_dotplot(
#'   data = data_sim,
#'   y_axis = "Value_Pos",
#'   group_by = "Group",
#'   log_yn = TRUE,
#'   outcome_text = "Biomarker Concentration"
#' )
#' }
#'
#' @export
rcs_dotplot <- function(data,
                        y_axis,
                        group_by = NULL,
                        color_by = NULL,
                        panel_by = NULL,
                        miss_yn = FALSE,
                        log_yn = FALSE,
                        flip_yn = FALSE,
                        dot_size = "pm",
                        legend_pos = "right",
                        font_size = "20",
                        main_title = NULL,
                        main_subtitle = NULL,
                        outcome_text = NULL,
                        groupby_text = NULL,
                        colorby_text = NULL,
                        panelby_text = NULL,
                        miss_text = "(Unknown)") {
  
  # Input validation
  if (is.null(y_axis) || y_axis == "") {
    message("Cannot create plot: 'y_axis' must be specified.")
    return(NULL)
  }
  
  # Helper inline functions for safe type conversion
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
  
  # Size conversion & safety fallbacks
  font_size <- honest_numeric(font_size, default = 20) + 6
  if (font_size == 0) font_size <- 20
  
  # Resolve dot size divisor (supports jamovi codes, words, or numeric values)
  dot_divisor <- 30
  if (!is.null(dot_size)) {
    ds_chr <- tolower(as.character(dot_size))
    if (ds_chr %in% c("ps", "small")) {
      dot_divisor <- 40
    } else if (ds_chr %in% c("pm", "medium")) {
      dot_divisor <- 30
    } else if (ds_chr %in% c("pl", "large")) {
      dot_divisor <- 20
    } else {
      dot_divisor <- honest_numeric(dot_size, default = 30)
    }
  }
  
  # Labels and theme text fallbacks
  main_title    <- honest_text(main_title, "")
  main_subtitle <- honest_text(main_subtitle, "")
  outcome_text  <- honest_text(outcome_text, y_axis)
  groupby_text  <- if (!is.null(group_by)) honest_text(groupby_text, group_by) else NULL
  colorby_text  <- if (!is.null(color_by)) honest_text(colorby_text, color_by) else ""
  panelbyt      <- if (!is.null(panel_by)) honest_text(panelby_text, panel_by) else ""
  miss_text     <- honest_text(miss_text, "(Unknown)")
  legend_pos    <- honest_text(legend_pos, "right")
  
  # CRASH-PROOF BASE DATA PREPARATION LAYER
  keep_names <- unlist(list(
    y_axis   = y_axis,
    group_by = group_by,
    color_by = color_by,
    panel_by = panel_by
  ))
  indat <- as.data.frame(data)[, keep_names, drop = FALSE]
  
  new_names <- "y_axis_VAR"
  if (!is.null(group_by)) new_names <- c(new_names, "group_by_VAR")
  if (!is.null(color_by)) new_names <- c(new_names, "color_by_VAR")
  if (!is.null(panel_by)) new_names <- c(new_names, "panel_by_VAR")
  colnames(indat) <- new_names
  
  # Ensure continuous outcome variable is numeric
  indat$y_axis_VAR <- suppressWarnings(as.numeric(as.character(indat$y_axis_VAR)))
  
  # Deal with missing values
  cat_cols <- intersect(c("group_by_VAR", "color_by_VAR", "panel_by_VAR"), colnames(indat))
  if (!isTRUE(miss_yn)) {
    indat <- stats::na.omit(indat)
  } else {
    # Continuous y_axis cannot take a text label; always drop rows where y_axis is NA
    indat <- indat[!is.na(indat$y_axis_VAR), , drop = FALSE]
    
    for (col_nm in cat_cols) {
      if (is.factor(indat[[col_nm]])) {
        levels(indat[[col_nm]]) <- unique(c(levels(indat[[col_nm]]), miss_text))
      } else {
        indat[[col_nm]] <- as.character(indat[[col_nm]])
      }
      indat[[col_nm]][is.na(indat[[col_nm]])] <- miss_text
    }
  }
  
  # Enforce factor structure on categorical grouping/coloring/paneling variables
  for (col_nm in cat_cols) {
    if (!is.factor(indat[[col_nm]])) {
      indat[[col_nm]] <- factor(indat[[col_nm]])
    }
  }
  
  # Handle Log Transformation (log_yn)
  x_axis_lab <- outcome_text
  if (isTRUE(log_yn)) {
    x_axis_lab <- paste0("log (", outcome_text, ")")
    indat <- indat[indat$y_axis_VAR > 0, , drop = FALSE]
  }
  
  if (nrow(indat) == 0) {
    message("Cannot create plot: no valid non-missing observations remain.")
    return(NULL)
  }
  
  # Calculate dynamic binwidth on the valid (and optionally log10-transformed) scale
  calc_vals <- if (isTRUE(log_yn)) log10(indat$y_axis_VAR) else indat$y_axis_VAR
  data_range <- diff(range(calc_vals, na.rm = TRUE))
  bw <- if (data_range > 0) data_range / dot_divisor else 0.1
  
  # --- BUILD GGPLOT (IMMUNE TO NSE BUGS) ---
  has_group <- !is.null(group_by)
  has_color <- !is.null(color_by)
  
  if (!has_group && !has_color) {
    # Scenario 1: Single ungrouped dot plot
    fp <- ggplot2::ggplot(
      indat,
      ggplot2::aes(x = y_axis_VAR)
    ) +
      ggplot2::geom_dotplot(binwidth = bw) +
      ggplot2::scale_y_continuous(name = NULL, breaks = NULL)
    
  } else if (has_group && !has_color) {
    # Scenario 2: Grouped along Y-axis, single fill
    fp <- ggplot2::ggplot(
      indat,
      ggplot2::aes(x = y_axis_VAR, y = group_by_VAR)
    ) +
      ggplot2::geom_dotplot(binwidth = bw, binaxis = "x", stackdir = "up")
    
  } else if (has_group && has_color) {
    # Scenario 3: Grouped along Y-axis AND colored by category
    fp <- ggplot2::ggplot(
      indat,
      ggplot2::aes(x = y_axis_VAR, y = group_by_VAR, fill = color_by_VAR)
    ) +
      ggplot2::geom_dotplot(binwidth = bw, binaxis = "x", stackdir = "up") +
      ggplot2::scale_fill_discrete(name = colorby_text, drop = FALSE)
    
  } else {
    # Scenario 4: Ungrouped on Y-axis, colored by category
    fp <- ggplot2::ggplot(
      indat,
      ggplot2::aes(x = y_axis_VAR, fill = color_by_VAR)
    ) +
      ggplot2::geom_dotplot(binwidth = bw) +
      ggplot2::scale_y_continuous(name = NULL, breaks = NULL) +
      ggplot2::scale_fill_discrete(name = colorby_text, drop = FALSE)
  }
  
  # Faceting (multi-column grid layout)
  if (!is.null(panel_by)) {
    fp <- fp + ggplot2::facet_wrap(~panel_by_VAR)
  }
  
  # Log10 transformation on continuous axis
  if (isTRUE(log_yn)) {
    fp <- fp + ggplot2::scale_x_log10()
  }
  
  # Coordinate flip (vertical dot plot)
  if (isTRUE(flip_yn)) {
    fp <- fp + ggplot2::coord_flip()
  }
  
  # Labels, titles, and theme
  fp <- fp +
    ggplot2::labs(x = x_axis_lab, y = groupby_text) +
    ggplot2::theme_classic(base_size = font_size) +
    ggplot2::theme(
      text = ggplot2::element_text(size = font_size),
      legend.position = legend_pos,
      legend.key = ggplot2::element_rect(fill = NA, colour = NA)
    )
  
  if (!is.null(panel_by)) {
    fp <- fp + ggplot2::labs(caption = paste("Paneled by:", panelbyt))
  }
  
  if (main_title != "" || main_subtitle != "") {
    fp <- fp +
      ggplot2::ggtitle(
        label = if (main_title != "") main_title else NULL,
        subtitle = if (main_subtitle != "") main_subtitle else NULL
      ) +
      ggplot2::theme(
        plot.title = ggplot2::element_text(hjust = 0.5),
        plot.subtitle = ggplot2::element_text(hjust = 0.5)
      )
  }
  
  return(fp)
}