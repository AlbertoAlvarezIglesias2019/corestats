#' @title Create a Density Plot for Continuous Data
#'
#' @description Generates simple, grouped (overlaid), and faceted kernel density plots
#'   using \code{ggplot2}. Designed to align with jamovi \code{.a.yaml} options, the
#'   function uses a base R data preparation layer to prevent non-standard evaluation
#'   (NSE) errors, safely coerces string/numeric inputs, and supports log10
#'   transformations and explicit missing-category handling.
#'
#' @param data A data frame containing the observations to plot.
#' @param y_axis Character string giving the column name of the continuous outcome
#'   variable to plot along the X-axis (maps to \emph{Outcome} in jamovi). Must be
#'   specified.
#' @param group_by Character string giving the column name of the optional categorical
#'   variable used to group the density curves via fill and outline color (maps to
#'   \emph{Group by} in jamovi). Defaults to \code{NULL} for a single ungrouped density
#'   curve.
#' @param panel_by Character string giving the column name of the optional categorical
#'   variable used to split the chart into subplot panels via \code{facet_wrap()}
#'   (maps to \emph{Panel by} in jamovi). Defaults to \code{NULL}.
#' @param miss_yn Logical. If \code{TRUE}, \code{NA} values in \code{group_by} and
#'   \code{panel_by} are retained as an explicit factor level labeled by
#'   \code{miss_text} (rows with \code{NA} in the continuous \code{y_axis} variable are
#'   still omitted). If \code{FALSE} (default), rows with \code{NA} in any selected
#'   plotting variable are omitted.
#' @param log_yn Logical. If \code{TRUE}, filters out non-positive values
#'   (\code{y_axis <= 0}) and applies a \code{log10} transformation to the X-axis.
#'   Defaults to \code{FALSE}.
#' @param legend_pos Character string specifying legend placement when \code{group_by}
#'   is specified: \code{"right"} (default), \code{"left"}, \code{"top"},
#'   \code{"bottom"}, or \code{"none"}.
#' @param font_size Numeric or character string convertible to a positive number for
#'   the base theme font size in points. Defaults to \code{"20"}.
#' @param main_title Character string for the centered plot title. Defaults to \code{NULL}.
#' @param main_subtitle Character string for the centered plot subtitle. Defaults to
#'   \code{NULL}.
#' @param outcome_text Character string overriding the X-axis label (prefixed with
#'   \code{"log (...)"} when \code{log_yn = TRUE}). Defaults to \code{y_axis}.
#' @param groupby_text Character string overriding the legend title when \code{group_by}
#'   is specified. Defaults to \code{group_by}.
#' @param panelby_text Character string overriding the variable name shown in the
#'   \code{"Paneled by: ..."} caption when \code{panel_by} is active. Defaults to
#'   \code{panel_by}.
#' @param miss_text Character string used to label missing values in \code{group_by}
#'   and \code{panel_by} when \code{miss_yn = TRUE}. Defaults to \code{"(Unknown)"}.
#'
#' @return A \code{ggplot} object, or \code{NULL} (with a diagnostic message) if
#'   \code{y_axis} is missing, non-numeric, or no valid rows remain after filtering.
#'
#' @details
#' \itemize{
#'   \item \strong{Dependencies:} Relies solely on \code{ggplot2} and base R (no
#'     \code{tidyverse}, \code{ggridges}, or \code{scales} imports).
#'   \item \strong{Y-Axis Metric:} Displays kernel density estimates using
#'     \code{ggplot2::geom_density()}.
#'   \item \strong{Log Transformation:} When \code{log_yn = TRUE}, rows with
#'     \code{y_axis <= 0} are dropped prior to plotting and \code{scale_x_log10()} is
#'     applied.
#' }
#'
#' @seealso \code{\link{rcs_histogram}}, \code{\link{rcs_barchart}}
#' @importFrom stats na.omit
#' @importFrom ggplot2 ggplot aes geom_density scale_fill_discrete scale_color_discrete
#'   scale_y_continuous expansion facet_wrap scale_x_log10 labs theme_classic theme
#'   element_text element_rect ggtitle
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' set.seed(42)
#' data_sim <- data.frame(
#'   Value = rnorm(200, mean = 10, sd = 2),
#'   Group = factor(sample(c("A", "B", "C"), 200, replace = TRUE)),
#'   Panel = factor(sample(c("X", "Y"), 200, replace = TRUE))
#' )
#'
#' # 1. Simple Density Plot
#' rcs_densityplot(
#'   data = data_sim,
#'   y_axis = "Value",
#'   main_title = "Distribution of Measured Values"
#' )
#'
#' # 2. Grouped Density Plot
#' rcs_densityplot(
#'   data = data_sim,
#'   y_axis = "Value",
#'   group_by = "Group",
#'   outcome_text = "Measured Value",
#'   groupby_text = "Study Group",
#'   legend_pos = "bottom"
#' )
#'
#' # 3. Faceted Density Plot with Missing Categories Retained
#' data_sim$Group[c(1, 5, 12)] <- NA
#' rcs_densityplot(
#'   data = data_sim,
#'   y_axis = "Value",
#'   group_by = "Group",
#'   panel_by = "Panel",
#'   miss_yn = TRUE,
#'   miss_text = "Not Recorded",
#'   panelby_text = "Subgroup Panel"
#' )
#'
#' # 4. Log10-Transformed Density Plot
#' data_sim$Value_Pos <- abs(data_sim$Value) + 0.1
#' rcs_densityplot(
#'   data = data_sim,
#'   y_axis = "Value_Pos",
#'   group_by = "Group",
#'   log_yn = TRUE,
#'   outcome_text = "Measured Value"
#' )
#' }
#'
#' @export
rcs_densityplot <- function(data,
                            y_axis,
                            group_by = NULL,
                            panel_by = NULL,
                            miss_yn = FALSE,
                            log_yn = FALSE,
                            legend_pos = "right",
                            font_size = "20",
                            main_title = NULL,
                            main_subtitle = NULL,
                            outcome_text = NULL,
                            groupby_text = NULL,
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
    if (is.na(num) || num < 0) return(default)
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
  
  # Labels and theme text fallbacks
  main_title    <- honest_text(main_title, "")
  main_subtitle <- honest_text(main_subtitle, "")
  outcome_text  <- honest_text(outcome_text, y_axis)
  groupby_text  <- if (!is.null(group_by)) honest_text(groupby_text, group_by) else ""
  panelbyt      <- if (!is.null(panel_by)) honest_text(panelby_text, panel_by) else ""
  miss_text     <- honest_text(miss_text, "(Unknown)")
  legend_pos    <- honest_text(legend_pos, "right")
  
  # CRASH-PROOF BASE DATA PREPARATION LAYER
  keep_names <- unlist(list(y_axis = y_axis, group_by = group_by, panel_by = panel_by))
  indat <- as.data.frame(data)[, keep_names, drop = FALSE]
  
  new_names <- "y_axis_VAR"
  if (!is.null(group_by)) new_names <- c(new_names, "group_by_VAR")
  if (!is.null(panel_by)) new_names <- c(new_names, "panel_by_VAR")
  colnames(indat) <- new_names
  
  # Ensure continuous outcome variable is numeric
  indat$y_axis_VAR <- suppressWarnings(as.numeric(as.character(indat$y_axis_VAR)))
  
  # Deal with missing values
  if (!isTRUE(miss_yn)) {
    indat <- stats::na.omit(indat)
  } else {
    # Continuous y_axis cannot take a text label; always drop rows where y_axis is NA
    indat <- indat[!is.na(indat$y_axis_VAR), , drop = FALSE]
    
    cat_cols <- intersect(c("group_by_VAR", "panel_by_VAR"), colnames(indat))
    for (col_nm in cat_cols) {
      if (is.factor(indat[[col_nm]])) {
        levels(indat[[col_nm]]) <- unique(c(levels(indat[[col_nm]]), miss_text))
      } else {
        indat[[col_nm]] <- as.character(indat[[col_nm]])
      }
      indat[[col_nm]][is.na(indat[[col_nm]])] <- miss_text
    }
  }
  
  # Enforce factor structure on categorical grouping/paneling variables
  cat_cols <- intersect(c("group_by_VAR", "panel_by_VAR"), colnames(indat))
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
  
  # --- BUILD GGPLOT (IMMUNE TO NSE BUGS) ---
  if (is.null(group_by)) {
    fp <- ggplot2::ggplot(
      indat,
      ggplot2::aes(x = y_axis_VAR)
    ) +
      ggplot2::geom_density(
        fill = "#595959",
        color = "#262626",
        alpha = 0.5,
        linewidth = 0.8
      )
  } else {
    fp <- ggplot2::ggplot(
      indat,
      ggplot2::aes(
        x = y_axis_VAR,
        fill = group_by_VAR,
        color = group_by_VAR
      )
    ) +
      ggplot2::geom_density(
        alpha = 0.4,
        linewidth = 0.8
      ) +
      ggplot2::scale_fill_discrete(name = groupby_text, drop = FALSE) +
      ggplot2::scale_color_discrete(name = groupby_text, drop = FALSE)
  }
  
  # Remove bottom padding under density curve
  fp <- fp +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0, 0.05))
    )
  
  # Faceting (multi-column grid layout)
  if (!is.null(panel_by)) {
    fp <- fp + ggplot2::facet_wrap(~panel_by_VAR)
  }
  
  # Log10 transformation on X-axis scale
  if (isTRUE(log_yn)) {
    fp <- fp + ggplot2::scale_x_log10()
  }
  
  # Labels, titles, and theme
  fp <- fp +
    ggplot2::labs(x = x_axis_lab, y = "Density") +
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