#' @title Create a Bar Chart for Categorical Data (Counts or Percentages)
#'
#' @description Generates simple, grouped (dodged or stacked), and faceted bar charts
#'   using \code{ggplot2}. Designed to align with jamovi \code{.a.yaml} options, the
#'   function pre-aggregates frequencies in base R to prevent non-standard evaluation
#'   (NSE) errors, safely coerces string/numeric inputs, and plots counts or
#'   within-group percentages with optional bar value labels.
#'
#' @param data A data frame containing the observations to plot (one row per observation
#'   when \code{input_mode = "use_variables"}).
#' @param y_axis Character string giving the column name of the primary categorical
#'   outcome variable (plotted on the X-axis when \code{group_by = NULL}, or mapped to
#'   bar fill when \code{group_by} is specified). Must be specified.
#' @param group_by Character string giving the column name of the categorical grouping
#'   variable plotted on the X-axis (maps to \emph{Group by} in jamovi). Defaults to
#'   \code{NULL} for a single-variable bar chart.
#' @param panel_by Character string giving the column name of the categorical variable
#'   used to split the chart into subplot panels via \code{facet_wrap()} (maps to
#'   \emph{Panel by} in jamovi). Defaults to \code{NULL}.
#' @param miss_yn Logical. If \code{TRUE}, \code{NA} values in \code{y_axis},
#'   \code{group_by}, and \code{panel_by} are retained as an explicit factor level
#'   labeled by \code{miss_text}. If \code{FALSE} (default), rows with \code{NA} in any
#'   selected plotting variable are omitted.
#' @param flip_yn Logical. If \code{TRUE}, applies \code{coord_flip()} to render a
#'   horizontal bar chart. Defaults to \code{FALSE}.
#' @param stacked_yn Logical. If \code{TRUE} and \code{group_by} is specified, bars are
#'   stacked (\code{position = "stack"}) with centered white value labels. If
#'   \code{FALSE} (default), bars are placed side-by-side (\code{position_dodge()}).
#' @param rotatelabels_yn Logical. If \code{TRUE}, rotates X-axis tick labels by 45
#'   degrees to prevent overlap. Defaults to \code{FALSE}.
#' @param addlabels_yn Logical. If \code{TRUE}, displays bar value labels matching the
#'   selected \code{summ_type} (raw counts when \code{summ_type = "c"}, or formatted
#'   percentages when \code{summ_type = "p"}). Defaults to \code{FALSE}.
#' @param legend_pos Character string specifying legend placement when \code{group_by}
#'   is specified: \code{"right"} (default), \code{"left"}, \code{"top"},
#'   \code{"bottom"}, or \code{"none"}.
#' @param summ_type Character string specifying the Y-axis summary metric (and bar label
#'   format when \code{addlabels_yn = TRUE}):
#'   \itemize{
#'     \item \code{"c"}: Raw counts / frequencies (default).
#'     \item \code{"p"}: Within-group percentages.
#'   }
#' @param font_size Numeric or character string convertible to a positive number for
#'   the base theme font size in points. Defaults to \code{"20"}.
#' @param fontlabel_size Numeric or character string convertible to a positive number for
#'   the bar label text size (\code{geom_text} size). Defaults to \code{"4"}.
#' @param nd_num Numeric or character string specifying the number of decimal places
#'   used when formatting percentage labels (\code{summ_type = "p"} and
#'   \code{addlabels_yn = TRUE}). Defaults to \code{"1"}.
#' @param main_title Character string for the centered plot title. Defaults to \code{NULL}.
#' @param main_subtitle Character string for the centered plot subtitle. Defaults to
#'   \code{NULL}.
#' @param outcome_text Character string overriding the X-axis label (when
#'   \code{group_by = NULL}) or the legend title (when \code{group_by} is specified).
#'   Defaults to \code{y_axis}.
#' @param groupby_text Character string overriding the X-axis label when
#'   \code{group_by} is specified. Defaults to \code{group_by}.
#' @param panelby_text Character string overriding the variable name shown in the
#'   \code{"Paneled by: ..."} caption when \code{panel_by} is active. Defaults to
#'   \code{panel_by}.
#' @param miss_text Character string used to label missing values when
#'   \code{miss_yn = TRUE}. Defaults to \code{"(Unknown)"}.
#' @param input_mode Character string indicating data input mode (\code{"use_variables"}
#'   or \code{"use_matrix"}). Reserved for jamovi UI compatibility; defaults to
#'   \code{"use_variables"}.
#' @param table_json Character string containing serialized matrix data when
#'   \code{input_mode = "use_matrix"}. Reserved for jamovi UI compatibility; defaults to
#'   \code{""}.
#'
#' @return A \code{ggplot} object, or \code{NULL} (with a diagnostic message) if
#'   \code{y_axis} is missing or no valid rows remain after missing-value filtering.
#'
#' @details
#' \itemize{
#'   \item \strong{Variable Hierarchy:} When \code{group_by = NULL}, \code{y_axis} is
#'     plotted directly on the X-axis with a uniform default bar fill and no legend.
#'     When \code{group_by} is specified, \code{group_by} defines the primary X-axis
#'     groups and \code{y_axis} defines the colored fill subgroups. \code{panel_by}
#'     splits either chart type into separate panels.
#'   \item \strong{Percentage Denominators:} When \code{summ_type = "p"}, percentages
#'     are calculated within each \code{(group_by, panel_by)} subgroup so that bars
#'     within every X-axis group and panel sum to 100\%.
#'   \item \strong{Number Formatting:} Uses \code{ndformat()} if available in the
#'     calling environment, falling back to \code{sprintf()} otherwise.
#'   \item \strong{Color Palette:} For grouped charts (\code{group_by != NULL}), uses
#'     the default \code{ggplot2} discrete color palette with \code{drop = FALSE} to
#'     preserve all outcome factor levels.
#' }
#'
#' @seealso \code{\link{rcs_piechart}}
#'
#' @examples
#' \dontrun{
#' library(ggplot2)
#'
#' data(mtcars)
#' mtcars$cyl <- factor(mtcars$cyl, labels = c("4 Cyl", "6 Cyl", "8 Cyl"))
#' mtcars$vs  <- factor(mtcars$vs, labels = c("V-Shaped", "Straight"))
#' mtcars$am  <- factor(mtcars$am, labels = c("Automatic", "Manual"))
#'
#' # 1. Simple Bar Chart (Counts on Y-axis with count labels)
#' rcs_barchart(
#'   data = mtcars,
#'   y_axis = "cyl",
#'   summ_type = "c",
#'   addlabels_yn = TRUE,
#'   main_title = "Distribution of Cylinder Counts"
#' )
#'
#' # 2. Grouped Bar Chart (Percentages on Y-axis, custom axis & legend labels)
#' rcs_barchart(
#'   data = mtcars,
#'   y_axis = "vs",
#'   group_by = "cyl",
#'   stacked_yn = FALSE,
#'   rotatelabels_yn = TRUE,
#'   summ_type = "p",
#'   addlabels_yn = FALSE,
#'   legend_pos = "bottom",
#'   outcome_text = "Engine Shape",
#'   groupby_text = "Cylinder Count",
#'   main_title = "Engine Shape Percentage by Cylinder Count"
#' )
#'
#' # 3. Stacked Percentage Bar Chart with Percentage Labels
#' rcs_barchart(
#'   data = mtcars,
#'   y_axis = "vs",
#'   group_by = "am",
#'   stacked_yn = TRUE,
#'   summ_type = "p",
#'   addlabels_yn = TRUE,
#'   nd_num = "1",
#'   fontlabel_size = "4.5",
#'   outcome_text = "Engine Shape",
#'   groupby_text = "Transmission",
#'   main_title = "Engine Shape by Transmission",
#'   main_subtitle = "Within-group percentages"
#' )
#'
#' # 4. Faceted & Horizontal Bar Chart Including Missing Values
#' mtcars_na <- mtcars
#' mtcars_na$vs[c(1, 5, 12)] <- NA
#'
#' rcs_barchart(
#'   data = mtcars_na,
#'   y_axis = "vs",
#'   group_by = "cyl",
#'   panel_by = "am",
#'   miss_yn = TRUE,
#'   miss_text = "Not Recorded",
#'   flip_yn = TRUE,
#'   summ_type = "p",
#'   addlabels_yn = TRUE,
#'   groupby_text = "Cylinders",
#'   panelby_text = "Transmission Type",
#'   main_title = "Engine Shape Across Cylinders and Transmission"
#' )
#' }
#'
#' @export
rcs_barchart <- function(data,
                         y_axis,
                         group_by = NULL,
                         panel_by = NULL,
                         miss_yn = FALSE,
                         flip_yn = FALSE,
                         stacked_yn = FALSE,
                         rotatelabels_yn = FALSE,
                         addlabels_yn = FALSE,
                         legend_pos = "right",
                         summ_type = "c",
                         font_size = "20",
                         fontlabel_size = "4",
                         nd_num = "1",
                         main_title = NULL,
                         main_subtitle = NULL,
                         outcome_text = NULL,
                         groupby_text = NULL,
                         panelby_text = NULL,
                         miss_text = "(Unknown)",
                         input_mode = "use_variables",
                         table_json = "") {
  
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
  
  fmt_num <- function(x, digits) {
    if (exists("ndformat", mode = "function")) {
      return(ndformat(x, digits))
    }
    return(sprintf(paste0("%.", digits, "f"), x))
  }
  
  # Sizes conversion & safety fallbacks
  font_size  <- honest_numeric(font_size, default = 20) + 6
  if (font_size == 0) font_size <- 20
  fontlabel_size <- honest_numeric(fontlabel_size, default = 4)
  if (fontlabel_size == 0) fontlabel_size <- 4
  nd_num     <- honest_numeric(nd_num, default = 1)
  
  # Summary type fallback ("c" = Counts, "p" = Percentages)
  summ_type <- honest_text(summ_type, "c")
  if (!summ_type %in% c("c", "p")) summ_type <- "c"
  
  # Labels and theme text fallbacks
  main_title    <- honest_text(main_title, "")
  main_subtitle <- honest_text(main_subtitle, "")
  outcome_text  <- honest_text(outcome_text, y_axis)
  groupby_text  <- if (!is.null(group_by)) honest_text(groupby_text, group_by) else ""
  miss_text     <- honest_text(miss_text, "(Unknown)")
  panelbyt      <- if (!is.null(panel_by)) honest_text(panelby_text, panel_by) else ""
  
  # CRASH-PROOF BASE DATA PREPARATION LAYER
  keep_names <- unlist(list(y_axis = y_axis, group_by = group_by, panel_by = panel_by))
  indat <- as.data.frame(data)[, keep_names, drop = FALSE]
  
  new_names <- "y_axis_VAR"
  if (!is.null(group_by)) new_names <- c(new_names, "group_by_VAR")
  if (!is.null(panel_by)) new_names <- c(new_names, "panel_by_VAR")
  colnames(indat) <- new_names
  
  # Deal with missing values and enforce factor structure
  if (!miss_yn) {
    indat <- stats::na.omit(indat)
  } else {
    for (col_nm in colnames(indat)) {
      if (is.factor(indat[[col_nm]])) {
        levels(indat[[col_nm]]) <- unique(c(levels(indat[[col_nm]]), miss_text))
      } else {
        indat[[col_nm]] <- as.character(indat[[col_nm]])
      }
      indat[[col_nm]][is.na(indat[[col_nm]])] <- miss_text
    }
  }
  
  for (col_nm in colnames(indat)) {
    if (!is.factor(indat[[col_nm]])) {
      indat[[col_nm]] <- factor(indat[[col_nm]])
    }
  }
  
  if (nrow(indat) == 0) {
    message("Cannot create plot: no non-missing observations remain.")
    return(NULL)
  }
  
  # --- SAFE AGGREGATION & GRAPH ENGINE (IMMUNE TO NSE BUGS) ---
  tbl_args <- list(y_axis_VAR = indat$y_axis_VAR)
  if (!is.null(group_by)) tbl_args$group_by_VAR <- indat$group_by_VAR
  if (!is.null(panel_by)) tbl_args$panel_by_VAR <- indat$panel_by_VAR
  
  df <- as.data.frame(do.call(table, c(tbl_args, list(useNA = "no"))))
  colnames(df)[ncol(df)] <- "value"
  df$value <- as.numeric(df$value)
  
  # Restore original factor level ordering lost by table()
  df$y_axis_VAR <- factor(df$y_axis_VAR, levels = levels(indat$y_axis_VAR))
  if (!is.null(group_by)) {
    df$group_by_VAR <- factor(df$group_by_VAR, levels = levels(indat$group_by_VAR))
  }
  if (!is.null(panel_by)) {
    df$panel_by_VAR <- factor(df$panel_by_VAR, levels = levels(indat$panel_by_VAR))
  }
  
  # Compute denominator N within each (group_by, panel_by) group
  denom_vars <- intersect(c("group_by_VAR", "panel_by_VAR"), colnames(df))
  if (length(denom_vars) == 0) {
    df$N <- sum(df$value)
  } else {
    agg_formula <- stats::as.formula(paste("value ~", paste(denom_vars, collapse = " + ")))
    totals <- stats::aggregate(agg_formula, data = df, FUN = sum)
    colnames(totals)[ncol(totals)] <- "N"
    df <- merge(df, totals, by = denom_vars, all.x = TRUE, sort = FALSE)
  }
  
  df$pct <- ifelse(df$N > 0, df$value / df$N, 0)
  
  # Choose Y-axis metric and bar labels (controlled by summ_type & addlabels_yn)
  use_percent <- identical(summ_type, "p")
  df$plot_y   <- if (use_percent) df$pct else df$value
  y_axis_lab  <- if (use_percent) "Percent" else "Counts"
  
  if (isTRUE(addlabels_yn)) {
    df$label <- if (use_percent) {
      paste0(fmt_num(df$pct * 100, nd_num), "%")
    } else {
      paste0(df$value)
    }
    df$label[df$value == 0] <- ""
  } else {
    df$label <- ""
  }
  
  # Build base ggplot (Simple vs. Grouped by group_by)
  if (is.null(group_by)) {
    fp <- ggplot2::ggplot(
      df,
      ggplot2::aes(x = y_axis_VAR, y = plot_y)
    ) +
      ggplot2::geom_bar(stat = "identity", width = 0.65) +
      ggplot2::xlab(outcome_text)
    
    if (isTRUE(addlabels_yn)) {
      fp <- fp + ggplot2::geom_text(
        ggplot2::aes(label = label),
        vjust = if (flip_yn) 0.5 else -0.3,
        hjust = if (flip_yn) -0.15 else 0.5,
        size = fontlabel_size
      )
    }
  } else {
    if (isTRUE(stacked_yn)) {
      # Filter zero-count segments so stacked labels don't overlap
      df_plot <- df[df$value > 0, , drop = FALSE]
      
      fp <- ggplot2::ggplot(
        df_plot,
        ggplot2::aes(x = group_by_VAR, y = plot_y, fill = y_axis_VAR)
      ) +
        ggplot2::geom_bar(
          stat = "identity",
          position = "stack",
          width = 0.65,
          color = "white",
          linewidth = 0.3
        ) +
        ggplot2::xlab(groupby_text)
      
      if (isTRUE(addlabels_yn)) {
        fp <- fp + ggplot2::geom_text(
          ggplot2::aes(label = label),
          position = ggplot2::position_stack(vjust = 0.5),
          color = "white",
          size = fontlabel_size
        )
      }
    } else {
      dodge_pos <- ggplot2::position_dodge(width = 0.75)
      
      fp <- ggplot2::ggplot(
        df,
        ggplot2::aes(x = group_by_VAR, y = plot_y, fill = y_axis_VAR)
      ) +
        ggplot2::geom_bar(
          stat = "identity",
          position = dodge_pos,
          width = 0.7,
          color = "white",
          linewidth = 0.3
        ) +
        ggplot2::xlab(groupby_text)
      
      if (isTRUE(addlabels_yn)) {
        fp <- fp + ggplot2::geom_text(
          ggplot2::aes(label = label),
          position = dodge_pos,
          vjust = if (flip_yn) 0.5 else -0.3,
          hjust = if (flip_yn) -0.15 else 0.5,
          size = fontlabel_size
        )
      }
    }
    
    # Default ggplot2 discrete fill palette & legend title when grouped by group_by
    fp <- fp +
      ggplot2::scale_fill_discrete(drop = FALSE) +
      ggplot2::labs(fill = outcome_text)
  }
  
  # Scale Y axis & add headroom so bar-top labels never clip
  top_expand <- if (isTRUE(addlabels_yn) && (!isTRUE(stacked_yn) || is.null(group_by))) 0.14 else 0.05
  if (use_percent) {
    fp <- fp + ggplot2::scale_y_continuous(
      labels = scales::percent_format(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0, top_expand))
    )
  } else {
    fp <- fp + ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0, top_expand))
    )
  }
  
  # Faceting (Panel by -> panel_by)
  if (!is.null(panel_by)) {
    fp <- fp + ggplot2::facet_wrap(~panel_by_VAR, scales = "free_x", ncol = 2)
  }
  
  # Flip axes
  if (isTRUE(flip_yn)) {
    fp <- fp + ggplot2::coord_flip()
  }
  
  # Labels, titles, and default ggplot2 theme
  fp <- fp +
    ggplot2::ylab(y_axis_lab) +
    ggplot2::theme(
      text = ggplot2::element_text(size = font_size),
      legend.position = legend_pos
    )
  
  if (isTRUE(rotatelabels_yn)) {
    fp <- fp + ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, vjust = 1, hjust = 1)
    )
  }
  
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
