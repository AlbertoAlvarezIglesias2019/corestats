#' @title Generate a Customizable Pie Chart with Optional Multi-Variable Faceting and Slice Labels
#'
#' @description Generates a standalone `ggplot2` pie chart (using `coord_polar("y")` and the
#'   `RColorBrewer` `"Set1"` palette) displaying category counts and/or percentages for a
#'   categorical outcome variable (`y_axis`). Supports optional faceting across one or more
#'   grouping variables (`panel_by`) ordered via `expand.grid()`, automatic grid-column
#'   selection (`ncol = NULL`), explicit missing-value category handling (`miss_yn`),
#'   customizable slice annotations (`summ_type`), and flexible typography and layout controls.
#'
#' @param data A `data.frame`, `tibble`, `data.table`, or named `list` containing the variables to plot.
#' @param y_axis A character string specifying the column name of the categorical outcome
#'   variable to display as pie slices.
#' @param panel_by An optional character string or character vector of grouping variable names
#'   used to split the pie chart into faceted panels across all observed level combinations
#'   (ordered via `expand.grid()`). Default is `NULL`.
#' @param miss_yn A logical value. If `FALSE` (default), rows with `NA` in `y_axis` or any
#'   `panel_by` variable are removed via `stats::na.omit()`. If `TRUE`, `NA` values are retained
#'   as an explicit category labeled with `miss_text`.
#' @param miss_text A character string label assigned to missing (`NA`) values when
#'   `miss_yn = TRUE`. Default is `"NA"` (falls back to `"(Unknown)"` if `NULL` or `""`).
#' @param outcome_text An optional character string for the legend (`fill`) title. If `NULL`,
#'   `y_axis` is used. Default is `NULL`.
#' @param font_size A character string or numeric value controlling the base text font size.
#'   Default is `"20"` (falls back to `14` if invalid).
#' @param point_size A character string or numeric value controlling the text size of labels
#'   drawn inside pie slices. Default is `"4"` (falls back to `2.5` if invalid).
#' @param main_title An optional character string for the centered main plot title. Default is `NULL`.
#' @param main_subtitle An optional character string for the centered plot subtitle. Default is `NULL`.
#' @param panelby_text An optional character string for the caption text (`"Paneled by: ..."`)
#'   displayed when `panel_by` is specified. If `NULL`, the `panel_by` variable names joined by
#'   `", "` are used. Default is `NULL`.
#' @param legend_pos A character string specifying the legend position (e.g., `"right"`, `"left"`,
#'   `"top"`, `"bottom"`, `"none"`). Default is `"right"`.
#' @param summ_type A character string specifying the slice label format:
#'   `"n"` (no slice labels, default), `"c"` (counts only), `"p"` (percentages only), or
#'   `"pc"` (percentages and counts, e.g., `"43.75% (14)"`).
#' @param nd_num A character string or numeric value specifying the number of decimal places
#'   for percentage slice labels (formatted via `ndformat()`). Default is `"2"` (falls back to
#'   `0` if invalid).
#' @param ncol An optional positive integer (or numeric string) specifying the number of columns in
#'   `ggplot2::facet_wrap()` when `panel_by` is provided. If `NULL` (default), the number of
#'   columns is chosen automatically from the number of `panel_by` variables and their level
#'   counts (e.g., up to 3 panels in a single row, a 2x2 grid for 4 panels, or matching the
#'   first variable's level count when two `panel_by` variables are supplied).
#'
#' @return A `ggplot` object displaying the pie chart (or faceted pie charts), or `NULL` if
#'   `y_axis` is not specified or no valid observations remain.
#'
#' @examples
#' mtcars_df <- mtcars
#' mtcars_df$cyl <- factor(mtcars_df$cyl, labels = c("4 Cyl", "6 Cyl", "8 Cyl"))
#' mtcars_df$am  <- factor(mtcars_df$am, labels = c("Automatic", "Manual"))
#' mtcars_df$vs  <- factor(mtcars_df$vs, labels = c("V-shaped", "Straight"))
#'
#' # Example 1: Single pie chart with percentage and count slice labels
#' rcs_piechart(
#'   data = mtcars_df,
#'   y_axis = "cyl",
#'   outcome_text = "Cylinders",
#'   main_title = "Distribution of Engine Cylinders",
#'   summ_type = "pc",
#'   nd_num = "1"
#' )
#'
#' # Example 2: Pie chart paneled by a single grouping variable (auto ncol = 2)
#' rcs_piechart(
#'   data = mtcars_df,
#'   y_axis = "cyl",
#'   panel_by = "am",
#'   outcome_text = "Cylinders",
#'   panelby_text = "Transmission",
#'   summ_type = "p",
#'   nd_num = "1"
#' )
#'
#' # Example 3: Pie chart paneled across combinations of two variables (auto 2x2 layout)
#' rcs_piechart(
#'   data = mtcars_df,
#'   y_axis = "cyl",
#'   panel_by = c("am", "vs"),
#'   outcome_text = "Cylinders",
#'   main_title = "Cylinders by Transmission and Engine Shape",
#'   summ_type = "pc",
#'   nd_num = "1"
#' )
#'
#' @export
rcs_piechart <- function(data,
                         y_axis,
                         panel_by = NULL,
                         miss_yn = FALSE,
                         miss_text = "NA",
                         outcome_text = NULL,
                         font_size = "20",
                         point_size = "4",
                         main_title = NULL,
                         main_subtitle = NULL,
                         panelby_text = NULL,
                         legend_pos = "right",
                         summ_type = "n",
                         nd_num = "2",
                         ncol = NULL) {
  
  # Input validation
  if (is.null(y_axis)) {
    message("Cannot create plot: 'y_axis' must be specified.")
    return(NULL)
  }
  
  # Normalize panel_by (supports NULL, single string, or character vector of variables)
  if (!is.null(panel_by)) {
    panel_by <- as.character(panel_by)
    panel_by <- panel_by[!is.na(panel_by) & nzchar(panel_by)]
    if (length(panel_by) == 0L) panel_by <- NULL
  }
  
  # CRASH-PROOF BASE DATA PREPARATION LAYER (preserve spaces/special chars in column names)
  raw_df <- as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE)
  keep_names <- unique(c(y_axis, panel_by))
  if (!all(keep_names %in% names(raw_df))) {
    message("Cannot create plot: one or more specified variables do not exist in 'data'.")
    return(NULL)
  }
  indat <- raw_df[, keep_names, drop = FALSE]
  
  # Standardize outcome column name while keeping panel_by column names intact
  names(indat)[names(indat) == y_axis] <- "y_axis_VAR"
  
  # Helper inline functions to handle safe conversion
  honest_numeric <- function(val, default) {
    if (is.null(val)) return(default)
    num <- suppressWarnings(as.numeric(val))
    if (is.na(num) || num <= 0) return(default)
    return(num)
  }
  
  honest_text <- function(val, default) {
    if (is.null(val)) return(paste(default, collapse = ", "))
    tex <- as.character(val)
    tex <- tex[!is.na(tex) & nzchar(tex)]
    if (length(tex) == 0L) return(paste(default, collapse = ", "))
    return(paste(tex, collapse = ", "))
  }
  
  # Sizes conversion & safety fallbacks
  font_size  <- honest_numeric(font_size, default = 14)
  point_size <- honest_numeric(point_size, default = 2.5)
  nd_num     <- honest_numeric(nd_num, default = 0)
  ncol_user  <- honest_numeric(ncol, default = NULL)
  
  # Set labels and themes
  main_title    <- honest_text(main_title, "")
  main_subtitle <- honest_text(main_subtitle, "")
  panelbyt      <- honest_text(panelby_text, panel_by)
  outcome_text  <- honest_text(outcome_text, y_axis)
  miss_text     <- honest_text(miss_text, "(Unknown)")
  
  # Deal with missing values across y_axis and all panel_by variables
  if (!miss_yn) {
    indat <- stats::na.omit(indat)
  } else {
    if (is.factor(indat$y_axis_VAR)) {
      levels(indat$y_axis_VAR) <- unique(c(levels(indat$y_axis_VAR), miss_text))
    }
    indat$y_axis_VAR[is.na(indat$y_axis_VAR)] <- miss_text
    
    if (!is.null(panel_by)) {
      for (pb in panel_by) {
        if (is.factor(indat[[pb]])) {
          levels(indat[[pb]]) <- unique(c(levels(indat[[pb]]), miss_text))
        }
        indat[[pb]][is.na(indat[[pb]])] <- miss_text
      }
    }
  }
  
  if (nrow(indat) == 0L) {
    message("Cannot create plot: no non-missing rows available.")
    return(NULL)
  }
  
  if (!is.factor(indat$y_axis_VAR)) {
    indat$y_axis_VAR <- factor(indat$y_axis_VAR)
  }
  y_levels <- levels(indat$y_axis_VAR)
  
  # --- SAFE AGGREGATION & GRAPH ENGINE (IMMUNE TO NSE BUGS) ---
  if (is.null(panel_by)) {
    total_N <- sum(!is.na(indat$y_axis_VAR))
    
    df <- as.data.frame(table(y_axis_VAR = indat$y_axis_VAR, useNA = "no"))
    colnames(df) <- c("y_axis_VAR", "value")
    df$value <- as.numeric(df$value)
    df <- df[df$value > 0, , drop = FALSE]
    if (nrow(df) == 0L) return(NULL)
    df$N <- total_N
    
    if (summ_type == "n") {
      df$label <- ""
    } else if (summ_type == "c") {
      df$label <- paste0(df$value)
    } else if (summ_type == "p") {
      df$label <- paste0(ndformat(df$value / total_N * 100, nd_num), "%")
    } else if (summ_type == "pc") {
      df$label <- paste0(ndformat(df$value / total_N * 100, nd_num), "% (", df$value, ")")
    }
    
    df <- df[order(df$y_axis_VAR, decreasing = TRUE), ]
    df$ypos <- cumsum(df$value) - 0.5 * df$value
    
    fp <- ggplot2::ggplot(df, ggplot2::aes(x = "", y = value, fill = y_axis_VAR)) +
      ggplot2::geom_bar(stat = "identity", width = 1, color = "white") +
      ggplot2::coord_polar("y", start = 0) +
      ggplot2::theme_void() +
      ggplot2::geom_text(ggplot2::aes(y = ypos, label = label), color = "white", size = point_size) +
      ggplot2::scale_fill_brewer(palette = "Set1")
    
  } else {
    # Ensure each panel_by column is a factor so expand.grid preserves factor level order
    for (pb in panel_by) {
      if (!is.factor(indat[[pb]])) {
        indat[[pb]] <- factor(indat[[pb]])
      }
    }
    
    # Build expand.grid combination levels across all panel_by variables
    panel_levels_list <- lapply(panel_by, function(pb) levels(indat[[pb]]))
    names(panel_levels_list) <- panel_by
    panel_grid <- expand.grid(panel_levels_list, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    
    make_panel_label <- function(dframe) {
      if (length(panel_by) == 1L) {
        as.character(dframe[[panel_by]])
      } else {
        parts <- lapply(panel_by, function(pb) paste0(pb, ": ", as.character(dframe[[pb]])))
        do.call(paste, c(parts, list(sep = "\n")))
      }
    }
    all_panel_levels <- make_panel_label(panel_grid)
    
    # Cross-tabulate y_axis_VAR across all panel_by variables
    tab_args <- c(list(y_axis_VAR = indat$y_axis_VAR), unname(indat[panel_by]))
    tab_obj <- do.call(table, c(tab_args, list(useNA = "no")))
    df <- as.data.frame(tab_obj, stringsAsFactors = FALSE)
    names(df) <- c("y_axis_VAR", panel_by, "value")
    df$y_axis_VAR <- factor(df$y_axis_VAR, levels = y_levels)
    df$value <- as.numeric(df$value)
    df <- df[df$value > 0, , drop = FALSE]
    
    if (nrow(df) == 0L) {
      message("Cannot create plot: no positive cell counts to aggregate.")
      return(NULL)
    }
    
    active_panel_levels <- intersect(all_panel_levels, unique(make_panel_label(df)))
    df$panel_by_VAR <- factor(make_panel_label(df), levels = active_panel_levels)
    
    # Intelligent ncol selection when not explicitly supplied
    n_panels <- length(active_panel_levels)
    if (!is.null(ncol_user)) {
      ncol_final <- max(1L, as.integer(round(ncol_user)))
    } else if (length(panel_by) == 1L) {
      ncol_final <- if (n_panels <= 3L) {
        n_panels
      } else if (n_panels == 4L) {
        2L
      } else {
        min(4L, as.integer(ceiling(sqrt(n_panels))))
      }
    } else if (length(panel_by) == 2L) {
      n_first <- length(intersect(panel_levels_list[[1L]], unique(as.character(df[[panel_by[1L]]]))))
      ncol_final <- if (n_first >= 1L && n_first <= 4L && n_panels > n_first) {
        n_first
      } else if (n_panels <= 3L) {
        n_panels
      } else {
        min(4L, as.integer(ceiling(sqrt(n_panels))))
      }
    } else {
      ncol_final <- if (n_panels <= 3L) {
        n_panels
      } else {
        min(4L, as.integer(ceiling(sqrt(n_panels))))
      }
    }
    
    panel_totals <- stats::aggregate(value ~ panel_by_VAR, data = df, sum)
    df$N <- panel_totals$value[match(df$panel_by_VAR, panel_totals$panel_by_VAR)]
    
    if (summ_type == "n") {
      df$label <- ""
    } else if (summ_type == "c") {
      df$label <- paste0(df$value)
    } else if (summ_type == "p") {
      df$label <- paste0(ndformat(df$value / df$N * 100, nd_num), "%")
    } else if (summ_type == "pc") {
      df$label <- paste0(ndformat(df$value / df$N * 100, nd_num), "% (", df$value, ")")
    }
    
    df <- df[order(df$panel_by_VAR, df$y_axis_VAR, decreasing = c(FALSE, TRUE), method = "radix"), ]
    df$ypos <- unsplit(lapply(split(df, df$panel_by_VAR, drop = TRUE), function(sub) {
      cumsum(sub$value) - 0.5 * sub$value
    }), df$panel_by_VAR, drop = TRUE)
    
    fp <- ggplot2::ggplot(df, ggplot2::aes(x = "", y = value, fill = y_axis_VAR)) +
      ggplot2::geom_bar(stat = "identity", width = 1, color = "white") +
      ggplot2::coord_polar("y", start = 0) +
      ggplot2::theme_void() +
      ggplot2::geom_text(ggplot2::aes(y = ypos, label = label), color = "white", size = point_size) +
      ggplot2::scale_fill_brewer(palette = "Set1") +
      ggplot2::facet_wrap(~panel_by_VAR, scales = "free", ncol = ncol_final)
  }
  
  ylabe <- outcome_text
  fp <- fp + ggplot2::labs(y = ylabe)
  
  if (main_title != "") {
    fp <- fp + ggplot2::ggtitle(main_title, subtitle = main_subtitle) +
      ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5), plot.subtitle = ggplot2::element_text(hjust = 0.5))
  }
  
  if (!is.null(panel_by)) {
    fp <- fp + ggplot2::labs(fill = outcome_text, caption = paste("Paneled by:", panelbyt))
  } else {
    fp <- fp + ggplot2::labs(fill = outcome_text)
  }
  
  fp <- fp + ggplot2::theme(
    text = ggplot2::element_text(size = font_size),
    legend.position = legend_pos,
    strip.text = ggplot2::element_text(lineheight = 1.15, margin = ggplot2::margin(t = 4, b = 4, l = 4, r = 4))
  )
  
  return(fp)
}