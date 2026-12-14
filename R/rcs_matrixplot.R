#' @title Generate a Minitab-Style Matrix Plot with Multiple Customization Options
#'
#' @description This function generates a customizable matrix plot (scatter plot matrix)
#'    modeled after Minitab's Matrix Plot options and adapted to the `corestats`
#'    package conventions. It supports full, lower-left, and upper-right symmetric
#'    matrices as well as rectangular `Y vs. X` matrix layouts, group coloring,
#'    diagonal displays, and best-fit trend lines.
#'
#' @param data A data frame or data.table containing the variables to plot.
#' @param vars A character vector specifying the variables for a symmetric matrix plot
#'    (must contain at least 2 numeric variables). Ignored if both `y_vars` and `x_vars`
#'    are provided. Default is `NULL`.
#' @param y_vars An optional character vector specifying Y-axis variables for a Minitab-style
#'    "Each Y versus Each X" rectangular matrix plot. Default is `NULL`.
#' @param x_vars An optional character vector specifying X-axis variables for a Minitab-style
#'    "Each Y versus Each X" rectangular matrix plot. Default is `NULL`.
#' @param matrix_type A character string controlling which panels appear in a symmetric
#'    matrix (`vars`). Must be `"full"`, `"lower"` (lower-left triangle), or `"upper"`
#'    (upper-right triangle). Default is `"full"`.
#' @param diag_type A character string controlling what is displayed on the diagonal of a
#'    symmetric matrix (`vars`). Must be `"label"` (variable names inside diagonal boxes),
#'    `"hist"` (histograms), `"dens"` (density curves), or `"none"` (blank). Default is `"label"`.
#' @param color_by An optional character string specifying the name of the variable to use
#'    for point and trend color grouping. Default is `NULL`.
#' @param miss_yn A logical value. If TRUE, missing values in `color_by` are labeled with
#'    `miss_text` and pairwise complete observations are kept per cell; otherwise, rows
#'    with any missing values across selected variables are omitted via `na.omit()`. Default is `FALSE`.
#' @param miss_text A character string specifying the label for missing values. Default is `"NA"`.
#' @param var_labels An optional named character vector mapping variable names to custom
#'    display labels (e.g., `c(wt = "Weight", mpg = "MPG")`). Default is `NULL`.
#' @param log_vars An optional character vector of variable names that should be
#'    log-transformed on their respective axes. Default is `NULL`.
#' @param font_size A character string or numeric value controlling the plot text font size. Default is `"14"`.
#' @param point_size A character string or numeric value controlling the point size. Default is `"2.5"`.
#' @param line_size A character string or numeric value controlling the trend/diagonal line thickness. Default is `"1"`.
#' @param point_alpha A character string or numeric value between 0 and 1 controlling point transparency. Default is `"0.8"`.
#' @param best_fit_type A character string for the best-fit line in scatter panels. Must be
#'    `"none"`, `"reg"` (linear model), or `"smo"` (smooth loess). Default is `"none"`.
#' @param smooth_span A character string or numeric value specifying the smoothing alpha/span
#'    for loess. Must be >= 0.1 to be plotted. Default is `"0.75"`.
#' @param best_fit_int_yn A logical value. If TRUE, adds a confidence interval ribbon to the
#'    best-fit line. Default is `FALSE`.
#' @param cor_yn A logical value. If TRUE, displays the Pearson correlation coefficient (`r`)
#'    in the upper-left corner of each scatter panel. Default is `FALSE`.
#' @param grid_lines_yn A logical value. If TRUE, displays subtle panel borders and grid lines
#'    similar to Minitab's matrix layout. Default is `TRUE`.
#' @param main_title An optional character string for the main plot title. Default is `NULL`.
#' @param main_subtitle An optional character string for the plot subtitle. Default is `NULL`.
#' @param legend_title An optional character string for the legend title. Default is `NULL`.
#' @param legend_pos A character string for the legend position. Accepts standard ggplot2
#'    positions (e.g., `"right"`, `"left"`, `"top"`, `"bottom"`, `"none"`). Default is `"right"`.
#'
#' @return A `ggplot` object, which can be printed, modified, or saved.
#'
#' @details This function reproduces Minitab's Matrix Plot layouts ("Matrix of Plots"
#'    with Full, Lower Left, and Upper Right views, as well as "Each Y vs. Each X")
#'    using `ggplot2` for rendering and `data.table` for fast internal pairwise reshaping.
#'
#' @examples
#' # Use the built-in mtcars dataset
#' data(mtcars)
#' mtcars_f <- mtcars
#' mtcars_f$cyl <- factor(mtcars_f$cyl)
#'
#' # 1. Standard Minitab-style Full Matrix Plot with variable names on the diagonal
#' rcs_matrixplot(
#'   data = mtcars_f,
#'   vars = c("mpg", "disp", "hp", "wt")
#' )
#'
#' # 2. Full Matrix Plot with group colors, linear regression lines, and correlation labels
#' rcs_matrixplot(
#'   data = mtcars_f,
#'   vars = c("mpg", "disp", "hp", "wt"),
#'   color_by = "cyl",
#'   best_fit_type = "reg",
#'   cor_yn = TRUE,
#'   main_title = "Motor Trend Car Road Tests",
#'   main_subtitle = "Grouped by Number of Cylinders",
#'   legend_title = "Cylinders"
#' )
#'
#' # 3. Lower-left triangular matrix with diagonal density curves and custom labels
#' rcs_matrixplot(
#'   data = mtcars_f,
#'   vars = c("mpg", "disp", "hp", "wt"),
#'   matrix_type = "lower",
#'   diag_type = "dens",
#'   color_by = "cyl",
#'   var_labels = c(
#'     mpg = "MPG",
#'     disp = "Displacement",
#'     hp = "Horsepower",
#'     wt = "Weight (1000 lbs)"
#'   ),
#'   legend_pos = "bottom"
#' )
#'
#' # 4. Upper-right triangular matrix with diagonal histograms and loess smoothers
#' rcs_matrixplot(
#'   data = mtcars_f,
#'   vars = c("mpg", "hp", "wt"),
#'   matrix_type = "upper",
#'   diag_type = "hist",
#'   best_fit_type = "smo",
#'   best_fit_int_yn = TRUE,
#'   font_size = "12"
#' )
#'
#' # 5. Minitab "Each Y versus Each X" rectangular matrix plot with log transformation
#' rcs_matrixplot(
#'   data = mtcars_f,
#'   y_vars = c("mpg", "qsec"),
#'   x_vars = c("wt", "hp", "disp"),
#'   log_vars = c("disp"),
#'   color_by = "cyl",
#'   best_fit_type = "reg",
#'   cor_yn = TRUE,
#'   main_title = "Performance Metrics vs. Vehicle Size & Power"
#' )
#'
#' # 6. Advanced formatting with custom point/line scaling and clean grid-free panels
#' rcs_matrixplot(
#'   data = mtcars_f,
#'   vars = c("mpg", "hp", "wt"),
#'   point_size = "2",
#'   point_alpha = "0.6",
#'   line_size = "1.2",
#'   font_size = "14",
#'   grid_lines_yn = FALSE,
#'   best_fit_type = "smo",
#'   smooth_span = "0.8"
#' )
#'
#' @export
rcs_matrixplot <- function(data,
                           vars = NULL,
                           y_vars = NULL,
                           x_vars = NULL,
                           matrix_type = "full",
                           diag_type = "label",
                           color_by = NULL,
                           miss_yn = FALSE,
                           miss_text = "NA",
                           var_labels = NULL,
                           log_vars = NULL,
                           font_size = "14",
                           point_size = "2.5",
                           line_size = "1",
                           point_alpha = "0.8",
                           best_fit_type = "none",
                           smooth_span = "0.75",
                           best_fit_int_yn = FALSE,
                           cor_yn = FALSE,
                           grid_lines_yn = TRUE,
                           main_title = NULL,
                           main_subtitle = NULL,
                           legend_title = NULL,
                           legend_pos = "right") {
  
  # Determine matrix mode: symmetric ('vars') vs rectangular ('y_vars' vs 'x_vars')
  is_rectangular <- !is.null(y_vars) && !is.null(x_vars)
  
  if (!is_rectangular) {
    if (is.null(vars) || length(vars) < 2) {
      message("Cannot create matrix plot: specify at least 2 variables in 'vars', or provide both 'y_vars' and 'x_vars'.")
      return(NULL)
    }
    vars <- unique(vars)
    y_vars <- vars
    x_vars <- vars
  } else {
    y_vars <- unique(y_vars)
    x_vars <- unique(x_vars)
  }
  
  all_plot_vars <- unique(c(y_vars, x_vars))
  
  # Validate mode options
  if (!matrix_type %in% c("full", "lower", "upper")) matrix_type <- "full"
  if (!diag_type %in% c("label", "hist", "dens", "none")) diag_type <- "label"
  
  # Helper inline functions (consistent with rcs_scatterplot)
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
  font_size   <- honest_numeric(font_size, default = 14)
  point_size  <- honest_numeric(point_size, default = 2.5)
  line_size   <- honest_numeric(line_size, default = 1)
  point_alpha <- min(1, honest_numeric(point_alpha, default = 0.8))
  span_num    <- honest_numeric(smooth_span, default = 0.75)
  if (span_num <= 0.1) span_num <- 0.2
  
  # Text fallbacks
  main_title    <- honest_text(main_title, "")
  main_subtitle <- honest_text(main_subtitle, "")
  leg_title     <- honest_text(legend_title, color_by)
  miss_text     <- honest_text(miss_text, "(Unknown)")
  
  # Prepare data
  indat <- data.table::as.data.table(data)
  keep_cols <- unique(c(all_plot_vars, color_by))
  indat <- indat[, keep_cols, with = FALSE]
  
  isnum_color_by <- if (!is.null(color_by)) is.numeric(indat[[color_by]]) else FALSE
  
  # Handle missing values
  if (!miss_yn) {
    indat <- stats::na.omit(indat)
  } else if (!is.null(color_by) && !isnum_color_by) {
    if (is.factor(indat[[color_by]])) {
      levels(indat[[color_by]]) <- unique(c(levels(indat[[color_by]]), miss_text))
    }
    indat[is.na(get(color_by)), (color_by) := miss_text]
  }
  
  # Apply log transformations to requested variables before reshaping
  if (!is.null(log_vars)) {
    valid_logs <- intersect(log_vars, all_plot_vars)
    for (lv in valid_logs) {
      indat[, (lv) := ifelse(get(lv) > 0, log(get(lv)), NA_real_)]
    }
  }
  
  # Map display labels for strips and diagonal boxes
  get_label <- function(v) {
    lbl <- v
    if (!is.null(var_labels) && v %in% names(var_labels) && !is.na(var_labels[[v]]) && var_labels[[v]] != "") {
      lbl <- var_labels[[v]]
    }
    if (!is.null(log_vars) && v %in% log_vars) {
      lbl <- paste0("log(", lbl, ")")
    }
    return(lbl)
  }
  
  y_labels <- vapply(y_vars, get_label, character(1))
  x_labels <- vapply(x_vars, get_label, character(1))
  names(y_labels) <- y_vars
  names(x_labels) <- x_vars
  
  # Build pairwise grid of panels
  grid_pairs <- data.table::CJ(y_idx = seq_along(y_vars), x_idx = seq_along(x_vars))
  grid_pairs[, `:=`(
    y_var = y_vars[y_idx],
    x_var = x_vars[x_idx],
    is_diag = (!is_rectangular) & (y_idx == x_idx)
  )]
  
  # Filter cells according to Minitab matrix_type for symmetric matrices
  if (!is_rectangular) {
    if (matrix_type == "lower") {
      grid_pairs <- grid_pairs[y_idx >= x_idx]
    } else if (matrix_type == "upper") {
      grid_pairs <- grid_pairs[y_idx <= x_idx]
    }
  }
  
  # Assemble long pairwise dataset for scatter panels
  scatter_list <- list()
  cor_list     <- list()
  
  for (i in seq_len(nrow(grid_pairs))) {
    if (grid_pairs$is_diag[i]) next
    
    yv <- grid_pairs$y_var[i]
    xv <- grid_pairs$x_var[i]
    
    sub_dt <- data.table::data.table(
      x_val   = as.numeric(indat[[xv]]),
      y_val   = as.numeric(indat[[yv]]),
      x_panel = factor(x_labels[[xv]], levels = x_labels),
      y_panel = factor(y_labels[[yv]], levels = y_labels)
    )
    
    if (!is.null(color_by)) {
      sub_dt[, color_val := indat[[color_by]]]
    }
    
    sub_dt <- sub_dt[!is.na(x_val) & !is.na(y_val)]
    scatter_list[[length(scatter_list) + 1]] <- sub_dt
    
    if (cor_yn && nrow(sub_dt) > 2) {
      r_val <- suppressWarnings(stats::cor(sub_dt$x_val, sub_dt$y_val, use = "complete.obs"))
      if (!is.na(r_val)) {
        cor_list[[length(cor_list) + 1]] <- data.table::data.table(
          x_panel = factor(x_labels[[xv]], levels = x_labels),
          y_panel = factor(y_labels[[yv]], levels = y_labels),
          r_label = sprintf("r = %.2f", r_val)
        )
      }
    }
  }
  
  scatter_dt <- data.table::rbindlist(scatter_list, fill = TRUE)
  cor_dt     <- data.table::rbindlist(cor_list, fill = TRUE)
  
  # Ensure grid skeleton has all factor levels even in upper/lower triangular modes
  skeleton_dt <- data.table::data.table(
    x_panel = factor(x_labels[grid_pairs$x_var], levels = x_labels),
    y_panel = factor(y_labels[grid_pairs$y_var], levels = y_labels)
  )
  
  # Initialize base ggplot
  fp <- ggplot2::ggplot(scatter_dt, ggplot2::aes(x = x_val, y = y_val)) +
    ggplot2::geom_blank(data = skeleton_dt, ggplot2::aes(x = NULL, y = NULL), inherit.aes = FALSE)
  
  # Add scatter points
  if (!is.null(color_by)) {
    fp <- fp + ggplot2::geom_point(ggplot2::aes(colour = color_val), size = point_size, alpha = point_alpha)
  } else {
    fp <- fp + ggplot2::geom_point(size = point_size, alpha = point_alpha)
  }
  
  # Add best-fit trend lines (regression or loess smoother)
  if (best_fit_type %in% c("reg", "smo") && nrow(scatter_dt) > 0) {
    fit_method <- if (best_fit_type == "reg") "lm" else "loess"
    fit_color  <- if (best_fit_type == "reg") "blue" else "red"
    
    if (is.null(color_by) || isnum_color_by) {
      fp <- fp + ggplot2::geom_smooth(
        method = fit_method,
        se = best_fit_int_yn,
        span = span_num,
        linewidth = line_size,
        color = fit_color
      )
    } else {
      fp <- fp + ggplot2::geom_smooth(
        ggplot2::aes(colour = color_val),
        method = fit_method,
        se = best_fit_int_yn,
        span = span_num,
        linewidth = line_size
      )
    }
  }
  
  # Diagonal rendering for symmetric matrices (Minitab-style variable labels or distributions)
  if (!is_rectangular) {
    diag_grid <- grid_pairs[is_diag == TRUE]
    
    if (nrow(diag_grid) > 0) {
      diag_bounds <- data.table::rbindlist(lapply(seq_len(nrow(diag_grid)), function(k) {
        v_name <- diag_grid$x_var[k]
        vals <- as.numeric(indat[[v_name]])
        rng <- range(vals, na.rm = TRUE)
        if (any(!is.finite(rng))) rng <- c(0, 1)
        if (rng[1] == rng[2]) rng <- rng + c(-0.5, 0.5)
        data.table::data.table(
          x_panel = factor(x_labels[v_name], levels = x_labels),
          y_panel = factor(y_labels[v_name], levels = y_labels),
          x_min   = rng[1],
          x_max   = rng[2],
          y_min   = rng[1],
          y_max   = rng[2],
          x_mid   = mean(rng),
          y_mid   = mean(rng),
          lbl     = y_labels[v_name]
        )
      }))
      
      # Anchor diagonal x/y scales so rows and columns share identical axis bounds
      fp <- fp +
        ggplot2::geom_blank(
          data = diag_bounds,
          ggplot2::aes(x = x_min, y = y_min),
          inherit.aes = FALSE
        ) +
        ggplot2::geom_blank(
          data = diag_bounds,
          ggplot2::aes(x = x_max, y = y_max),
          inherit.aes = FALSE
        )
      
      if (diag_type == "label") {
        fp <- fp +
          ggplot2::geom_rect(
            data = diag_bounds,
            xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf,
            fill = "#F2F4F7", color = "#CBD5E1",
            inherit.aes = FALSE
          ) +
          ggplot2::geom_text(
            data = diag_bounds,
            ggplot2::aes(x = x_mid, y = y_mid, label = lbl),
            fontface = "bold",
            size = font_size / 3.6,
            inherit.aes = FALSE
          )
      } else if (diag_type == "hist") {
        has_cat_group <- !is.null(color_by) && !isnum_color_by
        grp_levels <- if (has_cat_group) {
          if (is.factor(indat[[color_by]])) levels(indat[[color_by]]) else sort(unique(indat[[color_by]]))
        } else {
          NULL
        }
        
        hist_rect_dt <- data.table::rbindlist(lapply(seq_len(nrow(diag_grid)), function(k) {
          v_name <- diag_grid$x_var[k]
          b_row <- diag_bounds[k]
          brks <- seq(b_row$x_min, b_row$x_max, length.out = 16)
          
          if (has_cat_group) {
            grp_list <- lapply(grp_levels, function(g) {
              v_sub <- as.numeric(indat[get(color_by) == g][[v_name]])
              v_sub <- v_sub[is.finite(v_sub)]
              if (length(v_sub) == 0) return(NULL)
              h <- graphics::hist(v_sub, breaks = brks, plot = FALSE)
              data.table::data.table(
                x_panel   = b_row$x_panel,
                y_panel   = b_row$y_panel,
                xmin      = h$breaks[-length(h$breaks)],
                xmax      = h$breaks[-1],
                y_min     = b_row$y_min,
                y_max     = b_row$y_max,
                dens_val  = h$density,
                color_val = if (is.factor(indat[[color_by]])) factor(g, levels = grp_levels) else g
              )
            })
            res <- data.table::rbindlist(grp_list)
          } else {
            v_sub <- as.numeric(indat[[v_name]])
            v_sub <- v_sub[is.finite(v_sub)]
            if (length(v_sub) == 0) return(NULL)
            h <- graphics::hist(v_sub, breaks = brks, plot = FALSE)
            res <- data.table::data.table(
              x_panel  = b_row$x_panel,
              y_panel  = b_row$y_panel,
              xmin     = h$breaks[-length(h$breaks)],
              xmax     = h$breaks[-1],
              y_min    = b_row$y_min,
              y_max    = b_row$y_max,
              dens_val = h$density
            )
          }
          
          if (!is.null(res) && nrow(res) > 0) {
            max_d <- max(res$dens_val, na.rm = TRUE)
            if (!is.finite(max_d) || max_d <= 0) max_d <- 1
            res[, y_top := y_min + (dens_val / max_d) * (y_max - y_min)]
          }
          res
        }), fill = TRUE)
        
        if (nrow(hist_rect_dt) > 0) {
          if (has_cat_group) {
            fp <- fp + ggplot2::geom_rect(
              data = hist_rect_dt,
              ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y_min, ymax = y_top, fill = color_val),
              color = "white", alpha = 0.5,
              inherit.aes = FALSE
            )
          } else {
            fp <- fp + ggplot2::geom_rect(
              data = hist_rect_dt,
              ggplot2::aes(xmin = xmin, xmax = xmax, ymin = y_min, ymax = y_top),
              fill = "#64748B", color = "white", alpha = 0.8,
              inherit.aes = FALSE
            )
          }
        }
      } else if (diag_type == "dens") {
        has_cat_group <- !is.null(color_by) && !isnum_color_by
        grp_levels <- if (has_cat_group) {
          if (is.factor(indat[[color_by]])) levels(indat[[color_by]]) else sort(unique(indat[[color_by]]))
        } else {
          NULL
        }
        
        dens_poly_dt <- data.table::rbindlist(lapply(seq_len(nrow(diag_grid)), function(k) {
          v_name <- diag_grid$x_var[k]
          b_row <- diag_bounds[k]
          
          if (has_cat_group) {
            grp_list <- lapply(grp_levels, function(g) {
              v_sub <- as.numeric(indat[get(color_by) == g][[v_name]])
              v_sub <- v_sub[is.finite(v_sub)]
              if (length(v_sub) < 2) return(NULL)
              d <- stats::density(v_sub, from = b_row$x_min, to = b_row$x_max, n = 128)
              data.table::data.table(
                x_panel   = b_row$x_panel,
                y_panel   = b_row$y_panel,
                x_val     = d$x,
                y_min     = b_row$y_min,
                y_max     = b_row$y_max,
                dens_val  = d$y,
                color_val = if (is.factor(indat[[color_by]])) factor(g, levels = grp_levels) else g
              )
            })
            res <- data.table::rbindlist(grp_list)
          } else {
            v_sub <- as.numeric(indat[[v_name]])
            v_sub <- v_sub[is.finite(v_sub)]
            if (length(v_sub) < 2) return(NULL)
            d <- stats::density(v_sub, from = b_row$x_min, to = b_row$x_max, n = 128)
            res <- data.table::data.table(
              x_panel  = b_row$x_panel,
              y_panel  = b_row$y_panel,
              x_val    = d$x,
              y_min    = b_row$y_min,
              y_max    = b_row$y_max,
              dens_val = d$y
            )
          }
          
          if (!is.null(res) && nrow(res) > 0) {
            max_d <- max(res$dens_val, na.rm = TRUE)
            if (!is.finite(max_d) || max_d <= 0) max_d <- 1
            res[, y_top := y_min + (dens_val / max_d) * (y_max - y_min)]
          }
          res
        }), fill = TRUE)
        
        if (nrow(dens_poly_dt) > 0) {
          if (has_cat_group) {
            fp <- fp + ggplot2::geom_ribbon(
              data = dens_poly_dt,
              ggplot2::aes(x = x_val, ymin = y_min, ymax = y_top, colour = color_val, fill = color_val),
              alpha = 0.25, linewidth = line_size,
              inherit.aes = FALSE
            )
          } else {
            fp <- fp + ggplot2::geom_ribbon(
              data = dens_poly_dt,
              ggplot2::aes(x = x_val, ymin = y_min, ymax = y_top),
              fill = "#64748B", color = "#334155", alpha = 0.35, linewidth = line_size,
              inherit.aes = FALSE
            )
          }
        }
      }
    }
  }
  
  # Optional correlation coefficient overlay per scatter cell
  if (cor_yn && nrow(cor_dt) > 0) {
    fp <- fp + ggplot2::geom_label(
      data = cor_dt,
      ggplot2::aes(x = -Inf, y = Inf, label = r_label),
      hjust = -0.1, vjust = 1.2,
      size = font_size / 3.8,
      fill = "white", alpha = 0.8, linewidth = 0.2,
      inherit.aes = FALSE
    )
  }
  
  # Facet into matrix grid
  fp <- fp + ggplot2::facet_grid(
    y_panel ~ x_panel,
    scales = "free",
    switch = "y"
  )
  
  # Labels and theme formatting
  fp <- fp + ggplot2::labs(x = NULL, y = NULL, colour = leg_title, fill = leg_title)
  
  if (main_title != "") {
    fp <- fp + ggplot2::ggtitle(main_title, subtitle = main_subtitle)
  }
  
  fp <- fp + ggplot2::theme_bw(base_size = font_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
      plot.subtitle = ggplot2::element_text(hjust = 0.5),
      legend.position = legend_pos,
      strip.placement = "outside",
      strip.background = ggplot2::element_rect(fill = "#E2E8F0", color = "#94A3B8"),
      strip.text = ggplot2::element_text(face = "bold"),
      panel.spacing = grid::unit(0.4, "lines")
    )
  
  # Hide redundant outer strips when variable names are already shown inside diagonal boxes
  if (!is_rectangular && diag_type == "label" && matrix_type == "full") {
    fp <- fp + ggplot2::theme(
      strip.text = ggplot2::element_blank(),
      strip.background = ggplot2::element_blank()
    )
  }
  
  if (!grid_lines_yn) {
    fp <- fp + ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank()
    )
  }
  
  return(fp)
}