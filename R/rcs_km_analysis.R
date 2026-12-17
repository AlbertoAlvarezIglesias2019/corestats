#' @title Perform Kaplan-Meier Survival Analysis with Summary Tables and Plot
#' @description Conducts a Kaplan-Meier survival analysis for unstratified,
#'   grouped, or panelled time-to-event data. Returns two formatted
#'   \pkg{kableExtra} HTML tables—one summarizing sample sizes,
#'   observed/expected events, and censored counts, and another reporting median
#'   survival estimates, confidence intervals, and optional log-rank test
#'   results—along with a Kaplan-Meier plot (faceted across \code{panel_by}
#'   levels when specified) with an aligned risk table.
#'
#' @param data A data frame containing the survival variables to be analyzed.
#' @param time A character string specifying the name of the follow-up time
#'   variable in \code{data}.
#' @param status A character string specifying the name of the event status
#'   variable in \code{data} (standard \code{0}/\code{1}, \code{1}/\code{2}, or
#'   logical coding accepted by \code{\link[survival]{Surv}}).
#' @param group_by Optional character string specifying the name of the grouping
#'   (stratifying) variable in \code{data}. If \code{NULL} or \code{""}, an
#'   overall unstratified analysis is performed.
#' @param groupby_text Optional character string specifying the display label
#'   for \code{group_by} in the summary table headers and plot legend (e.g.,
#'   \code{"Sex"}). If \code{NULL} (default), \code{group_by} is used.
#' @param panel_by Optional character string specifying the name of a
#'   categorical variable in \code{data} used to stratify the tables and facet
#'   the Kaplan-Meier plot into separate panels for each level. Defaults to
#'   \code{NULL}.
#' @param panelby_text Optional character string specifying the display label
#'   for \code{panel_by} in the plot facet headers and summary tables (e.g.,
#'   \code{"ECOG Status"}). If \code{NULL} (default), \code{panel_by} is used.
#'   Pass \code{""} to display only the level values in the facet headers.
#' @param conf_level A numeric value between 0 and 1 specifying the confidence
#'   level for survival curves and median survival confidence intervals.
#'   Defaults to \code{0.95}.
#' @param conf_type Character string specifying the transformation used for
#'   confidence intervals in \code{\link[survival]{survfit}}. Must be one of
#'   \code{"log"} (default), \code{"log-log"}, \code{"plain"}, or
#'   \code{"logit"}.
#' @param nd_num Integer specifying the number of decimal places for rounding
#'   numeric output in the summary tables. Defaults to \code{2}.
#' @param font_size Integer specifying the font size (in px) for the output
#'   HTML tables. Defaults to \code{16}.
#' @param plot_font_size Numeric value specifying the base font size (in pt)
#'   for the Kaplan-Meier plot and risk table. Defaults to \code{24}.
#' @param miss_yn Logical; if \code{TRUE}, includes a column for missing
#'   observations in the event summary table. Defaults to \code{FALSE}.
#' @param testyn Logical; if \code{TRUE} and \code{group_by} has two or more
#'   levels, includes the log-rank chi-square statistic and \emph{p}-value in
#'   the median estimates table. Defaults to \code{TRUE}.
#' @param plot_pvalue Logical; if \code{TRUE} and \code{group_by} has two or more
#'   levels, annotates the log-rank \emph{p}-value on the Kaplan-Meier plot.
#'   Defaults to \code{FALSE}.
#' @param miss_text Character string for the missing values column header.
#'   Defaults to \code{"Mis"}.
#' @param clean_strata Logical; if \code{TRUE} (default), strips the
#'   \code{"variable="} prefix from stratum labels.
#' @param conf_int Logical; if \code{TRUE} (default), draws confidence ribbons
#'   on the Kaplan-Meier plot.
#' @param censor_marks Logical; if \code{TRUE} (default), marks censored
#'   observations with \code{+} symbols on the survival curves.
#' @param median_line Logical; if \code{TRUE} (default), draws dashed reference
#'   lines at median survival times on the plot.
#' @param risk_table Logical; if \code{TRUE} (default), aligns a number-at-risk
#'   table beneath the Kaplan-Meier plot.
#' @param risk_format Character string controlling risk-table cell formatting:
#'   \code{"n.risk (n.event)"} (default), \code{"n.risk (cum.event)"}, or
#'   \code{"n.risk"}.
#' @param x_breaks Optional positive numeric value specifying the time
#'   increment between x-axis ticks and risk-table columns starting at \code{0}
#'   (e.g., \code{5} produces \code{0, 5, 10, ...}). If \code{NULL} (default)
#'   or \code{\le 0}, automatic breaks are chosen via \code{\link[base]{pretty}}.
#' @param xlab Character string for the plot x-axis label. Defaults to
#'   \code{"Time"}.
#' @param ylab Character string for the plot y-axis label. Defaults to
#'   \code{"Survival probability"}.
#' @param risk_title Optional character string for the risk-table header.
#' @param palette Optional character vector of colors mapped to strata.
#'
#' @return A list containing three elements:
#'   \item{table_events}{A \code{kableExtra} HTML table object summarizing sample
#'     sizes, missing counts (optional), observed events, expected events
#'     (when grouped), and censored counts.}
#'   \item{table_medians}{A \code{kableExtra} HTML table object summarizing
#'     median survival times, confidence intervals, and optional log-rank test
#'     results.}
#'   \item{plot}{A \code{ggkm_plot} object (when \code{risk_table = TRUE}),
#'     \code{ggplot} object (when \code{risk_table = FALSE}), or faceted
#'     \code{ggplot} object (when \code{panel_by} is specified).}
#'
#' @examples
#' library(survival)
#' lung_df <- lung
#' lung_df$sex <- factor(lung_df$sex, levels = c(1, 2), labels = c("Male", "Female"))
#' lung_df$ph.ecog <- factor(lung_df$ph.ecog)
#'
#' # 1. Unstratified Kaplan-Meier analysis
#' km_overall <- rcs_km_analysis(
#'   data = lung_df,
#'   time = "time",
#'   status = "status",
#'   xlab = "Days"
#' )
#' km_overall$table_events
#' km_overall$table_medians
#' km_overall$plot
#'
#' # 2. Grouped Kaplan-Meier analysis with log-rank test
#' km_by_sex <- rcs_km_analysis(
#'   data = lung_df,
#'   time = "time",
#'   status = "status",
#'   group_by = "sex",
#'   groupby_text = "Sex",
#'   plot_pvalue = TRUE,
#'   xlab = "Days"
#' )
#' km_by_sex$table_medians
#' km_by_sex$plot
#'
#' # 3. Panelled Kaplan-Meier analysis across levels of ECOG performance status
#' km_panelled <- rcs_km_analysis(
#'   data = subset(lung_df, ph.ecog %in% c("0", "1", "2")),
#'   time = "time",
#'   status = "status",
#'   group_by = "sex",
#'   groupby_text = "Sex",
#'   panel_by = "ph.ecog",
#'   panelby_text = "ECOG Status",
#'   plot_pvalue = TRUE,
#'   xlab = "Days"
#' )
#' km_panelled$table_events
#' km_panelled$table_medians
#' km_panelled$plot
#'
#' @importFrom data.table as.data.table
#' @importFrom survival Surv survfit survdiff
#' @importFrom stats as.formula complete.cases pchisq
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
#' @export
rcs_km_analysis <- function(
    data,
    time,
    status,
    group_by = NULL,
    groupby_text = NULL,
    panel_by = NULL,
    panelby_text = NULL,
    conf_level = 0.95,
    conf_type = c("log", "log-log", "plain", "logit"),
    nd_num = 2,
    font_size = 16,
    plot_font_size = 24,
    miss_yn = FALSE,
    testyn = TRUE,
    plot_pvalue = FALSE,
    miss_text = "Mis",
    clean_strata = TRUE,
    conf_int = TRUE,
    censor_marks = TRUE,
    median_line = TRUE,
    risk_table = TRUE,
    risk_format = c("n.risk (n.event)", "n.risk (cum.event)", "n.risk"),
    x_breaks = NULL,
    xlab = "Time",
    ylab = "Survival probability",
    risk_title = NULL,
    palette = NULL
) {
  conf_type <- match.arg(conf_type)
  risk_format <- match.arg(risk_format)
  
  fmt_num <- function(x, nd) {
    ifelse(is.na(x), "NR", sprintf(paste0("%.", nd, "f"), x))
  }
  fmt_pval <- function(p) {
    if (is.na(p)) return("NA")
    if (p < 0.001) "< 0.001" else sprintf("%.3f", p)
  }
  
  style_km_table <- function(df, headers, title_text, footnotes_vec = NULL,
                             has_panel_col = FALSE, panel_start_rows = integer(0)) {
    cap_html <- paste0(
      "<p style='text-align: left; margin-left: 0; font-size: ",
      font_size + 2,
      "px; color: maroon; font-weight: bold;'>",
      title_text,
      "</p>"
    )
    
    bold_cols <- if (has_panel_col && ncol(df) >= 2L) 1:2 else 1L
    
    out <- knitr::kable(
      df,
      format = "html",
      align = "c",
      col.names = headers,
      caption = cap_html,
      escape = FALSE
    ) |>
      kableExtra::kable_styling(
        full_width = FALSE,
        position = "left",
        font_size = font_size
      ) |>
      kableExtra::column_spec(
        column = 1:ncol(df),
        border_left = "1px solid #ddd",
        border_right = "1px solid #ddd",
        extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
      ) |>
      kableExtra::column_spec(
        column = bold_cols,
        bold = TRUE
      ) |>
      kableExtra::row_spec(
        row = 0,
        bold = TRUE,
        extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
      )
    
    if (length(panel_start_rows) > 0L) {
      out <- out |>
        kableExtra::row_spec(
          row = panel_start_rows,
          extra_css = "border-top: 1.5px solid #999;"
        )
    }
    
    out <- out |>
      kableExtra::row_spec(
        row = nrow(df),
        extra_css = "border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
      )
    
    if (!is.null(footnotes_vec) && length(footnotes_vec) > 0L) {
      out <- out |>
        kableExtra::footnote(
          number = footnotes_vec,
          escape = FALSE
        )
    }
    
    out
  }
  
  dt <- data.table::as.data.table(data)
  has_group <- !is.null(group_by) && nzchar(group_by)
  has_panel <- !is.null(panel_by) && nzchar(panel_by)
  
  if (has_group && !(group_by %in% names(dt))) {
    stop(sprintf("`group_by` column '%s' not found in `data`.", group_by))
  }
  if (has_panel && !(panel_by %in% names(dt))) {
    stop(sprintf("`panel_by` column '%s' not found in `data`.", panel_by))
  }
  
  group_col_header <- if (has_group) {
    if (!is.null(groupby_text) && nzchar(as.character(groupby_text)[1L])) {
      as.character(groupby_text)[1L]
    } else {
      group_by
    }
  } else {
    "Stratum"
  }
  
  panel_title_prefix <- if (has_panel) {
    if (is.null(panelby_text)) panel_by else as.character(panelby_text)[1L]
  } else {
    ""
  }
  
  panel_levels <- if (has_panel) {
    panel_col <- dt[[panel_by]]
    if (is.factor(panel_col)) {
      levels(droplevels(panel_col))
    } else {
      as.character(sort(unique(panel_col[!is.na(panel_col)])))
    }
  } else {
    character(0)
  }
  
  n_panels_total <- if (has_panel) length(panel_levels) else 1L
  is_multi_panel <- n_panels_total > 1L
  eff_plot_font  <- if (is_multi_panel) max(11, round(plot_font_size * 0.62)) else plot_font_size
  
  # Shared x-axis step and range across all panels for aligned faceting
  eff_x_breaks <- x_breaks
  shared_max_x <- NULL
  if (is_multi_panel) {
    t_vals <- dt[[time]]
    max_t  <- suppressWarnings(max(t_vals[is.finite(t_vals)], na.rm = TRUE))
    if (is.finite(max_t) && max_t > 0) {
      if (is.null(eff_x_breaks) || eff_x_breaks <= 0) {
        p_ticks <- pretty(c(0, max_t), n = 5)
        if (length(p_ticks) >= 2L) {
          eff_x_breaks <- diff(p_ticks)[1L]
        }
      }
      if (!is.null(eff_x_breaks) && eff_x_breaks > 0) {
        shared_max_x <- ceiling(max_t / eff_x_breaks) * eff_x_breaks
      } else {
        shared_max_x <- max_t
      }
    }
  }
  
  compute_subset_km <- function(dt_sub, panel_level = NULL, panel_strip = NULL,
                                panel_idx = 1L, ncol_grid = 1L) {
    req_cols <- if (has_group) c(time, status, group_by) else c(time, status)
    complete_mask <- stats::complete.cases(dt_sub[, req_cols, with = FALSE])
    dt_clean <- as.data.frame(dt_sub[complete_mask, ])
    
    rhs <- if (!has_group) "1" else sprintf("`%s`", group_by)
    fml <- stats::as.formula(sprintf("survival::Surv(`%s`, `%s`) ~ %s", time, status, rhs))
    
    fit <- survival::survfit(
      fml,
      data = dt_clean,
      conf.int = conf_level,
      conf.type = conf_type
    )
    
    s <- summary(fit)
    tbl <- s$table
    
    if (!is.matrix(tbl)) {
      tbl <- matrix(tbl, nrow = 1L, dimnames = list("Overall", names(tbl)))
    }
    
    strata_names <- rownames(tbl)
    if (clean_strata && has_group) {
      strata_names <- sub("^[^=]+=", "", strata_names)
    }
    
    lcl_col <- grep("LCL$", colnames(tbl), value = TRUE)[1L]
    ucl_col <- grep("UCL$", colnames(tbl), value = TRUE)[1L]
    
    n_valid <- as.integer(tbl[, "records"])
    n_events <- as.integer(tbl[, "events"])
    n_censored <- n_valid - n_events
    med_vals <- as.numeric(tbl[, "median"])
    lcl_vals <- as.numeric(tbl[, lcl_col])
    ucl_vals <- as.numeric(tbl[, ucl_col])
    
    if (!has_group) {
      n_miss <- sum(!complete_mask)
      n_disp <- if (miss_yn) nrow(dt_sub) else n_valid
    } else {
      grp_vec <- dt_sub[[group_by]]
      n_miss <- vapply(strata_names, function(lvl) {
        sum(as.character(grp_vec) == lvl & !complete_mask, na.rm = TRUE)
      }, integer(1L))
      n_disp <- if (miss_yn) n_valid + n_miss else n_valid
    }
    
    med_str <- fmt_num(med_vals, nd_num)
    ci_str <- paste0("(", fmt_num(lcl_vals, nd_num), ", ", fmt_num(ucl_vals, nd_num), ")")
    
    is_grouped <- nrow(tbl) > 1L
    show_table_test <- isTRUE(testyn) && is_grouped
    show_plot_pval  <- isTRUE(plot_pvalue) && is_grouped
    exp_str   <- rep("", nrow(tbl))
    chisq_str <- rep("", nrow(tbl))
    pval_str  <- rep("", nrow(tbl))
    pval_lr   <- NA_real_
    
    if (is_grouped) {
      sd <- survival::survdiff(fml, data = dt_clean)
      exp_str <- sprintf(paste0("%.", nd_num, "f"), as.numeric(sd$exp))
      df_lr <- length(sd$n) - 1L
      pval_lr <- stats::pchisq(sd$chisq, df = df_lr, lower.tail = FALSE)
      if (show_table_test) {
        chisq_str[1L] <- sprintf("%.*f (df = %d)", nd_num, sd$chisq, df_lr)
        pval_str[1L] <- fmt_pval(pval_lr)
      }
    }
    
    df_ev <- data.frame(
      Group = strata_names,
      N = n_disp,
      Mis = n_miss,
      Events = n_events,
      Expected = exp_str,
      Censored = n_censored,
      stringsAsFactors = FALSE
    )
    
    df_med <- data.frame(
      Group = strata_names,
      Median = med_str,
      Ci = ci_str,
      Chisq = chisq_str,
      Pval = pval_str,
      stringsAsFactors = FALSE
    )
    
    if (!is.null(panel_level)) {
      panel_col_vals <- c(panel_level, rep("", nrow(df_ev) - 1L))
      df_ev <- cbind(Panel = panel_col_vals, df_ev, stringsAsFactors = FALSE)
      df_med <- cbind(Panel = panel_col_vals, df_med, stringsAsFactors = FALSE)
      if (!has_group) {
        df_ev$Group <- NULL
        df_med$Group <- NULL
      }
    }
    
    col_pos <- ((panel_idx - 1L) %% ncol_grid) + 1L
    sub_ylab <- if (is_multi_panel && col_pos > 1L) NULL else ylab
    
    p_sub <- plot_km(
      fit = fit,
      data = dt_clean,
      conf_int = conf_int,
      censor_marks = censor_marks,
      median_line = median_line,
      risk_table = risk_table,
      risk_format = risk_format,
      pvalue = if (show_plot_pval) pval_lr else FALSE,
      clean_strata = clean_strata,
      x_breaks = eff_x_breaks,
      xlab = xlab,
      ylab = sub_ylab,
      risk_title = risk_title,
      palette = palette,
      base_size = eff_plot_font
    )
    
    # Apply custom groupby_text to plot legend title if specified
    if (has_group && !is.null(groupby_text) && nzchar(as.character(groupby_text)[1L])) {
      leg_lab <- ggplot2::labs(
        color = as.character(groupby_text)[1L],
        fill  = as.character(groupby_text)[1L]
      )
      if (inherits(p_sub, "ggplot")) {
        p_sub <- p_sub + leg_lab
      } else if (is.list(p_sub) && inherits(p_sub$plot, "ggplot")) {
        p_sub$plot <- p_sub$plot + leg_lab
      }
    }
    
    if (is_multi_panel && !is.null(shared_max_x) && is.finite(shared_max_x)) {
      x_coord <- ggplot2::coord_cartesian(xlim = c(0, shared_max_x))
      if (inherits(p_sub, "ggplot")) {
        p_sub <- p_sub + x_coord
      } else if (is.list(p_sub)) {
        if (inherits(p_sub$plot, "ggplot"))  p_sub$plot  <- p_sub$plot + x_coord
        if (inherits(p_sub$table, "ggplot")) p_sub$table <- p_sub$table + x_coord
      }
    }
    
    list(
      df_events = df_ev,
      df_medians = df_med,
      is_grouped = is_grouped,
      show_table_test = show_table_test,
      panel_label = panel_strip,
      plot = p_sub
    )
  }
  
  if (!has_panel) {
    res_list <- list(
      compute_subset_km(dt, panel_level = NULL, panel_strip = NULL, panel_idx = 1L, ncol_grid = 1L)
    )
    panel_start_rows <- integer(0)
  } else {
    ncol_grid <- min(length(panel_levels), 2L)
    res_list <- lapply(seq_along(panel_levels), function(idx) {
      lvl <- panel_levels[idx]
      row_mask <- !is.na(dt[[panel_by]]) & as.character(dt[[panel_by]]) == lvl
      strip_txt <- if (nzchar(panel_title_prefix)) {
        paste0(panel_title_prefix, ": ", lvl)
      } else {
        lvl
      }
      compute_subset_km(
        dt[row_mask, ],
        panel_level = lvl,
        panel_strip = strip_txt,
        panel_idx = idx,
        ncol_grid = ncol_grid
      )
    })
    
    row_counts <- vapply(res_list, function(x) nrow(x$df_events), integer(1L))
    if (length(row_counts) > 1L) {
      panel_start_rows <- cumsum(row_counts[-length(row_counts)]) + 1L
    } else {
      panel_start_rows <- integer(0)
    }
  }
  
  df_events <- do.call(rbind, lapply(res_list, `[[`, "df_events"))
  df_medians <- do.call(rbind, lapply(res_list, `[[`, "df_medians"))
  row.names(df_events) <- NULL
  row.names(df_medians) <- NULL
  
  any_grouped <- any(vapply(res_list, `[[`, logical(1L), "is_grouped"))
  any_table_test <- any(vapply(res_list, `[[`, logical(1L), "show_table_test"))
  
  # --- 2A. EVENT SUMMARY TABLE ---
  panel_col_header <- if (nzchar(panel_title_prefix)) panel_title_prefix else panel_by
  lead_headers <- if (has_panel) {
    if (has_group) c(panel_col_header, group_col_header) else panel_col_header
  } else {
    group_col_header
  }
  
  headers_events <- c(
    lead_headers,
    "N",
    miss_text,
    "Events",
    "Expected<sup>1</sup>",
    "Censored"
  )
  
  if (!miss_yn) {
    df_events$Mis <- NULL
    headers_events <- headers_events[headers_events != miss_text]
  }
  if (!any_grouped) {
    df_events$Expected <- NULL
    headers_events <- headers_events[headers_events != "Expected<sup>1</sup>"]
    footnotes_events <- NULL
  } else {
    footnotes_events <- "<i>Expected number of events under the null hypothesis of equal survival across groups.</i>"
  }
  
  table_events_out <- style_km_table(
    df = df_events,
    headers = headers_events,
    title_text = "Event Summary",
    footnotes_vec = footnotes_events,
    has_panel_col = has_panel && has_group,
    panel_start_rows = panel_start_rows
  )
  
  # --- 2B. MEDIAN ESTIMATES & INFERENCE TABLE ---
  headers_medians <- c(
    lead_headers,
    "Median<sup>1</sup>",
    paste0(round(conf_level * 100, 2), "% CI for Median<sup>1</sup>"),
    "Log-rank &chi;<sup>2</sup>",
    "P-value<sup>2</sup>"
  )
  
  fn1_med <- paste0(
    "<i>Kaplan-Meier product-limit estimate (",
    conf_type,
    " confidence interval); NR: Not Reached.</i>"
  )
  
  if (!any_table_test) {
    df_medians$Chisq <- NULL
    df_medians$Pval <- NULL
    headers_medians <- headers_medians[
      !headers_medians %in% c("Log-rank &chi;<sup>2</sup>", "P-value<sup>2</sup>")
    ]
    footnotes_medians <- fn1_med
  } else {
    fn2_med <- "<i>Log-rank (Mantel-Haenszel) test comparing survival distributions across groups.</i>"
    footnotes_medians <- c(fn1_med, fn2_med)
  }
  
  table_medians_out <- style_km_table(
    df = df_medians,
    headers = headers_medians,
    title_text = "Median Survival Estimates",
    footnotes_vec = footnotes_medians,
    has_panel_col = has_panel && has_group,
    panel_start_rows = panel_start_rows
  )
  
  # --- 3. BUILD / FACET THE KAPLAN-MEIER PLOT ---
  panel_plots <- lapply(res_list, `[[`, "plot")
  
  if (length(panel_plots) == 1L) {
    plot_out <- panel_plots[[1L]]
    if (has_panel && !is.null(res_list[[1L]]$panel_label)) {
      lbl <- res_list[[1L]]$panel_label
      if (inherits(plot_out, "ggplot")) {
        plot_out <- plot_out + ggplot2::ggtitle(lbl)
      } else if (is.list(plot_out) && inherits(plot_out$plot, "ggplot")) {
        plot_out$plot <- plot_out$plot + ggplot2::ggtitle(lbl)
      }
    }
  } else {
    # Prevent ggplotGrob() from opening an interactive R Graphics window in jamovi
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    
    # Extract a single shared legend from the first grouped panel
    shared_legend <- NULL
    if (has_group) {
      for (p in panel_plots) {
        p_main <- if (inherits(p, "ggplot")) p else if (is.list(p)) p$plot else NULL
        if (inherits(p_main, "ggplot")) {
          g_tmp <- ggplot2::ggplotGrob(
            p_main + ggplot2::theme(
              legend.position = "top",
              legend.justification = "center",
              legend.title = ggplot2::element_text(face = "bold", size = eff_plot_font * 0.85),
              legend.text  = ggplot2::element_text(size = eff_plot_font * 0.8)
            )
          )
          leg_idx <- which(vapply(g_tmp$grobs, function(x) x$name, character(1L)) == "guide-box")
          if (length(leg_idx) > 0L) {
            shared_legend <- g_tmp$grobs[[leg_idx[1L]]]
            break
          }
        }
      }
    }
    
    strip_h_npc <- 0.085
    
    grobs <- lapply(seq_along(panel_plots), function(idx) {
      p   <- panel_plots[[idx]]
      lbl <- res_list[[idx]]$panel_label
      
      # Facet-style strip header grob
      strip_grob <- grid::grobTree(
        grid::rectGrob(
          gp = grid::gpar(fill = "#EBEBEB", col = "#B0B0B0", lwd = 1)
        ),
        grid::textGrob(
          label = lbl,
          gp = grid::gpar(fontface = "bold", col = "#222222", fontsize = eff_plot_font * 0.85)
        )
      )
      
      no_leg <- ggplot2::theme(
        legend.position = "none",
        plot.margin = ggplot2::margin(t = 2, r = 6, b = 2, l = 4, unit = "pt")
      )
      
      body_grob <- if (inherits(p, "ggplot")) {
        ggplot2::ggplotGrob(p + no_leg)
      } else if (is.list(p) && inherits(p$plot, "ggplot")) {
        g_top <- ggplot2::ggplotGrob(p$plot + no_leg)
        if (!is.null(p$table) && inherits(p$table, "ggplot")) {
          g_bot <- ggplot2::ggplotGrob(
            p$table + ggplot2::theme(
              plot.margin = ggplot2::margin(t = 0, r = 6, b = 4, l = 4, unit = "pt")
            )
          )
          max_w <- grid::unit.pmax(g_top$widths, g_bot$widths)
          g_top$widths <- max_w
          g_bot$widths <- max_w
          
          n_st  <- if (!is.null(p$n_strata)) p$n_strata else 1L
          tbl_h <- min(0.42, 0.14 + 0.05 * n_st)
          plt_h <- 1 - tbl_h
          
          grid::grobTree(
            grid::grobTree(g_top, vp = grid::viewport(y = 1 - plt_h / 2, height = plt_h)),
            grid::grobTree(g_bot, vp = grid::viewport(y = tbl_h / 2, height = tbl_h))
          )
        } else {
          g_top
        }
      } else {
        grid::nullGrob()
      }
      
      # Outer border + padded panel viewport
      grid::grobTree(
        grid::grobTree(
          strip_grob,
          vp = grid::viewport(y = 1 - strip_h_npc / 2, height = strip_h_npc)
        ),
        grid::grobTree(
          body_grob,
          vp = grid::viewport(y = (1 - strip_h_npc) / 2, height = 1 - strip_h_npc)
        ),
        vp = grid::viewport(width = 0.96, height = 0.96)
      )
    })
    
    n_panels  <- length(grobs)
    ncol_grid <- min(n_panels, 2L)
    nrow_grid <- ceiling(n_panels / ncol_grid)
    
    vp_grobs <- lapply(seq_along(grobs), function(idx) {
      r <- (idx - 1L) %/% ncol_grid + 1L
      c <- (idx - 1L) %% ncol_grid + 1L
      vp <- grid::viewport(
        x      = (c - 0.5) / ncol_grid,
        y      = 1 - (r - 0.5) / nrow_grid,
        width  = 1 / ncol_grid,
        height = 1 / nrow_grid
      )
      grid::grobTree(grobs[[idx]], vp = vp)
    })
    
    panels_tree <- do.call(grid::grobTree, vp_grobs)
    
    if (!is.null(shared_legend)) {
      leg_h_npc <- 0.07
      combined_grob <- grid::grobTree(
        grid::grobTree(
          shared_legend,
          vp = grid::viewport(y = 1 - leg_h_npc / 2, height = leg_h_npc)
        ),
        grid::grobTree(
          panels_tree,
          vp = grid::viewport(y = (1 - leg_h_npc) / 2, height = 1 - leg_h_npc)
        )
      )
    } else {
      combined_grob <- panels_tree
    }
    
    plot_out <- ggplot2::ggplot() +
      ggplot2::annotation_custom(combined_grob) +
      ggplot2::theme_void()
  }
  
  list(
    table_events = table_events_out,
    table_medians = table_medians_out,
    plot = plot_out
  )
}