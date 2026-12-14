#' @title Generate a Forest Plot of Post-Hoc Pairwise Comparison Results for Repeated-Measures ANOVA
#'
#' @description This function performs post-hoc pairwise comparisons for one-way (`group = NULL`)
#'   or two-way (`group != NULL`) repeated-measures ANOVA designs and generates a forest plot
#'   to visualize the point estimates and confidence intervals of the differences using base R
#'   and `data.table` (no `rstatix` or `dplyr`). Within-subject contrasts are paired by
#'   `subject_id`, while between-group contrasts at each `by` level are evaluated as independent
#'   comparisons.
#'
#' @param data A `data.frame` or `data.table` containing the variables.
#' @param variable A character string specifying the name of the continuous dependent variable.
#' @param by A character string specifying the name of the within-subject categorical variable
#'   (e.g., time point or condition).
#' @param subject_id A character string specifying the name of the subject/patient ID variable
#'   used to pair repeated observations from the same individual.
#' @param group An optional character string specifying a between-subjects grouping variable
#'   (e.g., `"Treatment"` or `"Diet"`). Default is `NULL`.
#' @param ev A logical value (`FALSE` by default) specifying whether equal variances are assumed
#'   for between-group comparisons when `group` is provided.
#' @param miss_yn A logical value indicating whether missing values are retained before pairwise
#'   complete-case matching. Defaults to `FALSE`.
#' @param type A character string specifying the type of post-hoc test to perform and the
#'   p-value adjustment method. Valid options are:
#'   \itemize{
#'     \item `"none"`: No p-value adjustment.
#'     \item `"holm"`: Holm (1979) method (default).
#'     \item `"hochberg"`: Hochberg (1988) method.
#'     \item `"hommel"`: Hommel (1988) method.
#'     \item `"bonferroni"`: Bonferroni correction.
#'     \item `"tukey"`: Tukey's studentized range test (Tukey, 1949).
#'   }
#' @param compare When `group` is specified, a character string controlling which simple-effects
#'   comparisons to plot: `"both"` (default; between groups at each `by` level and across `by`
#'   levels within each `group`), `"group"` (between groups at each `by` level only), or `"by"`
#'   (across `by` levels within each `group` only). Ignored when `group = NULL`.
#'
#' @return A `ggplot` object representing the forest plot of the repeated-measures pairwise
#'   comparisons.
#'
#' @references
#' \itemize{
#'   \item Holm, S. (1979). A simple sequentially rejective multiple test procedure. \emph{Scandinavian Journal of Statistics}, 6, 65–70.
#'   \item Hochberg, Y. (1988). A sharper Bonferroni procedure for multiple tests of significance. \emph{Biometrika}, 75, 800–803.
#'   \item Hommel, G. (1988). A stagewise rejective multiple test procedure based on a modified Bonferroni test. \emph{Biometrika}, 75, 383–386.
#'   \item Tukey, J. W. (1949). The problem of multiple comparisons. Unpublished manuscript.
#' }
#'
#' @seealso \code{\link[stats]{t.test}}, \code{\link[stats]{p.adjust}}, \code{\link[stats]{qtukey}}
#' @importFrom stats t.test p.adjust aov ptukey qtukey complete.cases as.formula
#' @importFrom data.table as.data.table data.table rbindlist copy fcase
#' @importFrom utils combn
#' @importFrom ggplot2 ggplot aes geom_errorbar geom_point geom_vline scale_y_discrete facet_wrap labs theme_minimal theme element_text
#'
#' @examples
#' data(ChickWeight)
#' cw_sub <- subset(ChickWeight, Time %in% c(0, 4, 8, 12))
#' cw_sub$Time <- as.factor(cw_sub$Time)
#'
#' # 1. Forest plot for one-way repeated-measures ANOVA (paired across Time)
#' plot1 <- rcs_rm_anova_ph_interval_plot(
#'   data = cw_sub,
#'   variable = "weight",
#'   by = "Time",
#'   subject_id = "Chick",
#'   type = "bonferroni"
#' )
#' print(plot1)
#'
#' # 2. Forest plot for two-way repeated-measures ANOVA (Diet groups x Time)
#' plot2 <- rcs_rm_anova_ph_interval_plot(
#'   data = cw_sub,
#'   variable = "weight",
#'   by = "Time",
#'   subject_id = "Chick",
#'   group = "Diet",
#'   type = "tukey",
#'   compare = "group"
#' )
#' print(plot2)
#'
#' @export
rcs_rm_anova_ph_interval_plot <- function(data, variable, by, subject_id, group = NULL,
                                          ev = FALSE, miss_yn = FALSE, type = "holm",
                                          compare = "both") {
  
  cole <- 0.95
  has_group <- !is.null(group) && nzchar(as.character(group))
  
  if (!compare %in% c("both", "group", "by")) compare <- "both"
  
  # --- 1. PREPARE DATA AND CHECK SIZES ---
  if (is.null(data) ||
      is.null(variable)   || length(variable)   == 0 || !nzchar(as.character(variable[1])) ||
      is.null(by)         || length(by)         == 0 || !nzchar(as.character(by[1])) ||
      is.null(subject_id) || length(subject_id) == 0 || !nzchar(as.character(subject_id[1]))) {
    return(NULL)
  }
  
  variable   <- as.character(variable[1])
  by         <- as.character(by[1])
  subject_id <- as.character(subject_id[1])
  has_group  <- !is.null(group) && length(group) > 0 && nzchar(as.character(group[1]))
  if (has_group) group <- as.character(group[1])
  
  dt <- data.table::copy(data.table::as.data.table(data))
  
  req_cols <- c(variable, by, subject_id, if (has_group) group)
  if (!all(req_cols %in% names(dt))) return(NULL)
  
  # Ensure input is a data.table
  #dt <- data.table::copy(data.table::as.data.table(data))
  
  if (!miss_yn) {
    keep_cols <- c(variable, by, subject_id, if (has_group) group)
    dt <- dt[stats::complete.cases(dt[, keep_cols, with = FALSE])]
  }
  
  # Choose the label for the type
  typelab <- data.table::fcase(
    type == "none", "None",
    type == "holm", "Holm",
    type == "hochberg", "Hochberg",
    type == "hommel", "Hommel",
    type == "bonferroni", "Bonferroni",
    type == "tukey", "Tukey",
    default = "Holm"
  )
  
  # Helper: paired pairwise comparisons across levels of `cond_col` matched by `id_col`
  run_paired_block <- function(sub_dt, cond_col, id_col, stratum_label = NULL) {
    cond_levels <- levels(factor(sub_dt[[cond_col]]))
    if (length(cond_levels) < 2) return(NULL)
    pairs <- utils::combn(cond_levels, 2, simplify = FALSE)
    num_comp <- length(pairs)
    adj_conf <- if (type == "bonferroni") 1 - (1 - cole) / num_comp else cole
    
    if (type == "tukey") {
      y_v <- sub_dt[[variable]]
      c_v <- factor(sub_dt[[cond_col]])
      s_v <- factor(sub_dt[[id_col]])
      ok  <- stats::complete.cases(y_v, c_v, s_v)
      fit_rm  <- stats::aov(y_v[ok] ~ c_v[ok] + s_v[ok])
      s_tab   <- summary(fit_rm)[[1]]
      err_idx <- which(trimws(rownames(s_tab)) == "Residuals")
      ms_err  <- s_tab[err_idx, "Mean Sq"]
      df_err  <- s_tab[err_idx, "Df"]
      k_means <- length(cond_levels)
    }
    
    res_list <- lapply(pairs, function(p) {
      g1 <- p[1]
      g2 <- p[2]
      
      d1 <- sub_dt[as.character(get(cond_col)) == g1, .(id = get(id_col), y1 = get(variable))]
      d2 <- sub_dt[as.character(get(cond_col)) == g2, .(id = get(id_col), y2 = get(variable))]
      m  <- merge(d1, d2, by = "id")
      m  <- m[stats::complete.cases(y1, y2)]
      
      if (nrow(m) < 2) {
        return(data.table::data.table(
          stratum   = if (is.null(stratum_label)) "" else stratum_label,
          contrast  = paste(g1, g2, sep = " - "),
          estimate  = NA_real_,
          conf.low  = NA_real_,
          conf.high = NA_real_,
          p         = NA_real_
        ))
      }
      
      est <- mean(m$y1 - m$y2)
      
      if (type == "tukey") {
        n_pair  <- nrow(m)
        se_diff <- sqrt(2 * ms_err / n_pair)
        q_stat  <- abs(est) / sqrt(ms_err / n_pair)
        p_val   <- stats::ptukey(q_stat, nmeans = k_means, df = df_err, lower.tail = FALSE)
        q_crit  <- stats::qtukey(cole, nmeans = k_means, df = df_err) / sqrt(2)
        c_low   <- est - q_crit * se_diff
        c_high  <- est + q_crit * se_diff
      } else {
        t_res  <- stats::t.test(m$y1, m$y2, paired = TRUE, conf.level = adj_conf)
        c_low  <- t_res$conf.int[1]
        c_high <- t_res$conf.int[2]
        p_val  <- t_res$p.value
      }
      
      data.table::data.table(
        stratum   = if (is.null(stratum_label)) "" else stratum_label,
        contrast  = paste(g1, g2, sep = " - "),
        estimate  = est,
        conf.low  = c_low,
        conf.high = c_high,
        p         = p_val
      )
    })
    
    blk <- data.table::rbindlist(res_list)
    if (type %in% c("none", "tukey")) {
      blk[, p.adj := p]
    } else {
      blk[, p.adj := stats::p.adjust(p, method = type)]
    }
    blk[, p := NULL]
    return(blk)
  }
  
  # Helper: unpaired pairwise comparisons across levels of `grp_col` at a fixed `by` level
  run_unpaired_block <- function(sub_dt, grp_col, stratum_label) {
    grp_levels <- levels(factor(sub_dt[[grp_col]]))
    if (length(grp_levels) < 2) return(NULL)
    pairs <- utils::combn(grp_levels, 2, simplify = FALSE)
    num_comp <- length(pairs)
    adj_conf <- if (type == "bonferroni") 1 - (1 - cole) / num_comp else cole
    
    if (type == "tukey") {
      formu_sub <- stats::as.formula(paste(variable, "~", grp_col))
      fit_aov <- stats::aov(formu_sub, data = sub_dt)
      th <- stats::TukeyHSD(fit_aov)[[1]]
      split_names <- strsplit(rownames(th), "-")
      
      blk <- data.table::rbindlist(lapply(seq_len(nrow(th)), function(i) {
        data.table::data.table(
          stratum   = stratum_label,
          contrast  = paste(split_names[[i]][2], split_names[[i]][1], sep = " - "),
          estimate  = -th[i, "diff"],
          conf.low  = -th[i, "upr"],
          conf.high = -th[i, "lwr"],
          p.adj     = th[i, "p adj"]
        )
      }))
      return(blk)
    }
    
    res_list <- lapply(pairs, function(p) {
      g1 <- p[1]
      g2 <- p[2]
      x1 <- sub_dt[as.character(get(grp_col)) == g1, get(variable)]
      x2 <- sub_dt[as.character(get(grp_col)) == g2, get(variable)]
      x1 <- x1[!is.na(x1)]
      x2 <- x2[!is.na(x2)]
      
      if (length(x1) < 2 || length(x2) < 2) {
        return(data.table::data.table(
          stratum   = stratum_label,
          contrast  = paste(g1, g2, sep = " - "),
          estimate  = NA_real_,
          conf.low  = NA_real_,
          conf.high = NA_real_,
          p         = NA_real_
        ))
      }
      
      t_res <- stats::t.test(x1, x2, paired = FALSE, var.equal = ev, conf.level = adj_conf)
      data.table::data.table(
        stratum   = stratum_label,
        contrast  = paste(g1, g2, sep = " - "),
        estimate  = mean(x1) - mean(x2),
        conf.low  = t_res$conf.int[1],
        conf.high = t_res$conf.int[2],
        p         = t_res$p.value
      )
    })
    
    blk <- data.table::rbindlist(res_list)
    if (type == "none") {
      blk[, p.adj := p]
    } else {
      blk[, p.adj := stats::p.adjust(p, method = type)]
    }
    blk[, p := NULL]
    return(blk)
  }
  
  # --- RUN COMPARISONS ---
  if (!has_group) {
    if (nlevels(factor(dt[[by]])) < 2) {
      stop("The grouping variable must have at least 2 levels.")
    }
    out <- run_paired_block(dt, cond_col = by, id_col = subject_id)
    if (is.null(out) || nrow(out) == 0) return(NULL)
    out[, stratum := NULL]
    out <- out[stats::complete.cases(estimate, conf.low, conf.high)]
    if (nrow(out) == 0) return(NULL)
    
    plot_intervals <- ggplot2::ggplot(out, ggplot2::aes(x = estimate, y = contrast)) +
      ggplot2::geom_errorbar(
        ggplot2::aes(xmin = conf.low, xmax = conf.high),
        orientation = "y",
        width = 0.2,
        linewidth = 1.2
      ) +
      ggplot2::geom_point(size = 3) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "blue", linewidth = 2) +
      ggplot2::scale_y_discrete(limits = rev(out$contrast)) +
      ggplot2::labs(
        title = "Interval Plot of Repeated-Measures Differences",
        subtitle = paste0("Confidence intervals (method = ", typelab, "; paired by ", subject_id, ")"),
        x = "Difference (Point Estimate)",
        y = "Contrast"
      )
  } else {
    by_levels  <- levels(factor(dt[[by]]))
    grp_levels <- levels(factor(dt[[group]]))
    if (length(by_levels) < 2 || length(grp_levels) < 2) {
      stop("Both 'by' and 'group' must have at least 2 levels.")
    }
    
    blocks <- list()
    
    if (compare %in% c("both", "group")) {
      grp_blocks <- lapply(by_levels, function(b_lvl) {
        sub_b <- dt[as.character(get(by)) == b_lvl]
        run_unpaired_block(sub_b, grp_col = group, stratum_label = paste0(by, " = ", b_lvl))
      })
      blocks <- c(blocks, grp_blocks)
    }
    
    if (compare %in% c("both", "by")) {
      by_blocks <- lapply(grp_levels, function(g_lvl) {
        sub_g <- dt[as.character(get(group)) == g_lvl]
        run_paired_block(sub_g, cond_col = by, id_col = subject_id, stratum_label = paste0(group, " = ", g_lvl))
      })
      blocks <- c(blocks, by_blocks)
    }
    
    out <- data.table::rbindlist(blocks, fill = TRUE)
    if (is.null(out) || nrow(out) == 0) return(NULL)
    out <- out[stats::complete.cases(estimate, conf.low, conf.high)]
    if (nrow(out) == 0) return(NULL)
    
    # Preserve stratum order and reverse contrast order top-to-bottom within each facet
    stratum_order <- unique(out$stratum)
    out[, stratum := factor(stratum, levels = stratum_order)]
    contrast_order <- rev(unique(out$contrast))
    out[, contrast := factor(contrast, levels = contrast_order)]
    
    plot_intervals <- ggplot2::ggplot(out, ggplot2::aes(x = estimate, y = contrast)) +
      ggplot2::geom_errorbar(
        ggplot2::aes(xmin = conf.low, xmax = conf.high),
        orientation = "y",
        width = 0.2,
        linewidth = 1.2
      ) +
      ggplot2::geom_point(size = 3) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed", color = "blue", linewidth = 2) +
      ggplot2::facet_wrap(~stratum, scales = "free_y", ncol = 1) +
      ggplot2::labs(
        title = "Interval Plot of Repeated-Measures Differences",
        subtitle = paste0("Confidence intervals (method = ", typelab, ")"),
        x = "Difference (Point Estimate)",
        y = "Contrast"
      )
  }
  
  # Customize the theme to match rcs_anova_ph_interval_plot
  plot_intervals <- plot_intervals +
    ggplot2::theme_minimal(base_size = 18) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 22, face = "bold"),
      plot.subtitle = ggplot2::element_text(size = 18),
      axis.title = ggplot2::element_text(size = 20),
      axis.text = ggplot2::element_text(size = 22),
      strip.text = ggplot2::element_text(size = 18, face = "bold"),
      legend.title = ggplot2::element_text(size = 18),
      legend.text = ggplot2::element_text(size = 16)
    )
  
  return(plot_intervals)
}