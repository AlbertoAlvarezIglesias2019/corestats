#' @title Generate an HTML Table of Post-Hoc Pairwise Comparisons for Repeated-Measures ANOVA
#'
#' @description This function performs post-hoc pairwise comparisons for one-way (`group = NULL`)
#'   or two-way (`group != NULL`) repeated-measures ANOVA designs and formats the results into a
#'   styled HTML table using base R and `data.table`. Within-subject time/condition contrasts
#'   are automatically paired by `subject_id`, while between-group contrasts at each time point
#'   are evaluated as independent comparisons.
#'
#' @param data A `data.frame` or `data.table` containing the variables.
#' @param variable A character string specifying the name of the continuous dependent variable.
#' @param by A character string specifying the name of the within-subject categorical variable
#'   (e.g., time point or condition).
#' @param subject_id A character string specifying the name of the subject/patient ID variable
#'   used to pair repeated observations from the same individual.
#' @param group An optional character string specifying a between-subjects grouping variable
#'   (e.g., `"Treatment"` or `"Diet"`). Default is `NULL`.
#' @param nd_num An integer specifying the number of decimal places for formatting estimates
#'   and confidence intervals. Defaults to `1`.
#' @param ev A logical value (`FALSE` by default) specifying whether equal variances are assumed
#'   for between-group comparisons when `group` is provided.
#' @param font_size A numeric value for the font size of the table. Defaults to `14`.
#' @param miss_yn A logical value indicating whether missing values are retained before pairwise
#'   complete-case matching. Defaults to `FALSE`.
#' @param type A character string specifying the post-hoc test / p-value adjustment method.
#'   Valid options are:
#'   \itemize{
#'     \item `"none"`: No p-value adjustment.
#'     \item `"holm"`: Holm (1979) method (default).
#'     \item `"hochberg"`: Hochberg (1988) method.
#'     \item `"hommel"`: Hommel (1988) method.
#'     \item `"bonferroni"`: Bonferroni correction.
#'     \item `"tukey"`: Tukey's studentized range test.
#'   }
#' @param compare When `group` is specified, a character string controlling which simple-effects
#'   comparisons to include: `"both"` (default; between groups at each `by` level and across
#'   `by` levels within each `group`), `"group"` (between groups at each `by` level only), or
#'   `"by"` (across `by` levels within each `group` only). Ignored when `group = NULL`.
#'
#' @return A `kableExtra` HTML table object.
#'
#' @references
#' \itemize{
#'   \item Holm, S. (1979). A simple sequentially rejective multiple test procedure. \emph{Scandinavian Journal of Statistics}, 6, 65–70.
#'   \item Hochberg, Y. (1988). A sharper Bonferroni procedure for multiple tests of significance. \emph{Biometrika}, 75, 800–803.
#'   \item Hommel, G. (1988). A stagewise rejective multiple test procedure based on a modified Bonferroni test. \emph{Biometrika}, 75, 383–386.
#' }
#'
#' @seealso \code{\link[stats]{t.test}}, \code{\link[stats]{p.adjust}}, \code{\link[stats]{ptukey}}
#' @importFrom stats t.test p.adjust aov ptukey qtukey complete.cases
#' @importFrom data.table as.data.table data.table rbindlist copy
#' @importFrom utils combn
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
#'
#' @examples
#' data(ChickWeight)
#' cw_sub <- subset(ChickWeight, Time %in% c(0, 4, 8, 12))
#' cw_sub$Time <- as.factor(cw_sub$Time)
#'
#' # 1. One-way repeated-measures post-hoc comparisons (paired across Time)
#' rcs_rm_anova_posthoc(
#'   data = cw_sub,
#'   variable = "weight",
#'   by = "Time",
#'   subject_id = "Chick",
#'   nd_num = 1,
#'   font_size = 14,
#'   type = "holm"
#' )
#'
#' # 2. Two-way repeated-measures post-hoc comparisons (Diet groups x Time)
#' rcs_rm_anova_posthoc(
#'   data = cw_sub,
#'   variable = "weight",
#'   by = "Time",
#'   subject_id = "Chick",
#'   group = "Diet",
#'   nd_num = 1,
#'   font_size = 14,
#'   type = "bonferroni",
#'   compare = "both"
#' )
#'
#' @export
rcs_rm_anova_posthoc <- function(data, variable, by, subject_id, group = NULL,
                                 nd_num = 1, ev = FALSE, font_size = 14,
                                 miss_yn = FALSE, type = "holm", compare = "both") {
  
  cole <- 0.95
  nd <- nd_num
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
  
  
  #dt <- data.table::copy(data.table::as.data.table(data))
  
  if (!miss_yn) {
    keep_cols <- c(variable, by, subject_id, if (has_group) group)
    dt <- dt[stats::complete.cases(dt[, keep_cols, with = FALSE])]
  }
  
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
    
    # For Tukey on repeated measures, extract within-subject MS_Error and df_Error
    if (type == "tukey") {
      y_v <- sub_dt[[variable]]
      c_v <- factor(sub_dt[[cond_col]])
      s_v <- factor(sub_dt[[id_col]])
      ok  <- stats::complete.cases(y_v, c_v, s_v)
      fit_rm <- stats::aov(y_v[ok] ~ c_v[ok] + s_v[ok])
      s_tab  <- summary(fit_rm)[[1]]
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
          stratum  = if (is.null(stratum_label)) "" else stratum_label,
          contrast = paste(g1, g2, sep = " - "),
          estimate = NA_real_,
          conf.low = NA_real_,
          conf.high = NA_real_,
          p = NA_real_
        ))
      }
      
      est <- mean(m$y1 - m$y2)
      
      if (type == "tukey") {
        n_pair <- nrow(m)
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
  
  # --- 2. RUN COMPARISONS ---
  if (!has_group) {
    if (nlevels(factor(dt[[by]])) < 2) {
      stop("The grouping variable must have at least 2 levels.")
    }
    out <- run_paired_block(dt, cond_col = by, id_col = subject_id)
    if (is.null(out) || nrow(out) == 0) return(NULL)
    out[, stratum := NULL]
    
    foot_note_txt <- paste0(
      "<i>Using a ", typelab, " correction on subject-paired comparisons (matched by ", subject_id, ").</i>"
    )
  } else {
    by_levels  <- levels(factor(dt[[by]]))
    grp_levels <- levels(factor(dt[[group]]))
    if (length(by_levels) < 2 || length(grp_levels) < 2) {
      stop("Both 'by' and 'group' must have at least 2 levels.")
    }
    
    blocks <- list()
    
    # Block A: Compare between groups at each time/condition level (unpaired)
    if (compare %in% c("both", "group")) {
      grp_blocks <- lapply(by_levels, function(b_lvl) {
        sub_b <- dt[as.character(get(by)) == b_lvl]
        run_unpaired_block(sub_b, grp_col = group, stratum_label = paste0(by, " = ", b_lvl))
      })
      blocks <- c(blocks, grp_blocks)
    }
    
    # Block B: Compare across time/condition levels within each group (paired by subject_id)
    if (compare %in% c("both", "by")) {
      by_blocks <- lapply(grp_levels, function(g_lvl) {
        sub_g <- dt[as.character(get(group)) == g_lvl]
        run_paired_block(sub_g, cond_col = by, id_col = subject_id, stratum_label = paste0(group, " = ", g_lvl))
      })
      blocks <- c(blocks, by_blocks)
    }
    
    out <- data.table::rbindlist(blocks, fill = TRUE)
    if (is.null(out) || nrow(out) == 0) return(NULL)
    
    foot_note_txt <- paste0(
      "<i>Using a ", typelab, " correction within each stratum. ",
      "Comparisons across ", group, " are unpaired; comparisons across ", by,
      " are paired by ", subject_id, ".</i>"
    )
  }
  
  # --- 3. FORMAT TABLE DATA ---
  dframe <- data.table::copy(out)
  dframe[, `:=`(
    estimate  = ndformat(estimate, nd),
    conf.low  = ndformat(conf.low, nd),
    conf.high = ndformat(conf.high, nd),
    p.adj     = pvformat(p.adj)
  )]
  dframe[, Ci := ifelse(conf.low == "" | conf.high == "", "", paste0("(", conf.low, ", ", conf.high, ")"))]
  
  if (!has_group) {
    dframe <- dframe[, .(contrast, estimate, Ci, p.adj)]
    col_headers_html <- c("Contrast", "Diff in Means", "95% adjusted CI<sup>1</sup>", "Adjusted P-value<sup>1</sup>")
    alit <- "lccc"
  } else {
    dframe <- dframe[, .(stratum, contrast, estimate, Ci, p.adj)]
    col_headers_html <- c("Stratum", "Contrast", "Diff in Means", "95% adjusted CI<sup>1</sup>", "Adjusted P-value<sup>1</sup>")
    alit <- "llccc"
  }
  
  dframe <- as.data.frame(dframe)
  row.names(dframe) <- NULL
  
  caption_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Post-Hoc Pairwise Comparisons (Repeated-Measures)</p>"
  )
  
  table_out <- knitr::kable(
    dframe,
    format = "html",
    align = alit,
    col.names = col_headers_html,
    caption = caption_html,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:ncol(dframe),
      border_left = "0.5px solid #ddd",
      border_right = "0.5px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 1:nrow(dframe),
      extra_css = "border-top: 1px solid #ddd;"
    ) |>
    kableExtra::row_spec(
      row = nrow(dframe),
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    ) |>
    kableExtra::footnote(
      number = foot_note_txt,
      escape = FALSE
    )
  
  if (has_group) {
    table_out <- table_out |>
      kableExtra::column_spec(column = 1, bold = TRUE)
  }
  
  return(table_out)
}