#' @title Repeated-Measures ANOVA Test and Summary Tables (1-Way and 2-Way Group Comparison)
#' @description This function performs a repeated-measures ANOVA test using base R and
#'   `data.table`. When `group = NULL`, it runs a one-way repeated-measures ANOVA across
#'   `by` (partitioning Between vs. Within [Subjects + Error]). When `group` is specified
#'   (e.g., Treated vs. Control), it performs a standard two-way repeated-measures (mixed)
#'   ANOVA, partitioning Between-Subjects (`group` and `Subjects within Group`) and
#'   Within-Subjects (`by`, `group x by` interaction, and `Error`). When `ev = FALSE`,
#'   sphericity/unequal-variance corrections (Greenhouse-Geisser or Huynh-Feldt for
#'   within-subject effects, plus Welch's adjustment for between-group effects) are applied.
#'
#' @param data A `data.frame` or `data.table` containing the variables.
#' @param variable A character string specifying the name of the numeric variable
#'   (dependent variable) for the analysis.
#' @param by A character string specifying the name of the categorical within-subject
#'   variable (e.g., time point or condition).
#' @param subject_id A character string specifying the name of the subject/patient ID
#'   variable identifying repeated observations from the same individual.
#' @param group An optional character string specifying a between-subjects grouping
#'   variable (e.g., `"Treatment"` or `"Diet"`). Default is `NULL`.
#' @param nd_num An integer specifying the number of decimal places for formatting numeric
#'   values in the descriptive statistics table. Defaults to `1`.
#' @param ev A logical value (`TRUE` by default) to assume sphericity and equal variances.
#'   If `FALSE`, applies the within-subject sphericity correction (`correction`) and
#'   Welch's unequal-variance adjustment for between-group comparisons.
#' @param correction A character string specifying the within-subject sphericity correction
#'   used when `ev = FALSE`: `"gg"` for Greenhouse-Geisser (default) or `"hf"` for
#'   Huynh-Feldt.
#' @param font_size An integer specifying the font size for the output tables. Defaults to `14`.
#' @param miss_yn A logical value (`FALSE` by default) to include a missing values column
#'   and missing grouping row in the descriptive statistics table.
#' @param miss_text A character string for the missing values column header and missing
#'   grouping row label. Defaults to `"Mis"`.
#'
#' @return A `list` containing two elements:
#'   \itemize{
#'     \item \strong{table_summ}: A `kableExtra` HTML table with group, Overall, and conditional missing-group counts.
#'     \item \strong{table_infe}: A `kableExtra` HTML table with the repeated-measures ANOVA results,
#'       highlighting the within-subject variance partition.
#'   }
#' @seealso \code{\link[stats]{aov}}, \code{\link[stats]{oneway.test}}, \code{\link[stats]{pf}}
#' @importFrom stats aov oneway.test pf sd cov contr.helmert complete.cases setNames reshape
#' @importFrom data.table as.data.table data.table setnames copy setorderv
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling add_header_above column_spec row_spec footnote
#'
#' @examples
#' data(ChickWeight)
#' cw_sub <- subset(ChickWeight, Time %in% c(0, 4, 8, 12))
#' cw_sub$Time <- as.factor(cw_sub$Time)
#'
#' # 1. One-way repeated-measures ANOVA with Greenhouse-Geisser correction (ev = FALSE)
#' rm_1way <- rcs_rm_anova_test(
#'   data = cw_sub,
#'   variable = "weight",
#'   by = "Time",
#'   subject_id = "Chick",
#'   nd_num = 1,
#'   ev = FALSE,
#'   correction = "gg",
#'   font_size = 14
#' )
#' rm_1way$table_summ
#' rm_1way$table_infe
#'
#' # 2. Two-way repeated-measures ANOVA with unequal-variance corrections
#' rm_2way <- rcs_rm_anova_test(
#'   data = cw_sub,
#'   variable = "weight",
#'   by = "Time",
#'   subject_id = "Chick",
#'   group = "Diet",
#'   nd_num = 1,
#'   ev = FALSE,
#'   correction = "gg",
#'   font_size = 14,
#'   miss_yn = TRUE
#' )
#' rm_2way$table_summ
#' rm_2way$table_infe
#'
#' @export
rcs_rm_anova_test <- function(data, variable, by, subject_id, group = NULL,
                              nd_num = 1, ev = TRUE, correction = "gg",
                              font_size = 14, miss_yn = FALSE,
                              miss_text = "Mis") {
  
  imis <- miss_yn
  nd <- nd_num
  if (!correction %in% c("gg", "hf")) correction <- "gg"
  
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
  
  # Helper: compute Greenhouse-Geisser and Huynh-Feldt epsilon from complete subject x condition matrix
  calc_sphericity_eps <- function(y_v, by_v, subj_v, grp_v = NULL) {
    k <- nlevels(by_v)
    if (k <= 2) return(list(eps = 1, gg = 1, hf = 1, n_comp = nlevels(subj_v)))
    
    df_long <- data.frame(subj = subj_v, cond = by_v, val = y_v)
    if (!is.null(grp_v)) df_long$grp <- grp_v
    
    # Average duplicate subject-condition cells if any exist
    if (is.null(grp_v)) {
      agg <- stats::aggregate(val ~ subj + cond, data = df_long, FUN = mean)
      wide <- stats::reshape(agg, idvar = "subj", timevar = "cond", direction = "wide")
      mat  <- as.matrix(wide[, -1, drop = FALSE])
      ok_r <- stats::complete.cases(mat)
      mat  <- mat[ok_r, , drop = FALSE]
      n_tot <- nrow(mat)
      n_grp <- 1L
      if (n_tot < 2) return(list(eps = 1, gg = 1, hf = 1, n_comp = n_tot))
      S_cov <- stats::cov(mat)
    } else {
      agg <- stats::aggregate(val ~ subj + grp + cond, data = df_long, FUN = mean)
      wide <- stats::reshape(agg, idvar = c("subj", "grp"), timevar = "cond", direction = "wide")
      mat  <- as.matrix(wide[, -(1:2), drop = FALSE])
      ok_r <- stats::complete.cases(mat)
      mat  <- mat[ok_r, , drop = FALSE]
      g_vec <- droplevels(wide$grp[ok_r])
      n_tot <- nrow(mat)
      n_grp <- nlevels(g_vec)
      if (n_tot <= n_grp) return(list(eps = 1, gg = 1, hf = 1, n_comp = n_tot))
      
      # Pooled within-group covariance matrix
      S_pool <- matrix(0, nrow = k, ncol = k)
      for (gl in levels(g_vec)) {
        sub_m <- mat[g_vec == gl, , drop = FALSE]
        if (nrow(sub_m) > 1) {
          S_pool <- S_pool + (nrow(sub_m) - 1) * stats::cov(sub_m)
        }
      }
      S_cov <- S_pool / (n_tot - n_grp)
    }
    
    # Orthonormalized Helmert contrast matrix (k x (k - 1))
    C_mat <- stats::contr.helmert(k)
    C_mat <- apply(C_mat, 2, function(col) col / sqrt(sum(col^2)))
    
    Sigma <- t(C_mat) %*% S_cov %*% C_mat
    evals <- eigen(Sigma, symmetric = TRUE, only.values = TRUE)$values
    evals <- pmax(evals, 0)
    
    denom <- (k - 1) * sum(evals^2)
    if (denom <= 0) return(list(eps = 1, gg = 1, hf = 1, n_comp = n_tot))
    
    eps_gg <- (sum(evals)^2) / denom
    eps_gg <- min(1, max(1 / (k - 1), eps_gg))
    
    hf_denom <- (k - 1) * ((n_tot - n_grp) - (k - 1) * eps_gg)
    eps_hf <- if (hf_denom > 0) {
      (n_tot * (k - 1) * eps_gg - 2) / hf_denom
    } else {
      1
    }
    eps_hf <- min(1, max(eps_gg, eps_hf))
    
    eps_chosen <- if (correction == "hf") eps_hf else eps_gg
    list(eps = eps_chosen, gg = eps_gg, hf = eps_hf, n_comp = n_tot)
  }
  
  var_data  <- dt[[variable]]
  by_data   <- factor(dt[[by]])
  subj_data <- factor(dt[[subject_id]])
  
  if (!has_group) {
    # =========================================================================
    # CASE A: ONE-WAY REPEATED-MEASURES ANOVA (group = NULL)
    # =========================================================================
    valid_idx <- stats::complete.cases(var_data, by_data, subj_data)
    if (sum(valid_idx) < 4) return(NULL)
    
    by_valid   <- droplevels(by_data[valid_idx])
    subj_valid <- droplevels(subj_data[valid_idx])
    var_valid  <- var_data[valid_idx]
    
    if (nlevels(by_valid) < 2 || nlevels(subj_valid) < 2) return(NULL)
    
    fit <- stats::aov(var_valid ~ by_valid + subj_valid)
    aov_summary <- summary(fit)[[1]]
    
    terms <- trimws(rownames(aov_summary))
    idx_between <- which(terms == "by_valid")
    idx_subj    <- which(terms == "subj_valid")
    idx_error   <- which(terms == "Residuals")
    
    if (length(idx_between) == 0 || length(idx_subj) == 0 || length(idx_error) == 0) {
      return(NULL)
    }
    
    ss_between <- aov_summary[idx_between, "Sum Sq"]
    df_between <- aov_summary[idx_between, "Df"]
    
    ss_subj <- aov_summary[idx_subj, "Sum Sq"]
    df_subj <- aov_summary[idx_subj, "Df"]
    ms_subj <- aov_summary[idx_subj, "Mean Sq"]
    
    ss_error <- aov_summary[idx_error, "Sum Sq"]
    df_error <- aov_summary[idx_error, "Df"]
    
    ss_within <- ss_subj + ss_error
    df_within <- df_subj + df_error
    ms_within <- if (df_within > 0) ss_within / df_within else NA_real_
    
    ss_total <- ss_between + ss_within
    df_total <- df_between + df_within
    ms_total <- if (df_total > 0) ss_total / df_total else NA_real_
    
    # Apply sphericity correction if ev = FALSE
    sph <- if (!ev) calc_sphericity_eps(var_valid, by_valid, subj_valid) else list(eps = 1, gg = 1, hf = 1)
    eps <- sph$eps
    
    df_between_adj <- df_between * eps
    df_error_adj   <- df_error * eps
    ms_between_adj <- if (df_between_adj > 0) ss_between / df_between_adj else NA_real_
    ms_error_adj   <- if (df_error_adj > 0) ss_error / df_error_adj else NA_real_
    
    f_stat <- if (!is.na(ms_error_adj) && ms_error_adj > 0) ms_between_adj / ms_error_adj else NA_real_
    p_val  <- if (!is.na(f_stat)) {
      stats::pf(f_stat, df1 = df_between_adj, df2 = df_error_adj, lower.tail = FALSE)
    } else {
      NA_real_
    }
    
    # Descriptive statistics per condition
    fit2 <- dt[!is.na(get(by)), .(
      nn = .N,
      mm = sum(is.na(get(variable))),
      me = mean(get(variable), na.rm = TRUE),
      sd = stats::sd(get(variable), na.rm = TRUE)
    ), by = get(by)]
    data.table::setnames(fit2, 1, by)
    fit2[[by]] <- as.character(fit2[[by]])
    fit2[, `:=`(me = ndformat(me, nd), sd = ndformat(sd, nd))]
    
    fit2_total <- dt[!is.na(get(by)), .(
      grp = "Overall",
      nn = .N,
      mm = sum(is.na(get(variable))),
      me = ndformat(mean(get(variable), na.rm = TRUE), nd),
      sd = ndformat(stats::sd(get(variable), na.rm = TRUE), nd)
    )]
    data.table::setnames(fit2_total, 1, by)
    fit2 <- rbind(fit2, fit2_total)
    
    has_unk <- any(is.na(dt[[by]])) & miss_yn
    if (has_unk) {
      fit2_unk <- dt[is.na(get(by)), .(
        grp = miss_text,
        nn = .N,
        mm = sum(is.na(get(variable))),
        me = "",
        sd = ""
      )]
      data.table::setnames(fit2_unk, 1, by)
      fit2 <- rbind(fit2, fit2_unk)
    }
    
    # Summary Table
    dframe_summ <- data.table::copy(fit2)
    col_headers_html <- c(by, "N", miss_text, "Mean", "SD")
    if (!imis) {
      dframe_summ[, nn := nn - mm]
      dframe_summ[, mm := NULL]
      col_headers_html <- c(by, "N", "Mean", "SD")
    }
    
    dframe_summ_df <- as.data.frame(dframe_summ)
    row.names(dframe_summ_df) <- NULL
    header_vector <- if (!imis) stats::setNames(c(2, 2), c(" ", variable)) else stats::setNames(c(3, 2), c(" ", variable))
    
    caption_html_summ <- paste0(
      "<p style='text-align: left; margin-left: 0; font-size: ",
      font_size + 2, "px; color: maroon; font-weight: bold;'>Descriptive Statistics</p>"
    )
    sep_row <- if (has_unk) nrow(dframe_summ_df) - 1 else nrow(dframe_summ_df)
    alit <- if (!imis) "lccc" else "lcccc"
    
    table_out_summ <- knitr::kable(
      dframe_summ_df, format = "html", align = alit,
      col.names = col_headers_html, caption = caption_html_summ, escape = FALSE
    ) |>
      kableExtra::kable_styling(full_width = FALSE, position = "left", font_size = font_size) |>
      kableExtra::add_header_above(header_vector) |>
      kableExtra::column_spec(
        column = 1:ncol(dframe_summ_df), border_left = "1px solid #ddd", border_right = "1px solid #ddd",
        extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
      ) |>
      kableExtra::column_spec(column = 1, bold = TRUE) |>
      kableExtra::row_spec(row = 0, bold = TRUE, extra_css = "white-space: nowrap; border-bottom: 2px solid #666; padding-left: 10px; padding-right: 10px;") |>
      kableExtra::row_spec(row = sep_row, extra_css = "border-top: 2px solid #666;") |>
      kableExtra::footnote(
        general = paste0("Number of unique subjects (<i>", subject_id, "</i>): ", nlevels(subj_valid)),
        general_title = "", escape = FALSE
      )
    
    # Inference Table
    df_col <- if (ev) {
      as.character(c(df_between, df_within, df_subj, df_error, df_total))
    } else {
      c(
        ndformat(df_between_adj, 2),
        as.character(df_within),
        as.character(df_subj),
        ndformat(df_error_adj, 2),
        as.character(df_total)
      )
    }
    
    fit1 <- data.table::data.table(
      term      = c("Between", "Within", "Subjects", "Error", "Total"),
      df        = df_col,
      sumsq     = c(ss_between, ss_within, ss_subj, ss_error, ss_total),
      meansq    = c(ms_between_adj, ms_within, ms_subj, ms_error_adj, ms_total),
      statistic = c(f_stat, NA_real_, NA_real_, NA_real_, NA_real_),
      p.value   = c(pvformat(p_val), "", "", "", "")
    )
    fit1[, `:=`(
      sumsq = ndformat(sumsq, 1),
      meansq = ndformat(meansq, 1),
      statistic = ndformat(statistic, 2)
    )]
    fit1[is.na(fit1)] <- ""
    
    dframe_infe_df <- as.data.frame(fit1)
    row.names(dframe_infe_df) <- NULL
    col_headers_infe <- c("Source of<br>Variation", "df", "Sum of<br>Squares", "Mean<br>Square", "F", "P-value")
    
    corr_label <- if (ev) "" else if (correction == "hf") " (Huynh-Feldt Corrected)" else " (Greenhouse-Geisser Corrected)"
    caption_html_infe <- paste0(
      "<p style='text-align: left; margin-left: 0; font-size: ",
      font_size + 2, "px; color: maroon; font-weight: bold;'>Repeated-Measures One-Way ANOVA Test", corr_label, "</p>"
    )
    
    table_out_infe <- knitr::kable(
      dframe_infe_df, format = "html", align = "lccccc",
      col.names = col_headers_infe, caption = caption_html_infe, escape = FALSE
    ) |>
      kableExtra::kable_styling(full_width = FALSE, position = "left", font_size = font_size) |>
      kableExtra::column_spec(
        column = 1:ncol(dframe_infe_df), border_left = "0.5px solid #ddd", border_right = "0.5px solid #ddd",
        extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
      ) |>
      kableExtra::row_spec(row = 0, bold = TRUE, extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;") |>
      kableExtra::row_spec(row = c(3, 4), background = "#dff0d8") |>
      kableExtra::row_spec(row = 3, extra_css = "border-top: 1px solid #bbb;") |>
      kableExtra::row_spec(row = 4, extra_css = "border-bottom: 1.5px solid #666;") |>
      kableExtra::row_spec(row = 5, bold = TRUE, extra_css = "border-bottom: 1.5px solid #666;")
    
    if (!ev) {
      eps_name <- if (correction == "hf") "Huynh-Feldt" else "Greenhouse-Geisser"
      table_out_infe <- table_out_infe |>
        kableExtra::footnote(
          general = paste0(
            "Sphericity correction applied (", eps_name, " &epsilon; = ", ndformat(eps, 3), "). ",
            "<i>df</i><sub>Between</sub> and <i>df</i><sub>Error</sub> are multiplied by &epsilon;."
          ),
          general_title = "", escape = FALSE
        )
    }
    
    table_out_infe <- sub(">Subjects<", " style='padding-left: 24px;'>Subjects<", table_out_infe, fixed = TRUE)
    table_out_infe <- sub(">Error<", " style='padding-left: 24px;'>Error<", table_out_infe, fixed = TRUE)
    
    return(list(table_summ = table_out_summ, table_infe = table_out_infe))
  }
  
  # ===========================================================================
  # CASE B: TWO-WAY REPEATED-MEASURES (MIXED) ANOVA (group != NULL)
  # ===========================================================================
  grp_data <- factor(dt[[group]])
  valid_idx <- stats::complete.cases(var_data, by_data, subj_data, grp_data)
  if (sum(valid_idx) < 6) return(NULL)
  
  by_valid   <- droplevels(by_data[valid_idx])
  subj_valid <- droplevels(subj_data[valid_idx])
  grp_valid  <- droplevels(grp_data[valid_idx])
  var_valid  <- var_data[valid_idx]
  
  if (nlevels(by_valid) < 2 || nlevels(grp_valid) < 2 || nlevels(subj_valid) < 3) return(NULL)
  
  # Fit two-way mixed repeated-measures ANOVA
  fit <- suppressWarnings(
    stats::aov(var_valid ~ grp_valid * by_valid + Error(subj_valid / by_valid))
  )
  s <- summary(fit)
  
  stratum_between <- s[["Error: subj_valid"]][[1]]
  stratum_within  <- if (!is.null(s[["Error: subj_valid:by_valid"]])) {
    s[["Error: subj_valid:by_valid"]][[1]]
  } else {
    s[["Error: Within"]][[1]]
  }
  
  if (is.null(stratum_between) || is.null(stratum_within)) return(NULL)
  
  b_terms <- trimws(rownames(stratum_between))
  w_terms <- trimws(rownames(stratum_within))
  
  idx_grp      <- which(b_terms == "grp_valid")
  idx_subj_err <- which(b_terms == "Residuals")
  idx_by       <- which(w_terms == "by_valid")
  idx_inter    <- which(w_terms == "grp_valid:by_valid")
  idx_w_err    <- which(w_terms == "Residuals")
  
  if (any(c(length(idx_grp), length(idx_subj_err), length(idx_by), length(idx_inter), length(idx_w_err)) == 0)) {
    return(NULL)
  }
  
  # Between-Subjects rows
  ss_grp <- stratum_between[idx_grp, "Sum Sq"]
  df_grp <- stratum_between[idx_grp, "Df"]
  ms_grp <- stratum_between[idx_grp, "Mean Sq"]
  f_grp  <- stratum_between[idx_grp, "F value"]
  p_grp  <- stratum_between[idx_grp, "Pr(>F)"]
  
  ss_subj_err <- stratum_between[idx_subj_err, "Sum Sq"]
  df_subj_err <- stratum_between[idx_subj_err, "Df"]
  ms_subj_err <- stratum_between[idx_subj_err, "Mean Sq"]
  
  # Within-Subjects rows
  ss_by <- stratum_within[idx_by, "Sum Sq"]
  df_by <- stratum_within[idx_by, "Df"]
  
  ss_inter <- stratum_within[idx_inter, "Sum Sq"]
  df_inter <- stratum_within[idx_inter, "Df"]
  
  ss_w_err <- stratum_within[idx_w_err, "Sum Sq"]
  df_w_err <- stratum_within[idx_w_err, "Df"]
  
  # Total
  ss_total <- ss_grp + ss_subj_err + ss_by + ss_inter + ss_w_err
  df_total <- df_grp + df_subj_err + df_by + df_inter + df_w_err
  ms_total <- if (df_total > 0) ss_total / df_total else NA_real_
  
  # Unequal-variance corrections when ev = FALSE
  if (!ev) {
    # 1. Between-subjects Welch test on subject means
    subj_df <- stats::aggregate(
      data.frame(val = var_valid),
      by = list(subj = subj_valid, grp = grp_valid),
      FUN = mean
    )
    welch_grp <- tryCatch(
      stats::oneway.test(val ~ grp, data = subj_df, var.equal = FALSE),
      error = function(e) NULL
    )
    if (!is.null(welch_grp)) {
      df_grp_disp      <- ndformat(welch_grp$parameter[1], 2)
      df_subj_err_disp <- ndformat(welch_grp$parameter[2], 2)
      f_grp            <- as.numeric(welch_grp$statistic)
      p_grp            <- as.numeric(welch_grp$p.value)
    } else {
      df_grp_disp      <- as.character(df_grp)
      df_subj_err_disp <- as.character(df_subj_err)
    }
    
    # 2. Within-subjects GG / HF sphericity adjustment
    sph <- calc_sphericity_eps(var_valid, by_valid, subj_valid, grp_valid)
    eps <- sph$eps
    
    df_by_adj    <- df_by * eps
    df_inter_adj <- df_inter * eps
    df_w_err_adj <- df_w_err * eps
    
    ms_by_adj    <- if (df_by_adj > 0) ss_by / df_by_adj else NA_real_
    ms_inter_adj <- if (df_inter_adj > 0) ss_inter / df_inter_adj else NA_real_
    ms_w_err_adj <- if (df_w_err_adj > 0) ss_w_err / df_w_err_adj else NA_real_
    
    f_by    <- if (!is.na(ms_w_err_adj) && ms_w_err_adj > 0) ms_by_adj / ms_w_err_adj else NA_real_
    p_by    <- if (!is.na(f_by)) stats::pf(f_by, df1 = df_by_adj, df2 = df_w_err_adj, lower.tail = FALSE) else NA_real_
    
    f_inter <- if (!is.na(ms_w_err_adj) && ms_w_err_adj > 0) ms_inter_adj / ms_w_err_adj else NA_real_
    p_inter <- if (!is.na(f_inter)) stats::pf(f_inter, df1 = df_inter_adj, df2 = df_w_err_adj, lower.tail = FALSE) else NA_real_
    
    df_col <- c(
      df_grp_disp,
      df_subj_err_disp,
      ndformat(df_by_adj, 2),
      ndformat(df_inter_adj, 2),
      ndformat(df_w_err_adj, 2),
      as.character(df_total)
    )
    ms_col <- c(ms_grp, ms_subj_err, ms_by_adj, ms_inter_adj, ms_w_err_adj, ms_total)
  } else {
    eps    <- 1
    ms_by  <- stratum_within[idx_by, "Mean Sq"]
    f_by   <- stratum_within[idx_by, "F value"]
    p_by   <- stratum_within[idx_by, "Pr(>F)"]
    
    ms_inter <- stratum_within[idx_inter, "Mean Sq"]
    f_inter  <- stratum_within[idx_inter, "F value"]
    p_inter  <- stratum_within[idx_inter, "Pr(>F)"]
    
    ms_w_err <- stratum_within[idx_w_err, "Mean Sq"]
    
    df_col <- as.character(c(df_grp, df_subj_err, df_by, df_inter, df_w_err, df_total))
    ms_col <- c(ms_grp, ms_subj_err, ms_by, ms_inter, ms_w_err, ms_total)
  }
  
  # --- Descriptive Statistics Table (Group x Time) ---
  fit2 <- dt[!is.na(get(group)) & !is.na(get(by)), .(
    nn = .N,
    mm = sum(is.na(get(variable))),
    me = mean(get(variable), na.rm = TRUE),
    sd = stats::sd(get(variable), na.rm = TRUE)
  ), by = c(group, by)]
  data.table::setorderv(fit2, c(group, by))
  fit2[[group]] <- as.character(fit2[[group]])
  fit2[[by]]    <- as.character(fit2[[by]])
  fit2[, `:=`(me = ndformat(me, nd), sd = ndformat(sd, nd))]
  
  fit2_total <- dt[!is.na(get(group)) & !is.na(get(by)), .(
    g1 = "Overall",
    g2 = "",
    nn = .N,
    mm = sum(is.na(get(variable))),
    me = ndformat(mean(get(variable), na.rm = TRUE), nd),
    sd = ndformat(stats::sd(get(variable), na.rm = TRUE), nd)
  )]
  data.table::setnames(fit2_total, c("g1", "g2"), c(group, by))
  fit2 <- rbind(fit2, fit2_total)
  
  has_unk <- (any(is.na(dt[[group]])) | any(is.na(dt[[by]]))) & miss_yn
  if (has_unk) {
    fit2_unk <- dt[is.na(get(group)) | is.na(get(by)), .(
      g1 = miss_text,
      g2 = "",
      nn = .N,
      mm = sum(is.na(get(variable))),
      me = "",
      sd = ""
    )]
    data.table::setnames(fit2_unk, c("g1", "g2"), c(group, by))
    fit2 <- rbind(fit2, fit2_unk)
  }
  
  dframe_summ <- data.table::copy(fit2)
  col_headers_html <- c(group, by, "N", miss_text, "Mean", "SD")
  if (!imis) {
    dframe_summ[, nn := nn - mm]
    dframe_summ[, mm := NULL]
    col_headers_html <- c(group, by, "N", "Mean", "SD")
  }
  
  dframe_summ_df <- as.data.frame(dframe_summ)
  row.names(dframe_summ_df) <- NULL
  header_vector <- if (!imis) stats::setNames(c(3, 2), c(" ", variable)) else stats::setNames(c(4, 2), c(" ", variable))
  
  caption_html_summ <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2, "px; color: maroon; font-weight: bold;'>Descriptive Statistics</p>"
  )
  sep_row <- if (has_unk) nrow(dframe_summ_df) - 1 else nrow(dframe_summ_df)
  alit <- if (!imis) "llccc" else "llcccc"
  
  table_out_summ <- knitr::kable(
    dframe_summ_df, format = "html", align = alit,
    col.names = col_headers_html, caption = caption_html_summ, escape = FALSE
  ) |>
    kableExtra::kable_styling(full_width = FALSE, position = "left", font_size = font_size) |>
    kableExtra::add_header_above(header_vector) |>
    kableExtra::column_spec(
      column = 1:ncol(dframe_summ_df), border_left = "1px solid #ddd", border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(column = 1, bold = TRUE) |>
    kableExtra::row_spec(row = 0, bold = TRUE, extra_css = "white-space: nowrap; border-bottom: 2px solid #666; padding-left: 10px; padding-right: 10px;") |>
    kableExtra::row_spec(row = sep_row, extra_css = "border-top: 2px solid #666;") |>
    kableExtra::footnote(
      general = paste0("Number of unique subjects (<i>", subject_id, "</i>): ", nlevels(subj_valid)),
      general_title = "", escape = FALSE
    )
  
  # --- Inference Table (Between-Subjects & Within-Subjects Strata) ---
  fit1 <- data.table::data.table(
    term      = c(
      group,
      paste0("Subjects (within ", group, ")"),
      by,
      paste0(group, " \u00D7 ", by),
      "Error",
      "Total"
    ),
    df        = df_col,
    sumsq     = c(ss_grp, ss_subj_err, ss_by, ss_inter, ss_w_err, ss_total),
    meansq    = ms_col,
    statistic = c(f_grp, NA_real_, f_by, f_inter, NA_real_, NA_real_),
    p.value   = c(pvformat(p_grp), "", pvformat(p_by), pvformat(p_inter), "", "")
  )
  
  fit1[, `:=`(
    sumsq     = ndformat(sumsq, 1),
    meansq    = ndformat(meansq, 1),
    statistic = ndformat(statistic, 2)
  )]
  fit1[is.na(fit1)] <- ""
  
  dframe_infe_df <- as.data.frame(fit1)
  row.names(dframe_infe_df) <- NULL
  col_headers_infe <- c("Source of<br>Variation", "df", "Sum of<br>Squares", "Mean<br>Square", "F", "P-value")
  
  corr_label <- if (ev) "" else if (correction == "hf") " (Welch & Huynh-Feldt Corrected)" else " (Welch & Greenhouse-Geisser Corrected)"
  caption_html_infe <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2, "px; color: maroon; font-weight: bold;'>Two-Way Repeated-Measures ANOVA Test", corr_label, "</p>"
  )
  
  foot_txt <- if (ev) {
    paste0(
      "Between-subjects effect (<i>", group, "</i>) is tested against<i>Subjects (within ", group, ")</i>. ",
      "Highlighted rows show within-subject effects (<i>", by, "</i> and <i>", group, " \u00D7 ", by, "</i>) tested against residual<i>Error</i>."
    )
  } else {
    eps_name <- if (correction == "hf") "Huynh-Feldt" else "Greenhouse-Geisser"
    paste0(
      "Between-subjects effect (<i>", group, "</i>) uses Welch's unequal-variance adjustment on subject means. ",
      "Highlighted within-subject effects use ", eps_name, " sphericity correction (&epsilon; = ", ndformat(eps, 3), ")."
    )
  }
  
  table_out_infe <- knitr::kable(
    dframe_infe_df, format = "html", align = "lccccc",
    col.names = col_headers_infe, caption = caption_html_infe, escape = FALSE
  ) |>
    kableExtra::kable_styling(full_width = FALSE, position = "left", font_size = font_size) |>
    kableExtra::column_spec(
      column = 1:ncol(dframe_infe_df), border_left = "0.5px solid #ddd", border_right = "0.5px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(row = 0, bold = TRUE, extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;") |>
    kableExtra::row_spec(row = 2, extra_css = "border-bottom: 1.5px solid #666;") |>
    kableExtra::row_spec(row = c(3, 4, 5), background = "#dff0d8") |>
    kableExtra::row_spec(row = 5, extra_css = "border-bottom: 1.5px solid #666;") |>
    kableExtra::row_spec(row = 6, bold = TRUE, extra_css = "border-bottom: 1.5px solid #666;") |>
    kableExtra::footnote(
      general = foot_txt,
      general_title = "", escape = FALSE
    )
  
  # Indent error rows cleanly for readability
  subj_label <- paste0("Subjects (within ", group, ")")
  table_out_infe <- sub(paste0(">", subj_label, "<"), paste0(" style='padding-left: 24px;'>", subj_label, "<"), table_out_infe, fixed = TRUE)
  table_out_infe <- sub(">Error<", " style='padding-left: 24px;'>Error<", table_out_infe, fixed = TRUE)
  
  list(table_summ = table_out_summ, table_infe = table_out_infe)
}