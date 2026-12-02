#' @title 2x2 Contingency Table, Measures of Association, and Diagnostic Accuracy Tables
#' @description Computes counts with row/column percentages, epidemiological measures
#'   of association (Absolute Risk Reduction, NNT/NNH, Risk Ratio, Odds Ratio with
#'   confidence intervals and p-values, plus Pearson Chi-Square and Fisher's Exact tests),
#'   and diagnostic test accuracy metrics (Sensitivity, Specificity, PPV, NPV,
#'   Likelihood Ratios, Diagnostic Odds Ratio, Prevalence, Youden's J, and Accuracy
#'   with Wilson/logit confidence intervals) using only base R, `data.table`, `knitr`,
#'   and `kableExtra`.
#'
#' @param a Numeric count in cell (Row 1, Col 1) — Exposed / Test (+) & Outcome (+).
#' @param b Numeric count in cell (Row 1, Col 2) — Exposed / Test (+) & Outcome (-).
#' @param c Numeric count in cell (Row 2, Col 1) — Unexposed / Test (-) & Outcome (+).
#' @param d Numeric count in cell (Row 2, Col 2) — Unexposed / Test (-) & Outcome (-).
#' @param row_labels Character vector of length 2 for row labels
#'   (default `c("Exposed / Test (+)", "Unexposed / Test (-)")`).
#' @param col_labels Character vector of length 2 for column labels
#'   (default `c("Outcome (+)", "Outcome (-)")`).
#' @param exposure_title Character string for the top-left row header label
#'   (default `"Exposure / Test"`).
#' @param outcome_title Character string for the spanning column header label
#'   (default `"Outcome / Condition"`).
#' @param conf_level Numeric confidence level between 0 and 1 (default `0.95`).
#' @param continuity_correction Logical; if `TRUE` (or if `auto_cc = TRUE` when a zero cell
#'   is present), adds 0.5 to all cells for ratio calculations (default `FALSE`).
#' @param auto_cc Logical; automatically apply Haldane-Anscombe +0.5 correction to ratio
#'   metrics when any cell is 0 (default `TRUE`).
#' @param nd_num Integer specifying decimal places for continuous ratios and estimates (default `2`).
#' @param nd_cat Integer specifying decimal places for categorical outputs / percentages (default `1`).
#' @param font_size Integer specifying the font size for the output tables (default `20`).
#'
#' @return A `list` containing:
#'   \itemize{
#'     \item \strong{table_counts}: A `kableExtra` HTML 2x2 contingency table with counts, row %, and marginal totals.
#'     \item \strong{table_assoc}: A `kableExtra` HTML table with ARR, NNT/NNH, Risk Ratio, Odds Ratio, and Chi-square / Fisher tests.
#'     \item \strong{table_diag}: A `kableExtra` HTML table with Sensitivity, Specificity, PPV, NPV, LR+, LR-, Accuracy, Prevalence, Youden's J, and Diagnostic OR.
#'     \item \strong{metrics}: A raw numeric list of all computed statistics.
#'   }
#' @examples
#' # Example 1: Randomized Clinical Trial (Treatment vs. Placebo)
#' # 18 events in 200 treated patients vs. 36 events in 200 placebo patients
#' rct_res <- rcs_twobytwo_output(
#'   a = 18, b = 182,
#'   c = 36, d = 164,
#'   row_labels     = c("Active Drug", "Placebo"),
#'   col_labels     = c("Event (+)", "No Event (-)"),
#'   exposure_title = "Treatment Arm",
#'   outcome_title  = "Primary Endpoint",
#'   nd_num         = 2,
#'   nd_cat         = 3,
#'   font_size      = 14
#' )
#'
#' rct_res$table_counts
#' rct_res$table_assoc
#'
#' # Example 2: Diagnostic Screening Test Evaluation
#' # Rapid antigen test evaluated against gold-standard PCR
#' diag_res <- rcs_twobytwo_output(
#'   a = 85, b = 12,
#'   c = 15, d = 288,
#'   row_labels     = c("Rapid Test (+)", "Rapid Test (-)"),
#'   col_labels     = c("PCR Positive", "PCR Negative"),
#'   exposure_title = "Index Test",
#'   outcome_title  = "Reference Standard",
#'   nd_num         = 2,
#'   nd_cat         = 2
#' )
#'
#' diag_res$table_counts
#' diag_res$table_diag
#'
#' # Extract raw numeric metrics programmatically
#' diag_res$metrics$sensitivity
#' diag_res$metrics$specificity
#'
#' # Example 3: Rare Event with Zero Cell (Automatic Haldane-Anscombe Correction) & 99% CI
#' rare_res <- rcs_twobytwo_output(
#'   a = 0, b = 120,
#'   c = 8, d = 115,
#'   row_labels = c("Vaccinated", "Unvaccinated"),
#'   col_labels = c("Hospitalized", "Not Hospitalized"),
#'   conf_level = 0.99,
#'   auto_cc    = TRUE,
#'   nd_num     = 3,
#'   nd_cat     = 1
#' )
#'
#' rare_res$table_assoc
#'
#' @export
rcs_twobytwo_output <- function(a, b, c, d,
                                row_labels = c("Exposed / Test (+)", "Unexposed / Test (-)"),
                                col_labels = c("Outcome (+)", "Outcome (-)"),
                                exposure_title = "Exposure / Test",
                                outcome_title = "Outcome / Condition",
                                conf_level = 0.95,
                                continuity_correction = FALSE,
                                auto_cc = TRUE,
                                nd_num = 2,
                                nd_cat = 1,
                                font_size = 20) {
  
  # --- 1. VALIDATE INPUTS & COMPUTE MARGINALS ---
  a <- as.numeric(a); b <- as.numeric(b)
  c <- as.numeric(c); d <- as.numeric(d)
  
  if (any(is.na(c(a, b, c, d))) || any(c(a, b, c, d) < 0)) {
    stop("Cells a, b, c, and d must be non-negative numeric values.")
  }
  
  # Safe wrapper around package pvformat()
  safe_pv <- function(p) {
    if (is.null(p) || length(p) == 0 || is.na(p)) return("—")
    out <- as.character(pvformat(p))
    if (length(out) == 0 || is.na(out) || !nzchar(out)) return("—")
    out
  }
  
  # Wilson score interval for binomial proportions
  wilson_ci <- function(k, n, z_val) {
    if (is.na(n) || n <= 0) return(c(NA_real_, NA_real_))
    p <- k / n
    denom <- 1 + (z_val^2) / n
    center <- (p + (z_val^2) / (2 * n)) / denom
    half <- (z_val * sqrt((p * (1 - p) / n) + (z_val^2) / (4 * n^2))) / denom
    c(max(0, center - half), min(1, center + half))
  }
  
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  ci_pct_label <- paste0(round(conf_level * 100), "% CI")
  
  r1 <- a + b
  r2 <- c + d
  c1 <- a + c
  c2 <- b + d
  N  <- r1 + r2
  
  has_zero <- any(c(a, b, c, d) == 0)
  use_cc   <- isTRUE(continuity_correction) || (isTRUE(auto_cc) && has_zero)
  
  ac <- if (use_cc) a + 0.5 else a
  bc <- if (use_cc) b + 0.5 else b
  cc <- if (use_cc) c + 0.5 else c
  dc <- if (use_cc) d + 0.5 else d
  r1c <- ac + bc
  r2c <- cc + dc
  
  # --- 2. BUILD 2x2 CONTINGENCY TABLE (table_counts) ---
  fmt_cell <- function(cnt, denom) {
    pct <- if (denom > 0) paste0(" (", ndformat(100 * cnt / denom, nd_cat), "%)") else ""
    paste0(formatC(cnt, format = "f", digits = 0, big.mark = ","), pct)
  }
  
  full_pct_str <- paste0(" (", ndformat(100, nd_cat), "%)")
  
  counts_dt <- data.table::data.table(
    Group = c(row_labels[1], row_labels[2], "Total"),
    Col1  = c(fmt_cell(a, r1), fmt_cell(c, r2), fmt_cell(c1, N)),
    Col2  = c(fmt_cell(b, r1), fmt_cell(d, r2), fmt_cell(c2, N)),
    Total = c(
      paste0(formatC(r1, format = "f", digits = 0, big.mark = ","), full_pct_str),
      paste0(formatC(r2, format = "f", digits = 0, big.mark = ","), full_pct_str),
      paste0(formatC(N,  format = "f", digits = 0, big.mark = ","), full_pct_str)
    )
  )
  
  dframe_counts <- as.data.frame(counts_dt)
  row.names(dframe_counts) <- NULL
  
  caption_counts <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>2×2 Contingency Table</p>"
  )
  
  header_above_vec <- setNames(c(1, 2, 1), c(" ", outcome_title, " "))
  
  table_out_counts <- knitr::kable(
    dframe_counts,
    format = "html",
    align = "lccc",
    col.names = c(exposure_title, col_labels[1], col_labels[2], "Total"),
    caption = caption_counts,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::add_header_above(header_above_vec, bold = TRUE) |>
    kableExtra::column_spec(
      column = 1:4,
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 3px; padding-bottom: 3px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(column = 1, bold = TRUE) |>
    kableExtra::column_spec(column = 4, bold = TRUE, background = "#fafafa") |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 3,
      bold = TRUE,
      background = "#f5f5f5",
      extra_css = "border-top: 1.5px solid #666; border-bottom: 1.5px solid #666;"
    )
  
  # --- 3. MEASURES OF ASSOCIATION (table_assoc) ---
  p1 <- if (r1 > 0) a / r1 else NA_real_
  p2 <- if (r2 > 0) c / r2 else NA_real_
  
  # Wilson CIs for group risks
  w1 <- wilson_ci(a, r1, z)
  w2 <- wilson_ci(c, r2, z)
  
  # A. Absolute Risk Reduction (ARR = p2 - p1) & Newcombe-Wilson CI
  arr      <- p2 - p1
  arr_low  <- arr - sqrt((p2 - w2[1])^2 + (w1[2] - p1)^2)
  arr_high <- arr + sqrt((w2[2] - p2)^2 + (p1 - w1[1])^2)
  
  # Hypothesis tests (Pearson Chi-Square & Fisher's Exact)
  mat <- matrix(c(a, c, b, d), nrow = 2)
  chisq_obj  <- tryCatch(suppressWarnings(stats::chisq.test(mat, correct = FALSE)), error = function(e) NULL)
  chisq_stat <- if (!is.null(chisq_obj)) as.numeric(chisq_obj$statistic) else NA_real_
  chisq_p    <- if (!is.null(chisq_obj)) as.numeric(chisq_obj$p.value) else NA_real_
  
  fisher_obj <- tryCatch(stats::fisher.test(round(mat), conf.level = conf_level), error = function(e) NULL)
  fisher_or  <- if (!is.null(fisher_obj)) as.numeric(fisher_obj$estimate) else NA_real_
  fisher_ci  <- if (!is.null(fisher_obj)) as.numeric(fisher_obj$conf.int) else c(NA_real_, NA_real_)
  fisher_p   <- if (!is.null(fisher_obj)) as.numeric(fisher_obj$p.value) else NA_real_
  
  # B. Number Needed to Treat / Harm (NNT = 1 / |ARR|)
  nnt_est <- if (!is.na(arr) && abs(arr) > 1e-12) 1 / abs(arr) else Inf
  nnt_label <- if (!is.na(arr) && arr < 0) "Number Needed to Harm (NNH)" else "Number Needed to Treat (NNT)"
  
  if (is.na(arr_low) || is.na(arr_high) || abs(arr) < 1e-12) {
    nnt_ci_str <- "—"
  } else if (arr_low > 0 && arr_high > 0) {
    nnt_ci_str <- paste0(ndformat(1 / arr_high, 1), ", ", ndformat(1 / arr_low, 1))
  } else if (arr_low < 0 && arr_high < 0) {
    nnt_ci_str <- paste0(ndformat(1 / abs(arr_low), 1), ", ", ndformat(1 / abs(arr_high), 1))
  } else {
    nntb_bound <- if (arr_high > 0) ndformat(1 / arr_high, 1) else "∞"
    nnth_bound <- if (arr_low < 0)  ndformat(1 / abs(arr_low), 1) else "∞"
    nnt_ci_str <- paste0("NNTB ", nntb_bound, " to ∞ to NNTH ", nnth_bound)
  }
  
  # C. Risk Ratio (RR) & Katz Log CI
  p1c <- ac / r1c
  p2c <- cc / r2c
  rr <- p1c / p2c
  se_log_rr <- sqrt((1 / ac) - (1 / r1c) + (1 / cc) - (1 / r2c))
  rr_low  <- exp(log(rr) - z * se_log_rr)
  rr_high <- exp(log(rr) + z * se_log_rr)
  rr_p    <- 2 * stats::pnorm(-abs(log(rr) / se_log_rr))
  
  # D. Odds Ratio (OR) & Woolf Logit CI
  or <- (ac * dc) / (bc * cc)
  se_log_or <- sqrt((1 / ac) + (1 / bc) + (1 / cc) + (1 / dc))
  or_low  <- exp(log(or) - z * se_log_or)
  or_high <- exp(log(or) + z * se_log_or)
  or_p    <- 2 * stats::pnorm(-abs(log(or) / se_log_or))
  
  assoc_dt <- data.table::data.table(
    Measure = c(
      paste0("Risk in ", row_labels[1]),
      paste0("Risk in ", row_labels[2]),
      "Absolute Risk Reduction (ARR)",
      nnt_label,
      "Risk Ratio (RR)",
      "Odds Ratio (OR)",
      "Pearson Chi-Square Test",
      "Fisher's Exact Test"
    ),
    Estimate = c(
      paste0(ndformat(p1 * 100, nd_cat), "%"),
      paste0(ndformat(p2 * 100, nd_cat), "%"),
      paste0(ndformat(arr * 100, nd_cat), "%"),
      if (is.finite(nnt_est)) ndformat(nnt_est, 1) else "∞",
      ndformat(rr, nd_num),
      ndformat(or, nd_num),
      if (!is.na(chisq_stat)) paste0("&chi;<sup>2</sup> = ", ndformat(chisq_stat, 2)) else "—",
      if (!is.na(fisher_or) && is.finite(fisher_or)) paste0("OR = ", ndformat(fisher_or, nd_num)) else "—"
    ),
    CI = c(
      paste0(ndformat(w1[1] * 100, nd_cat), "%, ", ndformat(w1[2] * 100, nd_cat), "%"),
      paste0(ndformat(w2[1] * 100, nd_cat), "%, ", ndformat(w2[2] * 100, nd_cat), "%"),
      paste0(ndformat(arr_low * 100, nd_cat), "%, ", ndformat(arr_high * 100, nd_cat), "%"),
      nnt_ci_str,
      paste0(ndformat(rr_low, nd_num), ", ", ndformat(rr_high, nd_num)),
      paste0(ndformat(or_low, nd_num), ", ", ndformat(or_high, nd_num)),
      "—",
      if (!any(is.na(fisher_ci)) && all(is.finite(fisher_ci))) {
        paste0(ndformat(fisher_ci[1], nd_num), ", ", ndformat(fisher_ci[2], nd_num))
      } else {
        "—"
      }
    ),
    Pval = c(
      "",
      "",
      safe_pv(chisq_p),
      "",
      safe_pv(rr_p),
      safe_pv(or_p),
      safe_pv(chisq_p),
      safe_pv(fisher_p)
    )
  )
  
  dframe_assoc <- as.data.frame(assoc_dt)
  row.names(dframe_assoc) <- NULL
  
  caption_assoc <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Measures of Association &amp; Effect Size</p>"
  )
  
  fn_assoc <- c(
    "ARR = Absolute Risk Reduction (Unexposed − Exposed); CI via Newcombe-Wilson method.",
    "NNT/NNH = 1 / |ARR|; when CI spans zero, bounds follow Altman's NNTB / NNTH convention."
  )
  if (use_cc) {
    fn_assoc <- c(fn_assoc, "Haldane-Anscombe continuity correction (+0.5 per cell) applied to RR and OR.")
  }
  
  table_out_assoc <- knitr::kable(
    dframe_assoc,
    format = "html",
    align = "lccc",
    col.names = c("Measure", "Estimate", paste0(ci_pct_label, "<sup>1</sup>"), "P-value"),
    caption = caption_assoc,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:4,
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(column = 1, bold = TRUE) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = c(2, 6),
      extra_css = "border-bottom: 1px solid #bbb;"
    ) |>
    kableExtra::row_spec(
      row = nrow(dframe_assoc),
      extra_css = "border-bottom: 1.5px solid #666;"
    ) |>
    kableExtra::footnote(number = fn_assoc, escape = FALSE)
  
  # --- 4. DIAGNOSTIC TEST ACCURACY TABLE (table_diag) ---
  sens <- if (c1 > 0) a / c1 else NA_real_
  spec <- if (c2 > 0) d / c2 else NA_real_
  ppv  <- if (r1 > 0) a / r1 else NA_real_
  npv  <- if (r2 > 0) d / r2 else NA_real_
  acc  <- if (N  > 0) (a + d) / N else NA_real_
  prev <- if (N  > 0) c1 / N else NA_real_
  
  sens_ci <- wilson_ci(a, c1, z)
  spec_ci <- wilson_ci(d, c2, z)
  ppv_ci  <- wilson_ci(a, r1, z)
  npv_ci  <- wilson_ci(d, r2, z)
  acc_ci  <- wilson_ci(a + d, N, z)
  prev_ci <- wilson_ci(c1, N, z)
  
  # Likelihood Ratios (Simel et al. log-method CI)
  c1c <- ac + cc
  c2c <- bc + dc
  sens_c <- ac / c1c
  spec_c <- dc / c2c
  
  lr_pos <- sens_c / (1 - spec_c)
  se_lr_pos <- sqrt((1 / ac) - (1 / c1c) + (1 / bc) - (1 / c2c))
  lr_pos_ci <- c(exp(log(lr_pos) - z * se_lr_pos), exp(log(lr_pos) + z * se_lr_pos))
  
  lr_neg <- (1 - sens_c) / spec_c
  se_lr_neg <- sqrt((1 / cc) - (1 / c1c) + (1 / dc) - (1 / c2c))
  lr_neg_ci <- c(exp(log(lr_neg) - z * se_lr_neg), exp(log(lr_neg) + z * se_lr_neg))
  
  # Youden's J Index = Sensitivity + Specificity - 1
  youden_j <- sens + spec - 1
  se_j <- sqrt((sens * (1 - sens) / c1) + (spec * (1 - spec) / c2))
  youden_ci <- c(youden_j - z * se_j, youden_j + z * se_j)
  
  diag_dt <- data.table::data.table(
    Metric = c(
      "Sensitivity (True Positive Rate)",
      "Specificity (True Negative Rate)",
      "Positive Predictive Value (PPV)",
      "Negative Predictive Value (NPV)",
      "Positive Likelihood Ratio (LR+)",
      "Negative Likelihood Ratio (LR−)",
      "Diagnostic Accuracy",
      "Disease Prevalence",
      #"Youden's J Statistic",
      "Diagnostic Odds Ratio (DOR)"
    ),
    Formula = c(
      "a / (a + c)",
      "d / (b + d)",
      "a / (a + b)",
      "d / (c + d)",
      "Sens / (1 − Spec)",
      "(1 − Sens) / Spec",
      "(a + d) / N",
      "(a + c) / N",
      #"Sens + Spec − 1",
      "(a × d) / (b × c)"
    ),
    Estimate = c(
      paste0(ndformat(sens * 100, nd_cat), "%"),
      paste0(ndformat(spec * 100, nd_cat), "%"),
      paste0(ndformat(ppv * 100, nd_cat), "%"),
      paste0(ndformat(npv * 100, nd_cat), "%"),
      ndformat(lr_pos, nd_num),
      ndformat(lr_neg, nd_num),
      paste0(ndformat(acc * 100, nd_cat), "%"),
      paste0(ndformat(prev * 100, nd_cat), "%"),
      #ndformat(youden_j, nd_num),
      ndformat(or, nd_num)
    ),
    CI = c(
      paste0(ndformat(sens_ci[1] * 100, nd_cat), "%, ", ndformat(sens_ci[2] * 100, nd_cat), "%"),
      paste0(ndformat(spec_ci[1] * 100, nd_cat), "%, ", ndformat(spec_ci[2] * 100, nd_cat), "%"),
      paste0(ndformat(ppv_ci[1] * 100, nd_cat), "%, ", ndformat(ppv_ci[2] * 100, nd_cat), "%"),
      paste0(ndformat(npv_ci[1] * 100, nd_cat), "%, ", ndformat(npv_ci[2] * 100, nd_cat), "%"),
      paste0(ndformat(lr_pos_ci[1], nd_num), ", ", ndformat(lr_pos_ci[2], nd_num)),
      paste0(ndformat(lr_neg_ci[1], nd_num), ", ", ndformat(lr_neg_ci[2], nd_num)),
      paste0(ndformat(acc_ci[1] * 100, nd_cat), "%, ", ndformat(acc_ci[2] * 100, nd_cat), "%"),
      paste0(ndformat(prev_ci[1] * 100, nd_cat), "%, ", ndformat(prev_ci[2] * 100, nd_cat), "%"),
      #paste0(ndformat(youden_ci[1], nd_num), ", ", ndformat(youden_ci[2], nd_num)),
      paste0(ndformat(or_low, nd_num), ", ", ndformat(or_high, nd_num))
    )
  )
  
  dframe_diag <- as.data.frame(diag_dt)
  row.names(dframe_diag) <- NULL
  
  caption_diag <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Diagnostic Test Evaluation</p>"
  )
  
  fn_diag <- c(
    "Proportion confidence intervals computed via Wilson score method; LR+ and LR− via Simel log-method.",
    "PPV and NPV reflect the sample prevalence shown above."
  )
  
  table_out_diag <- knitr::kable(
    dframe_diag,
    format = "html",
    align = "llcc",
    col.names = c("Diagnostic Metric", "Formula", "Estimate", paste0(ci_pct_label, "<sup>1</sup>")),
    caption = caption_diag,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::column_spec(
      column = 1:4,
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(column = 1, bold = TRUE) |>
    kableExtra::column_spec(column = 2, extra_css = "color: #666; font-family: monospace;") |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = c(4, 6),
      extra_css = "border-bottom: 1px solid #bbb;"
    ) |>
    kableExtra::row_spec(
      row = nrow(dframe_diag),
      extra_css = "border-bottom: 1.5px solid #666;"
    ) |>
    kableExtra::footnote(number = fn_diag, escape = FALSE)
  
  # --- 5. RETURN STRUCTURED OUTPUT ---
  list(
    table_counts = table_out_counts,
    table_assoc  = table_out_assoc,
    table_diag   = table_out_diag,
    metrics      = list(
      a = a, b = b, c = c, d = d, N = N,
      risk_exposed = p1, risk_unexposed = p2,
      arr = arr, arr_ci = c(arr_low, arr_high),
      nnt = nnt_est,
      rr = rr, rr_ci = c(rr_low, rr_high), rr_p = rr_p,
      or = or, or_ci = c(or_low, or_high), or_p = or_p,
      chisq_stat = chisq_stat, chisq_p = chisq_p,
      fisher_or = fisher_or, fisher_ci = fisher_ci, fisher_p = fisher_p,
      sensitivity = sens, sensitivity_ci = sens_ci,
      specificity = spec, specificity_ci = spec_ci,
      ppv = ppv, ppv_ci = ppv_ci,
      npv = npv, npv_ci = npv_ci,
      lr_pos = lr_pos, lr_pos_ci = lr_pos_ci,
      lr_neg = lr_neg, lr_neg_ci = lr_neg_ci,
      accuracy = acc, accuracy_ci = acc_ci,
      prevalence = prev, prevalence_ci = prev_ci,
      youden_j = youden_j, youden_ci = youden_ci
    )
  )
}