#' @title Two-sample Proportions Test
#'
#' @description
#' Performs a two-sample proportions test using either the unpooled Wald method,
#' base R's `prop.test()` (score test when `nh_normal == 0`), or the
#' Farrington–Manning score method (when `nh_normal != 0`), and formats the
#' output into professional HTML tables.
#'
#' @param data A data frame or data.table containing the variables for the analysis.
#' @param variable The name of the outcome variable (as a string). This should be a factor or a variable with two levels, where the first level is considered the event of interest.
#' @param by The name of the grouping variable (as a string). This must be a factor with exactly two levels.
#' @param conf_normal The confidence level for the interval, as a decimal (e.g., `0.95` for a 95% confidence interval).
#' @param alt_normal A string specifying the alternative hypothesis, one of `"two.sided"`, `"less"`, or `"greater"`.
#' @param yatc A logical value (`TRUE`/`FALSE`) indicating whether to apply Yates' continuity correction (applied when `meth = "score"` and `nh_normal == 0`).
#' @param nd_cat The number of decimal places for rounding the output. When `output = "proportions"`, proportion estimates, differences, SEs, and CIs use `nd_cat + 2` decimal places.
#' @param font_size The font size for the output tables (in pixels).
#' @param miss_yn A logical value (`TRUE`/`FALSE`). If `TRUE`, missing values are counted and displayed in the descriptive table; otherwise, they are omitted (formerly `imis`).
#' @param meth Method for the confidence interval and test: `"asymptotic"` (Wald) or `"score"`.
#' @param testyn_normal A logical value (`TRUE`/`FALSE`). If `TRUE`, the inference table with test statistics and P-value is included in the output.
#' @param miss_text Column header label for missing counts (default is `"Mis"`).
#' @param nh_normal Null hypothesis value for the difference in proportions (`p1 - p2`), default is `0`.
#' @param output A character string specifying whether to display results as `"proportions"` or `"percentages"` (default is `"proportions"`).
#'
#' @details
#' This function uses `wald_prop_diff_ci()` when `meth = "asymptotic"`. When
#' `meth = "score"`, it uses base R's `prop.test()` if `nh_normal == 0` and
#' `fm_score_prop_diff()` (Farrington–Manning) if `nh_normal != 0`.
#'
#' The function produces two HTML tables formatted using `kableExtra`:
#' - **Descriptive Statistics Table**: Summarizes the sample sizes ($N$), missing values ($Mis$), and proportions/percentages overall and for each of the two groups.
#' - **Test for Two Proportions Table**: Provides the difference in proportions, confidence interval, test statistic ($Z$ for Wald; $\chi^2$ and `df` for Score), and P-value.
#'
#' @return A list containing two `kableExtra` HTML table objects:
#'   - `table_summ`: An HTML object representing the descriptive statistics table.
#'   - `table_infe`: An HTML object representing the test for two proportions table.
#'
#' @seealso [prop.test()], [wald_prop_diff_ci()], [fm_score_prop_diff()], [data.table::data.table()], [kableExtra::kable_styling()]
#'
#' @examples
#' # A simple, runnable example
#' library(data.table)
#' 
#' # Create a dummy data frame
#' dummy_data <- data.frame(
#'   outcome = sample(factor(c("Yes", "No", "Yes", "No", "Yes", "Yes", "No", "No", "Yes", "No")), size = 20, replace = TRUE),
#'   group = sample(factor(c("A", "A", "A", "A", "A", "B", "B", "B", "B", "B")), size = 20, replace = TRUE)
#' )
#'
#' # Run the function with sample parameters (proportions default)
#' results <- rcs_twoprop_normal(
#'   data = dummy_data,
#'   variable = "outcome",
#'   by = "group",
#'   conf_normal = 0.95,
#'   alt_normal = "two.sided",
#'   nh_normal = 0.1,
#'   yatc = TRUE,
#'   nd_cat = 2,
#'   font_size = 14,
#'   miss_yn = FALSE,
#'   testyn_normal = TRUE,
#'   output = "proportions"
#' )
#'
#' # Access the returned tables
#' if (requireNamespace("knitr", quietly = TRUE) && requireNamespace("kableExtra", quietly = TRUE)) {
#'   print(results$table_summ)
#'   print(results$table_infe)
#' }
#' 
#' rcs_twoprop_normal(
#'   data = dummy_data,
#'   variable = "outcome",
#'   by = "group",
#'   conf_normal = 0.95,
#'   alt_normal = "two.sided",
#'   yatc = TRUE,
#'   nd_cat = 2,
#'   font_size = 14,
#'   miss_yn = FALSE,
#'   meth = "asymptotic",
#'   testyn_normal = TRUE,
#'   output = "percentages"
#' ) 
#' 
#' rcs_twoprop_normal(
#'   data = dummy_data,
#'   variable = "outcome",
#'   by = "group",
#'   conf_normal = 0.95,
#'   alt_normal = "two.sided",
#'   yatc = TRUE,
#'   nd_cat = 2,
#'   font_size = 14,
#'   miss_yn = FALSE,
#'   meth = "score",
#'   testyn_normal = TRUE
#' ) 
#' @export
rcs_twoprop_normal <- function(data, variable, by, conf_normal, alt_normal, yatc,
                               nd_cat, font_size, miss_yn = FALSE, meth = "asymptotic", testyn_normal = FALSE,
                               miss_text = "Mis", nh_normal = 0,
                               output = c("proportions", "percentages")) {
  
  output <- match.arg(output)
  is_pct <- output == "percentages"
  is_score <- meth != "asymptotic"
  use_fm <- is_score && (nh_normal != 0)
  scale_val <- if (is_pct) 100 else 1
  pct_sign <- if (is_pct) "%" else ""
  nd_prop <- if (is_pct) nd_cat else nd_cat + 2
  
  # --- 1. PREPARE DATA AND RUN TEST USING data.table ---
  
  dt <- data.table::as.data.table(data)
  
  dt_work <- data.table::data.table(outcome = dt[[variable]],
                                    group = dt[[by]])
  
  misgroup <- sum(is.na(dt_work$group))
  dt_work <- dt_work[!is.na(group)]
  
  if (!is.factor(dt_work$group)) dt_work[, group := as.factor(group)]
  if (!is.factor(dt_work$outcome)) dt_work[, outcome := as.factor(outcome)]
  
  group_levels <- levels(dt_work$group)
  grol <- group_levels[1]
  refl <- levels(dt_work$outcome)[1]
  
  # Missing outcome counts by group
  misoutcome <- dt_work[, .(m = sum(is.na(outcome))), by = .(group = factor(group, levels = group_levels))]
  
  # Summary of non-missing values by group
  summary_df <- dt_work[!is.na(outcome) & !is.na(group), .(
    n = .N,
    x = sum(outcome == refl)
  ), by = .(group = factor(group, levels = group_levels))]
  
  # Ensure all group levels are represented
  all_groups <- data.table::data.table(group = factor(group_levels, levels = group_levels))
  summary_df <- merge(all_groups, summary_df, by = "group", all.x = TRUE)
  summary_df[is.na(n), n := 0]
  summary_df[is.na(x), x := 0]
  
  summary_df <- merge(summary_df, misoutcome, by = "group", all.x = TRUE)
  summary_df[is.na(m), m := 0]
  
  x1 <- summary_df[group == group_levels[1], x]
  x2 <- summary_df[group == group_levels[2], x]
  n1 <- summary_df[group == group_levels[1], n]
  n2 <- summary_df[group == group_levels[2], n]
  
  # Calculate and format descriptive statistics (by group)
  cc <- summary_df$x
  pp <- ndformat(summary_df$x / summary_df$n * scale_val, nd_prop)
  pp <- paste0(pp, pct_sign)
  esti <- paste0(pp, " (", cc, ")")
  
  # Calculate and format overall descriptive statistics
  cc_ov <- x1 + x2
  n_valid_ov <- n1 + n2
  mm_ov <- sum(summary_df$m)
  pp_ov <- paste0(ndformat(cc_ov / n_valid_ov * scale_val, nd_prop), pct_sign)
  esti_ov <- paste0(pp_ov, " (", cc_ov, ")")
  
  # Get counts for N and missing values.
  nn <- summary_df$n
  mm <- summary_df$m
  
  # Correct N if missing values are not to be included in the count.
  if (!miss_yn) nn <- nn - mm
  nn_ov <- sum(nn)
  
  if (!is_score) {
    # Wald (asymptotic)
    ffiitt <- wald_prop_diff_ci(x1, n1, x2, n2, conf.level = conf_normal, alternative = alt_normal, nh_normal = nh_normal)
    diff <- paste0(ndformat(ffiitt$Estimate * scale_val, nd_prop), pct_sign)
    out <- paste0(ndformat(c(ffiitt$Lower_CI, ffiitt$Upper_CI) * scale_val, nd_prop), pct_sign)
    out <- paste(out, collapse = ", ")
    ci <- paste0("(", out, ")")
    ssee <- paste0(ndformat(ffiitt$SE * scale_val, nd_prop), pct_sign)
    
    z_val <- ffiitt$Z_Statistic
    tt <- ndformat(z_val, nd_cat)
    pv <- switch(alt_normal,
                 "greater" = pnorm(z_val, lower.tail = FALSE),
                 "less" = pnorm(z_val, lower.tail = TRUE),
                 "two.sided" = 2 * pnorm(-abs(z_val))
    )
    pval <- pvformat(pv)
    
  } else if (!use_fm) {
    # Score with nh_normal == 0: base R prop.test()
    fit <- withCallingHandlers(
      prop.test(c(x1, x2), c(n1, n2), conf.level = conf_normal, alternative = alt_normal, correct = yatc),
      warning = function(w) {
        if (grepl("Chi-squared approximation may be incorrect", conditionMessage(w))) {
          invokeRestart("muffleWarning")
        }
      }
    )
    diff <- paste0(ndformat((fit$estimate[1] - fit$estimate[2]) * scale_val, nd_prop), pct_sign)
    out <- paste0(ndformat(fit$conf.int * scale_val, nd_prop), pct_sign)
    ci <- paste0("(", paste(out, collapse = ", "), ")")
    ssee <- NA
    defr <- as.numeric(fit$parameter)
    chisq_val <- ndformat(as.numeric(fit$statistic), nd_cat)
    pval <- pvformat(fit$p.value)
    
  } else {
    # Score with nh_normal != 0: Farrington–Manning score test
    fm <- fm_score_prop_diff(
      x1 = x1, n1 = n1, x2 = x2, n2 = n2,
      conf.level = conf_normal,
      alternative = alt_normal,
      nh_normal = nh_normal
    )
    diff <- paste0(ndformat(fm$Estimate * scale_val, nd_prop), pct_sign)
    out <- paste0(ndformat(c(fm$Lower_CI, fm$Upper_CI) * scale_val, nd_prop), pct_sign)
    ci <- paste0("(", paste(out, collapse = ", "), ")")
    ssee <- NA
    defr <- fm$df
    chisq_val <- ndformat(fm$ChiSq, nd_cat)
    pval <- pvformat(fm$p.value)
  }
  
  # --- 2. BUILD THE SUMMARY TABLE DATA AND HTML STRINGS ---
  
  dframe <- data.frame(
    Variable = refl,
    N_ov = nn_ov,
    Mis_ov = mm_ov,
    Mean_ov = esti_ov,
    N1 = nn[1],
    Mis1 = mm[1],
    Mean1 = esti[1],
    N2 = nn[2],
    Mis2 = mm[2],
    Mean2 = esti[2]
  )
  row.names(dframe) <- NULL
  
  stat_col <- if (is_pct) "% (n)" else "p (n)"
  col_headers_html <- c(
    variable,
    "N", miss_text, stat_col,
    "N", miss_text, stat_col,
    "N", miss_text, stat_col
  )
  
  header_vector <- setNames(c(1, 3, 3, 3), c(" ", "Overall", group_levels[1], group_levels[2]))
  if (!miss_yn) {
    dframe <- dframe[, !grepl("^Mis", names(dframe))]
    col_headers_html <- col_headers_html[!col_headers_html %in% miss_text]
    header_vector <- setNames(c(1, 2, 2, 2), c(" ", "Overall", group_levels[1], group_levels[2]))
  }
  
  caption_html <- paste(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Descriptive Statistics</p>",
    sep = ""
  )
  
  # --- 3. BUILD THE KABLEEXTRA TABLE ---
  
  if (miss_yn) aa <- 1 else aa <- 0
  table_out_summ <- knitr::kable(
    dframe,
    format = "html",
    align = "c",
    col.names = col_headers_html,
    caption = caption_html,
    escape = FALSE
  ) |>
    kableExtra::kable_styling(
      full_width = FALSE,
      position = "left",
      font_size = font_size
    ) |>
    kableExtra::add_header_above(header_vector) |>
    kableExtra::column_spec(
      column = 1:dim(dframe)[2],
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(
      column = c(1, 3 + aa, 5 + 2 * aa, 7 + 3 * aa),
      border_right = "3px solid #666"
    ) |>
    kableExtra::column_spec(
      column = 1,
      border_left = "3px solid #666"
    ) |>
    kableExtra::column_spec(
      column = 1,
      bold = TRUE
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd;; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    )
  
  # --- 4. BUILD THE INFERENCE DATA AND HTML STRINGS ---
  
  dlist <- list(Variable = refl, diff = diff)
  col_headers_html <- c(variable, "Diff")
  
  if (!is_score) {
    dlist$Se <- ssee
    col_headers_html <- c(col_headers_html, "SE Diff")
  }
  
  dlist$Ci <- ci
  col_headers_html <- c(
    col_headers_html,
    paste0(conf_normal * 100, "% CI for p<sub>1</sub> - p<sub>2</sub><sup>1</sup>")
  )
  
  if (testyn_normal) {
    if (is_score) {
      dlist$ChiSq <- chisq_val
      dlist$df <- defr
      col_headers_html <- c(col_headers_html, "&chi;<sup>2</sup>", "df")
    } else {
      dlist$Tt <- tt
      col_headers_html <- c(col_headers_html, "Z")
    }
    dlist$Pval <- pval
    col_headers_html <- c(col_headers_html, "P-value<sup>2</sup>")
  }
  
  dframe <- as.data.frame(dlist, stringsAsFactors = FALSE)
  row.names(dframe) <- NULL
  
  caption_html <- paste(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Test for Two Proportions</p>",
    sep = ""
  )
  
  ffnn1 <- if (!is_score) {
    "Interval method: Wald"
  } else if (!use_fm) {
    "Interval method: Score"
  } else {
    "Interval method: Farrington-Manning score"
  }
  
  if (testyn_normal) {
    fn1 <- ffnn1
    test_label <- if (!is_score || !use_fm) "Normal approximation" else "Farrington-Manning score test"
    fn2 <- switch(alt_normal,
                  "greater" = paste0(test_label, "; H<sub>1</sub>: p<sub>1</sub> - p<sub>2</sub> &gt; ", nh_normal),
                  "less" = paste0(test_label, "; H<sub>1</sub>: p<sub>1</sub> - p<sub>2</sub> &lt; ", nh_normal),
                  "two.sided" = paste0(test_label, "; H<sub>1</sub>: p<sub>1</sub> - p<sub>2</sub> &ne; ", nh_normal)
    )
    if (is_score && !use_fm && yatc) {
      fn2 <- paste0(fn2, "; (with Yates correction)")
    }
    fn1 <- paste0("<i>", fn1, "</i>")
    fn2 <- paste0("<i>", fn2, "</i>")
    footnotes_html <- c(fn1, fn2)
  } else {
    footnotes_html <- paste0("<i>", ffnn1, "</i>")
  }
  
  # --- 5. BUILD THE KABLEEXTRA TABLE ---
  
  table_out_infe <- knitr::kable(
    dframe,
    format = "html",
    align = "c",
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
      column = 1:dim(dframe)[2],
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::column_spec(
      column = 1,
      bold = TRUE
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd;; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    ) |>
    kableExtra::footnote(
      number = footnotes_html,
      escape = FALSE
    )
  
  # Return the table as a list.
  list(table_summ = table_out_summ, table_infe = table_out_infe)
}
