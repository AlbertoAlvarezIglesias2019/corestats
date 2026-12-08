#' @title Perform One-Sample Bootstrap Inference for Kaplan-Meier Median Survival
#' @description Conducts a one-sample non-parametric bootstrap analysis for the
#'   Kaplan-Meier median survival time. Resamples \code{(time, status)} pairs
#'   with replacement (or reuses pre-computed \code{boot_samples}) to construct
#'   directional percentile confidence intervals and, optionally, computes a
#'   hypothesis test \emph{p}-value using a shifted null distribution. Returns a
#'   customizable \pkg{kableExtra} HTML summary table along with optional plots
#'   of the null and bootstrap distributions.
#'
#' @param data A data frame containing the survival variables to be analyzed.
#' @param time A character string specifying the name of the follow-up time
#'   variable in \code{data}.
#' @param status A character string specifying the name of the event status
#'   variable in \code{data} (standard \code{0}/\code{1}, \code{1}/\code{2}, or
#'   logical coding accepted by \code{\link[survival]{Surv}}).
#' @param conf_boot A numeric value between 0 and 1 specifying the confidence
#'   level for the bootstrap confidence interval. Defaults to \code{0.95}.
#' @param nh_boot The numeric value of the null hypothesis median survival time
#'   (\eqn{\nu_0}). Defaults to \code{0}.
#' @param alt_boot A character string specifying the alternative hypothesis
#'   direction. Must be one of \code{"greater"}, \code{"less"}, or
#'   \code{"two.sided"}. Defaults to \code{"two.sided"}.
#' @param nd_num Integer specifying the number of decimal places for rounding
#'   numeric output. Defaults to \code{2}.
#' @param font_size Integer specifying the font size (in px) for the output
#'   HTML table. Defaults to \code{16}.
#' @param testyn_boot Logical; if \code{TRUE}, includes a \emph{p}-value for
#'   the hypothesis test in the table. Defaults to \code{FALSE}.
#' @param boot_nullplot_yn Logical; if \code{TRUE}, generates a \code{ggplot}
#'   object visualizing the null distribution. Defaults to \code{FALSE}.
#' @param boot_intervalplot_yn Logical; if \code{TRUE}, generates a
#'   \code{ggplot} object visualizing the bootstrap confidence interval.
#'   Defaults to \code{FALSE}.
#' @param n_boot Integer specifying the number of bootstrap replicates.
#'   Defaults to \code{1000}.
#' @param boot_samples Optional numeric vector of pre-computed bootstrap median
#'   survival replicates (e.g., from a previous call's \code{$boot_samples}).
#'   When supplied and \code{resample = FALSE}, resampling is skipped. Defaults
#'   to \code{NULL}.
#' @param resample Logical; if \code{TRUE} (default) or if \code{boot_samples}
#'   is \code{NULL}, generates a fresh bootstrap distribution. Set to
#'   \code{FALSE} alongside \code{boot_samples} to reuse cached replicates.
#' @param seed Optional integer random seed for reproducibility. Defaults to
#'   \code{NULL}.
#'
#' @return A list containing four elements:
#'   \item{table}{A \code{kableExtra} HTML table object showing the observed
#'     Kaplan-Meier median survival, bootstrap confidence interval, and
#'     \emph{p}-value (if requested).}
#'   \item{plot_null}{A \code{ggplot} object visualizing the null distribution,
#'     or \code{NULL}.}
#'   \item{plot_interval}{A \code{ggplot} object visualizing the bootstrap
#'     confidence interval, or \code{NULL}.}
#'   \item{boot_samples}{Numeric vector of length \code{n_boot} containing the
#'     bootstrap replicate medians (for caching across repeated calls).}
#'
#' @importFrom stats complete.cases quantile
#' @importFrom data.table as.data.table data.table fcase
#' @importFrom ggplot2 ggplot aes geom_histogram geom_vline annotate labs
#'   theme_minimal
#' @importFrom knitr kable
#' @importFrom kableExtra kable_styling column_spec row_spec footnote
#' @export
rcs_onesurv_boot <- function(
    data,
    time,
    status,
    conf_boot = 0.95,
    nh_boot = 0,
    alt_boot = c("two.sided", "greater", "less"),
    nd_num = 2,
    font_size = 16,
    testyn_boot = FALSE,
    boot_nullplot_yn = FALSE,
    boot_intervalplot_yn = FALSE,
    n_boot = 1000L,
    boot_samples = NULL,
    resample = TRUE,
    seed = NULL
) {
  .data <- NULL
  alt_boot <- match.arg(alt_boot)
  
  if (!is.null(seed)) {
    set.seed(seed)
  }
  
  fmt_num <- function(x, nd) {
    ifelse(is.na(x), "NR", sprintf(paste0("%.", nd, "f"), x))
  }
  fmt_pval <- function(p) {
    if (is.na(p)) return("NR")
    if (p < 0.001) "< 0.001" else sprintf("%.3f", p)
  }
  
  # Fast product-limit median survival matching survival::survfit()
  km_median <- function(t_vec, e_vec) {
    ord <- order(t_vec)
    t_s <- t_vec[ord]
    e_s <- e_vec[ord]
    idx <- which(!duplicated(t_s))
    n_risk <- length(t_s) - idx + 1L
    cum_e <- cumsum(e_s)
    end_idx <- c(idx[-1L] - 1L, length(t_s))
    d <- diff(c(0L, cum_e[end_idx]))
    surv <- cumprod(1 - d / n_risk)
    pos <- which(surv <= 0.5 + 1e-12)[1L]
    if (is.na(pos)) NA_real_ else t_s[idx[pos]]
  }
  
  # =========================================================================
  # 1. DATA PREPARATION AND BOOTSTRAP RESAMPLING (OR CACHE REUSE)
  # =========================================================================
  
  dt <- data.table::as.data.table(data)
  req_cols <- c(time, status)
  complete_mask <- stats::complete.cases(dt[, req_cols, with = FALSE])
  dt_clean <- dt[complete_mask, ]
  
  t_obs <- as.numeric(dt_clean[[time]])
  s_raw <- dt_clean[[status]]
  
  # Normalize 0/1, logical, or 1/2 status coding into integer 0/1 event indicator
  if (is.logical(s_raw)) {
    e_obs <- as.integer(s_raw)
  } else {
    s_num <- as.numeric(s_raw)
    if (length(s_num) > 0L && max(s_num, na.rm = TRUE) == 2 && min(s_num, na.rm = TRUE) >= 1) {
      e_obs <- as.integer(s_num == 2)
    } else {
      e_obs <- as.integer(s_num == 1)
    }
  }
  n <- length(t_obs)
  
  # Observed Kaplan-Meier median survival
  x_tilde <- km_median(t_obs, e_obs)
  
  # Reuse cached bootstrap replicates if requested and available; otherwise resample
  if (!isTRUE(resample) && !is.null(boot_samples) && length(boot_samples) > 0L) {
    boot_vals <- boot_samples
  } else {
    boot_vals <- replicate(n_boot, {
      idx <- sample.int(n, size = n, replace = TRUE)
      km_median(t_obs[idx], e_obs[idx])
    })
  }
  
  n_total_reps <- length(boot_vals)
  n_nr_reps <- sum(is.na(boot_vals))
  valid_boot <- boot_vals[!is.na(boot_vals)]
  boot_dist <- data.table::data.table(stat = valid_boot)
  
  # Shifted null distribution centered at nh_boot
  can_compute <- !is.na(x_tilde) && length(valid_boot) >= 10L
  null_dist <- if (can_compute) {
    data.table::data.table(stat = boot_dist$stat - x_tilde + nh_boot)
  } else {
    data.table::data.table(stat = numeric(0))
  }
  
  # =========================================================================
  # 2. P-VALUE AND CONFIDENCE INTERVAL CALCULATION
  # =========================================================================
  
  if (!can_compute) {
    pv <- NA_real_
    percentile_ci <- c(NA_real_, NA_real_)
    percentile_ci_str <- "(NR, NR)"
  } else {
    if (alt_boot == "greater") {
      pv <- mean(null_dist$stat >= x_tilde)
    } else if (alt_boot == "less") {
      pv <- mean(null_dist$stat <= x_tilde)
    } else {
      obs_diff <- abs(x_tilde - nh_boot)
      null_diff <- abs(null_dist$stat - nh_boot)
      pv <- mean(null_diff >= obs_diff)
    }
    
    alpha <- 1 - conf_boot
    
    if (alt_boot == "greater") {
      ci_lower <- as.numeric(stats::quantile(boot_dist$stat, probs = alpha, na.rm = TRUE))
      percentile_ci <- c(ci_lower, Inf)
      percentile_ci_str <- paste0("(", fmt_num(ci_lower, nd_num), ", Inf)")
    } else if (alt_boot == "less") {
      ci_upper <- as.numeric(stats::quantile(boot_dist$stat, probs = 1 - alpha, na.rm = TRUE))
      percentile_ci <- c(-Inf, ci_upper)
      percentile_ci_str <- paste0("(-Inf, ", fmt_num(ci_upper, nd_num), ")")
    } else {
      percentile_ci <- as.numeric(stats::quantile(boot_dist$stat, probs = c(alpha / 2, 1 - alpha / 2), na.rm = TRUE))
      percentile_ci_str <- paste0("(", paste(fmt_num(percentile_ci, nd_num), collapse = ", "), ")")
    }
  }
  
  pvalue <- fmt_pval(pv)
  
  # 3. Diagnostic plots
  plot_null <- NULL
  if (boot_nullplot_yn && nrow(null_dist) > 0L) {
    plot_null <- ggplot2::ggplot(null_dist, ggplot2::aes(x = .data$stat)) +
      ggplot2::geom_histogram(bins = 30, fill = "gray80", color = "white") +
      ggplot2::geom_vline(xintercept = x_tilde, color = "red", linewidth = 1, linetype = "dashed") +
      ggplot2::labs(
        title = "Null Distribution of Median Survival",
        x = "Median survival",
        y = "Count"
      ) +
      ggplot2::theme_minimal()
  }
  
  plot_interval <- NULL
  if (boot_intervalplot_yn && nrow(boot_dist) > 0L && all(!is.na(percentile_ci))) {
    plot_interval <- ggplot2::ggplot(boot_dist, ggplot2::aes(x = .data$stat)) +
      ggplot2::geom_histogram(bins = 20, fill = "gray30", color = "white") +
      ggplot2::annotate(
        "rect",
        xmin = percentile_ci[1],
        xmax = percentile_ci[2],
        ymin = 0,
        ymax = Inf,
        fill = "#56D6B5",
        alpha = 0.5
      ) +
      ggplot2::labs(
        title = "Bootstrap Distribution of Kaplan-Meier Median Survival",
        x = "Median survival",
        y = "Count"
      ) +
      ggplot2::theme_minimal()
    
    if (is.finite(percentile_ci[1])) {
      plot_interval <- plot_interval +
        ggplot2::geom_vline(xintercept = percentile_ci[1], color = "#2ECC71", linewidth = 1)
    }
    if (is.finite(percentile_ci[2])) {
      plot_interval <- plot_interval +
        ggplot2::geom_vline(xintercept = percentile_ci[2], color = "#2ECC71", linewidth = 1)
    }
  }
  
  # =========================================================================
  # 3. BUILD THE TABLE DATA AND HTML STRINGS
  # =========================================================================
  
  dframe <- data.frame(
    me = fmt_num(x_tilde, nd_num),
    Ci = percentile_ci_str,
    Pval = pvalue,
    stringsAsFactors = FALSE
  )
  row.names(dframe) <- NULL
  
  col_headers_html <- c(
    "KM Median",
    paste0(round(conf_boot * 100, 2), "% Bootstrap CI for &nu;<sup>1</sup>"),
    "P-value<sup>2</sup>"
  )
  
  if (!testyn_boot) {
    dframe <- dframe[, c("me", "Ci"), drop = FALSE]
    col_headers_html <- col_headers_html[!col_headers_html %in% "P-value<sup>2</sup>"]
  }
  
  caption_html <- paste0(
    "<p style='text-align: left; margin-left: 0; font-size: ",
    font_size + 2,
    "px; color: maroon; font-weight: bold;'>Bootstrap inference</p>"
  )
  
  nr_note <- if (n_nr_reps > 0L) {
    sprintf(" (%d/%d replicates did not reach median; NR: Not Reached)", n_nr_reps, n_total_reps)
  } else {
    " (NR: Not Reached)"
  }
  fn1 <- paste0("<i>&nu;: population median survival. Interval based on percentiles", nr_note, ".</i>")
  
  if (testyn_boot) {
    fn2_body <- data.table::fcase(
      alt_boot == "greater", paste0("H<sub>1</sub>: &nu;&gt;", nh_boot),
      alt_boot == "less",    paste0("H<sub>1</sub>: &nu;&lt;", nh_boot),
      default =              paste0("H<sub>1</sub>: &nu;&ne;", nh_boot)
    )
    fn2 <- paste0("<i>", fn2_body, "</i>")
    footnotes_html <- c(fn1, fn2)
  } else {
    footnotes_html <- fn1
  }
  
  # =========================================================================
  # 4. BUILD THE KABLEEXTRA TABLE
  # =========================================================================
  
  table_out <- knitr::kable(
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
      column = 1:ncol(dframe),
      border_left = "1px solid #ddd",
      border_right = "1px solid #ddd",
      extra_css = "white-space: nowrap; padding-top: 2px; padding-bottom: 2px; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 0,
      bold = TRUE,
      extra_css = "white-space: nowrap; border-bottom: 2px solid #666; border-top: 1px solid #ddd; padding-left: 10px; padding-right: 10px;"
    ) |>
    kableExtra::row_spec(
      row = 1,
      extra_css = "border-bottom: 2px solid #666; border-top: 1px solid #ddd;"
    ) |>
    kableExtra::footnote(
      number = footnotes_html,
      escape = FALSE
    )
  
  list(
    table = table_out,
    plot_null = plot_null,
    plot_interval = plot_interval,
    boot_samples = boot_vals
  )
}