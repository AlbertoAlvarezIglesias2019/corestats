#' Fit and Plot a Conditional Inference Survival Tree (FWER or FDR Pruned)
#'
#' Fits an unbiased conditional inference survival tree using
#' \code{\link[partykit]{ctree}} for a right-censored time-to-event outcome—supporting
#' either standard Bonferroni pre-pruning (FWER) or Benjamini-Hochberg
#' False Discovery Rate (FDR) post-pruning via \code{\link{rcs_ctree_prune}}—and
#' renders a customizable tree diagram suitable for jamovi modules.
#'
#' @param data A \code{data.frame} containing the time, event, and predictor
#'   variables. Can be \code{NULL} if a pre-fitted \code{fit} object is provided.
#' @param time A single character string naming the numeric follow-up time
#'   column in \code{data}.
#' @param event A single character string naming the event status column in
#'   \code{data} (coded as \code{0}/\code{1} or \code{FALSE}/\code{TRUE}, where
#'   \code{1} or \code{TRUE} indicates the event of interest).
#' @param predictors A character vector naming one or more predictor columns in
#'   \code{data}. Non-syntactic column names (e.g., containing spaces) are
#'   supported automatically. Can be \code{NULL} if \code{fit} is provided.
#' @param pruning Character string specifying the tree pruning strategy:
#'   \code{"fwer"} (default, standard \code{ctree} Bonferroni pre-pruning at
#'   level \code{alpha}) or \code{"fdr"} (calls \code{\link{rcs_ctree_prune}}
#'   to grow a saturated tree at \code{sat_alpha} and post-prune via the
#'   Benjamini-Hochberg procedure at FDR upper bound \code{qstar}).
#' @param alpha Numeric significance level (\eqn{1 - \text{mincriterion}}) used
#'   when \code{pruning = "fwer"}. Defaults to \code{0.05}.
#' @param qstar Numeric target False Discovery Rate upper bound (\eqn{q^*})
#'   used when \code{pruning = "fdr"}. Defaults to \code{0.05}.
#' @param sat_alpha Numeric significance level in \eqn{(0, 1)} used to grow the
#'   initial saturated tree when \code{pruning = "fdr"}. Defaults to \code{0.999}.
#' @param minsplit Integer specifying the minimum number of observations in a
#'   node required to attempt a split. Defaults to \code{20L}.
#' @param minbucket Integer specifying the minimum number of observations allowed
#'   in any terminal leaf node. Defaults to \code{7L}.
#' @param maxdepth Numeric or integer specifying the maximum depth of the tree.
#'   Defaults to \code{Inf} (no depth limit).
#' @param terminal_type Character string controlling the visualization drawn at
#'   terminal nodes: \code{"surv"} (default, displays Kaplan-Meier survival
#'   curves) or \code{"simple"} (displays sample size \code{n} and median
#'   survival time).
#' @param nd_num Integer specifying the number of decimal places used when
#'   formatting median survival times and split cutpoints. Defaults to \code{2L}.
#' @param show_pval Logical; if \code{TRUE} (default), displays permutation test
#'   p-values inside internal split nodes.
#' @param show_id Logical; if \code{TRUE} (default), displays node ID badges on
#'   internal and terminal nodes.
#' @param font_size Numeric font size in points passed to \code{grid::gpar()}
#'   to scale text cleanly in compact plot viewports. Defaults to \code{10}.
#' @param main Optional character string for the plot title. Defaults to
#'   \code{"Survival Tree: <time>"}.
#' @param plot_tree Logical; if \code{TRUE} (default), renders the plot
#'   immediately. Set to \code{FALSE} to fit and return the model without plotting.
#' @param seed Optional integer random seed for reproducible permutation tests
#'   in \code{\link[partykit]{ctree}}. Defaults to \code{123L}. Set to
#'   \code{NULL} to use the current RNG state.
#' @param fit Optional pre-fitted \code{party} object. If supplied, skips
#'   re-fitting and pruning and renders the plot directly.
#'
#' @return Invisibly returns the fitted (and pruned) \code{party} object
#'   produced by \code{\link[partykit]{ctree}} or \code{\link{rcs_ctree_prune}},
#'   which can be passed to \code{print()}, \code{predict()}, or summary helpers.
#'
#' @examples
#' # 1. Standard FWER pre-pruned survival tree on GBSG2 breast cancer data
#' data("GBSG2", package = "TH.data")
#' fit_fwer <- rcs_survtrees_plot(
#'   data = GBSG2,
#'   time = "time",
#'   event = "cens",
#'   predictors = c("horTh", "age", "menostat", "tsize", "tgrade", "pnodes", "progrec", "estrec"),
#'   pruning = "fwer",
#'   alpha = 0.05
#' )
#'
#' # 2. FDR post-pruned survival tree with simple median survival labels
#' fit_fdr <- rcs_survtrees_plot(
#'   data = GBSG2,
#'   time = "time",
#'   event = "cens",
#'   predictors = c("horTh", "age", "menostat", "tsize", "tgrade", "pnodes", "progrec", "estrec"),
#'   pruning = "fdr",
#'   qstar = 0.05,
#'   terminal_type = "simple",
#'   nd_num = 1
#' )
#'
#'
#' fit_fdr <- rcs_survtrees_plot(
#'   data = GBSG2,
#'   time = "time",
#'   event = "cens",
#'   predictors = c("horTh", "age", "menostat", "tsize", "tgrade", "pnodes", "progrec", "estrec"),
#'   pruning = "fwer",
#'   qstar = 0.05,
#'   terminal_type = "simple",
#'   nd_num = 1
#' )
#' 
#' @importFrom partykit ctree ctree_control node_surv node_terminal nodeids
#' @importFrom survival Surv
#' @export
rcs_survtrees_plot <- function(
    data,
    time,
    event,
    predictors,
    pruning = c("fwer", "fdr"),
    alpha = 0.05,
    qstar = 0.05,
    sat_alpha = 0.999,
    minsplit = 20L,
    minbucket = 7L,
    maxdepth = Inf,
    terminal_type = c("surv", "simple"),
    nd_num = 2L,
    show_pval = TRUE,
    show_id = TRUE,
    font_size = 10,
    main = NULL,
    plot_tree = TRUE,
    seed = 123L,
    fit = NULL
) {
  # 1. Validate arguments
  pruning <- match.arg(pruning)
  terminal_type <- match.arg(terminal_type)
  nd_num <- as.integer(nd_num)
  
  if (is.na(nd_num) || nd_num < 0L) {
    stop("'nd_num' must be a non-negative integer.")
  }
  
  if (is.null(fit)) {
    if (!is.data.frame(data)) {
      stop("'data' must be a data.frame.")
    }
    if (!is.character(time) || length(time) != 1L || !(time %in% names(data))) {
      stop("'time' must be a single column name present in 'data'.")
    }
    if (!is.numeric(data[[time]])) {
      stop("Time variable '", time, "' must be numeric.")
    }
    if (any(data[[time]] < 0, na.rm = TRUE)) {
      stop("Time variable '", time, "' cannot contain negative values.")
    }
    if (!is.character(event) || length(event) != 1L || !(event %in% names(data))) {
      stop("'event' must be a single column name present in 'data'.")
    }
    
    ev_col <- data[[event]]
    if (is.factor(ev_col)) {
      ev_col <- as.integer(ev_col) - 1L
    } else if (is.logical(ev_col)) {
      ev_col <- as.integer(ev_col)
    }
    if (!is.numeric(ev_col) || !all(stats::na.omit(ev_col) %in% c(0, 1))) {
      stop("Event variable '", event, "' must be coded as 0/1 or FALSE/TRUE.")
    }
    if (sum(ev_col == 1, na.rm = TRUE) < 1L) {
      stop("Event variable '", event, "' must contain at least one observed event (1).")
    }
    
    if (!is.character(predictors) || length(predictors) < 1L) {
      stop("'predictors' must be a non-empty character vector of column names.")
    }
    missing_vars <- setdiff(predictors, names(data))
    if (length(missing_vars) > 0L) {
      stop("Predictors not found in 'data': ", paste(missing_vars, collapse = ", "))
    }
    
    # Build temporary Surv response column so both ctree() and rcs_ctree_prune()
    # automatically use log-rank score tests
    surv_col <- ".rcs_surv_outcome"
    data[[surv_col]] <- survival::Surv(time = data[[time]], event = ev_col)
    
    # 2. Fit tree via FDR post-pruning or standard FWER pre-pruning
    if (pruning == "fdr") {
      fit <- rcs_ctree_prune(
        data = data,
        outcome = surv_col,
        predictors = predictors,
        qstar = qstar,
        size_satu = sat_alpha,
        minsplit = minsplit,
        minbucket = minbucket,
        maxdepth = maxdepth,
        seed = seed
      )
    } else {
      escaped_predictors <- sprintf("`%s`", predictors)
      fml <- stats::as.formula(
        paste(surv_col, "~", paste(escaped_predictors, collapse = " + "))
      )
      
      if (!is.null(seed)) {
        set.seed(as.integer(seed))
      }
      
      ctrl <- partykit::ctree_control(
        alpha = alpha,
        minsplit = as.integer(minsplit),
        minbucket = as.integer(minbucket),
        maxdepth = maxdepth
      )
      
      fit <- partykit::ctree(
        formula = fml,
        data = data,
        na.action = stats::na.pass,
        ytrafo    = logrank_ytrafo,
        control = ctrl
      )
    }
  } else if (!inherits(fit, "party")) {
    stop("'fit' must be a fitted 'party' object.")
  }
  
  # 3. Custom formatter for node_terminal (extracts median survival from survfit)
  simple_terminal_fun <- function(info) {
    n_obs <- as.integer(info$n)[1L]
    sf <- info$prediction
    med_val <- tryCatch(
      as.numeric(stats::median(sf))[1L],
      error = function(e) NA_real_
    )
    med_txt <- if (is.na(med_val)) "NR" else sprintf("%.*f", nd_num, med_val)
    c(
      sprintf("n = %d", n_obs),
      sprintf("med = %s", med_txt)
    )
  }
  
  # 4. Render plot if requested
  if (isTRUE(plot_tree)) {
    plot_title <- if (is.null(main)) {
      if (!is.null(time)) paste("Survival Tree:", time) else "Survival Tree"
    } else {
      main
    }
    
    # Handle 0-split (root-only) trees using partykit's native terminal panel
    if (length(partykit::nodeids(fit)) <= 1L) {
      grid::grid.newpage()
      root_layout <- grid::grid.layout(
        nrow = 3, ncol = 3,
        widths = grid::unit(c(0.15, 0.70, 0.15), "npc"),
        heights = grid::unit(c(2.5, 1, 0.08), c("lines", "null", "npc"))
      )
      grid::pushViewport(grid::viewport(
        layout = root_layout,
        gp = grid::gpar(fontsize = font_size)
      ))
      
      # Title row
      grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
      grid::grid.text(
        plot_title,
        gp = grid::gpar(fontface = "bold", fontsize = font_size + 2)
      )
      grid::popViewport()
      
      # Center panel row: invoke partykit's terminal panel directly on fit$node
      grid::pushViewport(grid::viewport(layout.pos.row = 2, layout.pos.col = 2))
      tp_fun <- if (terminal_type == "simple") {
        partykit::node_terminal(
          fit,
          digits = nd_num,
          id = show_id,
          FUN = simple_terminal_fun
        )
      } else {
        partykit::node_surv(fit, id = show_id)
      }
      tp_fun(fit$node)
      grid::popViewport(2)
      
      return(invisible(fit))
    }
    
    if (terminal_type == "simple") {
      plot(
        fit,
        type = "simple",
        digits = nd_num,
        main = plot_title,
        tp_args = list(id = show_id, FUN = simple_terminal_fun),
        ip_args = list(pval = show_pval, id = show_id),
        gp = grid::gpar(fontsize = font_size)
      )
    } else {
      plot(
        fit,
        type = "extended",
        digits = nd_num,
        main = plot_title,
        terminal_panel = partykit::node_surv,
        tp_args = list(id = show_id),
        ip_args = list(pval = show_pval, id = show_id),
        gp = grid::gpar(fontsize = font_size)
      )
    }
  }
  
  invisible(fit)
}