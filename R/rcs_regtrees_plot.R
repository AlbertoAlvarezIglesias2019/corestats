#' Fit and Plot a Conditional Inference Regression Tree (FWER or FDR Pruned)
#'
#' Fits an unbiased conditional inference regression tree using
#' \code{\link[partykit]{ctree}} for a continuous outcome variable—supporting
#' either standard Bonferroni pre-pruning (FWER) or Benjamini-Hochberg
#' False Discovery Rate (FDR) post-pruning via \code{\link{rcs_ctree_prune}}—and
#' renders a customizable tree diagram suitable for jamovi modules.
#'
#' @param data A \code{data.frame} containing the outcome and predictor variables.
#'   Can be \code{NULL} if a pre-fitted \code{fit} object is provided.
#' @param outcome A single character string naming the continuous (numeric)
#'   outcome column in \code{data}.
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
#'   terminal nodes: \code{"boxplot"} (default, displays distribution boxplots),
#'   \code{"simple"} (displays predicted mean and sample size \code{n}), or
#'   \code{"density"} (displays kernel density plots).
#' @param nd_num Integer specifying the number of decimal places used when
#'   formatting numeric summaries and split cutpoints. Defaults to \code{2L}.
#' @param show_pval Logical; if \code{TRUE} (default), displays permutation test
#'   p-values inside internal split nodes.
#' @param show_id Logical; if \code{TRUE} (default), displays node ID badges on
#'   internal and terminal nodes.
#' @param font_size Numeric font size in points passed to \code{grid::gpar()}
#'   to scale text cleanly in compact plot viewports. Defaults to \code{10}.
#' @param main Optional character string for the plot title. Defaults to
#'   \code{"Regression Tree: <outcome>"}.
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
#' # 1. Standard FWER pre-pruned regression tree
#' fit_fwer <- rcs_regtrees_plot(
#'   data = mtcars,
#'   outcome = "mpg",
#'   predictors = c("wt", "hp", "cyl", "disp"),
#'   pruning = "fwer",
#'   alpha = 0.05
#' )
#'
#' # 2. FDR post-pruned regression tree (Benjamini-Hochberg at q* = 0.05)
#' fit_fdr <- rcs_regtrees_plot(
#'   data = airquality,
#'   outcome = "Ozone",
#'   predictors = c("Solar.R", "Wind", "Temp", "Month"),
#'   pruning = "fdr",
#'   qstar = 0.05,
#'   terminal_type = "simple",
#'   nd_num = 1
#' )
#'
#' @importFrom partykit ctree ctree_control node_boxplot node_terminal fitted_node nodeids id_node
#' @export
rcs_regtrees_plot <- function(
    data,
    outcome,
    predictors,
    pruning = c("fwer", "fdr"),
    alpha = 0.05,
    qstar = 0.05,
    sat_alpha = 0.999,
    minsplit = 20L,
    minbucket = 7L,
    maxdepth = Inf,
    terminal_type = c("boxplot", "simple", "density"),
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
    if (!is.character(outcome) || length(outcome) != 1L || !(outcome %in% names(data))) {
      stop("'outcome' must be a single column name present in 'data'.")
    }
    if (!is.numeric(data[[outcome]])) {
      stop("Outcome variable '", outcome, "' must be continuous (numeric).")
    }
    if (!is.character(predictors) || length(predictors) < 1L) {
      stop("'predictors' must be a non-empty character vector of column names.")
    }
    missing_vars <- setdiff(predictors, names(data))
    if (length(missing_vars) > 0L) {
      stop("Predictors not found in 'data': ", paste(missing_vars, collapse = ", "))
    }
    
    # 2. Fit tree via FDR post-pruning or standard FWER pre-pruning
    if (pruning == "fdr") {
      fit <- rcs_ctree_prune(
        data = data,
        outcome = outcome,
        predictors = predictors,
        qstar = qstar,
        size_satu = sat_alpha,
        minsplit = minsplit,
        minbucket = minbucket,
        maxdepth = maxdepth,
        seed = seed
      )
    } else {
      escaped_outcome <- sprintf("`%s`", outcome)
      escaped_predictors <- sprintf("`%s`", predictors)
      fml <- stats::as.formula(
        paste(escaped_outcome, "~", paste(escaped_predictors, collapse = " + "))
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
        control = ctrl
      )
    }
  } else if (!inherits(fit, "party")) {
    stop("'fit' must be a fitted 'party' object.")
  }
  
  # 3. Custom formatter for node_terminal (receives node's `info` list)
  simple_terminal_fun <- function(info) {
    pred <- as.numeric(info$prediction)[1L]
    n_obs <- as.integer(info$n)[1L]
    c(
      sprintf("n = %d", n_obs),
      sprintf("y = %.*f", nd_num, pred)
    )
  }
  
  # 4. Custom grid panel generator for terminal kernel density plots
  make_density_panel <- function(obj, id = TRUE, digits = 2L) {
    y_all <- obj$fitted[["(response)"]]
    ylim <- range(y_all, na.rm = TRUE)
    ylim <- ylim + c(-0.05, 0.05) * diff(ylim)
    
    term_ids <- partykit::nodeids(obj, terminal = TRUE)
    max_d <- max(vapply(term_ids, function(nid) {
      y_sub <- y_all[partykit::fitted_node(obj$node, obj$data) == nid]
      y_sub <- y_sub[!is.na(y_sub)]
      if (length(y_sub) < 2L) return(1)
      max(stats::density(y_sub, from = ylim[1L], to = ylim[2L])$y)
    }, numeric(1)), na.rm = TRUE)
    
    function(node) {
      nid <- partykit::id_node(node)
      y <- y_all[partykit::fitted_node(obj$node, obj$data) == nid]
      y <- y[!is.na(y)]
      y_mean <- if (length(y) >= 1L) sprintf("%.*f", digits, mean(y)) else "NA"
      
      top_vp <- grid::viewport(
        layout = grid::grid.layout(
          nrow = 2, ncol = 3,
          widths = grid::unit(c(2.5, 1, 0.5), c("lines", "null", "lines")),
          heights = grid::unit(c(1.5, 1), c("lines", "null"))
        ),
        width = grid::unit(1, "npc"),
        height = grid::unit(1, "npc")
      )
      grid::pushViewport(top_vp)
      
      grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = 2))
      grid::grid.rect(gp = grid::gpar(fill = "grey90", col = "black"))
      header_txt <- if (id) {
        sprintf("Node %d (n = %d, y = %s)", nid, length(y), y_mean)
      } else {
        sprintf("n = %d, y = %s", length(y), y_mean)
      }
      grid::grid.text(header_txt)
      grid::popViewport()
      
      plot_vp <- grid::viewport(
        layout.pos.row = 2, layout.pos.col = 2,
        xscale = c(0, max_d * 1.15),
        yscale = ylim
      )
      grid::pushViewport(plot_vp)
      grid::grid.rect(gp = grid::gpar(fill = "white", col = "black"))
      grid::grid.yaxis()
      
      if (length(y) >= 2L) {
        d <- stats::density(y, from = ylim[1L], to = ylim[2L])
        grid::grid.polygon(
          x = c(0, d$y, 0),
          y = c(d$x[1L], d$x, d$x[length(d$x)]),
          default.units = "native",
          gp = grid::gpar(fill = "grey80", col = "black")
        )
      }
      if (length(y) >= 1L) {
        grid::grid.lines(
          x = grid::unit(c(0, 1), "npc"),
          y = grid::unit(rep(mean(y), 2L), "native"),
          gp = grid::gpar(col = "black", lty = 2, lwd = 1.2)
        )
      }
      
      grid::popViewport(2)
    }
  }
  
  # 5. Render plot if requested
  if (isTRUE(plot_tree)) {
    plot_title <- if (is.null(main)) {
      if (!is.null(outcome)) paste("Regression Tree:", outcome) else "Regression Tree"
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
      tp_fun <- if (terminal_type == "density") {
        make_density_panel(fit, id = show_id, digits = nd_num)
      } else if (terminal_type == "simple") {
        partykit::node_terminal(
          fit,
          digits = nd_num,
          id = show_id,
          FUN = simple_terminal_fun
        )
      } else {
        partykit::node_boxplot(fit, id = show_id)
      }
      tp_fun(fit$node)
      grid::popViewport(2)
      
      return(invisible(fit))
    }
    
    if (terminal_type == "density") {
      plot(
        fit,
        type = "extended",
        digits = nd_num,
        main = plot_title,
        terminal_panel = make_density_panel(fit, id = show_id, digits = nd_num),
        ip_args = list(pval = show_pval, id = show_id),
        gp = grid::gpar(fontsize = font_size)
      )
    } else if (terminal_type == "simple") {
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
        terminal_panel = partykit::node_boxplot,
        tp_args = list(id = show_id),
        ip_args = list(pval = show_pval, id = show_id),
        gp = grid::gpar(fontsize = font_size)
      )
    }
  }
  
  invisible(fit)
}