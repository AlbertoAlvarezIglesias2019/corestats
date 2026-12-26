#' Fit and Post-Prune a Conditional Inference Tree Using FDR
#'
#' Grows a saturated conditional inference tree via \code{\link[partykit]{ctree}}
#' and prunes non-significant branches bottom-up using the Benjamini-Hochberg
#' False Discovery Rate (FDR) controlling procedure. If the root node splits
#' into either two non-significant splits or one terminal node and one
#' non-significant split—and the root predictor does not appear in any other
#' split—that root predictor is removed and the procedure repeats until no
#' more variables can be removed.
#'
#' @param data A \code{data.frame} containing the outcome and predictor variables.
#' @param outcome A single character string naming the outcome column in \code{data}.
#' @param predictors A character vector naming one or more predictor columns in
#'   \code{data}. Non-syntactic column names (e.g., containing spaces) are
#'   supported automatically.
#' @param qstar Numeric target False Discovery Rate upper bound (\eqn{q^*}).
#'   Defaults to \code{0.05}.
#' @param size_satu Numeric value in \eqn{(0, 1)} controlling the stopping
#'   criterion (\code{mincriterion = 1 - size_satu}) for the initial saturated
#'   tree. Values closer to \code{1} grow larger initial trees. Defaults to
#'   \code{0.999}.
#' @param minsplit Integer specifying the minimum number of observations in a
#'   node required to attempt a split. Defaults to \code{20L}.
#' @param minbucket Integer specifying the minimum number of observations allowed
#'   in any terminal leaf node. Defaults to \code{7L}.
#' @param maxdepth Numeric or integer specifying the maximum depth of the initial
#'   saturated tree. Defaults to \code{Inf}.
#' @param seed Optional integer random seed for reproducible permutation tests.
#'   Defaults to \code{123L}. Set to \code{NULL} to use the current RNG state.
#'
#' @return A pruned \code{party} object produced by \code{\link[partykit]{ctree}}
#'   and \code{\link[partykit]{nodeprune}}.
#'
#' @examples
#' # 1. Standard continuous outcome with FDR post-pruning (q* = 0.05)
#' tree_mtcars <- rcs_ctree_prune(
#'   data = mtcars,
#'   outcome = "mpg",
#'   predictors = c("wt", "hp", "cyl", "disp", "qsec"),
#'   qstar = 0.05
#' )
#' print(tree_mtcars)
#' predict(tree_mtcars, newdata = head(mtcars))
#' if (length(partykit::nodeids(tree_mtcars)) > 1L) {
#'   plot(tree_mtcars)
#' }
#'
#' # 2. Recovering a pure XOR interaction hidden among noise predictors
#' set.seed(42)
#' n <- 300
#' sim_df <- data.frame(
#'   X1 = factor(rbinom(n, 1, 0.5)),
#'   X2 = factor(rbinom(n, 1, 0.5)),
#'   noise1 = rnorm(n, mean = 30, sd = 10),
#'   noise2 = factor(sample(1:3, n, replace = TRUE, prob = c(0.2, 0.1, 0.7))),
#'   noise3 = rnorm(n, mean = 70, sd = 10)
#' )
#' sim_df$Y <- ifelse(sim_df$X1 == sim_df$X2, 2, 0) + rnorm(n, sd = 1)
#'
#' tree_xor <- rcs_ctree_prune(
#'   data = sim_df,
#'   outcome = "Y",
#'   predictors = c("X1", "X2", "noise1", "noise2", "noise3"),
#'   qstar = 0.05
#' )
#' print(tree_xor)
#' if (length(partykit::nodeids(tree_xor)) > 1L) {
#'   plot(tree_xor)
#' }
#'
#' # 3. Combining rcs_ctree_prune() with rcs_regtrees_plot() (safe even if 0 splits remain)
#' tree_aq <- rcs_ctree_prune(
#'   data = airquality,
#'   outcome = "Ozone",
#'   predictors = c("Solar.R", "Wind", "Temp", "Month"),
#'   qstar = 0.10
#' )
#' rcs_regtrees_plot(
#'   data = NULL,
#'   outcome = "Ozone",
#'   predictors = NULL,
#'   fit = tree_aq,
#'   terminal_type = "simple",
#'   nd_num = 1
#' )
#'
#' @importFrom partykit ctree ctree_control nodeids nodeapply id_node kids_node info_node nodeprune data_party
#' @export
rcs_ctree_prune <- function(
    data,
    outcome,
    predictors,
    qstar = 0.05,
    size_satu = 0.999,
    minsplit = 20L,
    minbucket = 7L,
    maxdepth = Inf,
    seed = 123L
) {
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.")
  }
  if (!is.character(outcome) || length(outcome) != 1L || !(outcome %in% names(data))) {
    stop("'outcome' must be a single column name present in 'data'.")
  }
  if (!is.character(predictors) || length(predictors) < 1L) {
    stop("'predictors' must be a non-empty character vector of column names.")
  }
  missing_vars <- setdiff(predictors, names(data))
  if (length(missing_vars) > 0L) {
    stop("Predictors not found in 'data': ", paste(missing_vars, collapse = ", "))
  }
  
  # Helper: extract node p-value safely across partykit versions
  get_node_pval <- function(n) {
    inf <- partykit::info_node(n)
    p <- inf$p.value
    if ((is.null(p) || length(p) == 0L) &&
        !is.null(inf$criterion) &&
        "p.value" %in% rownames(inf$criterion)) {
      p <- min(inf$criterion["p.value", ], na.rm = TRUE)
    }
    if (is.null(p) || length(p) == 0L) NA_real_ else as.numeric(p[1L])
  }
  
  # Step 1: Grow saturated tree and perform a single bottom-up FDR pruning pass
  fit_and_fdr_prune <- function(curr_predictors) {
    fml <- stats::as.formula(
      paste(
        sprintf("`%s`", outcome),
        "~",
        paste(sprintf("`%s`", curr_predictors), collapse = " + ")
      )
    )
    
    if (!is.null(seed)) {
      set.seed(as.integer(seed))
    }
    
    ctrl <- partykit::ctree_control(
      mincriterion = 1 - size_satu,
      minsplit = as.integer(minsplit),
      minbucket = as.integer(minbucket),
      maxdepth = maxdepth
    )
    
    is_surv <- inherits(data[[outcome]], "Surv")
    
    fit <- if (is_surv) {
      partykit::ctree(
        formula   = fml,
        data      = data,
        na.action = stats::na.pass,
        ytrafo    = logrank_ytrafo,
        control   = ctrl
      )
    } else {
      partykit::ctree(
        formula   = fml,
        data      = data,
        na.action = stats::na.pass,
        control   = ctrl
      )
    }
    
    nid <- partykit::nodeids(fit)
    if (length(nid) <= 1L) {
      return(list(tree = fit, alpha_bh = -1))
    }
    
    # Extract flat node table in a single pass
    node_rows <- partykit::nodeapply(fit, ids = nid, FUN = function(n) {
      kids <- partykit::kids_node(n)
      data.frame(
        node = partykit::id_node(n),
        left = if (is.null(kids)) NA_integer_ else partykit::id_node(kids[[1L]]),
        right = if (is.null(kids)) NA_integer_ else partykit::id_node(kids[[2L]]),
        pvalue = get_node_pval(n),
        terminal = is.null(kids),
        pruneYN = FALSE
      )
    })
    datNo <- do.call(rbind, node_rows)
    
    # Map parent node IDs via vectorized matching
    datNo$parent <- NA_integer_
    left_idx <- match(datNo$left, datNo$node)
    right_idx <- match(datNo$right, datNo$node)
    valid_l <- !is.na(left_idx)
    valid_r <- !is.na(right_idx)
    datNo$parent[left_idx[valid_l]] <- datNo$node[valid_l]
    datNo$parent[right_idx[valid_r]] <- datNo$node[valid_r]
    
    # Benjamini-Hochberg FDR threshold across all internal split p-values
    pval <- sort(datNo$pvalue[!is.na(datNo$pvalue)])
    m <- length(pval)
    if (m == 0L) {
      return(list(tree = fit, alpha_bh = -1))
    }
    
    bh_thresh <- (seq_len(m) / m) * qstar
    passing <- which(pval <= bh_thresh)
    alpha_bh <- if (length(passing) > 0L) bh_thresh[max(passing)] else -1
    
    # Bottom-up pruning from terminal leaves until a significant split is reached
    tn_rows <- which(datNo$terminal)
    for (r in tn_rows) {
      curr <- r
      while (!is.na(curr) &&
             (is.na(datNo$pvalue[curr]) || datNo$pvalue[curr] > alpha_bh) &&
             datNo$node[curr] != 1L) {
        datNo$pruneYN[curr] <- TRUE
        curr <- match(datNo$parent[curr], datNo$node)
      }
    }
    
    # Top-down protection: ensure all ancestors of retained splits stay non-terminal
    keep_rows <- which(!datNo$pruneYN)
    for (r in keep_rows) {
      curr <- r
      while (!is.na(curr) && datNo$node[curr] != 1L) {
        datNo$pruneYN[curr] <- FALSE
        curr <- match(datNo$parent[curr], datNo$node)
      }
    }
    
    # Collapse to root node if no splits in the entire tree are FDR-significant
    root_row <- which(datNo$node == 1L)
    if (all(datNo$pruneYN[-root_row]) &&
        (is.na(datNo$pvalue[root_row]) || datNo$pvalue[root_row] > alpha_bh)) {
      return(list(tree = partykit::nodeprune(fit, ids = 1L), alpha_bh = alpha_bh))
    }
    
    # Prune only the highest (minimal) nodes marked for pruning
    parent_rows <- match(datNo$parent, datNo$node)
    parent_pruned <- ifelse(is.na(parent_rows), FALSE, datNo$pruneYN[parent_rows])
    nodes_to_prune <- datNo$node[datNo$pruneYN & !parent_pruned]
    
    if (length(nodes_to_prune) == 0L) {
      return(list(tree = fit, alpha_bh = alpha_bh))
    }
    
    list(tree = partykit::nodeprune(fit, ids = nodes_to_prune), alpha_bh = alpha_bh)
  }
  
  curr_predictors <- unique(predictors)
  
  repeat {
    res <- fit_and_fdr_prune(curr_predictors)
    fit <- res$tree
    alpha_bh <- res$alpha_bh
    
    # Stop if tree has no splits or only 1 predictor remains
    inner_ids <- partykit::nodeids(fit, terminal = FALSE)
    if (length(inner_ids) == 0L || length(curr_predictors) <= 1L) {
      break
    }
    
    # Inspect the root node and its two immediate children
    root_node <- partykit::nodeapply(fit, ids = 1L)[[1L]]
    root_kids <- partykit::kids_node(root_node)
    if (is.null(root_kids) || length(root_kids) < 2L) {
      break
    }
    
    child1 <- root_kids[[1L]]
    child2 <- root_kids[[2L]]
    
    c1_term <- is.null(partykit::kids_node(child1))
    c2_term <- is.null(partykit::kids_node(child2))
    
    c1_pval <- get_node_pval(child1)
    c2_pval <- get_node_pval(child2)
    
    c1_nonsig_split <- !c1_term && (is.na(c1_pval) || c1_pval > alpha_bh)
    c2_nonsig_split <- !c2_term && (is.na(c2_pval) || c2_pval > alpha_bh)
    
    # Check if root splits into (2 non-significant splits) OR (1 terminal + 1 non-significant split)
    spurious_root <- (c1_nonsig_split && c2_nonsig_split) ||
      (c1_term && c2_nonsig_split) ||
      (c1_nonsig_split && c2_term)
    
    if (!spurious_root) {
      break
    }
    
    # Check whether the root split variable appears in any other internal split
    party_names <- names(partykit::data_party(fit))
    root_var <- party_names[root_node$split$varid]
    
    other_inner_ids <- setdiff(inner_ids, 1L)
    other_vars <- if (length(other_inner_ids) > 0L) {
      other_varids <- unique(unlist(
        partykit::nodeapply(fit, ids = other_inner_ids, FUN = function(n) n$split$varid)
      ))
      party_names[other_varids]
    } else {
      character(0)
    }
    
    if (root_var %in% other_vars) {
      break
    }
    
    # Remove the root variable and repeat Step 1 with the reduced predictor set
    curr_predictors <- setdiff(curr_predictors, root_var)
    if (length(curr_predictors) == 0L) {
      break
    }
  }
  
  fit
}

