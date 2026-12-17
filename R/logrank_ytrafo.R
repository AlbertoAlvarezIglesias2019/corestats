logrank_ytrafo <- function(y, x = NULL, weights = NULL, offset = NULL, start = NULL, ...) {
  time   <- y[, 1L]
  status <- y[, 2L]
  n_sub  <- length(time)
  
  w_sub <- if (is.null(weights) || length(weights) == 0L) {
    rep.int(1, n_sub)
  } else {
    weights
  }
  
  # Mantel-Haenszel / log-rank scores matching coin::logrank_trafo()
  event_times <- sort(unique(time[status == 1]))
  scores      <- numeric(n_sub)
  
  for (t_i in event_times) {
    at_risk <- time >= t_i
    events  <- (time == t_i) & (status == 1)
    n_risk  <- sum(w_sub[at_risk])
    n_ev    <- sum(w_sub[events])
    if (n_risk > 0) {
      scores[events]  <- scores[events] + 1
      scores[at_risk] <- scores[at_risk] - (n_ev / n_risk)
    }
  }
  
  stats::lm(scores ~ 1)
}

