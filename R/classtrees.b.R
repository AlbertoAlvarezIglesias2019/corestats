
# This file is a generated template, your changes will not be overwritten

classtreesClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "classtreesClass",
    inherit = classtreesBase,
    private = list(
      .init = function() {
        has_vars <- !is.null(self$options$outcome) && length(self$options$predictors) > 0
        self$results$predPlot$setVisible(has_vars)
      },
      
      .run = function() {
        if (is.null(self$options$outcome) || length(self$options$predictors) == 0) {
          return()
        }
        
        outcome <- self$options$outcome
        predictors <- self$options$predictors
        
        # Keep only active variables and ensure outcome is a clean factor
        cols <- unique(c(outcome, predictors))
        df <- self$data[, cols, drop = FALSE]
        df <- df[!is.na(df[[outcome]]), , drop = FALSE]
        df[[outcome]] <- droplevels(as.factor(df[[outcome]]))
        
        if (nrow(df) == 0L) {
          jmvcore::reject("No complete observations available for the selected outcome variable.")
        }
        if (nlevels(df[[outcome]]) < 2L) {
          jmvcore::reject("Outcome variable must have at least 2 distinct categories.")
        }
        
        # Fit and prune the classification tree once deterministically
        fit <- rcs_classtrees_plot(
          data = df,
          outcome = outcome,
          predictors = predictors,
          pruning = self$options$pruning_strategy,
          alpha = self$options$sig_level,
          qstar = self$options$qstar,
          plot_tree = FALSE,
          seed = 123L
        )
        
        plot_state <- list(
          fit = fit,
          outcome = outcome,
          terminal_type = self$options$terminal_type,
          nd_num = self$options$nd_num,
          show_pval = self$options$show_pval,
          show_id = self$options$show_id,
          font_size = self$options$font_size
        )
        
        self$results$predPlot$setState(plot_state)
      },
      
      .plot = function(image, ggtheme, theme, ...) {
        state <- image$state
        if (is.null(state)) {
          return(FALSE)
        }
        
        rcs_classtrees_plot(
          data = NULL,
          outcome = state$outcome,
          predictors = NULL,
          fit = state$fit,
          terminal_type = state$terminal_type,
          nd_num = state$nd_num,
          show_pval = state$show_pval,
          show_id = state$show_id,
          font_size = state$font_size,
          main = paste("Regression Tree:", state$outcome),
          plot_tree = TRUE
        )
        
        return(TRUE)
      },
      
      .ghostplot = function(image, ggtheme, theme, ...) {
        return(FALSE)
      }
    )
)
