# This file is a generated template, your changes will not be overwritten

survtreesClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
  "survtreesClass",
  inherit = survtreesBase,
  private = list(
    .init = function() {
      has_vars <- !is.null(self$options$time) &&
        !is.null(self$options$status) &&
        length(self$options$predictors) > 0
      self$results$predPlot$setVisible(has_vars)
      if (!has_vars && !is.null(self$results$warning_message)) {
        self$results$warning_message$setVisible(FALSE)
      }
    },
    
    .run = function() {
      if (is.null(self$options$time) ||
          is.null(self$options$status) ||
          length(self$options$predictors) == 0) {
        self$results$predPlot$setVisible(FALSE)
        if (!is.null(self$results$warning_message)) {
          self$results$warning_message$setVisible(FALSE)
        }
        return()
      }
      
      self$results$predPlot$setVisible(TRUE)
      
      time_var   <- self$options$time
      status_var <- self$options$status
      predictors <- self$options$predictors
      
      # Keep active variables and preserve NAs in predictors (handled via na.pass in ctree)
      cols <- unique(c(time_var, status_var, predictors))
      df <- self$data[, cols, drop = FALSE]
      df[[time_var]] <- jmvcore::toNumeric(df[[time_var]])
      
      # Drop rows with missing follow-up time or censor status
      df <- df[!is.na(df[[time_var]]) & !is.na(df[[status_var]]), , drop = FALSE]
      
      if (nrow(df) == 0L) {
        jmvcore::reject("No complete observations available for the selected Time and Censor Indicator variables.")
      }
      if (any(df[[time_var]] < 0)) {
        jmvcore::reject("Time variable cannot contain negative values.")
      }
      
      # Encode Censor Indicator (0 = censored, 1 = event) and collect warnings
      warnings_list <- character(0)
      raw_status <- df[[status_var]]
      
      if (is.factor(raw_status)) {
        raw_status <- droplevels(raw_status)
        lvls <- levels(raw_status)
        
        if (length(lvls) < 2L) {
          jmvcore::reject("Censor Indicator must have at least 2 distinct levels (censored and event).")
        }
        
        refl_val <- if (!is.null(self$options$refl) && nzchar(as.character(self$options$refl))) {
          as.character(self$options$refl)
        } else {
          ""
        }
        
        if (!nzchar(refl_val) || !(refl_val %in% lvls)) {
          fallback_lvl <- lvls[2L]
          df[[status_var]] <- as.integer(as.character(raw_status) == fallback_lvl)
          warnings_list <- c(
            warnings_list,
            sprintf(
              "Note: No valid Event level was selected; '%s' is currently treated as the event (1) and '%s' as censored (0).",
              fallback_lvl,
              lvls[1L]
            )
          )
        } else {
          df[[status_var]] <- as.integer(as.character(raw_status) == refl_val)
          if (length(lvls) > 2L) {
            other_lvls <- setdiff(lvls, refl_val)
            warnings_list <- c(
              warnings_list,
              sprintf(
                "Note: Censor Indicator has %d levels. '%s' is treated as the event (1), and all other levels (%s) are grouped as censored (0).",
                length(lvls),
                refl_val,
                paste(other_lvls, collapse = ", ")
              )
            )
          }
        }
      } else {
        df[[status_var]] <- jmvcore::toNumeric(raw_status)
        if (!all(df[[status_var]] %in% c(0, 1))) {
          jmvcore::reject("Numeric Censor Indicator must be coded as 0 (censored) and 1 (event).")
        }
      }
      
      n_events   <- sum(df[[status_var]] == 1L, na.rm = TRUE)
      n_censored <- sum(df[[status_var]] == 0L, na.rm = TRUE)
      
      if (n_events < 1L) {
        jmvcore::reject("Censor Indicator must contain at least one observed event (1) for the selected Event level.")
      }
      if (n_censored == 0L) {
        warnings_list <- c(
          warnings_list,
          "Note: All observations experienced the event (0 censored observations present)."
        )
      }
      
      # Display or hide warning_message in results
      if (!is.null(self$results$warning_message)) {
        if (length(warnings_list) > 0L) {
          self$results$warning_message$setVisible(TRUE)
          self$results$warning_message$setContent(
            sprintf(
              "<p style='color: #D35400; font-size: 1.25em; font-weight: bold;'>%s</p>",
              paste(warnings_list, collapse = "<br/>")
            )
          )
        } else {
          self$results$warning_message$setVisible(FALSE)
        }
      }
      
      # Guard terminal_type in case .a.yaml still has default: barplot
      term_type <- if (!is.null(self$options$terminal_type) &&
                       self$options$terminal_type %in% c("surv", "simple")) {
        self$options$terminal_type
      } else {
        "surv"
      }
      
      # Fit and prune the survival tree once deterministically
      fit <- rcs_survtrees_plot(
        data          = df,
        time          = time_var,
        event         = status_var,
        predictors    = predictors,
        pruning       = self$options$pruning_strategy,
        alpha         = self$options$sig_level,
        qstar         = self$options$qstar,
        terminal_type = term_type,
        nd_num        = self$options$nd_num,
        show_pval     = self$options$show_pval,
        show_id       = self$options$show_id,
        font_size     = self$options$font_size,
        plot_tree     = FALSE,
        seed          = 123L
      )
      
      plot_state <- list(
        fit           = fit,
        time          = time_var,
        terminal_type = term_type,
        nd_num        = self$options$nd_num,
        show_pval     = self$options$show_pval,
        show_id       = self$options$show_id,
        font_size     = self$options$font_size
      )
      
      self$results$predPlot$setState(plot_state)
    },
    
    .plot = function(image, ggtheme, theme, ...) {
      state <- image$state
      if (is.null(state)) {
        return(FALSE)
      }
      
      rcs_survtrees_plot(
        data          = NULL,
        time          = state$time,
        event         = NULL,
        predictors    = NULL,
        fit           = state$fit,
        terminal_type = state$terminal_type,
        nd_num        = state$nd_num,
        show_pval     = state$show_pval,
        show_id       = state$show_id,
        font_size     = state$font_size,
        main          = paste("Survival Tree:", state$time),
        plot_tree     = TRUE
      )
      
      return(TRUE)
    },
    
    .ghostplot = function(image, ggtheme, theme, ...) {
      return(FALSE)
    }
  )
)