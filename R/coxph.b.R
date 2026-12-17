# This file is a generated template, your changes will not be overwritten

coxphClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
  "coxphClass",
  inherit = coxphBase,
  private = list(
    .run = function() {
      
      timeVar   <- self$options$time
      statusVar <- self$options$status
      factors   <- self$options$factors
      terms     <- self$options$modelTerms
      
      hideAllResults <- function() {
        if (!is.null(self$results$tablestyle_summ))   self$results$tablestyle_summ$setVisible(FALSE)
        if (!is.null(self$results$tablestyle_test_1)) self$results$tablestyle_test_1$setVisible(FALSE)
        if (!is.null(self$results$tablestyle_test_2)) self$results$tablestyle_test_2$setVisible(FALSE)
        if (!is.null(self$results$tablestyle_test_3)) self$results$tablestyle_test_3$setVisible(FALSE)
        if (!is.null(self$results$tablestyle_test_4)) self$results$tablestyle_test_4$setVisible(FALSE)
        if (!is.null(self$results$tablestyle_test_5)) self$results$tablestyle_test_5$setVisible(FALSE)
        if (!is.null(self$results$residual_plot))     self$results$residual_plot$setVisible(FALSE)
        if (!is.null(self$results$predPlot))          self$results$predPlot$setVisible(FALSE)
        if (!is.null(self$results$km_plot))          self$results$km_plot$setVisible(FALSE)
      }
      
      if (is.null(timeVar) || is.null(statusVar) || length(terms) == 0) {
        hideAllResults()
        return()
      }
      
      data <- self$data
      
      # ------------------------------------------------------
      # 0A. CHECK TIME VARIABLE (NUMERIC & NON-NEGATIVE)
      # ------------------------------------------------------
      time_vec <- suppressWarnings(as.numeric(as.character(data[[timeVar]])))
      if (all(is.na(time_vec)) || any(time_vec < 0, na.rm = TRUE)) {
        hideAllResults()
        
        timeErrNotice <- jmvcore::Notice$new(
          options = self$options,
          name = "timeVarError",
          type = jmvcore::NoticeType$ERROR
        )
        timeErrNotice$setContent(
          sprintf(
            "The time variable '%s' must be numeric and contain only non-negative values.",
            timeVar
          )
        )
        self$results$insert(1, timeErrNotice)
        return()
      }
      data[[timeVar]] <- time_vec
      
      # ------------------------------------------------------
      # 0B. CHECK CENSOR / STATUS INDICATOR (MUST HAVE 2 LEVELS)
      # ------------------------------------------------------
      raw_status <- data[[statusVar]]
      if (is.factor(raw_status)) {
        raw_status <- droplevels(raw_status)
        data[[statusVar]] <- raw_status
        n_status_levels <- nlevels(raw_status)
      } else {
        n_status_levels <- length(unique(raw_status[!is.na(raw_status)]))
      }
      
      if (n_status_levels < 2L) {
        hideAllResults()
        
        errNotice <- jmvcore::Notice$new(
          options = self$options,
          name = "statusLevelsError",
          type = jmvcore::NoticeType$ERROR
        )
        errNotice$setContent(
          sprintf(
            "The censor/event indicator '%s' must have exactly 2 levels (currently has %d).",
            statusVar, n_status_levels
          )
        )
        self$results$insert(1, errNotice)
        return()
      }
      
      if (n_status_levels > 2L) {
        hideAllResults()
        
        warnNotice <- jmvcore::Notice$new(
          options = self$options,
          name = "statusLevelsWarning",
          type = jmvcore::NoticeType$WARNING
        )
        warnNotice$setContent(
          sprintf(
            "The censor/event indicator '%s' has %d levels, but Cox proportional hazards regression requires a binary indicator with only 2 levels (event vs. censored).",
            statusVar, n_status_levels
          )
        )
        self$results$insert(1, warnNotice)
        return()
      }
      
      # Resolve event level from LevelSelector option (`refl`)
      event_val <- NULL
      if (!is.null(self$options$refl) && nzchar(as.character(self$options$refl))) {
        event_val <- as.character(self$options$refl)
        if (is.numeric(data[[statusVar]])) {
          num_ev <- suppressWarnings(as.numeric(event_val))
          if (!is.na(num_ev)) event_val <- num_ev
        }
      }
      
      # ------------------------------------------------------
      # 1. APPLY REFERENCE LEVELS FROM refSpecs
      # ------------------------------------------------------
      refSpecs <- list()
      if (!is.null(self$options$refSpecs) && nzchar(self$options$refSpecs)) {
        refSpecs <- tryCatch(
          jsonlite::fromJSON(self$options$refSpecs, simplifyVector = TRUE),
          error = function(e) list()
        )
      }
      
      for (varName in names(refSpecs)) {
        if (varName %in% names(data) && is.factor(data[[varName]])) {
          targetRef <- as.character(refSpecs[[varName]])
          if (targetRef %in% levels(data[[varName]])) {
            if (is.ordered(data[[varName]])) {
              data[[varName]] <- factor(data[[varName]], ordered = FALSE)
            }
            data[[varName]] <- stats::relevel(data[[varName]], ref = targetRef)
          }
        }
      }
      
      # ------------------------------------------------------
      # 2. BUILD RHS FORMULA & FIT COX PH MODEL
      # ------------------------------------------------------
      rhsTerms <- sapply(terms, function(term) {
        jmvcore::composeTerm(term)
      })
      rhsFormula <- stats::as.formula(paste("~", paste(rhsTerms, collapse = " + ")))
      
      ties_method     <- self$options$ties
      hr_ci_type      <- self$options$ci_type
      surv_ci_type    <- self$options$surv_ci_type
      nd_num_val      <- as.integer(self$options$nd_num)
      nd_cat_val      <- as.integer(self$options$nd_cat)
      nd_betas_val    <- as.integer(self$options$nd_betas)
      nd_expbetas_val <- as.integer(self$options$nd_expbetas)
      font_sz_val     <- as.integer(self$options$font_size)
      
      call_test <- corestats::rcs_coxph_output(
        data        = data,
        time        = timeVar,
        status      = statusVar,
        rhs         = rhsFormula,
        event_val   = event_val,
        nd_num      = nd_num_val,
        nd_betas    = nd_betas_val,
        nd_expbetas = nd_expbetas_val,
        font_size   = font_sz_val,
        miss_yn     = self$options$miss_yn,
        miss_text   = "Mis",
        ss_type     = self$options$method,
        ci_type     = hr_ci_type,
        ties        = ties_method
      )
      
      wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
      
      if (!is.null(self$results$tablestyle_summ) && !is.null(call_test$table_summ)) {
        self$results$tablestyle_summ$setVisible(TRUE)
        self$results$tablestyle_summ$setContent(
          sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_summ))
        )
        self$results$km_plot$setVisible(TRUE)
        self$results$km_plot$setState(call_test$plot_km)
      }
      
      self$results$tablestyle_test_1$setVisible(TRUE)
      self$results$tablestyle_test_1$setContent(
        sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_infe))
      )
      
      # Optional information state updates
      if (isTRUE(self$options$add_anova) && !is.null(call_test$table_anova)) {
        self$results$tablestyle_test_2$setVisible(TRUE)
        self$results$tablestyle_test_2$setContent(
          sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_anova))
        )
      } else {
        self$results$tablestyle_test_2$setVisible(FALSE)
      }
      
      if (isTRUE(self$options$add_eq) && !is.null(call_test$table_eq)) {
        self$results$tablestyle_test_3$setVisible(TRUE)
        self$results$tablestyle_test_3$setContent(
          sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_eq))
        )
      } else {
        self$results$tablestyle_test_3$setVisible(FALSE)
      }
      
      if (isTRUE(self$options$add_model_sum) && !is.null(call_test$table_fit)) {
        self$results$tablestyle_test_4$setVisible(TRUE)
        self$results$tablestyle_test_4$setContent(
          sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_fit))
        )
      } else {
        self$results$tablestyle_test_4$setVisible(FALSE)
      }
      
      # ------------------------------------------------------
      # 3. DIAGNOSTIC RESIDUAL PLOTS
      # ------------------------------------------------------
      if (isTRUE(self$options$residual_plot_yn)) {
        self$results$residual_plot$setVisible(TRUE)
        self$results$residual_plot$setState(list(
          data      = data,
          time      = timeVar,
          status    = statusVar,
          rhs       = rhsFormula,
          event_val = event_val,
          ties      = ties_method
        ))
      } else {
        self$results$residual_plot$setVisible(FALSE)
      }
      
      # ------------------------------------------------------
      # 4. COMPUTE PREDICTIONS FROM predictionSpecs
      # ------------------------------------------------------
      if (!is.null(self$options$predictionSpecs) && nzchar(self$options$predictionSpecs) && isTRUE(self$options$prediction_yn)) {
        predSpecs <- tryCatch(
          jsonlite::fromJSON(self$options$predictionSpecs, simplifyVector = TRUE),
          error = function(e) list()
        )
        
        args <- list(
          data          = data,
          time          = timeVar,
          status        = statusVar,
          rhs           = rhsFormula,
          event_val     = event_val,
          predSpecs     = predSpecs,
          pred_type     = "survival",
          nd_cat        = nd_cat_val,
          nd_num        = nd_num_val,
          font_size     = font_sz_val,
          interval_type = self$options$interval_type,
          ci_type       = surv_ci_type,
          ties          = ties_method
        )
        
        call_pred <- do.call(corestats::rcs_coxph_prediction, args)
        
        self$results$tablestyle_test_5$setVisible(TRUE)
        self$results$tablestyle_test_5$setContent(
          sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_pred$table_pred))
        )
      } else {
        self$results$tablestyle_test_5$setVisible(FALSE)
      }
      
      # ------------------------------------------------------
      # 5. COMPUTE SURVIVAL CURVE VISUALISATION
      # ------------------------------------------------------
      if (isTRUE(self$options$prediction_visualisation_plot_yn) && !is.null(call_test$model_fit)) {
        specstmp <- tryCatch(
          jsonlite::fromJSON(self$options$plotSpecs, simplifyVector = FALSE),
          error = function(e) list()
        )
        if (!is.list(specstmp)) specstmp <- list()
        
        # Strip fresh R environments so identical() succeeds when model/plot inputs haven't changed
        clean_model <- call_test$model_fit
        attr(clean_model$terms, ".Environment") <- baseenv()
        environment(clean_model$formula) <- baseenv()
        
        new_plot_state <- list(
          model       = clean_model,
          data        = data,
          specs       = specstmp,
          time        = timeVar,
          ci_type     = surv_ci_type,
          font_size   = self$options$font_size,
          fit_int_yn  = self$options$fit_int_yn,
          collapseyn  = self$options$collapseyn,
          legend_pos  = self$options$legend_pos
        )
        
        self$results$predPlot$setVisible(TRUE)
        if (!identical(self$results$predPlot$state, new_plot_state)) {
          self$results$predPlot$setState(new_plot_state)
        }
      } else {
        self$results$predPlot$setVisible(FALSE)
      }
      
      
    },
    
    .residual_plot = function(image, ...) {
      state <- image$state
      if (is.null(state) || is.null(state$data) || is.null(state$rhs)) return(FALSE)
      
      pt <- corestats::rcs_coxph_residuals(
        data      = state$data,
        time      = state$time,
        status    = state$status,
        rhs       = state$rhs,
        event_val = state$event_val,
        ties      = state$ties
      )
      print(pt)
      return(TRUE)
    },
    
    .plot = function(image, ggtheme, theme, ...) {
      state <- image$state
      if (is.null(state) || is.null(state$model) || is.null(state$data)) {
        return(FALSE)
      }
      
      args <- list(
        model       = state$model,
        data        = state$data,
        specs       = state$specs,
        pred_type   = "survival",
        x_axis_text = state$time,
        font_size   = self$options$font_size,
        fit_int_yn  = self$options$fit_int_yn,
        ci_type     = state$ci_type,
        collapseyn  = self$options$collapseyn,
        legend_pos  = self$options$legend_pos
      )
      
      fp <- do.call(corestats::rcs_coxph_visualise, args)
      #if (is.null(fp)) return(FALSE)
      
      print(fp)
      return(TRUE)
    },
    .km_plot = function(image, ...) {
      if (is.null(image$state)) return(FALSE)
      print(image$state)
      return(TRUE)
    })
)