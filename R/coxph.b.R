# This file is a generated template, your changes will not be overwritten

coxphClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
  "coxphClass",
  inherit = coxphBase,
  private = list(
    .model_cache = NULL,
    .model_key   = NULL,
    
    .hideAllResults = function() {
      nms <- c(
        "tablestyle_summ", "tablestyle_test_1", "tablestyle_test_2",
        "tablestyle_test_3", "tablestyle_test_4", "tablestyle_test_5",
        "residual_plot", "predPlot", "km_plot"
      )
      for (nm in nms) {
        el <- self$results[[nm]]
        if (!is.null(el)) el$setVisible(FALSE)
      }
    },
    
    .insertNotice = function(name, type, msg) {
      notice <- jmvcore::Notice$new(
        options = self$options,
        name = name,
        type = type
      )
      notice$setContent(msg)
      self$results$insert(1, notice)
    },
    
    .setHtmlTable = function(el, html, style, show = TRUE) {
      if (is.null(el)) return()
      if (show && !is.null(html)) {
        el$setVisible(TRUE)
        el$setContent(sprintf('<div style="%s">%s</div>', style, as.character(html)))
      } else {
        el$setVisible(FALSE)
      }
    },
    
    .updateImageState = function(el, new_state, show = TRUE) {
      if (is.null(el)) return()
      if (show && !is.null(new_state)) {
        el$setVisible(TRUE)
        if (!identical(el$state, new_state)) {
          el$setState(new_state)
        }
      } else {
        el$setVisible(FALSE)
      }
    },
    
    .run = function() {
      timeVar   <- self$options$time
      statusVar <- self$options$status
      terms     <- self$options$modelTerms
      
      if (is.null(timeVar) || is.null(statusVar) || length(terms) == 0L) {
        private$.hideAllResults()
        return()
      }
      
      # Subset data once to only the columns needed by the model
      needed_vars <- unique(c(timeVar, statusVar, unlist(terms)))
      needed_vars <- needed_vars[needed_vars %in% names(self$data)]
      data <- self$data[, needed_vars, drop = FALSE]
      
      # ------------------------------------------------------
      # 0A. CHECK TIME VARIABLE (NUMERIC & NON-NEGATIVE)
      # ------------------------------------------------------
      time_vec <- suppressWarnings(as.numeric(as.character(data[[timeVar]])))
      if (all(is.na(time_vec)) || any(time_vec < 0, na.rm = TRUE)) {
        private$.hideAllResults()
        private$.insertNotice(
          "timeVarError",
          jmvcore::NoticeType$ERROR,
          sprintf("The time variable '%s' must be numeric and contain only non-negative values.", timeVar)
        )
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
        private$.hideAllResults()
        private$.insertNotice(
          "statusLevelsError",
          jmvcore::NoticeType$ERROR,
          sprintf("The censor/event indicator '%s' must have exactly 2 levels (currently has %d).", statusVar, n_status_levels)
        )
        return()
      }
      
      if (n_status_levels > 2L) {
        private$.hideAllResults()
        private$.insertNotice(
          "statusLevelsWarning",
          jmvcore::NoticeType$WARNING,
          sprintf(
            "The censor/event indicator '%s' has %d levels, but Cox proportional hazards regression requires a binary indicator with only 2 levels (event vs. censored).",
            statusVar, n_status_levels
          )
        )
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
      # 2. BUILD RHS FORMULA & FIT COX PH MODEL (CACHED)
      # ------------------------------------------------------
      rhsTerms   <- vapply(terms, jmvcore::composeTerm, character(1))
      rhsFormula <- stats::as.formula(paste("~", paste(rhsTerms, collapse = " + ")))
      
      ties_method     <- self$options$ties
      hr_ci_type      <- self$options$ci_type
      surv_ci_type    <- self$options$surv_ci_type
      nd_num_val      <- as.integer(self$options$nd_num)
      nd_cat_val      <- as.integer(self$options$nd_cat)
      nd_betas_val    <- as.integer(self$options$nd_betas)
      nd_expbetas_val <- as.integer(self$options$nd_expbetas)
      font_sz_val     <- as.integer(self$options$font_size)
      add_anova_flag  <- isTRUE(self$options$add_anova)
      add_eq_flag     <- isTRUE(self$options$add_eq)
      add_fit_flag    <- isTRUE(self$options$add_model_sum)
      
      model_key <- list(
        data        = data,
        time        = timeVar,
        status      = statusVar,
        event_val   = event_val,
        rhs         = paste(rhsTerms, collapse = " + "),
        refs        = refSpecs,
        ties        = ties_method,
        ci_type     = hr_ci_type,
        method      = self$options$method,
        miss_yn     = isTRUE(self$options$miss_yn),
        nd_num      = nd_num_val,
        nd_betas    = nd_betas_val,
        nd_expbetas = nd_expbetas_val,
        font_size   = font_sz_val,
        add_anova   = add_anova_flag,
        add_eq      = add_eq_flag,
        add_fit     = add_fit_flag
      )
      
      if (!identical(private$.model_key, model_key)) {
        private$.model_cache <- corestats::rcs_coxph_output(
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
          ties        = ties_method,
          add_anova   = add_anova_flag,
          add_eq      = add_eq_flag,
          add_fit     = add_fit_flag,
          add_km      = TRUE
        )
        private$.model_key <- model_key
      }
      
      call_test <- private$.model_cache
      wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
      
      # Core summary + KM plot + main inference table
      private$.setHtmlTable(self$results$tablestyle_summ,   call_test$table_summ,  wrapper_div_style, !is.null(call_test$table_summ))
      private$.updateImageState(self$results$km_plot,       call_test$plot_km,     !is.null(call_test$table_summ))
      private$.setHtmlTable(self$results$tablestyle_test_1, call_test$table_infe,  wrapper_div_style, TRUE)
      
      # Optional tables
      private$.setHtmlTable(self$results$tablestyle_test_2, call_test$table_anova, wrapper_div_style, add_anova_flag)
      private$.setHtmlTable(self$results$tablestyle_test_3, call_test$table_eq,    wrapper_div_style, add_eq_flag)
      private$.setHtmlTable(self$results$tablestyle_test_4, call_test$table_fit,   wrapper_div_style, add_fit_flag)
      
      # Strip fresh R environments once so identical() works reliably for plot state caching
      clean_model <- call_test$model_fit
      if (!is.null(clean_model)) {
        attr(clean_model$terms, ".Environment") <- baseenv()
        environment(clean_model$formula) <- baseenv()
      }
      
      # ------------------------------------------------------
      # 3. DIAGNOSTIC RESIDUAL PLOTS (REUSES FITTED MODEL)
      # ------------------------------------------------------
      if (isTRUE(self$options$residual_plot_yn) && !is.null(clean_model)) {
        private$.updateImageState(
          self$results$residual_plot,
          list(
            fit       = clean_model,
            data      = data,
            time      = timeVar,
            status    = statusVar,
            rhs       = rhsFormula,
            event_val = event_val,
            ties      = ties_method
          ),
          show = TRUE
        )
      } else {
        private$.updateImageState(self$results$residual_plot, NULL, show = FALSE)
      }
      
      # ------------------------------------------------------
      # 4. COMPUTE PREDICTIONS (REUSES FITTED MODEL)
      # ------------------------------------------------------
      if (!is.null(self$options$predictionSpecs) &&
          nzchar(self$options$predictionSpecs) &&
          isTRUE(self$options$prediction_yn)) {
        predSpecs <- tryCatch(
          jsonlite::fromJSON(self$options$predictionSpecs, simplifyVector = TRUE),
          error = function(e) list()
        )
        
        call_pred <- corestats::rcs_coxph_prediction(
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
          ties          = ties_method,
          fit           = call_test$model_fit
        )
        
        private$.setHtmlTable(self$results$tablestyle_test_5, call_pred$table_pred, wrapper_div_style, TRUE)
      } else {
        private$.setHtmlTable(self$results$tablestyle_test_5, NULL, wrapper_div_style, FALSE)
      }
      
      # ------------------------------------------------------
      # 5. COMPUTE SURVIVAL CURVE VISUALISATION
      # ------------------------------------------------------
      if (isTRUE(self$options$prediction_visualisation_plot_yn) && !is.null(clean_model)) {
        specstmp <- tryCatch(
          jsonlite::fromJSON(self$options$plotSpecs, simplifyVector = FALSE),
          error = function(e) list()
        )
        if (!is.list(specstmp)) specstmp <- list()
        
        private$.updateImageState(
          self$results$predPlot,
          list(
            model      = clean_model,
            data       = data,
            specs      = specstmp,
            time       = timeVar,
            ci_type    = surv_ci_type,
            font_size  = self$options$font_size,
            fit_int_yn = self$options$fit_int_yn,
            collapseyn = self$options$collapseyn,
            legend_pos = self$options$legend_pos
          ),
          show = TRUE
        )
      } else {
        private$.updateImageState(self$results$predPlot, NULL, show = FALSE)
      }
    },
    
    .residual_plot = function(image, ...) {
      state <- image$state
      if (is.null(state) || is.null(state$fit)) return(FALSE)
      
      pt <- corestats::rcs_coxph_residuals(
        data      = state$data,
        time      = state$time,
        status    = state$status,
        rhs       = state$rhs,
        event_val = state$event_val,
        ties      = state$ties,
        fit       = state$fit
      )
      print(pt)
      TRUE
    },
    
    .plot = function(image, ggtheme, theme, ...) {
      state <- image$state
      if (is.null(state) || is.null(state$model) || is.null(state$data)) return(FALSE)
      
      fp <- corestats::rcs_coxph_visualise(
        model       = state$model,
        data        = state$data,
        specs       = state$specs,
        pred_type   = "survival",
        x_axis_text = state$time,
        font_size   = state$font_size,
        fit_int_yn  = state$fit_int_yn,
        ci_type     = state$ci_type,
        collapseyn  = state$collapseyn,
        legend_pos  = state$legend_pos
      )
      if (is.null(fp)) return(FALSE)
      
      print(fp)
      TRUE
    },
    
    .km_plot = function(image, ...) {
      if (is.null(image$state)) return(FALSE)
      print(image$state)
      TRUE
    }
  )
)

