
# This file is a generated template, your changes will not be overwritten

regressionClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "regressionClass",
    inherit = regressionBase,
    private = list(
      .run = function() {
        
        # `self$data` contains the data
        # `self$options` contains the options
        # `self$results` contains the results object (to populate)
        
        dep <- self$options$dep
        factors <- self$options$factors
        terms <- self$options$modelTerms
        
        if (is.null(dep) || length(terms) == 0) {
          self$results$tablestyle_test_1$setVisible(FALSE)
          self$results$tablestyle_test_2$setVisible(FALSE)
          self$results$tablestyle_test_3$setVisible(FALSE)
          self$results$tablestyle_test_4$setVisible(FALSE)
          self$results$tablestyle_test_4$setVisible(FALSE)
          self$results$residual_plot$setVisible(FALSE)
          self$results$predPlot$setVisible(FALSE)
          return()
        }
        
        
        data <- self$data
        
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
              # Convert ordinal (ordered) factors to standard unordered factors so relevel() & treatment contrasts work
              if (is.ordered(data[[varName]])) {
                data[[varName]] <- factor(data[[varName]], ordered = FALSE)
              }
              data[[varName]] <- stats::relevel(data[[varName]], ref = targetRef)
            }
          }
        }
        
        # ------------------------------------------------------
        # 2. BUILD FORMULA & FIT MODEL
        # ------------------------------------------------------
        rhsTerms <- sapply(terms, function(term) {
          jmvcore::composeTerm(term)
        })
        
        formulaStr <- paste(jmvcore::composeTerm(dep), "~", paste(rhsTerms, collapse = " + "))
        modelFormula <- as.formula(formulaStr)
        
        
        call_test <- rcs_regression_output(
          data = data,
          modelFormula = modelFormula,
          nd_num = as.integer(self$options$nd_num), 
          nd_betas = as.integer(self$options$nd_betas), 
          font_size = as.integer(self$options$font_size),
          miss_yn = self$options$miss_yn,
          miss_text = "Mis",
          show_intercept = self$options$intercept_yn,
          ss_type = self$options$method)
        
        
        wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
        self$results$tablestyle_summ$setContent(sprintf('<div style="%s">%s</div>',
                                                          wrapper_div_style, as.character(call_test$table_summ)))
        self$results$tablestyle_test_1$setContent(sprintf('<div style="%s">%s</div>',
                                                          wrapper_div_style, as.character(call_test$table_infe)))
        
        # Optional information state updates
        if (self$options$add_anova) {
          self$results$tablestyle_test_2$setContent(sprintf('<div style="%s">%s</div>',
                                                            wrapper_div_style, as.character(call_test$table_anova)))
        } else self$results$tablestyle_test_2$setVisible(FALSE)
        
        if (self$options$add_eq) {
          self$results$tablestyle_test_3$setContent(sprintf('<div style="%s">%s</div>',
                                                            wrapper_div_style, as.character(call_test$table_eq)))
        } else self$results$tablestyle_test_3$setVisible(FALSE)
        
        if (self$options$add_model_sum) {
          self$results$tablestyle_test_4$setContent(sprintf('<div style="%s">%s</div>',
                                                            wrapper_div_style, as.character(call_test$table_fit)))
        } else self$results$tablestyle_test_4$setVisible(FALSE)
        
        #model <- lm(modelFormula, data = data)   ###++++++++++++++++++++++++++ This is the call to see the model
        #self$results$text$setContent(summary(model))
        
        
        # --------------
        # RESIDUAL PLOT
        # --------------
        # Optional plots state updates
        if (self$options$residual_plot_yn) {
          self$results$residual_plot$setState(list(data = data, modelFormula = modelFormula))
        } else self$results$residual_plot$setVisible(FALSE)
        
        
        # ------------------------------------------------------
        # 3. COMPUTE PREDICTIONS FROM predictionSpecs (SUPPORTS MULTI-SELECT)
        # ------------------------------------------------------
        # 1. Parse predictionSpecs JSON safely
        predSpecs <- list()
        if (!is.null(self$options$predictionSpecs) && nzchar(self$options$predictionSpecs) && self$options$prediction_yn) {
          predSpecs <- tryCatch(
            jsonlite::fromJSON(self$options$predictionSpecs, simplifyVector = TRUE),
            error = function(e) list()
          )
          
          args <- list(
            data          = data,
            modelFormula  = modelFormula,
            predSpecs     = predSpecs,
            nd_num        = as.integer(self$options$nd_num),
            font_size     = as.integer(self$options$font_size),
            interval_type = self$options$interval_type)
          
          call_pred <- do.call(corestats::rcs_regression_prediction,args)
          
          wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
          self$results$tablestyle_test_5$setContent(sprintf('<div style="%s">%s</div>',
                                                            wrapper_div_style, as.character(call_pred$table_pred)))
          
        } else self$results$tablestyle_test_5$setVisible(FALSE)
        
        
        
        # ------------------------------------
        # 3. COMPUTE PREDICTION VISUALISATION
        # ------------------------------------
        specstmp <- tryCatch(
          jsonlite::fromJSON(self$options$plotSpecs, simplifyVector = FALSE),
          error = function(e) list()
        )
        hasValidPlot <- !is.null(specstmp$xVar) && nzchar(trimws(as.character(specstmp$xVar)))
        
        if (hasValidPlot && isTRUE(self$options$prediction_visualisation_plot_yn)) {
          self$results$predPlot$setVisible(TRUE)
          self$results$predPlot$setState(list(model = call_test$model_fit, data = data, specs = specstmp))
        } else {
          self$results$predPlot$setVisible(FALSE)
        }
        
        #self$results$predPlot$setState(list(model = model, data = data,specs=specstmp))
        #specs <- list(
        #  xVar = "Sepal.Width",
        #  xRange = "",
        #  splitVars = list(
        #    Species = "",
        #    Petal.Length = "2, 5"
        #  )
        #)
        
        
      },
      .residual_plot = function(image,...){
        if (is.null(self$options$dep) || length(self$options$factors) == 0) return(FALSE)
        pt <- rcs_regression_residuals(
          data = image$state$data,
          modelFormula = image$state$modelFormula
        )
        print(pt)
        return(TRUE)
      },
      .plot = function(image, ggtheme, theme, ...) {
        
        state <- image$state
        if (is.null(state) || is.null(state$specs) || is.null(state$specs$xVar) || !nzchar(trimws(as.character(state$specs$xVar)))) {
          return(FALSE)
        }
        
        specs <- state$specs
        xVar <- specs$xVar
        dep <- self$options$dep
        if (!(xVar %in% names(state$data)) || !(dep %in% names(state$data))) {
          return(FALSE)
        }
        
        args <- list(
          model           = state$model,
          data            = state$data,
          specs           = state$specs, 
          #x_axis_text     = self$options$x_axis_text,
          #y_axis_text     = self$options$y_axis_text,
          #font_size       = self$options$font_size,
          #point_size      = self$options$point_size,
          #line_size       = self$options$line_size,
          #x_inc           = self$options$x_inc,
          #y_inc           = self$options$y_inc,
          fit_int_yn      = self$options$fit_int_yn,
          fit_pred_int_yn = self$options$fit_pred_int_yn,
          collapseyn      = self$options$collapseyn,
          #main_title      = self$options$main_title,
          #main_subtitle   = self$options$main_subtitle,
          #legend_title    = self$options$legend_title,
          legend_pos      = self$options$legend_pos
        )
        
        fp <- do.call(corestats::rcs_regression_visualise,args)
        
        print(fp)
        return(TRUE)
        
      })
)
