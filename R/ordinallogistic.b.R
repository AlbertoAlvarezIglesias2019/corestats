
# This file is a generated template, your changes will not be overwritten

ordinallogisticClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "ordinallogisticClass",
    inherit = ordinallogisticBase,
    private = list(
      .run = function() {
        
        # `self$data` contains the data
        # `self$options` contains the options
        # `self$results` contains the results object (to populate)
        
        dep <- self$options$dep
        factors <- self$options$factors
        terms <- self$options$modelTerms
        
        hideAllResults <- function() {
          self$results$tablestyle_summ$setVisible(FALSE)
          self$results$tablestyle_test_1$setVisible(FALSE)
          self$results$tablestyle_test_2$setVisible(FALSE)
          self$results$tablestyle_test_3$setVisible(FALSE)
          self$results$tablestyle_test_4$setVisible(FALSE)
          self$results$tablestyle_test_5$setVisible(FALSE)
          self$results$predPlot$setVisible(FALSE)
        }
        
        
        if (is.null(dep) || length(terms) == 0) {
          hideAllResults()
          return()
        }
        
        data <- self$data
        data[[dep]] <- as.factor(droplevels(as.factor(data[[dep]])))
        #data[[dep]] <- relevel(data[[dep]],ref = self$options$refl)
        
        
        # ------------------------------------------------------
        # 0. CHECK OUTCOME LEVELS (> 2 LEVELS EXPECTED)
        # ------------------------------------------------------
        n_dep_levels <- nlevels(data[[dep]])
        
        if (n_dep_levels < 2L) {
          hideAllResults()
          
          errNotice <- jmvcore::Notice$new(
            options = self$options,
            name = "depLevelsError",
            type = jmvcore::NoticeType$ERROR
          )
          errNotice$setContent(
            sprintf("The outcome variable '%s' must have more than 2 levels (currently has %d).", dep, n_dep_levels)
          )
          self$results$insert(1, errNotice)
          return()
        }
        
        if (n_dep_levels == 2L) {
          hideAllResults()
          
          warnNotice <- jmvcore::Notice$new(
            options = self$options,
            name = "depLevelsWarning",
            type = jmvcore::NoticeType$WARNING
          )
          warnNotice$setContent(
            sprintf(
              "The outcome variable '%s' only has 2 levels. Nominal logistic regression is intended for outcomes with more than 2 levels; consider using Binary Logistic Regression instead.",
              dep
            )
          )
          self$results$insert(1, warnNotice)
          return()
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
        
        call_test <- rcs_ordinallogistic_output(
          data = data,
          modelFormula = modelFormula,
          nd_betas = as.integer(self$options$nd_betas),
          nd_or = as.integer(self$options$nd_expbetas),
          nd_cat = as.integer(self$options$nd_cat),
          font_size = as.integer(self$options$font_size),
          miss_yn = self$options$miss_yn,
          miss_text = "Mis",
          show_intercept = self$options$intercept_yn,
          ss_type = self$options$method,
          ci_type = self$options$ci_type
        )
        
        wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
        self$results$tablestyle_summ$setContent(sprintf('<div style="%s">%s</div>',
                                                        wrapper_div_style, as.character(call_test$table_summ)))
        self$results$tablestyle_test_1$setContent(sprintf(
          '<div style="%s">%s</div>',
          wrapper_div_style, as.character(call_test$table_infe)
        ))
        
        # Optional information state updates
        if (self$options$add_anova) {
          self$results$tablestyle_test_2$setContent(sprintf(
            '<div style="%s">%s</div>',
            wrapper_div_style, as.character(call_test$table_anova)
          ))
        } else {
          self$results$tablestyle_test_2$setVisible(FALSE)
        }
        
        if (self$options$add_eq) {
          self$results$tablestyle_test_3$setContent(sprintf(
            '<div style="%s">%s</div>',
            wrapper_div_style, as.character(call_test$table_eq)
          ))
        } else {
          self$results$tablestyle_test_3$setVisible(FALSE)
        }
        
        if (self$options$add_model_sum) {
          self$results$tablestyle_test_4$setContent(sprintf(
            '<div style="%s">%s</div>',
            wrapper_div_style, as.character(call_test$table_fit)
          ))
        } else {
          self$results$tablestyle_test_4$setVisible(FALSE)
        }
        
        # ------------------------------------------------------
        # 3. COMPUTE PREDICTIONS FROM predictionSpecs (SUPPORTS MULTI-SELECT)
        # ------------------------------------------------------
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
            nd_cat        = as.integer(self$options$nd_cat),
            nd_num        = as.integer(self$options$nd_num),
            font_size     = as.integer(self$options$font_size),
            interval_type = self$options$interval_type,
            ci_type       = self$options$ci_type
          )
          
          call_pred <- do.call(corestats::rcs_ordinallogistic_prediction, args)
          
          self$results$tablestyle_test_5$setContent(sprintf(
            '<div style="%s">%s</div>',
            wrapper_div_style, as.character(call_pred$table_pred)
          ))
        } else {
          self$results$tablestyle_test_5$setVisible(FALSE)
        }
        
        # ------------------------------------------------------
        # 4. COMPUTE PREDICTION VISUALISATION
        # ------------------------------------------------------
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
          model         = state$model,
          data          = state$data,
          specs         = state$specs,
          fit_int_yn    = self$options$fit_int_yn,
          ci_type       = self$options$ci_type,
          obs_points_yn = TRUE,
          collapseyn    = self$options$collapseyn,
          legend_pos    = self$options$legend_pos
        )
        
        fp <- do.call(corestats::rcs_ordinallogistic_visualise, args)
        
        print(fp)
        return(TRUE)
      })
)
