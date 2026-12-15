
# This file is a generated template, your changes will not be overwritten

rmanova1wClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "rmanova1wClass",
    inherit = rmanova1wBase,
    private = list(
      .run = function() {
        
        # `self$data` contains the data
        # `self$options` contains the options
        # `self$results` contains the results object (to populate)
        
        varsName <- self$options$variable
        byName <- self$options$by
        subject_id <- self$options$subject_id
        
        # Initial check: No variables selected
        if (is.null(varsName) || is.null(byName)|| is.null(subject_id)) {
          self$results$warning_message_1$setVisible(FALSE)
          self$results$warning_message_2$setVisible(FALSE)
          self$results$tablestyle_test_1$setVisible(FALSE)
          self$results$tablestyle_test_2$setVisible(FALSE)
          self$results$tablestyle_ph$setVisible(FALSE)
          self$results$residual_plot$setVisible(FALSE)
          self$results$data_plot$setVisible(FALSE)
          self$results$ph_interval_plot$setVisible(FALSE)
          return()
        }
        
        # Prepare the data efficiently using data.table
        dt <- data.table::as.data.table(jmvcore::select(self$data, c(varsName, byName,subject_id)))
        dt[[varsName]]   <- jmvcore::toNumeric(dt[[varsName]])
        dt[[byName]]     <- factor(dt[[byName]])
        dt[[subject_id]] <- factor(dt[[subject_id]])
        
        ## Some checks first
        ddd <- as.data.frame(dt)
        by_levels_table <- table(ddd[[byName]])
        
        # Check condition for warning message 1 (<= 2 levels)
        if (length(by_levels_table) <= 2) {
          self$results$warning_message_2$setVisible(FALSE)
          self$results$warning_message_1$setContent(
            "<p style='color: #D35400; font-size: 1.5em; font-weight: bold;'>The selected Grouping variable has less than three levels.<br>Only three or more levels are supported by this analysis.</p>"
          )
          self$results$warning_message_1$setVisible(TRUE)
          self$results$tablestyle_test_1$setVisible(FALSE)
          self$results$tablestyle_test_2$setVisible(FALSE)
          self$results$tablestyle_ph$setVisible(FALSE)
          self$results$residual_plot$setVisible(FALSE)
          self$results$data_plot$setVisible(FALSE)
          self$results$ph_interval_plot$setVisible(FALSE)
          return()
        }
        
        # Check condition for warning message 2 (less than 2 observations per level)
        if (any(by_levels_table < 2)) {
          self$results$warning_message_1$setVisible(FALSE)
          self$results$warning_message_2$setContent(
            "<p style='color: #4D9900; font-size: 1.5em; font-weight: bold;'>One of the levels in the grouping variable has less than 2 observations.<br>Only three or more observations per level are supported by this analysis.</p>"
          )
          self$results$warning_message_2$setVisible(TRUE)
          self$results$tablestyle_test_1$setVisible(FALSE)
          self$results$tablestyle_test_2$setVisible(FALSE)
          self$results$tablestyle_ph$setVisible(FALSE)
          self$results$residual_plot$setVisible(FALSE)
          self$results$data_plot$setVisible(FALSE)
          self$results$ph_interval_plot$setVisible(FALSE)
          return()
        }
        
        # Clear warnings if conditions are met
        self$results$warning_message_1$setVisible(FALSE)
        self$results$warning_message_2$setVisible(FALSE)
        
        tmpDat <- as.data.frame(dt)
        
        ### Continue
        nd <- as.numeric(self$options$nd_num)
        font_size <- as.numeric(self$options$font_size)
        #ev <- self$options$ev
        
        mt <- ifelse(is.null(self$options$miss_text) || self$options$miss_text == "", "Mis", self$options$miss_text)
        
        # Run ANOVA test and populate tables
        call_test <- rcs_rm_anova_test(
          data = tmpDat,
          variable = varsName,
          by = byName,
          subject_id = subject_id,
          group = NULL,
          nd_num = nd,
          ev = self$options$ev,
          font_size = font_size,
          miss_yn = self$options$miss_yn,
          miss_text = mt
        )
  

        wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
        self$results$tablestyle_test_1$setContent(sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_summ)))
        self$results$tablestyle_test_2$setContent(sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_infe)))
        self$results$tablestyle_test_1$setVisible(TRUE)
        self$results$tablestyle_test_2$setVisible(TRUE)
        
        # Optional plots state & visibility updates
        if (self$options$norma_assess_yn) {
          self$results$residual_plot$setState(tmpDat)
          self$results$residual_plot$setVisible(TRUE)
        } else {
          self$results$residual_plot$setVisible(FALSE)
        }
        
        if (self$options$plotdata_yn) {
          self$results$data_plot$setState(tmpDat)
          self$results$data_plot$setVisible(TRUE)
        } else {
          self$results$data_plot$setVisible(FALSE)
        }
        
        # Post-Hoc Analysis
        if (self$options$ph_yn) {
          call_ph <- rcs_rm_anova_posthoc(
            data = tmpDat,
            variable = varsName,
            by = byName,
            subject_id = subject_id,
            group = NULL,
            nd_num = nd,
            ev = self$options$ev,
            font_size = font_size,
            miss_yn = self$options$miss_yn,
            type = self$options$method
          )
          self$results$tablestyle_ph$setContent(sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_ph)))
          self$results$tablestyle_ph$setVisible(TRUE)
        } else {
          self$results$tablestyle_ph$setVisible(FALSE)
        }
        
        if (self$options$ph_yn && self$options$ph_plot_intervals_yn) {
          self$results$ph_interval_plot$setState(tmpDat)
          self$results$ph_interval_plot$setVisible(TRUE)
        } else {
          self$results$ph_interval_plot$setVisible(FALSE)
        }
        
        
      },
      .ghostplot = function(image, ...) {
        return(FALSE)
      },
      .residual_plot = function(image, ...) {
        if (is.null(self$options$variable) || is.null(self$options$by) || 
            is.null(self$options$subject_id) || is.null(image$state)) return(FALSE)       
        pt <- rcs_rm_anova_residual_plot(
          data = image$state,
          variable = self$options$variable,
          by = self$options$by,
          subject_id = self$options$subject_id,
          group=NULL
        )
        if (is.null(pt)) return(FALSE)
        print(pt)
        return(TRUE)
      },
      .data_plot = function(image, ...) {
        if (is.null(self$options$variable) || is.null(self$options$by) || 
            is.null(self$options$subject_id) || is.null(image$state)) return(FALSE)  
        pt <- rcs_lineplot(
          data = image$state,
          y_axis = self$options$variable,
          x_axis = self$options$by,
          subject_id = self$options$subject_id,
          avg_line_yn = TRUE,
          boxplot_yn = TRUE,
          lines_yn = FALSE,
          points_yn = FALSE
        )
        if (is.null(pt)) return(FALSE)
        print(pt)
        return(TRUE)
      },
      .ph_interval_plot = function(image, ...) {
        if (is.null(self$options$variable) || is.null(self$options$by) || 
            is.null(self$options$subject_id) || is.null(image$state)) return(FALSE)  
        pt <- rcs_rm_anova_ph_interval_plot(
          data = image$state,
          variable = self$options$variable,
          by = self$options$by,
          subject_id = self$options$subject_id,
          group=NULL,
          type = self$options$method
        )
        if (is.null(pt)) return(FALSE)
        print(pt)
        return(TRUE)
      })
)
