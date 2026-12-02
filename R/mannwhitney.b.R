
# This file is a generated template, your changes will not be overwritten

mannwhitneyClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "mannwhitneyClass",
    inherit = mannwhitneyBase,
    private = list(
      .run = function() {
        
        # `self$data` contains the data
        # `self$options` contains the options
        # `self$results` contains the results object (to populate)
        
        # 1. Early Return Guard: Check if required inputs are missing
        if (is.null(self$options$variable) || length(self$options$variable) == 0 ||
            is.null(self$options$by) || length(self$options$by) == 0) {
          self$results$warning_message$setVisible(FALSE)
          self$results$tablestyle_ttest_1$setVisible(FALSE)
          self$results$tablestyle_ttest_2$setVisible(FALSE)
          self$results$tablestyle_boot$setVisible(FALSE)
          self$results$boot_plot_null$setVisible(FALSE)
          self$results$boot_plot_interval$setVisible(FALSE)
          return(NULL)
        }
        

        # 2. Determine column names
        var_name <- self$options$variable
        grp_name <- self$options$by
        
        # 3. Construct data.table dynamically
        raw_data <- self$data[, c(var_name, grp_name), drop = FALSE]
        dasu <- data.table::as.data.table(raw_data)
        
        # Ensure grouping column is treated as a factor and relevel if specified
        dasu[[grp_name]] <- as.factor(dasu[[grp_name]])
        if (!is.null(self$options$refl) && self$options$refl %in% levels(dasu[[grp_name]])) {
          dasu[[grp_name]] <- stats::relevel(dasu[[grp_name]], ref = self$options$refl)
        }
        
        # 4. Validate that the grouping variable has exactly 2 levels
        num_levels <- nlevels(dasu[[grp_name]])
        
        if (num_levels != 2) {
          self$results$tablestyle_ttest_1$setVisible(FALSE)
          self$results$tablestyle_ttest_2$setVisible(FALSE)
          self$results$tablestyle_boot$setVisible(FALSE)
          self$results$boot_plot_null$setVisible(FALSE)
          self$results$boot_plot_interval$setVisible(FALSE)
          
          self$results$warning_message$setContent(
            paste(
              "<p style='color: #D35400; font-size: 1.5em; font-weight: bold;'>",
              "The selected Grouping variable must have exactly two levels.\n",
              "Found:", num_levels, "level(s).",
              "</p>"
            )
          )
          self$results$warning_message$setVisible(TRUE)
          return(NULL)
        } else {
          self$results$warning_message$setVisible(FALSE)
        }
        
        mt <- ifelse(is.null(self$options$miss_text) || self$options$miss_text == "", "Mis", self$options$miss_text)
        wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
        
        ###################################
        ### Creates the output (Mann-Whitney)
        ###################################
        call_mw <- rcs_mannwhitney_test(
          data = dasu,
          variable = var_name,
          by = grp_name,
          conf_test = as.numeric(self$options$conf_level) / 100,
          nh_test = as.numeric(self$options$nh_test),
          alt_test = self$options$alt_test,
          nd_num = as.numeric(self$options$nd_num),
          font_size = as.numeric(self$options$font_size),
          miss_yn = self$options$miss_yn,
          testyn_test = self$options$testyn_test,
          miss_text = mt
        )
        
        tbl1 <- as.character(call_mw$table_summ)
        tbl2 <- as.character(call_mw$table_infe)
        
        final_html_output1 <- sprintf('<div style="%s">%s</div>', wrapper_div_style, tbl1)
        final_html_output2 <- sprintf('<div style="%s">%s</div>', wrapper_div_style, tbl2)
        
        self$results$tablestyle_ttest_1$setContent(final_html_output1)
        self$results$tablestyle_ttest_2$setContent(final_html_output2)
        
        ###################################
        ### Creates the output (bootstrap)
        ###################################
        if (self$options$boot_yn) {
          call_boot <- rcs_mannwhitney_boot(
            data = dasu,
            variable = var_name,
            by = grp_name,
            conf_boot = as.numeric(self$options$conf_level) / 100,
            nh_boot = as.numeric(self$options$nh_test),
            alt_boot = self$options$alt_test,
            nd_num = as.numeric(self$options$nd_num),
            font_size = as.numeric(self$options$font_size),
            testyn_boot = self$options$testyn_test,
            boot_nullplot_yn = self$options$boot_nullplot_yn,
            boot_intervalplot_yn = self$options$boot_intervalplot_yn
          )
          
          tbl <- as.character(call_boot$table)
          final_html_output <- sprintf('<div style="%s">%s</div>', wrapper_div_style, tbl)
          
          self$results$tablestyle_boot$setContent(final_html_output)
          
          #*************************************
          #*** Bootstrap null distribution plot
          #*************************************
          self$results$boot_plot_null$setState(call_boot$plot_null)
          
          #*********************************
          #*** Bootstrap Visualise Interval
          #*********************************
          self$results$boot_plot_interval$setState(call_boot$plot_interval)
        }
        
      },
      .boot_plot_null = function(image, ...) {
        if (is.null(self$options$variable) || is.null(self$options$by)) return(FALSE)
        if (is.null(image$state)) return(FALSE)
        
        bp <- image$state
        print(bp)
        return(TRUE)
      },
      .boot_plot_interval = function(image, ...) {
        if (is.null(self$options$variable) || is.null(self$options$by)) return(FALSE)
        if (is.null(image$state)) return(FALSE)
        
        bp <- image$state
        print(bp)
        return(TRUE)
      }
    )
)
