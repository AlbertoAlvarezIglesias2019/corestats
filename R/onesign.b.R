
# This file is a generated template, your changes will not be overwritten

onesignClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "onesignClass",
    inherit = onesignBase,
    private = list(
      .run = function() {
        
        # `self$data` contains the data
        # `self$options` contains the options
        # `self$results` contains the results object (to populate)
        

        if (is.null(self$options$variable) || length(self$options$variable) == 0) {
          self$results$tablestyle_boot$setVisible(FALSE)
          self$results$boot_plot_null$setVisible(FALSE)
          self$results$boot_plot_interval$setVisible(FALSE)
          return(NULL)
        }
        
        
        # 3. Determine column name 
        var_name <- self$options$variable

        
        # 4. Construct data.table dynamically
        dasu <- data.table::as.data.table(self$data[, var_name, drop = FALSE])
        
        mt <- ifelse(is.null(self$options$miss_text) || self$options$miss_text=="", "Mis",self$options$miss_text )
        
        ###################################
        ### Creates the output (ttest)
        ###################################
        call_ttest <- rcs_onesign_test(data = dasu,
                                        variable = var_name,
                                        conf_test = as.numeric(self$options$conf_level)/100,
                                        nh_test = as.numeric(self$options$nh_test),
                                        alt_test = self$options$alt_test,
                                        nd_num = as.numeric(self$options$nd_num),
                                        font_size = as.numeric(self$options$font_size),
                                        miss_yn = self$options$miss_yn,
                                        testyn_test = self$options$testyn_test,
                                        miss_text = mt) 
        
        tbl <- as.character(call_ttest$table)
        wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
        final_html_output <- sprintf('<div style="%s">%s</div>', wrapper_div_style, tbl)
        self$results$tablestyle_ttest$setContent(final_html_output)
        
        
        ###################################
        ### Creates the output (bootstrap)
        ###################################
        if (self$options$boot_yn) {
          call_boot <- rcs_onesign_boot(data = dasu,
                                        variable = var_name,
                                        conf_boot = as.numeric(self$options$conf_level)/100,
                                        nh_boot = as.numeric(self$options$nh_test),
                                        alt_boot = self$options$alt_test,
                                        nd_num = as.numeric(self$options$nd_num),
                                        font_size = as.numeric(self$options$font_size),
                                        testyn_boot = self$options$testyn_test,
                                        boot_nullplot_yn = self$options$boot_nullplot_yn,
                                        boot_intervalplot_yn = self$options$boot_intervalplot_yn) 
          
          tbl <- as.character(call_boot$table)
          wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
          final_html_output <- sprintf('<div style="%s">%s</div>', wrapper_div_style, tbl)
          
          self$results$tablestyle_boot$setContent(final_html_output)
          
          #*************************************
          #*** Bootstrap null distribution plot
          #*************************************
          #if (self$options$boot_nullplot_yn) {
          #  boot_plot <- call_boot$plot_null
          self$results$boot_plot_null$setState(call_boot$plot_null)
          #}
          #*********************************
          #*** Bootstrap Visualise Interval
          #*********************************
          #if (self$options$boot_intervalplot_yn) {
          #  boot_plot <- call_boot$plot_interval
          self$results$boot_plot_interval$setState(call_boot$plot_interval)
          #}
        }
        
        
        
      },
      .boot_plot_null = function(image,...){
        if (is.null(self$options$variable)) return(FALSE)
        if (is.null(image$state))
          return(FALSE)
        
        bp <- image$state
        print(bp)
        return(TRUE)
      },
      .boot_plot_interval = function(image,...){
        if (is.null(self$options$variable)) return(FALSE)
        if (is.null(image$state))
          return(FALSE)
        
        bp <- image$state
        print(bp)
        return(TRUE)
      })
)
