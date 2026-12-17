# This file is a generated template, your changes will not be overwritten

twosurvivalClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
  "twosurvivalClass",
  inherit = twosurvivalBase,
  private = list(
    .boot_cache = NULL,
    .boot_key   = NULL,
    
    .run = function() {
      
      # `self$data` contains the data
      # `self$options` contains the options
      # `self$results` contains the results object (to populate)
      
      if (is.null(self$options$time) || is.null(self$options$status) || is.null(self$options$by)) {
        private$.boot_cache <- NULL
        private$.boot_key   <- NULL
        self$results$km_plot$setVisible(FALSE)
        self$results$warning_message$setVisible(FALSE)
        self$results$tablestyle_boot$setVisible(FALSE)
        self$results$boot_plot_null$setVisible(FALSE)
        self$results$boot_plot_interval$setVisible(FALSE)
        return(NULL)
      }
      
      self$results$km_plot$setVisible(TRUE)
      
      # 1. Extract column names and build data.table
      time_var   <- self$options$time
      status_var <- self$options$status
      panel_var  <- self$options$panel_by
      grp_name   <- self$options$by
      has_panel  <- !is.null(panel_var) && nzchar(as.character(panel_var))
      
      cols_to_extract <- unique(c(time_var, status_var, grp_name, if (has_panel) panel_var))
      dasu <- data.table::as.data.table(self$data[, cols_to_extract, drop = FALSE])
      dasu[[time_var]] <- jmvcore::toNumeric(dasu[[time_var]])
      
      dasu[[grp_name]] <- as.factor(dasu[[grp_name]])
      if (!is.null(self$options$refl) && nzchar(as.character(self$options$refl)) &&
          as.character(self$options$refl) %in% levels(dasu[[grp_name]])) {
        dasu[[grp_name]] <- stats::relevel(dasu[[grp_name]], ref = as.character(self$options$refl))
      }
      
      if (has_panel) {
        dasu[[panel_var]] <- as.factor(dasu[[panel_var]])
      }
      
      # Ensure status is numeric/logical for survival::Surv() if passed as a factor
      if (is.factor(dasu[[status_var]])) {
        if (!is.null(self$options$evel) && nzchar(as.character(self$options$evel))) {
          dasu[[status_var]] <- as.integer(as.character(dasu[[status_var]]) == as.character(self$options$evel))
        } else {
          dasu[[status_var]] <- as.integer(dasu[[status_var]]) - 1L
        }
      } else {
        dasu[[status_var]] <- jmvcore::toNumeric(dasu[[status_var]])
      }
      
      # 2. Map UI option values to rcs_km_analysis() arguments
      mt <- if (is.null(self$options$miss_text) || !nzchar(self$options$miss_text)) {
        "Mis"
      } else {
        self$options$miss_text
      }
      
      pate <- if (is.null(self$options$panelby_text) || !nzchar(self$options$panelby_text)) {
        panel_var
      } else {
        self$options$panelby_text
      }
      
      gbte <- if (is.null(self$options$groupby_text) || !nzchar(self$options$groupby_text)) {
        grp_name
      } else {
        self$options$groupby_text
      }
      
      conf_type_val <- if (!is.null(self$options$conf_type) && self$options$conf_type == "loglog") {
        "log-log"
      } else if (!is.null(self$options$conf_type)) {
        self$options$conf_type
      } else {
        "log"
      }
      
      risk_format_val <- switch(
        if (is.null(self$options$risk_format)) "nrisk" else self$options$risk_format,
        "nrisk"  = "n.risk",
        "nevent" = "n.risk (n.event)",
        "cevent" = "n.risk (cum.event)",
        "n.risk"
      )
      
      x_inc <- as.numeric(self$options$x_inc)
      if (length(x_inc) == 0L || is.na(x_inc) || x_inc <= 0) {
        x_inc <- NULL
      }
      
      
      ###################################
      ### Creates the output (KM Summary & Plot)
      ###################################
      call_km <- rcs_km_analysis(
        data         = dasu,
        time         = time_var,
        status       = status_var,
        group_by     = grp_name,
        panel_by     = panel_var,
        conf_level   = as.numeric(self$options$conf_level) / 100,
        conf_type    = conf_type_val,
        nd_num       = as.numeric(self$options$nd_num),
        font_size    = as.numeric(self$options$font_size),
        miss_yn      = isTRUE(self$options$miss_yn),
        testyn       = TRUE,
        plot_pvalue  = isTRUE(self$options$plot_pvalue),
        miss_text    = mt,
        panelby_text = pate,
        groupby_text = gbte,
        conf_int     = isTRUE(self$options$conf_int),
        censor_marks = isTRUE(self$options$censor_marks),
        median_line  = isTRUE(self$options$median_line),
        risk_table   = isTRUE(self$options$risk_table),
        risk_format  = risk_format_val,
        x_breaks     = x_inc,
        xlab         = time_var
      )
      
      wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
      self$results$tablestyle_events$setContent(
        sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_km$table_events))
      )
      self$results$tablestyle_medians$setContent(
        sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_km$table_medians))
      )
      
      
      # Store plot object in image state for .km_plot_interval()
      self$results$km_plot$setState(call_km$plot)
      
      ###################################
      ### Creates the output (Bootstrap - 2 Groups Only)
      ###################################
      if (isTRUE(self$options$boot_yn)) {
        num_levels <- nlevels(droplevels(dasu[[grp_name]]))
        
        if (num_levels != 2L) {
          self$results$tablestyle_boot$setState(NULL)
          self$results$tablestyle_boot$setVisible(FALSE)
          self$results$boot_plot_null$setVisible(FALSE)
          self$results$boot_plot_interval$setVisible(FALSE)
          
          self$results$warning_message$setVisible(TRUE)
          self$results$warning_message$setContent(
            paste(
              "<p style='color: #D35400; font-size: 1.5em; font-weight: bold;'>",
              "Bootstrap difference in medians requires the Grouping variable to have exactly two levels.<br>",
              "Found:", num_levels, "level(s).",
              "</p>"
            )
          )
        } else {
          if (has_panel) {
            self$results$warning_message$setVisible(TRUE)
            self$results$warning_message$setContent(
              sprintf(
                paste0(
                  "<p style='color: #D35400; font-size: 1.25em; font-weight: bold;'>",
                  "Note: Bootstrap difference in medians is computed across the full dataset and ignores the '%s' panel variable.",
                  "</p>"
                ),
                pate
              )
            )
          } else {
            self$results$warning_message$setVisible(FALSE)
          }
          
          self$results$tablestyle_boot$setVisible(TRUE)
          self$results$boot_plot_null$setVisible(isTRUE(self$options$testyn_test) && isTRUE(self$options$boot_nullplot_yn))
          self$results$boot_plot_interval$setVisible(isTRUE(self$options$boot_intervalplot_yn))
          
          current_key <- list(
            time   = time_var,
            status = status_var,
            evel   = self$options$evel,
            by     = grp_name,
            refl   = self$options$refl,
            t_vec  = dasu[[time_var]],
            s_vec  = dasu[[status_var]],
            g_vec  = dasu[[grp_name]]
          )
          
          cached <- self$results$tablestyle_boot$state
          need_resample <- is.null(cached) || !identical(cached$key, current_key)
          
          call_boot <- rcs_twosurv_boot(
            data                 = dasu,
            time                 = time_var,
            status               = status_var,
            group                = grp_name,
            ref_group            = self$options$refl,
            conf_boot            = as.numeric(self$options$conf_level) / 100,
            nh_boot              = as.numeric(self$options$nh_test),
            alt_boot             = self$options$alt_test,
            nd_num               = as.numeric(self$options$nd_num),
            font_size            = as.numeric(self$options$font_size),
            testyn_boot          = isTRUE(self$options$testyn_test),
            boot_nullplot_yn     = isTRUE(self$options$boot_nullplot_yn),
            boot_intervalplot_yn = isTRUE(self$options$boot_intervalplot_yn),
            boot_samples         = if (need_resample) NULL else cached$samples,
            resample             = need_resample
          )
          
          if (need_resample) {
            self$results$tablestyle_boot$setState(list(
              key     = current_key,
              samples = call_boot$boot_samples
            ))
          }
          
          tbl_boot <- as.character(call_boot$table)
          final_boot_html <- sprintf('<div style="%s">%s</div>', wrapper_div_style, tbl_boot)
          self$results$tablestyle_boot$setContent(final_boot_html)
          
          self$results$boot_plot_null$setState(call_boot$plot_null)
          self$results$boot_plot_interval$setState(call_boot$plot_interval)
        }
      } else {
        self$results$warning_message$setVisible(FALSE)
        self$results$tablestyle_boot$setState(NULL)
        self$results$tablestyle_boot$setVisible(FALSE)
        self$results$boot_plot_null$setVisible(FALSE)
        self$results$boot_plot_interval$setVisible(FALSE)
      }
      
      
    },
    
    .ghostplot = function(image, ...) {
      return(FALSE)
    },
    
    .km_plot_interval = function(image, ...) {
      if (is.null(self$options$time) || is.null(self$options$status))
        return(FALSE)
      if (is.null(image$state))
        return(FALSE)
      
      print(image$state)
      return(TRUE)
    },
    
    .boot_plot_null = function(image, ...) {
      if (is.null(self$options$time) || is.null(self$options$status))
        return(FALSE)
      if (is.null(image$state))
        return(FALSE)
      
      print(image$state)
      return(TRUE)
    },
    
    .boot_plot_interval = function(image, ...) {
      if (is.null(self$options$time) || is.null(self$options$status))
        return(FALSE)
      if (is.null(image$state))
        return(FALSE)
      
      print(image$state)
      return(TRUE)
    })
)

