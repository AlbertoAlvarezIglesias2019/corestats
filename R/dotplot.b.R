
# This file is a generated template, your changes will not be overwritten

dotplotClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "dotplotClass",
    inherit = dotplotBase,
    private = list(
      .run = function() {
        
        # Guard: If no variable is selected, hide plot and exit safely
        if (is.null(self$options$y_axis)) {
          self$results$plot$setVisible(FALSE)
          return()
        }
        plot_data <- self$data
        
        
        
        # ===================================================================
        # 2. STATE COMMITTAL & VISIBILITY GATE
        # ===================================================================
        # We passed all guards! Safe to activate container and pass the data frame
        self$results$plot$setVisible(TRUE)
        
        image <- self$results$plot
        image$setState(plot_data)
        
      },
      
      .plot = function(image, ...) {
        # Direct exit if there is no data state ready to render
        if (is.null(image$state) || nrow(as.data.frame(image$state)) == 0) return(FALSE)
        
        y_axis_target   <- self$options$y_axis
        group_by_target <- self$options$group_by
        color_by_target <- self$options$color_by
        panel_by_target <- self$options$panel_by
        
        
        # Build core argument list payload
        args <- list(
          data            = image$state,
          y_axis          = y_axis_target,
          group_by        = group_by_target,
          color_by        = color_by_target,
          panel_by        = panel_by_target,
          miss_yn         = self$options$miss_yn,
          log_yn         = self$options$log_yn,
          flip_yn         = self$options$flip_yn,
          legend_pos      = self$options$legend_pos,
          font_size       = self$options$font_size,
          main_title      = self$options$main_title,
          main_subtitle   = self$options$main_subtitle,
          outcome_text    = self$options$outcome_text,
          groupby_text    = self$options$groupby_text,
          colorby_text    = self$options$colorby_text,
          panelby_text    = self$options$panelby_text,
          miss_text       = self$options$miss_text
        )
        
        # Generate the ggplot visualization
        fp <- do.call(corestats::rcs_dotplot, args)
        if (is.null(fp)) return(FALSE)
        
        print(fp)
        return(TRUE)
      })
)
