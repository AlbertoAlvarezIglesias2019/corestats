
# This file is a generated template, your changes will not be overwritten

lineplotClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "lineplotClass",
    inherit = lineplotBase,
    private = list(
      .run = function() {
        # Only show the plot when both y_axis and x_axis are selected
        if (is.null(self$options$y_axis) || is.null(self$options$x_axis) || is.null(self$options$subject_id)) {
          self$results$plot$setVisible(FALSE)
          return()
        }
        
        self$results$plot$setVisible(TRUE)
        image <- self$results$plot
        image$setState(self$data)
      },
      
      .plot = function(image, ...) {
        if (is.null(self$options$y_axis) || is.null(self$options$x_axis) || is.null(self$options$subject_id)) {
          return(FALSE)
        }
        
        # Use legend_title if provided, otherwise fall back to color_by
        leg_title <- self$options$legend_title
        if (is.null(leg_title) || leg_title == "") {
          leg_title <- self$options$color_by
        }
        
        args <- list(
          data          = image$state,
          y_axis        = self$options$y_axis,
          x_axis        = self$options$x_axis,
          subject_id    = self$options$subject_id,
          color_by      = self$options$color_by,
          panel_by      = self$options$panel_by,
          avg_line_yn   = self$options$avg_line_yn,
          avg_type      = self$options$avg_type,
          avg_int_yn    = self$options$avg_int_yn,
          points_yn     = self$options$points_yn,
          lines_yn     = self$options$lines_yn,
          x_axis_text   = self$options$x_axis_text,
          y_axis_text   = self$options$y_axis_text,
          y_axis_logyn  = self$options$y_axis_logyn,
          y_inc         = as.numeric(self$options$y_inc),
          font_size     = self$options$font_size,
          point_size    = self$options$point_size,
          line_size     = self$options$line_size,
          main_title    = self$options$main_title,
          main_subtitle = self$options$main_subtitle,
          legend_title  = leg_title,
          panelby_text  = self$options$panelby_text,
          legend_pos    = self$options$legend_pos
        )
        
        # Drop any options not defined in your .a.yaml so do.call doesn't pass NULL overrides
        args <- Filter(Negate(is.null), args)
        
        args <- lapply(args, function(x) if (length(x) == 0) NULL else x)
        fp <- do.call(corestats::rcs_lineplot, args)
        
        print(fp)
        return(TRUE)
      })
)
