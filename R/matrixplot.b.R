# This file is a generated template, your changes will not be overwritten

matrixplotClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
  "matrixplotClass",
  inherit = matrixplotBase,
  private = list(
    .run = function() {
      # Only show the plot when more than one variable is selected
      if (is.null(self$options$vars) || length(self$options$vars) < 2) {
        self$results$plot$setVisible(FALSE)
        return()
      }
      
      self$results$plot$setVisible(TRUE)
      image <- self$results$plot
      image$setState(self$data)
    },
    
    .plot = function(image, ...) {
      if (is.null(self$options$vars) || length(self$options$vars) < 2) {
        return(FALSE)
      }
      
      # Use legend_title if provided, otherwise fall back to colorby_text from plotLabels
      leg_title <- self$options$legend_title
      if (is.null(leg_title) || leg_title == "") {
        leg_title <- self$options$color_by
      }
      
      args <- list(
        data            = image$state,
        vars            = self$options$vars,
        matrix_type     = self$options$matrix_type,
        diag_type       = self$options$diag_type,
        color_by        = self$options$color_by,
        #miss_yn         = self$options$miss_yn,
        #miss_text       = self$options$miss_text,
        font_size       = self$options$font_size,
        point_size      = self$options$point_size,
        line_size       = self$options$line_size,
        best_fit_type   = self$options$best_fit_type,
        smooth_span     = self$options$smooth_span,
        best_fit_int_yn = self$options$best_fit_int_yn,
        cor_yn          = self$options$cor_yn,
        main_title      = self$options$main_title,
        main_subtitle   = self$options$main_subtitle,
        legend_title    = leg_title,
        legend_pos      = self$options$legend_pos
      )
      
      fp <- do.call(corestats::rcs_matrixplot, args)
      
      print(fp)
      return(TRUE)
    }
  )
)

