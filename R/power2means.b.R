
# This file is a generated template, your changes will not be overwritten

power2meansClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "power2meansClass",
    inherit = power2meansBase,
    private = list(
      .run = function() {
        solvefor <- self$options$solvefor
        n_raw     <- trimws(self$options$n)
        delta_raw <- trimws(self$options$delta)
        power_raw <- trimws(self$options$power)
        sd_raw    <- trimws(self$options$sd)
        
        # Check required inputs for the chosen solvefor mode
        missing_req <- switch(
          solvefor,
          n     = !nzchar(delta_raw) || !nzchar(power_raw),
          delta = !nzchar(n_raw)     || !nzchar(power_raw),
          power = !nzchar(n_raw)     || !nzchar(delta_raw),
          TRUE
        )
        
        if (missing_req || !nzchar(sd_raw)) {
          self$results$tablestyle_html$setVisible(FALSE)
          self$results$power_plot$setVisible(FALSE)
          return()
        }
        
        # Helper to parse comma- and/or space-separated numeric vectors in base R
        parse_num_vec <- function(txt) {
          if (!nzchar(txt)) return(NULL)
          parts <- unlist(strsplit(txt, "[,[:space:]]+"))
          parts <- parts[nzchar(parts)]
          vals  <- suppressWarnings(as.numeric(parts))
          vals[!is.na(vals)]
        }
        
        n_val     <- parse_num_vec(n_raw)
        delta_val <- parse_num_vec(delta_raw)
        power_val <- parse_num_vec(power_raw)
        sd_val    <- parse_num_vec(sd_raw)
        
        # Validate parsed numeric vectors
        valid_inputs <- switch(
          solvefor,
          n     = length(delta_val) > 0 && length(power_val) > 0,
          delta = length(n_val) > 0     && length(power_val) > 0,
          power = length(n_val) > 0     && length(delta_val) > 0,
          FALSE
        )
        
        if (!valid_inputs || length(sd_val) == 0) {
          self$results$tablestyle_html$setVisible(FALSE)
          self$results$power_plot$setVisible(FALSE)
          return()
        }
        
        nd        <- as.integer(self$options$nd_num)
        font_size <- as.numeric(self$options$font_size)
        sig_level <- as.numeric(self$options$sig_level)
        
        # --- 1. Generate HTML Table & Plot Data ---
        results_html <- rcs_power2means_html(
          solvefor  = solvefor,
          n         = n_val,
          delta     = delta_val,
          sd        = sd_val[1L],
          sig.level = sig_level,
          power     = power_val,
          alt_ttest = self$options$alt_ttest,
          font_size = font_size,
          nd        = nd
        )
        
        tbl <- as.character(results_html$table_out)
        wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
        final_html_output <- sprintf('<div style="%s">%s</div>', wrapper_div_style, tbl)
        
        self$results$tablestyle_html$setVisible(TRUE)
        self$results$tablestyle_html$setContent(final_html_output)
        
        # --- 2. Power Plot (if selected) ---
        if (isTRUE(self$options$poplyn)) {
          self$results$power_plot$setVisible(TRUE)
          self$results$power_plot$setState(results_html$data_plot)
        } else {
          self$results$power_plot$setVisible(FALSE)
        }
      },
      
      .power_plot = function(image, ...) {
        plotData <- image$state
        if (is.null(plotData)) return(FALSE)
        
        pt <- rcs_power2means_plot(plotData)
        print(pt)
        return(TRUE)
      })
)
