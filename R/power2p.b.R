
# This file is a generated template, your changes will not be overwritten

power2pClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "power2pClass",
    inherit = power2pBase,
    private = list(
      .run = function() {
        solvefor  <- self$options$solvefor
        n_raw     <- trimws(self$options$n)
        p2_raw    <- trimws(self$options$p2)
        power_raw <- trimws(self$options$power)
        p1_raw    <- trimws(self$options$p1)
        
        # Helper to hide all outputs cleanly on early exit
        hide_all <- function() {
          self$results$tablestyle_html$setVisible(FALSE)
          self$results$power_plot$setVisible(FALSE)
          if (!is.null(self$results$warning_message_1))
            self$results$warning_message_1$setVisible(FALSE)
        }
        
        # Check required inputs for the chosen solvefor mode
        missing_req <- switch(
          solvefor,
          n     = !nzchar(p2_raw) || !nzchar(power_raw),
          p2    = !nzchar(n_raw)  || !nzchar(power_raw),
          power = !nzchar(n_raw)  || !nzchar(p2_raw),
          TRUE
        )
        
        if (missing_req || !nzchar(p1_raw)) {
          hide_all()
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
        p2_val    <- parse_num_vec(p2_raw)
        power_val <- parse_num_vec(power_raw)
        p1_val    <- parse_num_vec(p1_raw)
        
        # Validate parsed numeric vectors
        valid_inputs <- switch(
          solvefor,
          n     = length(p2_val) > 0 && length(power_val) > 0,
          p2    = length(n_val) > 0  && length(power_val) > 0,
          power = length(n_val) > 0  && length(p2_val) > 0,
          FALSE
        )
        
        if (!valid_inputs || length(p1_val) == 0) {
          hide_all()
          return()
        }
        
        p1_single <- p1_val[1L]
        alt_test  <- self$options$alt_test
        
        # --- Warning Check: Direction of pa vs p0 ---
        cond1 <- (solvefor != "p2") && (alt_test == "greater") && any(p2_val <= p1_single)
        cond2 <- (solvefor != "p2") && (alt_test == "less")    && any(p2_val >= p1_single)
        
        if (cond1 || cond2) {
          self$results$tablestyle_html$setVisible(FALSE)
          self$results$power_plot$setVisible(FALSE)
          
          msg <- if (cond1) {
            "Warning: p<sub>2</sub> must be greater than p<sub>1</sub> for a <i>greater than</i> alternative hypothesis."
          } else {
            "Warning: p<sub>2</sub> must be less than p<sub>1</sub> for a <i>less than</i> alternative hypothesis."
          }
          
          self$results$warning_message_1$setContent(
            paste0(
              "<p style='color: #D35400; font-size: 1.5em; font-weight: bold;'>",
              msg,
              "</p>"
            )
          )
          self$results$warning_message_1$setVisible(TRUE)
          return()
        } else {
          self$results$warning_message_1$setVisible(FALSE)
        }
        
        nd        <- as.integer(self$options$nd_num)
        font_size <- as.numeric(self$options$font_size)
        sig_level <- as.numeric(self$options$sig_level)
        
        # --- 1. Generate HTML Table & Plot Data ---
        results_html <- rcs_power2p_html(
          solvefor  = solvefor,
          p2        = p2_val,
          n         = n_val,
          p1        = p1_single,
          sig.level = sig_level,
          power     = power_val,
          alt_test  = alt_test,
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
        
        pt <- rcs_power2p_plot(plotData)
        print(pt)
        return(TRUE)
      })
)
