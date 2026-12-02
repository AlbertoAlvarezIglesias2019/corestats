
# This file is a generated template, your changes will not be overwritten

twobytwoClass <- if (requireNamespace('jmvcore', quietly=TRUE)) R6::R6Class(
    "twobytwoClass",
    inherit = twobytwoBase,
    private = list(
        .run = function() {

            # `self$data` contains the data
            # `self$options` contains the options
            # `self$results` contains the results object (to populate)
          specs <- list(
            a = "", b = "", c = "", d = "",
            row1 = "Exposed / Test (+)",
            row2 = "Unexposed / Test (−)",
            col1 = "Disease / Outcome (+)",
            col2 = "Disease / Outcome (−)"
          )
          
          # 2. Parse the JSON string stored in tableSpecs
          raw_specs <- self$options$tableSpecs
          if (!is.null(raw_specs) && nzchar(raw_specs)) {
            parsed <- tryCatch(jsonlite::fromJSON(raw_specs), error = function(e) NULL)
            if (is.list(parsed)) {
              specs <- modifyList(specs, parsed)
            }
          }
          
          # 3. Helper to safely convert empty strings ("") to numeric (0 or NA)
          parse_count <- function(val) {
            if (is.null(val) || identical(val, "") || is.na(val)) return(NA_real_)
            suppressWarnings(as.numeric(val))
          }
          
          a_val <- parse_count(specs$a)
          b_val <- parse_count(specs$b)
          c_val <- parse_count(specs$c)
          d_val <- parse_count(specs$d)
          
          # 4. Guard against incomplete table before running analysis
          if (any(is.na(c(a_val, b_val, c_val, d_val)))) {
            return() # Or show a helpful notice in your results
          }
          
          # 5. Extract row and column labels
          row_labels <- c(
            if (nzchar(specs$row1)) specs$row1 else "Exposed / Test (+)",
            if (nzchar(specs$row2)) specs$row2 else "Unexposed / Test (−)"
          )
          
          col_labels <- c(
            if (nzchar(specs$col1)) specs$col1 else "Disease / Outcome (+)",
            if (nzchar(specs$col2)) specs$col2 else "Disease / Outcome (−)"
          )
          
          
          exp_title <- if (!is.null(self$options$cols_text) && length(self$options$cols_text) > 0 && nzchar(trimws(self$options$cols_text))) {
            self$options$cols_text
          } else {
            "Exposure / Test"
          }
          
          out_title <- if (!is.null(self$options$rows_text) && length(self$options$rows_text) > 0 && nzchar(trimws(self$options$rows_text))) {
            self$options$rows_text
          } else {
            "Outcome / Condition"
          }
          
          
          # 6. Feed into your function
          call_test <- rcs_twobytwo_output(
            a = a_val,
            b = b_val,
            c = c_val,
            d = d_val,
            row_labels = row_labels,
            col_labels = col_labels,
            exposure_title = exp_title,
            outcome_title = out_title,
            conf_level = as.numeric(self$options$conf_level)/100,
            nd_num = self$options$nd_num,
            nd_cat = self$options$nd_cat,
            font_size = self$options$font_size,
            
            # Pass your remaining jamovi options here (e.g., conf_level = self$options$conf_level, etc.)
          )
          
          wrapper_div_style <- "width: 185%; max-width: 1400px; overflow-x: auto;"
          out_type <- self$options$output_type
          
          self$results$tablestyle_test_1$setContent(
            sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_counts)))
            
          
          # 2. Association & Effect Size
          if (out_type %in% c("association", "both")) {
            self$results$tablestyle_test_2$setVisible(TRUE)
            self$results$tablestyle_test_2$setContent(
              sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_assoc)) # Adjust list element name if needed
            )
          } else {
            self$results$tablestyle_test_2$setVisible(FALSE)
          }
          
          # 3. Diagnostic Test Evaluation
          if (out_type %in% c("diagnostic", "both")) {
            self$results$tablestyle_test_3$setVisible(TRUE)
            self$results$tablestyle_test_3$setContent(
              sprintf('<div style="%s">%s</div>', wrapper_div_style, as.character(call_test$table_diag)) # Adjust list element name if needed
            )
          } else {
            self$results$tablestyle_test_3$setVisible(FALSE)
          }
          
          

        })
)
