#' Print Method for \code{ggkm_plot} Objects
#'
#' @param x An object of class \code{"ggkm_plot"} returned by \code{\link{plot_km}}.
#' @param ... Additional arguments (unused).
#'
#' @return Invisibly returns \code{x}.
#' @export
print.ggkm_plot <- function(x, ...) {
  g_km   <- ggplot2::ggplotGrob(x$plot)
  g_risk <- ggplot2::ggplotGrob(x$table)
  
  max_widths <- grid::unit.pmax(g_km$widths, g_risk$widths)
  g_km$widths   <- max_widths
  g_risk$widths <- max_widths
  
  bs <- if (is.null(x$base_size)) 14 else x$base_size
  table_height_pt <- x$n_strata * (bs * 1.35) + (bs * 1.5) + 8
  
  grid::grid.newpage()
  vp <- grid::viewport(
    layout = grid::grid.layout(
      nrow = 2L,
      ncol = 1L,
      heights = grid::unit(c(1, table_height_pt), c("null", "pt"))
    )
  )
  grid::pushViewport(vp)
  
  grid::pushViewport(grid::viewport(layout.pos.row = 1L, layout.pos.col = 1L))
  grid::grid.draw(g_km)
  grid::upViewport()
  
  grid::pushViewport(grid::viewport(layout.pos.row = 2L, layout.pos.col = 1L))
  grid::grid.draw(g_risk)
  grid::upViewport(2L)
  
  invisible(x)
}