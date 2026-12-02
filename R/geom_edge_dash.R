#' Custom Stat for Edge Dashes
#' Calculates coordinates for perpendicular dash marks along a line segment.
#' @import ggplot2

StatEdgeDash <- ggplot2::ggproto("StatEdgeDash", ggplot2::Stat,
  
  required_aes = c("x", "y", "xend", "yend", "steps"),
  
  # Added 'ds' (Dash Spacing) to the compute panel
  compute_panel = function(data, scales, dl = 0.2, ds = 0.2) {
    
    results <- list()
    
    for (i in seq_len(nrow(data))) {
      row <- data[i, ]
      steps <- row$steps
      
      if (is.na(steps) || steps < 1) next
      
      dx <- row$xend - row$x
      dy <- row$yend - row$y
      len <- sqrt(dx^2 + dy^2)
      
      if (len == 0) next
      
      # Perpendicular Vector
      nx <- -dy / len
      ny <- dx / len
      
      # Unit Vector along the edge (for moving along the line)
      ux <- dx / len
      uy <- dy / len
      
      # Step 5: Fixed spacing centered on the edge midpoint
      mx <- row$x + dx / 2
      my <- row$y + dy / 2
      
      # Calculate the total length the dash group will take up
      total_dash_length <- (steps - 1) * ds
      start_offset <- -total_dash_length / 2
      
      # Step 6: Generate coordinates for each dash using absolute 'ds' spacing
      for (j in seq_len(steps)) {
        
        # Calculate how far from the midpoint this specific dash should be
        offset <- start_offset + (j - 1) * ds
        
        # Find the center point of this specific dash
        cx <- mx + offset * ux
        cy <- my + offset * uy
        
        new_row <- row
        
        # Offset the center point perpendicularly by half the dash length (dl/2)
        new_row$x    <- cx - nx * (dl / 2)
        new_row$y    <- cy - ny * (dl / 2)
        new_row$xend <- cx + nx * (dl / 2)
        new_row$yend <- cy + ny * (dl / 2)
        
        new_row$group <- paste0(row$group, "-", j)
        
        results[[length(results) + 1]] <- new_row
      }
    }
    
    if (length(results) > 0) {
      do.call(rbind, results)
    } else {
      data.frame()
    }
  }
)

#' Draw dash Marks on Network Edges
#' @export
geom_edge_dash <- function(mapping = NULL, data = NULL, position = "identity", 
                           show.legend = NA, dl = 0.3, dw = 0.8, ds = 0.2, ...) {
  
  ggplot2::layer(
    stat = StatEdgeDash, 
    geom = ggplot2::GeomSegment, 
    data = data, 
    mapping = mapping,
    position = position, 
    show.legend = show.legend, 
    inherit.aes = FALSE,
    params = list(dl = dl, linewidth = dw, ds = ds, ...)
  )
}