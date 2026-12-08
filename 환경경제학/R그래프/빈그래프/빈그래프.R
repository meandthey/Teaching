draw_blank_grid <- function(x_max = 20, y_max = 20) {
  stopifnot(length(x_max) == 1L, length(y_max) == 1L,
            is.finite(x_max), is.finite(y_max), x_max > 0, y_max > 0)
  
  x_ticks <- seq(0, x_max, by = 1)
  y_ticks <- seq(0, y_max, by = 1)
  
  old_par <- par(mar = c(4, 4, 1, 1), mgp = c(2.5, 0.6, 0),
                 tcl = -0.25)
  on.exit(par(old_par), add = TRUE)
  
  plot(NA_real_, NA_real_, type = "n",
       xlim = c(0, x_max), ylim = c(0, y_max),
       xaxs = "i", yaxs = "i", axes = FALSE, ann = FALSE)
  abline(v = x_ticks, h = y_ticks, col = "#E8E8E8")
  axis(1, at = x_ticks, col = "#B0B0B0", cex.axis = 0.8,
       gap.axis = -1)
  axis(2, at = y_ticks, las = 1, col = "#B0B0B0", cex.axis = 0.8,
       gap.axis = -1)
  box(col = "#B0B0B0")
  title(xlab = "Quantity (Q)", ylab = "Price (P)")
}

draw_blank_grid()

# Save as PNG if needed:
# png("blank_grid.png", width = 1800, height = 1800, res = 300, bg = "white")
# draw_blank_grid()
# dev.off()
