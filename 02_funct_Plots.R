# 02_funct_Plots.R
# Plotting function (base R).

cbPalette <- c("#999999", "#E69F00", "#56B4E9",
               "#009E73", "#F0E442", "#0072B2",
               "#D55E00", "#CC79A7")

# plot_scatter: scatter plot of y against x with the least squares line.
#   col can be one color, or one color per point.
plot_scatter <- function(x, y, xlab, ylab, main = "", col = cbPalette[6]) {
  plot(x, y, pch = 19, col = col, xlab = xlab, ylab = ylab, main = main)
  mod <- lm(y ~ x)
  abline(a = mod[["coefficients"]][1], b = mod[["coefficients"]][2], lwd = 2)
}
