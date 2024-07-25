

calculate_return_periods <- function(dataset) {
  
  return_levels <- seq(1, 365)
  
  if (dim(dataset)[2] > 1) {
    return_periods <- list()
    for (name in colnames(dataset)) {
      fit_params <- fitdist(as.vector(na.omit(dataset[[name]])), 'gamma')
      return_periods[[name]] <-
        1 / (1 - pgamma(return_levels,
                        shape=fit_params$estimate[['shape']],
                        rate=fit_params$estimate[['rate']]))
    }
    fit_params <- fitdist(rowMeans(dataset, na.rm=T), 'gamma')
    return_periods[['all']] <- 
      1 / (1 - pgamma(return_levels,
                      shape=fit_params$estimate[['shape']],
                      rate=fit_params$estimate[['rate']]))
  } else {
    fit_params <- fitdist(dataset$value, 'gamma')
    return_periods <- 
      1 / (1 - pgamma(return_levels,
                      shape=fit_params$estimate[['shape']],
                      rate=fit_params$estimate[['rate']]))
  }
  return (return_periods)
}

get_extremes <- function(dwd, cf, obs) {
  
  maxlevel <- max(dwd)
  maxlevelobs <- max(rowMeans(obs, na.rm=T))
  maxlevelcf <- max(rowMeans(cf, na.rm=T))
  return (list('dwd'=maxlevel, 'cf'=maxlevelcf, 'obs'=maxlevelobs))
}


plot_return_periods <- function(dwd, cf, obs, max_events, filename) {
  
  return_levels <- seq(1, 365)
  cols <- c("#1f77b4", "#ff7f0e")
  
  maxlevel <- max_events[['dwd']] # does not appear to be used in the original code
  maxlevelobs <- max_events[['obs']]
  maxlevelcf <- max_events[['cf']]
  
  maxallobs <- apply(do.call(cbind, obs), 1, max)
  minallobs <- apply(do.call(cbind, obs), 1, min)
  maxallcf <- apply(do.call(cbind, cf), 1, max)
  minallcf <- apply(do.call(cbind, cf), 1, min)

  rp_maxeventobs <- obs[['all']][round(maxlevelobs)]
  rp_maxeventcf <- cf[['all']][round(maxlevelcf)]
  
  ycf <- c(return_levels[maxallcf <= 1000], rev(return_levels[minallcf <= 1000]))
  yoc <- c(return_levels[maxallobs <= 1000], rev(return_levels[minallobs <= 1000]))
  xcf <- c(maxallcf[maxallcf <= 1000], rev(minallcf[minallcf <= 1000]))
  xoc <- c(maxallobs[maxallobs <= 1000], rev(minallobs[minallobs <= 1000]))
  # round(maxlevelobs - maxlevelcf, digits = 0)
  # round(rp_maxeventcf - rp_maxeventobs, digits = 0)
  
  png(filename = filename)
  par(las = 1, mar = c(4, 4, 0.1, 0.2), mgp = c(2.7, 1, 0))
  plot(return_levels, return_levels,
       type = "n", xlim = c(0, 1000), ylim = c(0, 200), xlab = "return period [year]",
       ylab = expression(paste(italic(D[paw40]), " [", days %*% year^-1, "]"))
  )
  polygon(xcf, ycf,
          density = -1,
          col = col2alpha(cols[2], 0.5),
          border = col2alpha(cols[2], 0.5)
  )
  polygon(xoc, yoc,
          density = -1,
          col = col2alpha(cols[1], 0.5),
          border = col2alpha(cols[1], 0.5)
  )
  lines(dwd, return_levels, lwd = 2)
  lines(cf[['all']], return_levels, col = cols[2], lwd = 2)
  lines(obs[['all']], return_levels, col = cols[1], lwd = 2)
  abline(h = maxlevelobs, lwd = 1, lty = 3)
  abline(v = rp_maxeventobs, lwd = 1, lty = 3)
  abline(h = maxlevelcf, lwd = 1, lty = 3)
  abline(v = rp_maxeventcf, lwd = 1, lty = 3)
  points(rp_maxeventobs, maxlevelobs, pch = 16)
  points(rp_maxeventcf, maxlevelcf, pch = 16)
  # text(280, 158, "2018", col = "navyblue", pos = 2, cex = 0.8)
  # text(870, 140, "2018", col = "red3", pos = 2, cex = 0.8)
  # text(250, 140, delta18, pos = 4, cex = 0.8)
  # text(460, 143, delta18year, pos = 4, cex = 0.8)
  legend("bottomright", c("mean+range factual", "mean+range counterfactual", "observed DWD 1961-2022"),
         bty = "n", lty = c(1, 1, 1),
         col = c(col2alpha(cols[1], 0.5), col2alpha(cols[2], 0.5), "black"), pch = c(15, 15, NA), pt.cex = 2, cex = 0.9
  )
  dev.off()

}

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col) / 255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}