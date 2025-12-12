
calculate_return_periods <- function(dataset, distribution='gamma') {
  print('all again :)')
  return_levels <- seq(1, 365)
  
  if (dim(dataset)[2] > 1) {
    return_periods <- list()
    for (name in colnames(dataset)) {
      fit_params <- fitdist(as.vector(na.omit(dataset[[name]])), distribution)
      if (distribution=='weibull') {
        return_periods[[name]] <-
          1 / (1 - pweibull(return_levels,
                          shape=fit_params$estimate[['shape']],
                          scale=fit_params$estimate[['scale']]))
      } else {
        return_periods[[name]] <-
          1 / (1 - pgamma(return_levels,
                          shape=fit_params$estimate[['shape']],
                          rate=fit_params$estimate[['rate']]))
      }
    }
    fit_params <- fitdist(rowMeans(dataset, na.rm=T), distribution)
    if (distribution=='weibull') {
      return_periods[['all']] <- 
        1 / (1 - pweibull(return_levels,
                        shape=fit_params$estimate[['shape']],
                        scale=fit_params$estimate[['scale']]))
    } else {
      return_periods[['all']] <- 
        1 / (1 - pgamma(return_levels,
                        shape=fit_params$estimate[['shape']],
                        rate=fit_params$estimate[['rate']]))
    }
  } else {
    fit_params <- fitdist(dataset$value, distribution)
    if (distribution=='weibull') {
      return_periods <- 
        1 / (1 - pweibull(return_levels,
                        shape=fit_params$estimate[['shape']],
                        scale=fit_params$estimate[['scale']]))
    } else {
      return_periods <- 
        1 / (1 - pgamma(return_levels,
                        shape=fit_params$estimate[['shape']],
                        rate=fit_params$estimate[['rate']]))
    }
    
  }
  return (return_periods)
}



get_extremes <- function(dwd, cf, obs) {
  
  maxlevel <- max(dwd)
  maxlevelobs <- max(rowMeans(obs, na.rm=T))
  maxlevelcf <- max(rowMeans(cf, na.rm=T))
  return (list('dwd'=maxlevel, 'cf'=maxlevelcf, 'obs'=maxlevelobs))
}

get_return_period_extreme_dwd <- function(dwd, max_events) {
  maxlevel <- max_events[['dwd']]
  rp_maxevent <- dwd[round(maxlevel)]
  
  return(rp_maxevent)
}


plot_return_periods <- function(dwd, cf, obs, max_events, filename) {
  return_levels <- seq(1, 365)
  blues_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
  greens_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
  other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300")
  
  maxlevel <- max_events[['dwd']] # does not appear to be used in the original code
  maxlevelobs <- max_events[['obs']]
  maxlevelcf <- max_events[['cf']]
  
  maxallobs <- apply(do.call(cbind, obs), 1, max)
  minallobs <- apply(do.call(cbind, obs), 1, min)
  maxallcf <- apply(do.call(cbind, cf), 1, max)
  minallcf <- apply(do.call(cbind, cf), 1, min)

  rp_maxevent <- dwd[round(maxlevel)]
  rp_maxeventobs <- obs[['all']][round(maxlevelobs)]
  rp_maxeventcf <- cf[['all']][round(maxlevelcf)]
  
  ycf <- c(return_levels[maxallcf <= 1000], rev(return_levels[minallcf <= 1000]))
  yoc <- c(return_levels[maxallobs <= 1000], rev(return_levels[minallobs <= 1000]))
  xcf <- c(maxallcf[maxallcf <= 1000], rev(minallcf[minallcf <= 1000]))
  xoc <- c(maxallobs[maxallobs <= 1000], rev(minallobs[minallobs <= 1000]))
  
  png(filename=filename, width = 14, height = 10, res = 300, pointsize = 12, units = "cm")
  par(las = 1, mar = c(4, 4, 0.1, 0.2), mgp = c(2.7, 1, 0))
  plot(return_levels, return_levels,
       type = "n", xlim = c(0, 1000), ylim = c(0, 200), xlab = "Return period [year]",
       ylab = expression(paste(italic(D[paw40]), " [", days %*% year^-1, "]")),axes=F
  )
  axis(1)
  axis(2)
  
  polygon(xcf, ycf,
          density = -1,
          col = col2alpha(greens_plot[2], 0.5),
          border = col2alpha(greens_plot[2], 0.5)
  )
  polygon(xoc, yoc,
          density = -1,
          col = col2alpha(blues_plot[3], 0.5),
          border = col2alpha(blues_plot[3], 0.5)
  )
  lines(dwd, return_levels, lwd = 2)
  lines(cf[['all']], return_levels, col = greens_plot[3], lwd = 2)
  lines(obs[['all']], return_levels, col = blues_plot[4], lwd = 2)
  abline(h = maxlevel, lwd = 1, lty = 3)
  abline(v = rp_maxevent, lwd = 1, lty = 3)
  # points on horizontal return level line
  points(cf[['all']][maxlevel], return_levels[maxlevel], pch = 16, col=other_cols[3])
  points(obs[['all']][maxlevel], return_levels[maxlevel], pch = 16, col=other_cols[3])
  
  print('points on horizontal return level line')
  print('obs:')
  print(obs[['all']][maxlevel])
  print('cf:')
  print(cf[['all']][maxlevel])
  
  
  # points on vertical return period line
  rl_obs_maxevent <- which(abs(obs[['all']] - rp_maxevent) == min(abs(obs[['all']] - rp_maxevent)))
  rl_cf_maxevent <- which(abs(cf[['all']] - rp_maxevent) == min(abs(cf[['all']] - rp_maxevent)))
  points(rp_maxevent, rl_obs_maxevent, pch = 16, col=other_cols[2])
  points(rp_maxevent, rl_cf_maxevent, pch = 16, col=other_cols[2])
  points(rp_maxevent, return_levels[maxlevel], pch = 16, col="black")
 
  print('points on vertical return period line')
  print('obs:')
  print(rl_obs_maxevent)
  print('cf:')
  print(rl_cf_maxevent)
  
  # just to be sure also the dwd values
  print('dwd values:')
  print(rp_maxevent)
  print(return_levels[maxlevel])
  
  
  
  # text(280, 158, "2018", col = "navyblue", pos = 2, cex = 0.8)
  # text(870, 140, "2018", col = "red3", pos = 2, cex = 0.8)
  # text(250, 140, delta18, pos = 4, cex = 0.8)
  # text(460, 143, delta18year, pos = 4, cex = 0.8)
  legend("bottomright", c("mean + range factual", "mean + range counterfactual", "DWD", "Values for return period DWD 2018", "Values for return level DWD 2018"),
         bty = "n", lty = c(1, 1, 1, NA, NA),
         col = c(col2alpha(blues_plot[3], 0.5), col2alpha(greens_plot[2], 0.5), "black", other_cols[2], other_cols[3]), pch = c(15, 15, NA, 16, 16), pt.cex = c(2, 2, NA, 1, 1), cex = 0.9
  )
  dev.off()
  
  
  ##################################
  # make a ggplot version
  dwd[is.infinite(dwd)] <- NaN
  cf[['all']][is.infinite(cf[['all']])] <- NaN
  obs[['all']][is.infinite(obs[['all']])] <- NaN
  
  df_alllines <- data.frame(
    dwd = dwd,
    cf = cf[['all']],
    obs = obs[['all']],
    return_levels = return_levels
  )
  lines_for_plot <- melt(df_alllines, id="return_levels")
  
  positions_points_dwd <- data.frame(
    x = c(rp_maxevent),
    y = c(maxlevel) 
  )
  positions_points_rp <- data.frame(
    x = c(rp_maxevent, rp_maxevent),
    y = c(rl_obs_maxevent, rl_cf_maxevent) 
  )
  positions_points_rl <- data.frame(
    x = c(obs[['all']][maxlevel], cf[['all']][maxlevel]),
    y = c(maxlevel, maxlevel) 
  )
  
  positions_obs <- data.frame(
    xoc = c(maxallobs[maxallobs <= 800], rev(minallobs[minallobs <= 800])),
    yoc = c(return_levels[maxallobs <= 800], rev(return_levels[minallobs <= 800]))
  )
  positions_cf <- data.frame(
    xcf = c(maxallcf[maxallcf <= 800], rev(minallcf[minallcf <= 800])),
    ycf = c(return_levels[maxallcf <= 800], rev(return_levels[minallcf <= 800]))
  )
  
  
  ### New plot ###
  pa <- ggplot() +
    geom_polygon(data=positions_cf, aes(x = xcf, y = ycf, fill="range counterfactual")) +
    geom_polygon(data=positions_obs, aes(x = xoc, y = yoc, fill="range factual")) +
    geom_line(data=lines_for_plot, aes(x=value, y=return_levels, group=variable, color=variable),na.rm = TRUE, linewidth=1.5) +
    scale_fill_manual(name="legend",
                      values = c(col2alpha(greens_plot[3], 0.5),col2alpha(blues_plot[3], 0.5)),
                      labels = c("range counterfactual","range factual")) +
    scale_color_manual(name = "legend",
                       values=c("black",greens_plot[3],blues_plot[3]),
                       labels=c("DWD","mean counterfactual","mean factual")) +
    # # extras
    geom_vline(xintercept = rp_maxevent, linetype="dashed", color = "grey50", linewidth=0.2) +
    geom_hline(yintercept = maxlevel, linetype="dashed", color = "grey50", linewidth=0.2) +
    geom_point(data=positions_points_rp, aes(x=x, y=y),colour=c(other_cols[2],other_cols[2]),size=4) +
    geom_point(data=positions_points_rl, aes(x=x, y=y),colour=c(other_cols[1],other_cols[1]),size=4) +
    geom_point(data=positions_points_dwd, aes(x=x, y=y),colour=c("black"),size=4) +
    geom_text(inherit.aes=FALSE, aes(x=0,y=240,label="a"),size=6) +
    # # labels and legend
    labs(x = "Return period [year]", y= expression(paste(italic(D[paw40])," [days/year]"))) +
    xlim(c(0, 800)) + 
    ylim(c(0, 250)) +
    guides(fill = guide_legend(position="inside"),
           color = guide_legend(position="inside"))+
    theme_classic(base_size = 20) +
    theme(legend.position.inside = c(0.69, 0.21),legend.title=element_blank(), legend.spacing= unit(-0.3,'cm'),
          plot.tag = element_text(),
          plot.margin=unit(c(0,0,0,0), 'cm'))
  return(pa)
}

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col) / 255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

plot_scenario_return_periods <- function(datasets, dwd, max_events, filename) {
  # datasets : list with the five different sets of simulations
  # (historical, SSP26, SSP45, SSP70, SSP85).
  return_levels <- seq(1, 365)
  sim_names <- c('one', 'two', 'three', 'four', 'five')
  allhist <- datasets[['historical']][sim_names]
  allssp26 <- datasets[['ssp26']][sim_names]
  allssp45 <- datasets[['ssp45']][sim_names]
  allssp70 <- datasets[['ssp70']][sim_names]
  allssp85 <- datasets[['ssp85']][sim_names]
  obs <- datasets[['obs']]
  maxlevel <- max_events[['dwd']]
  rp_maxevent <- dwd[round(maxlevel)]
  
  maxhist <- apply(do.call(cbind, allhist), 1, max, na.rm=T)
  medhist <- apply(do.call(cbind, allhist), 1, median, na.rm=T)
  meanhist <- apply(do.call(cbind, allhist), 1, mean, na.rm=T)
  minhist <- apply(do.call(cbind, allhist), 1, min, na.rm=T)
  xhist <- c(maxhist[maxhist <= 1000], rev(minhist[minhist <= 1000]))
  maxfut <- apply(
    do.call(cbind, c(allssp26, allssp45, allssp70, allssp85)),
    1, max, na.rm=T)
  med26 <- apply(do.call(cbind, allssp26), 1, median, na.rm=T)
  med45 <- apply(do.call(cbind, allssp45), 1, median, na.rm=T)
  med70 <- apply(do.call(cbind, allssp70), 1, median, na.rm=T)
  med85 <- apply(do.call(cbind, allssp85), 1, median, na.rm=T)
  
  minfut <- apply(
    do.call(cbind, c(allssp26, allssp45, allssp70, allssp85)),
    1, min, na.rm=T)
  xfut <- c(maxfut[maxfut <= 1000], rev(minfut[minfut <= 1000]))
  # xcf <- c(maxallcf, rev(minallcf))
  # 
  yhist <- c(return_levels[maxhist <= 1000], rev(return_levels[minhist <= 1000]))
  yfut <- c(return_levels[maxfut <= 1000], rev(return_levels[minfut <= 1000]))
  
  
  blues_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
  greens_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
  other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300","#804B85")

  png(filename=filename, width = 14, height = 10, res = 300, pointsize = 12, units = "cm")
  par(las = 1, mar = c(4, 4, 0.1, 0.2), mgp = c(2.7, 1, 0))

  plot(return_levels, return_levels, type = "n", xlim = c(0, 1000), ylim = c(0, 250), xlab = "Return period [year]", ylab = expression(paste(italic(D[paw40]), " [", days %*% year^-1, "]")),axes=F)
  axis(1)
  axis(2)
  polygon(xfut, yfut,
          density = -1,
          col = col2alpha(greens_plot[2], 0.5),
          border = col2alpha(greens_plot[2], 0.5)
  )
  polygon(xhist, yhist,
          density = -1,
          col = col2alpha(blues_plot[3], 0.8),
          border = col2alpha(blues_plot[3], 0.8)
  )
  #lines(obs[['all']], return_levels, col = "black", lwd = 2)
  lines(medhist, return_levels, col = blues_plot[4], lwd = 2)
  lines(med26, return_levels, col = other_cols[1], lwd = 2, type="o", pch=15, cex=0.7)
  lines(med45, return_levels, col = other_cols[2], lwd = 2, type="o", pch=16, cex=0.7)
  lines(med70, return_levels, col = other_cols[3], lwd = 2, type="o", pch=17, cex=0.7)
  lines(med85, return_levels, col = other_cols[4], lwd = 2, type="o", pch=18, cex=0.7)
  #lines(dwd, return_levels, col = "black", lwd = 2, type="o", pch=18, cex=0.7)
  
  abline(h = maxlevel, lwd = 1, lty = 3)
  abline(v = rp_maxevent, lwd = 1, lty = 3)
  points(rp_maxevent, maxlevel, pch = 16)
  
  
  rl_hist_maxevent <- which(abs(medhist - rp_maxevent) == min(abs(medhist - rp_maxevent)))
  rp_hist_maxlevel <- medhist[maxlevel]
  points(rp_maxevent, rl_hist_maxevent, pch = 16, col = blues_plot[4])
  points(rp_hist_maxlevel, maxlevel, pch = 16, col = blues_plot[4])
  
  legend("bottomright", c("range SSP126-SSP585", "median SSP126", "median SSP245", "median SSP370", "median SSP585", "median + range historic","2018 values DWD"),
         bty = "n",
         lty = c(NA, 1, 1, 1, 1, 1, NA),
         lwd = c(2,2, 2, 2, 2, 2, 2),
         #type = c(NA, "o", "o", "o", "o", NA),
         #pch = c(NA, 15, 16, 17, 18, NA),
         col = c(col2alpha(greens_plot[2], 0.5), other_cols, col2alpha(blues_plot[3], 0.5),"black"), pch = c(15, 15, 16, 17, 18, 15, 16), pt.cex = c(2, 0.7, 0.7, 0.7, 0.7, 2, 1), cex = 0.8
  )
  dev.off()
  
  #
  rl_hist_maxevent <- which(abs(medhist - rp_maxevent) == min(abs(medhist - rp_maxevent)))
  rl_126_maxevent <- which(abs(med26 - rp_maxevent) == min(abs(med26 - rp_maxevent)))
  rl_245_maxevent <- which(abs(med45 - rp_maxevent) == min(abs(med45 - rp_maxevent)))
  rl_370_maxevent <- which(abs(med70 - rp_maxevent) == min(abs(med70 - rp_maxevent)))
  rl_585_maxevent <- which(abs(med85 - rp_maxevent) == min(abs(med85 - rp_maxevent)))
  
  rp_hist_maxlevel <- medhist[maxlevel]
  rp_126_maxlevel <- med26[maxlevel]
  rp_245_maxlevel <- med45[maxlevel]
  rp_370_maxlevel <- med70[maxlevel]
  rp_585_maxlevel <- med85[maxlevel]
  
  print('print these again:')
  print('points on vertical return period line')
  print('hist:')
  print(rl_hist_maxevent)
  print('126:')
  print(rl_126_maxevent)
  print('245:')
  print(rl_245_maxevent)
  print('370:')
  print(rl_370_maxevent)
  print('585:')
  print(rl_585_maxevent)
  
  print('points on horizontal return level line')
  print('hist:')
  print(rp_hist_maxlevel)
  print('126:')
  print(rp_126_maxlevel)
  print('245:')
  print(rp_245_maxlevel)
  print('370:')
  print(rp_370_maxlevel)
  print('585:')
  print(rp_585_maxlevel)
  
  ##################################
  # make a ggplot version
  med85[is.infinite(med85)] <- NaN
  med70[is.infinite(med70)] <- NaN
  med45[is.infinite(med45)] <- NaN
  med26[is.infinite(med26)] <- NaN
  
  df_alllines <- data.frame(
    medhist = medhist,
    med85 = med85,
    med70 = med70,
    med45 = med45,
    med26 = med26,
    return_levels = return_levels
  )
  lines_for_plot <- melt(df_alllines, id="return_levels")
  
  positions_points_dwd <- data.frame(
    x = rp_maxevent,
    y = maxlevel
  )
  positions_scenarios <- data.frame(
    x = c(maxfut[maxfut <= 800], rev(minfut[minfut <= 800])),
    y1 = c(return_levels[maxfut <= 800], rev(return_levels[minfut <= 800]))
  )
  
  positions_scenarios_hist <- data.frame(
    x = c(maxhist[maxhist <= 800], rev(minhist[minhist <= 800])),
    y1 = c(return_levels[maxhist <= 800], rev(return_levels[minhist <= 800]))
  )
  
  
  positions_points_hist <- data.frame(
    x = c(rp_maxevent,rp_hist_maxlevel),
    y = c(rl_hist_maxevent, maxlevel)
  )
  
  ### New plot ###
  pb <- ggplot() +
    geom_polygon(data=positions_scenarios, aes(x = x, y = y1, fill="range SSP126-SSP585")) +
    geom_polygon(data=positions_scenarios_hist, aes(x = x, y = y1, fill="range historical")) +
    geom_line(data=lines_for_plot, aes(x=value, y=return_levels, group=variable, color=variable, shape=variable),na.rm = TRUE, linewidth=1) +
    geom_point(data=lines_for_plot, aes(x=value, y=return_levels, group=variable,shape=variable, color=variable),na.rm = TRUE, size=3) +
    scale_fill_manual(name="legend",
                      values = c(col2alpha(other_cols[3], 0.5),col2alpha(other_cols[2], 0.5)),
                      labels = c("range historical","range SSP126-SSP585")) +
    # scale_linetype_manual(name = "legend",
    #                       values=c("longdash"),
    #                       labels="something") +
    scale_shape_manual(name = "legend",
                       values=c(NA,8,17,15,18),
                       labels=c("median historical","median SSP585","median SSP370","median SSP245","median SSP126")) +
    scale_color_manual(name = "legend",
                       values=c(other_cols[3:5], greens_plot[6],blues_plot[6]),
                       labels=c("median historical","median SSP585","median SSP370","median SSP245","median SSP126")) +
    # # extras
    geom_vline(xintercept = rp_maxevent, linetype="dashed", color = "grey50", linewidth=0.2) +
    geom_hline(yintercept = maxlevel, linetype="dashed", color = "grey50", linewidth=0.2) +
    geom_point(data=positions_points_dwd, aes(x=x, y=y),colour="black",size=4) +
    geom_point(data=positions_points_hist, aes(x=x, y=y),colour=other_cols[3],size=4) +
    geom_text(inherit.aes=FALSE, aes(x=0,y=240,label="b"),size=6) +
    # # labels and legend
    #labs(x = "Return period [year]", y= "") +
    labs(x = "Return period [year]", y= expression(paste(italic(D[paw40])," [days/year]"))) +
    xlim(c(0, 800)) + 
    ylim(c(0, 250)) +
    guides(fill = guide_legend(position="inside"),
           linetype = guide_legend(position="inside"),
           color = guide_legend(position="inside"),
           shape = guide_legend(position="inside")) +
    theme_classic(base_size = 20) +
    theme(legend.position.inside = c(0.68, 0.24),legend.title=element_blank(), legend.spacing= unit(-0.4,'cm'),
          legend.background = element_rect(fill='transparent'),
          #axis.line.y=element_blank(),axis.text.y = element_blank(),axis.ticks.y = element_blank(),
          plot.tag = element_text(),
          plot.margin=unit(c(0,0,0,0), 'cm'))
  return(pb)
}

#legend.background = element_rect(fill='transparent'), #transparent legend bg
#legend.box.background = element_rect(fill='transparent') #transparent legend panel


plot_scenario_return_periods_conversion <- function(datasets, dwd, max_events, filename) {
  # datasets : list with the five different sets of simulations
  # (historical, SSP26, SSP45, SSP70, SSP85).
  maxlevel <- max_events[['dwd']]
  rp_maxevent <- dwd[round(maxlevel)]
  
  return_levels <- seq(1, 365)
  sim_names <- c('one', 'two', 'three', 'four', 'five')

  allssp26 <- datasets[['ssp26']][sim_names]
  allssp45 <- datasets[['ssp45']][sim_names]
  allssp70 <- datasets[['ssp70']][sim_names]
  allssp85 <- datasets[['ssp85']][sim_names]
  allssp26_conversion <- datasets[['ssp26_conversion']][sim_names]
  allssp45_conversion <- datasets[['ssp45_conversion']][sim_names]
  allssp70_conversion <- datasets[['ssp70_conversion']][sim_names]
  allssp85_conversion <- datasets[['ssp85_conversion']][sim_names]
  
  med26 <- apply(do.call(cbind, allssp26), 1, median, na.rm=T)
  med45 <- apply(do.call(cbind, allssp45), 1, median, na.rm=T)
  med70 <- apply(do.call(cbind, allssp70), 1, median, na.rm=T)
  med85 <- apply(do.call(cbind, allssp85), 1, median, na.rm=T)
  med26_conversion <- apply(do.call(cbind, allssp26_conversion), 1, median, na.rm=T)
  med45_conversion <- apply(do.call(cbind, allssp45_conversion), 1, median, na.rm=T)
  med70_conversion <- apply(do.call(cbind, allssp70_conversion), 1, median, na.rm=T)
  med85_conversion <- apply(do.call(cbind, allssp85_conversion), 1, median, na.rm=T)
 
  maxfut <- apply(
    do.call(cbind, c(allssp26_conversion, allssp45_conversion, allssp70_conversion, allssp85_conversion)),
    1, max, na.rm=T)
  minfut <- apply(
    do.call(cbind, c(allssp26_conversion, allssp45_conversion, allssp70_conversion, allssp85_conversion)),
    1, min, na.rm=T)
  xfut <- c(maxfut[maxfut <= 1000], rev(minfut[minfut <= 1000]))
  yfut <- c(return_levels[maxfut <= 1000], rev(return_levels[minfut <= 1000]))
  
  
  
  
  blues_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
  greens_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
  other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300","#804B85","#9D5E23")
  
  png(filename=filename, width = 14, height = 10, res = 300, pointsize = 12, units = "cm")
  par(las = 1, mar = c(4, 4, 0.1, 0.2), mgp = c(2.7, 1, 0))
  
  plot(return_levels, return_levels, type = "n", xlim = c(0, 1000), ylim = c(0, 250), xlab = "Return period [year]", ylab = expression(paste(italic(D[paw40]), " [", days %*% year^-1, "]")),axes=F)
  axis(1)
  axis(2)
  polygon(xfut, yfut,
          density = -1,
          col = col2alpha(greens_plot[2], 0.5),
          border = col2alpha(greens_plot[2], 0.5)
  )
  
  
  #lines(obs[['all']], return_levels, col = "black", lwd = 2)
  lines(med85, return_levels, col = col2alpha(other_cols[4], 0.3), lwd = 2, type="o", pch=18, cex=0.7)
  lines(med70, return_levels, col = col2alpha(other_cols[3], 0.3), lwd = 2, type="o", pch=17, cex=0.7)
  lines(med45, return_levels, col = col2alpha(other_cols[2], 0.3), lwd = 2, type="o", pch=16, cex=0.7)
  lines(med26, return_levels, col = col2alpha(other_cols[1], 0.3), lwd = 2, type="o", pch=15, cex=0.7)
  
  
  lines(med85_conversion, return_levels, col = other_cols[4], lwd = 2, lty=2, type="o", pch=18, cex=0.7)
  lines(med70_conversion, return_levels, col = other_cols[3], lwd = 2, lty=2, type="o", pch=17, cex=0.7)
  lines(med45_conversion, return_levels, col = other_cols[2], lwd = 2, lty=2, type="o", pch=16, cex=0.7)
  lines(med26_conversion, return_levels, col = other_cols[1], lwd = 2, lty=2, type="o", pch=15, cex=0.7)
  

  abline(h = maxlevel, lwd = 1, lty = 3)
  abline(v = rp_maxevent, lwd = 1, lty = 3)
  points(rp_maxevent, maxlevel, pch = 16)
  
  legend("bottomright", c("SSP126", "SSP245", "SSP370", "SSP585", "2018 values DWD"),
         bty = "n",
         lty = c(1, 1, 1, 1, NA),
         lwd = c(2,2, 2, 2, 2),
         #type = c(NA, "o", "o", "o", "o", NA),
         #pch = c(NA, 15, 16, 17, 18, NA),
         col = c(other_cols, "black"), pch = c(15, 16, 17, 18, 16), pt.cex = c(0.7, 0.7, 0.7, 0.7, 1), cex = 0.8
  )
  dev.off()
  
  #
  rl_126_maxevent <- which(abs(med26_conversion - rp_maxevent) == min(abs(med26_conversion - rp_maxevent)))
  rl_245_maxevent <- which(abs(med45_conversion - rp_maxevent) == min(abs(med45_conversion - rp_maxevent)))
  rl_370_maxevent <- which(abs(med70_conversion - rp_maxevent) == min(abs(med70_conversion - rp_maxevent)))
  rl_585_maxevent <- which(abs(med85_conversion - rp_maxevent) == min(abs(med85_conversion - rp_maxevent)))

  rp_126_maxlevel <- med26_conversion[maxlevel]
  rp_245_maxlevel <- med45_conversion[maxlevel]
  rp_370_maxlevel <- med70_conversion[maxlevel]
  rp_585_maxlevel <- med85_conversion[maxlevel]

  
  print('points on vertical return period line - conversion')
  print('126:')
  print(rl_126_maxevent)
  print('245:')
  print(rl_245_maxevent)
  print('370:')
  print(rl_370_maxevent)
  print('585:')
  print(rl_585_maxevent)

  print('points on horizontal return level line - conversion')
  print('126:')
  print(rp_126_maxlevel)
  print('245:')
  print(rp_245_maxlevel)
  print('370:')
  print(rp_370_maxlevel)
  print('585:')
  print(rp_585_maxlevel)
  
  
  ##################################
  # make a ggplot version
  med85[is.infinite(med85)] <- NaN
  med70[is.infinite(med70)] <- NaN
  med45[is.infinite(med45)] <- NaN
  med26[is.infinite(med26)] <- NaN
  med85_conversion[is.infinite(med85_conversion)] <- NaN
  med70_conversion[is.infinite(med70_conversion)] <- NaN
  med45_conversion[is.infinite(med45_conversion)] <- NaN
  med26_conversion[is.infinite(med26_conversion)] <- NaN
  
  
  df_alllines <- data.frame(
    #med85 = med85,
    #med70 = med70,
    #med45 = med45,
    #med26 = med26,
    med85_conversion = med85_conversion,
    med70_conversion = med70_conversion,
    med45_conversion = med45_conversion,
    med26_conversion = med26_conversion,
    return_levels = return_levels
  )
  lines_for_plot <- melt(df_alllines, id="return_levels")
  
  positions_points <- data.frame(
    x = rp_maxevent,
    y = maxlevel
  )
  
  positions_conversion <- data.frame(
    x = c(maxfut[maxfut <= 800], rev(minfut[minfut <= 800])),
    y1 = c(return_levels[maxfut <= 800], rev(return_levels[minfut <= 800]))
  )
  
  ### New plot ###
  pc <- ggplot() +
    geom_polygon(data=positions_conversion, aes(x = x, y = y1, fill="range conversion")) +
    geom_line(data=lines_for_plot, aes(x=value, y=return_levels, group=variable, color=variable),na.rm = TRUE, linewidth=1, linetype="longdash") +
    geom_point(data=lines_for_plot, aes(x=value, y=return_levels, group=variable,shape=variable, color=variable),na.rm = TRUE, size=3) +
    scale_fill_manual(name="legend",
                      values = col2alpha(other_cols[1], 0.5),
                      labels = "range conversion") +
    scale_shape_manual(name = "legend",
                       values=c(8,17,15,18),
                       labels=c("median SSP585 conversion","median SSP370 conversion","median SSP245 conversion","median SSP126 conversion")) +
    scale_color_manual(name = "legend",
                       values=c(other_cols[4:5], greens_plot[6],blues_plot[6]),
                       labels=c("median SSP585 conversion","median SSP370 conversion","median SSP245 conversion","median SSP126 conversion")) +
    # # extras
    geom_vline(xintercept = rp_maxevent, linetype="dashed", color = "grey50", linewidth=0.2) +
    geom_hline(yintercept = maxlevel, linetype="dashed", color = "grey50", linewidth=0.2) +
    geom_point(data=positions_points, aes(x=x, y=y),colour="black",size=4) +
    geom_text(inherit.aes=FALSE, aes(x=0,y=240,label="c"),size=6) +
    # # labels and legend
    #labs(x = "Return period [year]", y= NULL) +
    labs(x = "Return period [year]", y= expression(paste(italic(D[paw40])," [days/year]"))) +
    xlim(c(0, 800)) + 
    ylim(c(0, 250)) +
    guides(fill = guide_legend(position="inside"),
           linetype = guide_legend(position="inside"),
           color = guide_legend(position="inside"),
           shape = guide_legend(position="inside")) +
    theme_classic(base_size = 20) +
    theme(legend.position.inside = c(0.65, 0.21),legend.title=element_blank(), legend.spacing= unit(-0.4,'cm'),
          legend.background = element_rect(fill='transparent'),
          #axis.line.y=element_blank(),axis.text.y = element_blank(),axis.ticks.y = element_blank(),
          #axis.ticks.length.y = unit(0, "mm"),
          plot.tag = element_text("c"),
          plot.margin=unit(c(0,0,0,0.5), 'cm'))
  return(pc)
}



get_values_inidividual_models <- function(datasets, dwd, max_events) {
  # datasets : list with the five different sets of simulations
  # (historical, SSP26, SSP45, SSP70, SSP85).
  return_levels <- seq(1, 365)
  sim_names <- c('one', 'two', 'three', 'four', 'five')
  allhist <- datasets[['historical']][sim_names]
  allssp26 <- datasets[['ssp26']][sim_names]
  allssp45 <- datasets[['ssp45']][sim_names]
  allssp70 <- datasets[['ssp70']][sim_names]
  allssp85 <- datasets[['ssp85']][sim_names]
  maxlevel <- max_events[['dwd']]
  rp_maxevent <- dwd[round(maxlevel)]
  
  print('values for hist:')
  for (i in seq(1,length(allhist))) {
    print(i)
    rl_maxevent <- which(abs(allhist[[i]] - rp_maxevent) == min(abs(allhist[[i]] - rp_maxevent)))
    rp_maxlevel <- allhist[[i]][maxlevel]
    print(rl_maxevent)
    print(rp_maxlevel)
    }
  
  print('values for ssp126:')
  for (i in seq(1,length(allssp26))) {
    print(i)
    rl_maxevent <- which(abs(allssp26[[i]] - rp_maxevent) == min(abs(allssp26[[i]] - rp_maxevent)))
    rp_maxlevel <- allssp26[[i]][maxlevel]
    print(rl_maxevent)
    print(rp_maxlevel)
  }
  
  print('values for ssp245:')
  for (i in seq(1,length(allssp45))) {
    print(i)
    rl_maxevent <- which(abs(allssp45[[i]] - rp_maxevent) == min(abs(allssp45[[i]] - rp_maxevent)))
    rp_maxlevel <- allssp45[[i]][maxlevel]
    print(rl_maxevent)
    print(rp_maxlevel)
  }
  
  print('values for ssp370:')
  for (i in seq(1,length(allssp70))) {
    print(i)
    rl_maxevent <- which(abs(allssp70[[i]] - rp_maxevent) == min(abs(allssp70[[i]] - rp_maxevent)))
    rp_maxlevel <- allssp70[[i]][maxlevel]
    print(rl_maxevent)
    print(rp_maxlevel)
  }
  
  print('values for ssp585:')
  for (i in seq(1,length(allssp85))) {
    print(i)
    rl_maxevent <- which(abs(allssp85[[i]] - rp_maxevent) == min(abs(allssp85[[i]] - rp_maxevent)))
    rp_maxlevel <- allssp85[[i]][maxlevel]
    print(rl_maxevent)
    print(rp_maxlevel)
  }
  
  
  
}

