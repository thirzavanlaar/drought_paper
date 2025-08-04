
library(dplyr)
library(reshape2)
library(ggplot2)
library(cowplot)
library(RColorBrewer)

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col) / 255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}


return_periods_ssp26 <- tar_read(return_periods_ssp26)
return_periods_ssp45 <- tar_read(return_periods_ssp45)
return_periods_ssp70 <- tar_read(return_periods_ssp70)
return_periods_ssp85 <- tar_read(return_periods_ssp85)
return_periods_ssp26_conversion <- tar_read(return_periods_ssp26_conversion)
return_periods_ssp45_conversion <- tar_read(return_periods_ssp45_conversion)
return_periods_ssp70_conversion <- tar_read(return_periods_ssp70_conversion)
return_periods_ssp85_conversion <- tar_read(return_periods_ssp85_conversion)


datasets <- list(
  "ssp26"=return_periods_ssp26,
  "ssp45"=return_periods_ssp45,
  "ssp70"=return_periods_ssp70,
  "ssp85"=return_periods_ssp85,
  "ssp26_conversion"=return_periods_ssp26_conversion,
  "ssp45_conversion"=return_periods_ssp45_conversion,
  "ssp70_conversion"=return_periods_ssp70_conversion,
  "ssp85_conversion"=return_periods_ssp85_conversion
)

dwd <- tar_read(dwd_return_periods)
max_events <- tar_read(max_events)

### From function ###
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
other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300")

### Prep data ###



med85[is.infinite(med85)] <- NaN
med70[is.infinite(med70)] <- NaN
med45[is.infinite(med45)] <- NaN
med26[is.infinite(med26)] <- NaN
med85_conversion[is.infinite(med85_conversion)] <- NaN
med70_conversion[is.infinite(med70_conversion)] <- NaN
med45_conversion[is.infinite(med45_conversion)] <- NaN
med26_conversion[is.infinite(med26_conversion)] <- NaN


df_alllines <- data.frame(
  med85 = med85,
  med70 = med70,
  med45 = med45,
  med26 = med26,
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
  x = xfut,
  y1 = yfut
)


### New plot ###


pa_new <- ggplot() +
  geom_polygon(data=positions_conversion, aes(x = x, y = y1, fill="range conversion")) +
  geom_line(data=lines_for_plot, aes(x=value, y=return_levels, group=variable, color=variable),na.rm = TRUE) +
  scale_fill_manual(name="legend",
                   values = col2alpha(other_cols[3], 0.5),
                   labels = "range conversion") +
  scale_linetype_manual(name = "legend",
                        values=c("longdash"),
                        labels=c("DWD")) +
  scale_color_manual(name = "legend",
                        values=c("green","green","green","green","green","green","green","green","green"),
                        labels=c("DWD")) +
  # # extras
  geom_vline(xintercept = rp_maxevent, linetype="dashed", color = "grey50", size=0.2) +
  geom_hline(yintercept = maxlevel, linetype="dashed", color = "grey50", size=0.2) +
  geom_point(data=positions_points, aes(x=x, y=y),colour="black",size=2) +
  # # labels and legend
  labs(x = "Return period [year]", y= "") +
  xlim(c(0, 1000)) + 
  ylim(c(0, 250)) +
  guides(fill = guide_legend(position="inside"),
         linetype = guide_legend(position="inside"),
         color = guide_legend(position="inside"))+
  theme_classic() +
  theme(legend.position.inside = c(0.13, 0.8),legend.title=element_blank(), legend.spacing= unit(-0.3,'cm'),
        axis.line.y=element_blank(),axis.text.y = element_blank(),
        #axis.ticks.x = element_blank(),
        plot.tag = element_text(),
        plot.margin=unit(c(0,0,0,0.5), 'cm'))
pa_new



############
### ggplot objects from tar pipeline 
pa <- tar_read(return_periods_plot_all_sims)
pb <- tar_read(scenario_return_periods)
pc <- tar_read(scenario_return_periods_conversion)


#png("_targets/user/figures/all_rp.png",width=30,height=20,units="cm",res=300)
plot_grid(pa, pb, pc,
          labels = 'auto', hjust = -1, vjust = 1,
          align = "hv", axis="l",rel_widths = c(1,1,1), ncol = 3)
#dev.off()