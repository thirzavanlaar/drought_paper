# Figure 1


library(ggplot2)
library(cowplot)
library(RColorBrewer)
#library(ggtext)
library(dplyr)
library(reshape2)
#library(patchwork)


draw_key_polygon3 <- function(data, params, size) {
  lwd <- min(data$size, min(size) / 4)
  
  grid::rectGrob(
    width = grid::unit(0.6, "npc"),
    height = grid::unit(0.6, "npc"),
    gp = grid::gpar(
      col = data$colour,
      fill = alpha(data$fill, data$alpha),
      lty = data$linetype,
      lwd = lwd * .pt,
      linejoin = "mitre"
    ))
}

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

###############
### Panel a ###
###############

obsclim_time <- readRDS("plot_input/obs_min_max.rds")
counterclim_time <- readRDS("plot_input/cf_min_max.rds")
dwdweimean_23 <- readRDS("plot_input/dwd_weighted_mean.rds")


dwd_data_23 <- cbind(1961:2019,dwdweimean_23$value[1:59])
colnames(dwd_data_23) <- c('year', 'dwd')


mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")
x_axis <- 1901:2019

par(mar=c(4.8,5,0.25,0))
#par(mar=c(3,5,0,0))
#par(oma=c(1,1,1,1))
plot(1901:2023,1901:2023,type="n",ylim=c(0,160),xlab="",ylab=expression(paste(italic(D[paw40])," [days/year]")),axes=F,xaxt='n')
#axis(1, labels = F)
#axis(1)
axis(2)

#polygon(c(x_axis, rev(x_axis)), c(counterclim_time$maximum, rev(counterclim_time$minimum)),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
#polygon(c(x_axis, rev(x_axis)), c(obsclim_time$maximum, rev(obsclim_time$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
#lines(1961:2022,dwdweimean,lwd=1.5,col="black",lty=2)
#lines(1961:2023,dwd_data_23$dwd,lwd=1.5,col="black",lty=2)

abline(v=c(2018),lty=2,col='grey50')
text(2018,147,"2018",pos=2,cex=0.9)
points(c(2018),dwd_data_23[which(1961:2021 %in% c(2018)),2],pch=19,col=mycols["orange"])
abline(v=c(2003),lty=2,col='grey50')
text(2003,147,"2003",pos=2,cex=0.9)
points(c(2003),dwd_data_23[which(1961:2021 %in% c(2003)),2],pch=19,col=mycols["orange"])
abline(v=c(1976),lty=2,col='grey50')
text(1976,147,"1976",pos=2,cex=0.9)
points(c(1976),dwd_data_23[which(1961:2021 %in% c(1976)),2],pch=19,col=mycols["orange"])

legend(1900,150,c("range factual","range counterfactual","obs-DWD"),pch=c(15,15,NA),
       col=c(col2alpha(mycols['darkblue'], 0.5),col2alpha(mycols['lightblue'], 0.5),"black"),lty=c(NA,NA,2),lwd = c(NA,NA,2),bty="n",pt.cex = 2,cex=0.8)
pa <- recordPlot()

positions_obs <- data.frame(
  x = c(x_axis[1:119], rev(x_axis[1:119])),
  y1 = c(counterclim_time$maximum[1:119], rev(counterclim_time$minimum[1:119])),
  y2 = c(obsclim_time$maximum[1:119], rev(obsclim_time$minimum[1:119]))
)

positions_points <- data.frame(
  x = c(1976, 2003, 2018),
  y = c(dwd_data_23[which(1961:2021 %in% c(1976, 2003, 2018)),2])
)

blues_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
greens_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300")


pa_new <- ggplot() +
  geom_polygon(data=positions_obs, aes(x = x, y = y1, fill="range counterfactual")) +
  geom_polygon(data=positions_obs, aes(x = x, y = y2, fill="range factual")) +
  geom_line(data=dwd_data_23, aes(x=year, y=dwd, linetype="longdash")) +
  scale_fill_manual(name="legend",
                     values = c(col2alpha(greens_plot[3], 0.5), col2alpha(blues_plot[3], 0.5)),
                     labels = c("range counterfactual","range factual")) +
  scale_linetype_manual(name = "legend",
                       values=c("longdash"),
                       labels=c("DWD")) +
  # extras
  geom_vline(xintercept = positions_points$x, linetype="dashed", color = "grey50", size=0.2) +
  geom_point(data=positions_points, aes(x=x, y=y),colour=other_cols[3],size=2) +
  annotate("text", x=1971, y=150, label="1976") +
  annotate("text", x=1998, y=150, label="2003") +
  annotate("text", x=2013, y=150, label="2018") +
  # labels and legend
  labs(x = "", y= expression(paste(italic(D[paw40])," [days/year]"))) +
  xlim(c(1900, 2019)) +
  guides(fill = guide_legend(position="inside", order=1),
        linetype = guide_legend(position="inside", order=2))+
  theme_classic() +
  theme(legend.position.inside = c(0.18, 0.8),legend.title=element_blank(), legend.spacing= unit(-0.3,'cm'),
        legend.text = element_text(size = 12),
        axis.line.x=element_blank(),axis.text.x = element_blank(),axis.ticks.x = element_blank(),
        plot.tag = element_text(),
        axis.text=element_text(size=12),
        axis.title=element_text(size=12),
        plot.margin=unit(c(0,0,0,0.5), 'cm'))
pa_new
###############
### Panel c ###
###############

attribution_data <- readRDS("plot_input/attribution_weighted_mean.rds")
check <- readRDS("plot_input/attribution_weighted_mean_new.rds")

x_axis <- 1901:2023
mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")

par(mar=c(3,5,0,0))
#par(oma=c(1,1,1,1))
plot(1901:2023,1901:2023,type="n",ylim=c(0,30),xlab="",ylab=expression(paste("Attributed ",italic(D[paw40])," [days/year]")),axes=F,tck = 0.5)
#plot(1901:2023,1901:2023,type="n",ylim=c(0,30),xlab="",ylab="test",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')
polygon(c(x_axis[1:119], rev(x_axis[1:119])), c(attribution_data$max_runmean[1:119], rev(attribution_data$min_runmean[1:119])),lty=0,col = col2alpha(mycols['green'], 0.5))
lines(x_axis[1:122],attribution_data$runmean[1:122],lwd=1.0,col='black',lty=2)
lines(x_axis[118:122],rep(attribution_data$runmean_era5[122],5),lwd=2.0,col="#2B661A")

lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2018))], 123),lty=2,col='grey50')
#print(attribution_data$avg[which(1901:2023 %in% c(2018))])
abline(v=c(2018),lty=2,col='grey50')
points(c(2018),attribution_data$avg[which(1901:2023 %in% c(2018))],pch=19,col=mycols["orange"])
#text(2018,25,"2018",pos=2,cex=0.9)
text(1905,16.0,"18 days",pos=3,cex=0.9)

lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2003))], 123),lty=2,col='grey50')
#print(attribution_data$avg[which(1901:2023 %in% c(2003))])
abline(v=c(2003),lty=2,col='grey50')
points(c(2003),attribution_data$avg[which(1901:2023 %in% c(2003))],pch=19,col=mycols["orange"])
#text(2003,25,"2003",pos=2,cex=0.9)
text(1905,12.6,"15 days",pos=3,cex=0.9) 

lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(1976))], 123),lty=2,col='grey50')
#print(attribution_data$avg[which(1901:2023 %in% c(1976))])
abline(v=c(1976),lty=2,col='grey50')
points(c(1976),attribution_data$avg[which(1901:2023 %in% c(1976))],pch=19,col=mycols["orange"])
#text(1976,25,"1976",pos=2,cex=0.9)
text(1905,4.2,"7 days",pos=3,cex=0.9)

legend(1900,30,c("range factual-counterfactual","5-year running mean","annual mean","20CRv3-ERA5 average 2018-2022"),pch=c(15,NA,NA,NA),
       col=c(col2alpha(mycols['green'], 0.5),"black","grey50","#2B661A"),lty=c(NA,2,1,1),lwd = c(NA,2,2,3),bty="n",pt.cex = 2,cex=0.8)

pc <- recordPlot()  


attribution_data$year <- seq(1901,2023)
attribution_for_plot <- melt(select(attribution_data[1:119,], c(year, avg, runmean)), id="year")

positions <- data.frame(
  x = c(x_axis[1:119], rev(x_axis[1:119])),
  y = c(attribution_data$max_runmean[1:119], rev(attribution_data$min_runmean[1:119]))
)

positions_points <- data.frame(
  x = c(1976, 2003, 2018),
  y = c(attribution_data$avg[which(1901:2023 %in% c(1976, 2003, 2018))])
)

pc_new <- ggplot() +
  geom_polygon(data=positions, aes(x = x, y = y, fill="range factual-counterfactual")) +
  geom_line(data=attribution_for_plot, aes(x=year, y=value, group=variable, color=variable, linetype=variable, size=variable)) +
  scale_fill_manual(name="legend",
                    values = c(col2alpha(other_cols[2], 0.5)),
                    labels = c("range 5-year running mean")) +
  scale_color_manual(name = "legend",
                     values=c("grey50","black"),
                     labels=c("annual mean","5-year running mean")) +
  scale_linetype_manual(name = "legend",
                     values=c("solid", "longdash"),
                     labels=c("annual mean","5-year running mean")) +
  scale_size_manual(name = "legend",
                        values=c(0.5,0.5),
                        labels=c("annual mean","5-year running mean")) +
  # extras
  geom_vline(xintercept = positions_points$x, linetype="dashed", color = "grey50", size=0.2) +
  geom_hline(yintercept = positions_points$y, linetype="dashed", color = "grey50", size=0.2) +
  annotate("text", x=1901, y=17.3, label="18 days") +
  annotate("text", x=1901, y=20.0, label="19 days") + #15 for avg
  annotate("text", x=1901, y=7.9, label="9 days") +
  geom_point(data=positions_points, aes(x=x, y=y),colour=other_cols[3],size=2) +
  # labels and legend
  labs(x = "", y= expression(paste("Attributed ",italic(D[paw40])," [days/year]"))) +
  xlim(c(1900, 2019)) +
  guides(fill = guide_legend(position="inside"),
         colour = guide_legend(position="inside"),
         linetype = guide_legend(position="inside")) +
  #guides(fill = guide_legend(order=1),
  #       pattern = guide_legend(order=2))+
  theme_classic() +
  theme(legend.position.inside = c(0.22, 0.9),legend.title=element_blank(), legend.spacing= unit(-0.3,'cm'),
        legend.text = element_text(size = 12),
        plot.tag = element_text(),
        axis.text=element_text(size=12),
        axis.title=element_text(size=12),
        plot.margin=unit(c(0,0,0,0.5), 'cm'))
pc_new


###############
### Panel b ###
###############

shp_growth_area_mergeddata_obs <- readRDS("plot_input/map_dwd.rds")

colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
legendtitle <- expression(paste(atop(italic(D[paw40])," [days/year]")))
legendtitle_test <- expression(atop(paste("      ", italic(D[paw40]), "        "), "[days/year]"))

pb <- ggplot(shp_growth_area_mergeddata_obs) +
  geom_sf(aes(fill = mean_Dpaw40)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 240),
                    n.breaks = 6,
  #name = expression(paste(atop(italic(D[paw40])," [days/year]")))) +
  #name = expression(paste(italic(D[paw40])," [",days %*% year^-1,"]"))) +
  name = legendtitle_test) +
  #labs(fill = stringr::str_wrap(expression(paste(italic(D[paw40]),"  \n  [days/year]"))),width=20) +
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        #legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        #legend.spacing.y = unit(1, "cm"), 
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                            unit = "cm"))  


###############
### Panel d ###
###############

shp_growth_area_mergeddata_att <- readRDS("plot_input/map_attribution.rds")

colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
#legendtitle <- expression(paste("Attributed", italic(D[paw40]), "[days/year]"))
legendtitle <- expression(paste(atop(italic(D[paw40])," [days/year]")))
legendtitle_test <- expression(atop(paste("Attributed ", italic(D[paw40])), "[days/year]"))

pd <- ggplot(data = shp_growth_area_mergeddata_att)+
  geom_sf(aes(fill = diff), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 40), 
                    n.breaks = 7 ) +
                    #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
                    #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle_test) +
  theme_classic(base_size = 2) + 
  #annotate("text", x=5.2, y=55.5, label="D") +
  #mtext(2, text = "D-2", cex=5) +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                            unit = "cm"))  
pd

###########################
### All panels together ###
###########################

png("_targets/user/figures/figure1.png",width=30,height=20,units="cm",res=300)
plot_grid(pa_new, pb, pc_new, pd,
          labels = 'auto', hjust = -1, vjust = 1,
          align = "hv", axis="l",rel_widths = c(1.2,0.8,1.2,0.8))
dev.off()









