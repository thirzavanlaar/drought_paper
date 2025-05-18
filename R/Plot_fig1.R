# Figure 1


library(ggplot2)
#library(cowplot)
library(RColorBrewer)
library(ggtext)
library(dplyr)
library(reshape2)
library(patchwork)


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


dwd_data_23 <- cbind(1961:2023,dwdweimean_23)
colnames(dwd_data_23) <- c('year', 'dwd')


mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")
x_axis <- 1901:2023

par(mar=c(4.8,5,0.25,0))
#par(mar=c(3,5,0,0))
#par(oma=c(1,1,1,1))
plot(1901:2023,1901:2023,type="n",ylim=c(0,160),xlab="",ylab=expression(paste(italic(D[paw40])," [days/year]")),axes=F,xaxt='n')
#axis(1, labels = F)
#axis(1)
axis(2)

polygon(c(x_axis, rev(x_axis)), c(counterclim_time$maximum, rev(counterclim_time$minimum)),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
polygon(c(x_axis, rev(x_axis)), c(obsclim_time$maximum, rev(obsclim_time$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
#lines(1961:2022,dwdweimean,lwd=1.5,col="black",lty=2)
lines(1961:2023,dwd_data_23$dwd,lwd=1.5,col="black",lty=2)

abline(v=c(2018),lty=2,col='grey50')
text(2018,147,"2018",pos=2,cex=0.9)
points(c(2018),dwd_data_23[which(1961:2021 %in% c(2018)),2],pch=19,col=mycols["orange"])
abline(v=c(2003),lty=2,col='grey50')
text(2003,147,"2003",pos=2,cex=0.9)
points(c(2003),dwd_data_23[which(1961:2021 %in% c(2003)),2],pch=19,col=mycols["orange"])
abline(v=c(1976),lty=2,col='grey50')
text(1976,147,"1976",pos=2,cex=0.9)
points(c(1976),dwd_data_23[which(1961:2021 %in% c(1976)),2],pch=19,col=mycols["orange"])

legend(1900,150,c("range obsclim","range counterclim","obs-DWD"),pch=c(15,15,NA),
       col=c(col2alpha(mycols['darkblue'], 0.5),col2alpha(mycols['lightblue'], 0.5),"black"),lty=c(NA,NA,2),lwd = c(NA,NA,2),bty="n",pt.cex = 2,cex=0.8)
pa <- recordPlot()

positions_obs <- data.frame(
  x = c(x_axis, rev(x_axis)),
  y1 = c(counterclim_time$maximum, rev(counterclim_time$minimum)),
  y2 = c(obsclim_time$maximum, rev(obsclim_time$minimum))
)
positions_points <- data.frame(
  x = c(1976, 2003, 2018),
  y = c(dwd_data_23$dwd[which(1961:2021 %in% c(1976, 2003, 2018))])
)

pa_new <- ggplot() +
  geom_polygon(data=positions_obs, aes(x = x, y = y1, fill="range counterclim")) +
  geom_polygon(data=positions_obs, aes(x = x, y = y2, fill="range obsclim")) +
  geom_line(data=dwd_data_23, aes(x=year, y=dwd, linetype="longdash")) +
  scale_fill_manual(name="legend",
                     values = c(col2alpha(mycols['lightblue'], 0.5), col2alpha(mycols['darkblue'], 0.5)),
                     labels = c("range counterclim","range obslim")) +
  # scale_color_manual(name = "legend",
  #                    values=c("grey50","black"),
  #                    labels=c("annual mean","5-year running mean")) +
  scale_linetype_manual(name = "legend",
                       values=c("longdash"),
                       labels=c("obs-DWD")) +
  # scale_size_manual(name = "legend",
  #                   values=c(0.5,1),
  #                   labels=c("annual mean","5-year running mean")) +
  # extras
  geom_vline(xintercept = positions_points$x, linetype="dashed", color = "grey50", size=0.2) +
  # geom_hline(yintercept = positions_points$y, linetype="dashed", color = "grey50", size=0.2) +
  # annotate("text", x=1910, y=20, label="18 days") +
  # annotate("text", x=1910, y=17, label="15 days") +
  # annotate("text", x=1910, y=9, label="7 days") +
  geom_point(data=positions_points, aes(x=x, y=y),colour=mycols["orange"],size=2) +
  # # labels and legend
  labs(x = "", y= expression(paste(italic(D[paw40])," [days/year]")), tag="A") +
  # #theme(legend.position="inside",legend.position.inside = c(0.2, 0.8)) +
  # #theme(legend.position = c(0.2, 0.8), legend.background = element_rect(fill = "white")) +
  guides(fill = guide_legend(position="inside"),
        linetype = guide_legend(position="inside"))+
  theme_classic() +
  theme(legend.position.inside = c(0.2, 0.8),legend.title=element_blank(), legend.spacing= unit(-0.3,'cm'),axis.line.x=element_blank(),
        plot.tag = element_text())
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
print(attribution_data$avg[which(1901:2023 %in% c(2018))])
abline(v=c(2018),lty=2,col='grey50')
points(c(2018),attribution_data$avg[which(1901:2023 %in% c(2018))],pch=19,col=mycols["orange"])
#text(2018,25,"2018",pos=2,cex=0.9)
text(1905,16.0,"18 days",pos=3,cex=0.9)

lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2003))], 123),lty=2,col='grey50')
print(attribution_data$avg[which(1901:2023 %in% c(2003))])
abline(v=c(2003),lty=2,col='grey50')
points(c(2003),attribution_data$avg[which(1901:2023 %in% c(2003))],pch=19,col=mycols["orange"])
#text(2003,25,"2003",pos=2,cex=0.9)
text(1905,12.6,"15 days",pos=3,cex=0.9) 

lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(1976))], 123),lty=2,col='grey50')
print(attribution_data$avg[which(1901:2023 %in% c(1976))])
abline(v=c(1976),lty=2,col='grey50')
points(c(1976),attribution_data$avg[which(1901:2023 %in% c(1976))],pch=19,col=mycols["orange"])
#text(1976,25,"1976",pos=2,cex=0.9)
text(1905,4.2,"7 days",pos=3,cex=0.9)

legend(1900,30,c("range obsclim-counterclim","5-year running mean","annual mean","20CRv3-ERA5 average 2018-2022"),pch=c(15,NA,NA,NA),
       col=c(col2alpha(mycols['green'], 0.5),"black","grey50","#2B661A"),lty=c(NA,2,1,1),lwd = c(NA,2,2,3),bty="n",pt.cex = 2,cex=0.8)

pc <- recordPlot()  


attribution_data$year <- seq(1901,2023)
attribution_for_plot <- melt(select(attribution_data, c(year, avg, runmean)), id="year")



positions <- data.frame(
  x = c(x_axis[1:119], rev(x_axis[1:119])),
  y = c(attribution_data$max_runmean[1:119], rev(attribution_data$min_runmean[1:119]))
)

positions_points <- data.frame(
  x = c(1976, 2003, 2018),
  y = c(attribution_data$avg[which(1901:2023 %in% c(1976, 2003, 2018))])
)



pc_new <- ggplot() +
  geom_polygon(data=positions, aes(x = x, y = y, fill="range obsclim-counterclim")) +
  geom_line(data=attribution_for_plot, aes(x=year, y=value, group=variable, color=variable, linetype=variable, size=variable)) +
  scale_fill_manual(name="legend",
                    values = c(col2alpha(mycols['green'], 0.5)),
                    labels = c("range obsclim-counterclim")) +
  scale_color_manual(name = "legend",
                     values=c("grey50","black"),
                     labels=c("annual mean","5-year running mean")) +
  scale_linetype_manual(name = "legend",
                     values=c("solid", "longdash"),
                     labels=c("annual mean","5-year running mean")) +
  scale_size_manual(name = "legend",
                        values=c(0.5,1),
                        labels=c("annual mean","5-year running mean")) +
  # extras
  geom_vline(xintercept = positions_points$x, linetype="dashed", color = "grey50", size=0.2) +
  geom_hline(yintercept = positions_points$y, linetype="dashed", color = "grey50", size=0.2) +
  annotate("text", x=1910, y=20, label="18 days") +
  annotate("text", x=1910, y=17, label="15 days") +
  annotate("text", x=1910, y=9, label="7 days") +
  geom_point(data=positions_points, aes(x=x, y=y),colour=mycols["orange"],size=2) +
  # labels and legend
  labs(x = "", y= expression(paste("Attributed ",italic(D[paw40])," [days/year]")), tag="C") +
  #theme(legend.position="inside",legend.position.inside = c(0.2, 0.8)) +
  #theme(legend.position = c(0.2, 0.8), legend.background = element_rect(fill = "white")) +
  guides(colour = guide_legend(position="inside"),
         fill = guide_legend(position="inside"),
         linetype = guide_legend(position="inside"))+
  theme_classic() +
  theme(legend.position.inside = c(0.2, 0.8),legend.title=element_blank(), legend.spacing= unit(-0.3,'cm'),
        plot.tag = element_text())
pc_new


###############
### Panel b ###
###############

shp_growth_area_mergeddata_obs <- readRDS("plot_input/map_dwd.rds")

colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
legendtitle <- expression(paste(atop(italic(D[paw40])," [days/year]")))


pb <- ggplot(shp_growth_area_mergeddata_obs) +
  geom_sf(aes(fill = mean_Dpaw40)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 240),
                    n.breaks = 6,
  #name = expression(paste(atop(italic(D[paw40])," [days/year]")))) +
  #name = expression(paste(italic(D[paw40])," [",days %*% year^-1,"]"))) +
  name = legendtitle) +
  #labs(fill = stringr::str_wrap(expression(paste(italic(D[paw40]),"  \n  [days/year]"))),width=20) +
  annotate("text", x=5.0, y=55.5, label="B") +
  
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
                             b = 2,  # Bottom margin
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
  annotate("text", x=5.2, y=55.5, label="D") +
  mtext(2, text = "D-2", cex=5) +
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
                             b = 1,  # Bottom margin
                             l = 0,  # Left margin
                            unit = "cm"))  
pd



mtext(2, text = expression(" "^14*C*"-glyphosate line1"), line = 3)

mtext(2, text = "line2", line = 2)

###########################
### All panels together ###
###########################

#final_figure <- plot_grid(pa, pb, pc, pd,
#                          labels = 'AUTO',
#                          hjust = 0, vjust = 1, 
#                          align = "h",
#                          rel_widths = c(1.3,0.7,1.3,0.7),
#                          rel_heights = c(4,4,7,7))
#cowplot::save_plot("_targets/user/figures/figure1.png", final_figure, base_height = 7.8, base_width = 11)


#png("_targets/user/figures/figure1.png",width=30,height=20,units="cm",res=300)
#plot_grid(pa, pb, pc, pd,
#          labels = 'AUTO',
#          hjust = 0, vjust = 1, rel_widths = c(1.3,0.7,1.3,0.7))
#dev.off()




###########################
### All panels together ###
###########################



p_total <- pa_new + patchwork::plot_spacer() + pc_new + pb + patchwork::plot_spacer() + pd + patchwork::plot_layout(nrow = 3, 
                                                                                         byrow = FALSE)
                                                                                         #heights= c(5, -1.4, 5, 5, -1.4, 5),
                                                                                         #widths = c(17, 17, 17, 4, 4, 4))


p_total[[1]] = p_total[[1]] + theme(axis.text.x = element_blank(),
                                        axis.ticks.x = element_blank(),
                                        axis.title.x = element_blank() )

#p_total + patchwork::plot_annotation(tag_levels = "a")
p_total

############################
# best one so far:
(pa_new + theme(plot.margin = unit(c(0,30,0,0), "pt")) + pb + theme(plot.margin = unit(c(0,30,0,0), "pt"))) /
  (pc_new + theme(plot.margin = unit(c(0,0,0,30), "pt")) + pd + theme(plot.margin = unit(c(0,0,0,30), "pt")))


##########

# try from here:
pa_new2 <- pa_new + theme(axis.text.x = element_blank(),
                          axis.ticks.x = element_blank(),
                          axis.title.x = element_blank() )


p_total <- (pa_new2 + theme(plot.margin = unit(c(0,30,0,0), "pt")) + pb + theme(plot.margin = unit(c(0,30,0,0), "pt"))) /
  (pc_new + theme(plot.margin = unit(c(0,0,0,30), "pt")) + pd + theme(plot.margin = unit(c(0,0,0,30), "pt")))

#p_total + patchwork::plot_annotation(tag_levels = "a")
p_total


#############################

layout1 <- c(
  patchwork::area(t = 1, l = 1, b = 1, r = 2),
  patchwork::area(t = 2, l = 1, b = 2, r = 2)
)

pa_new + pc_new 
patchwork::plot_layout(design = layout1, byrow=FALSE)


layout <- c(
  patchwork::area(1, 1, 1, 2),
  patchwork::area(2, 1, 2, 2),
  patchwork::area(1, 4),
  patchwork::area(2, 4)
)

pa_new + pc_new + pb + pd
  patchwork::plot_layout(design = layout, byrow=FALSE)


  
  
  patchwork3 <- (pa_new+pb + plot_layout(widths = c(2, 1)))/(pc_new + pd) + plot_layout(widths=c(2,1))
  
################


