col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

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



####
# read data

results_conversion <- read.table("data/results_conversion_scenarios.csv",sep=",",header=T)
results_conversion <- results_conversion[results_conversion$scenario!="fast_pine_dpaw0_4",]
results_conversion <- results_conversion[results_conversion$scenario!="fast_pine_nfk10_4",]
results_conversion <- results_conversion[results_conversion$scenario!="slow_pine_withoutage_4",]

results_combination <- read.table("data/results_combination_conversion.csv",sep=",",header=T)

dwd_original <- results_conversion$avg_dpaw40[results_conversion$scenario=="dwd_23_corrected"]
slow_spruce <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("slow_spruce", results_conversion$scenario, fixed=TRUE))])
fast_spruce <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("fast_spruce", results_conversion$scenario, fixed=TRUE))])
slow_pine <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("slow_pine", results_conversion$scenario, fixed=TRUE))])
fast_pine <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("fast_pine", results_conversion$scenario, fixed=TRUE))])





#############

attribution_timeseries <- readRDS("plot_input/attribution_weighted_mean.rds")
value_to_offset <- attribution_timeseries$avg[which(1901:2023 %in% c(2018))]


# make figure
blues_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
greens_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300")

png("_targets/user/figures/figure5_timeseries.png",width=20,height=20,units="cm",res=300)
time_axis <- c(0, 15, 20, 25, 30)

plot(0:30,0:30,type="n",ylim=c(115,140),ylab="Dpaw40",xlab="Years after conversion",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(time_axis, slow_spruce, col=greens_plot[2], type = "b", pch = 19)
lines(time_axis, fast_spruce, col=greens_plot[4], type = "b", pch = 19)
lines(time_axis, slow_pine, col=blues_plot[2], type = "b", pch = 19)
lines(time_axis, fast_pine, col=blues_plot[4], type = "b", pch = 19)
lines(time_axis, c(dwd_original, results_combination$combination_fast), col=other_cols[1], type = "b", pch = 19)
lines(time_axis, c(dwd_original, results_combination$combination_slow), col=other_cols[3], type = "b", pch = 19)

lines(time_axis,rep(slow_spruce[1]-value_to_offset, 5),lty=2,col='grey50')
text(5,117,"dpaw40 without climate change",pos=3,cex=0.9)

legend(0,125,c("Current rate spruce","Ambitious rate spruce", "Current rate pine", "Ambitious rate pine","Combination ambitious rate", "Combination current rate"),
       col=c(greens_plot[2],greens_plot[4], blues_plot[2], blues_plot[4],other_cols[1],other_cols[3]),lty=c(1,1,1,1,1,1),lwd = c(2,2,2,2,2,2),bty="n",pt.cex = 2,cex=0.8)

dev.off()

#############
# make figure only spruce

mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")

#time_axis <- c(2012, 2027, 2032, 2037, 2042)
time_axis <- c(0, 15, 20, 25, 30)

plot(0:30,0:30,type="n",ylim=c(128,138),ylab="Dpaw40",xlab="Years after conversion",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(time_axis, slow_spruce, col=col2alpha(mycols['darkblue']), type = "b", pch = 19)
lines(time_axis, fast_spruce, col=col2alpha(mycols['green']), type = "b", pch = 19)

legend(0,131,c("Current rate","Ambitious rate"),
       col=c(col2alpha(mycols['darkblue']),col2alpha(mycols['green'])),lty=c(1,1,1),lwd = c(2,2,2),bty="n",pt.cex = 2,cex=0.8)


#################################################
#################################################
# Map


shp_fast_pinespruce <- readRDS("plot_input/map_fast_pinespruce.rds")
shp_fast_spruce <- readRDS("plot_input/map_fast_spruce.rds")
shp_fast_pine <- readRDS("plot_input/map_fast_pine.rds")

colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
#legendtitle <- expression(paste("Attributed", italic(D[paw40]), "[days/year]"))
legendtitle <- "percentage - fast spruce"

pa <- ggplot(data = shp_fast_spruce)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 1), 
                    n.breaks = 7 ) +
  #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
  #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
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
                             b = 2,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
pa

legendtitle <- "percentage - fast pine"
pb <- ggplot(data = shp_fast_pine)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 1), 
                    n.breaks = 7 ) +
  #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
  #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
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
                             b = 2,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
pb


legendtitle <- "percentage - fast combined"
pc <- ggplot(data = shp_fast_pinespruce)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 1), 
                    n.breaks = 7 ) +
  #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
  #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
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
                             b = 2,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
pc


png("_targets/user/figures/figure5_maps_conversion.png",width=30,height=10,units="cm",res=300)
plot_grid(pa, pb, pc,
          labels = 'AUTO',
          hjust = 0, vjust = 0, rel_widths = c(1,1,1), ncol=3)
dev.off()

######################################################################
# map slow
shp_slow_pinespruce <- readRDS("plot_input/map_slow_pinespruce.rds")
shp_slow_spruce <- readRDS("plot_input/map_slow_spruce.rds")
shp_slow_pine <- readRDS("plot_input/map_slow_pine.rds")

colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
#legendtitle <- expression(paste("Attributed", italic(D[paw40]), "[days/year]"))
legendtitle <- "percentage - slow spruce"

pa <- ggplot(data = shp_slow_spruce)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 1), 
                    n.breaks = 7 ) +
  #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
  #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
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
                             b = 2,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
pa

legendtitle <- "percentage - slow pine"
pb <- ggplot(data = shp_slow_pine)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 1), 
                    n.breaks = 7 ) +
  #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
  #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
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
                             b = 2,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
pb


legendtitle <- "percentage - slow combined"
pc <- ggplot(data = shp_slow_pinespruce)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 1), 
                    n.breaks = 7 ) +
  #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
  #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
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
                             b = 2,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
pc


png("_targets/user/figures/figure5_maps_conversion_slow.png",width=30,height=10,units="cm",res=300)
plot_grid(pa, pb, pc,
          labels = 'AUTO',
          hjust = 0, vjust = 0, rel_widths = c(1,1,1), ncol=3)
dev.off()