library(ggplot2)
library(cowplot)
library(reshape2)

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
# results_conversion <- results_conversion[results_conversion$scenario!="fast_pine_dpaw0_4",]
# results_conversion <- results_conversion[results_conversion$scenario!="fast_pine_nfk10_4",]
# results_conversion <- results_conversion[results_conversion$scenario!="slow_pine_withoutage_4",]

timeseries_combination_fast <- tar_read(timeseries_combination_fast)
timeseries_combination_slow <- tar_read(timeseries_combination_slow)
timeseries_pine_fast <- tar_read(timeseries_pine_fast)
timeseries_pine_slow <- tar_read(timeseries_pine_slow)
timeseries_spruce_fast <- tar_read(timeseries_spruce_fast)
timeseries_spruce_slow <- tar_read(timeseries_spruce_slow)

dwd_original <- results_conversion$avg_dpaw40[results_conversion$scenario=="dwd_23_corrected"]
slow_spruce <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("slow_spruce", results_conversion$scenario, fixed=TRUE))])
fast_spruce <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("fast_spruce", results_conversion$scenario, fixed=TRUE))])
slow_pine <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("slow_pine_", results_conversion$scenario, fixed=TRUE))])
fast_pine <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("fast_pine_", results_conversion$scenario, fixed=TRUE))])
fast_pinespruce <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("fast_pinespruce_", results_conversion$scenario, fixed=TRUE))])
slow_pinespruce <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("slow_pinespruce_", results_conversion$scenario, fixed=TRUE))])
#fast_pinespruce <- c(dwd_original, timeseries_combination_fast)
#slow_pinespruce <- c(dwd_original, timeseries_combination_slow)
#fast_pine <- c(dwd_original, timeseries_pine_fast)
#slow_pine <- c(dwd_original, timeseries_pine_slow)
#fast_spruce <- c(dwd_original, timeseries_spruce_fast)
#slow_spruce <- c(dwd_original, timeseries_spruce_slow)


all_results <- data.frame(
  year = c(0, 15, 20, 25, 30),
  slow_spruce = slow_spruce,
  fast_spruce = fast_spruce,
  slow_pine = slow_pine,
  fast_pine = fast_pine,
  slow_combined = slow_pinespruce,
  fast_combined = fast_pinespruce
)
all_results <- melt(all_results, id="year")


#############

attribution_timeseries <- readRDS("plot_input/attribution_weighted_mean.rds")
value_to_offset <- attribution_timeseries$avg[which(1901:2023 %in% c(2018))]


# make figure
blues_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
greens_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300")
oranges_plot <- c('#feedde','#fdd0a2','#fdae6b','#fd8d3c','#f16913','#d94801','#8c2d04')


# png("_targets/user/figures/figure5_timeseries.png",width=20,height=20,units="cm",res=300)
# time_axis <- c(0, 15, 20, 25, 30)
# 
# plot(0:30,0:30,type="n",ylim=c(115,140),ylab="Dpaw40",xlab="Years after conversion",axes=F,tck = 0.5)
# axis(1)
# axis(2)
# 
# lines(time_axis, slow_spruce, col=oranges_plot[2], type = "b", pch = 19)
# lines(time_axis, fast_spruce, col=oranges_plot[4], type = "b", pch = 19)
# lines(time_axis, slow_pine, col=blues_plot[2], type = "b", pch = 19)
# lines(time_axis, fast_pine, col=blues_plot[4], type = "b", pch = 19)
# lines(time_axis, c(dwd_original, results_combination$combination_fast), col=greens_plot[2], type = "b", pch = 19)
# lines(time_axis, c(dwd_original, results_combination$combination_slow), col=greens_plot[4], type = "b", pch = 19)
# 
# lines(time_axis,rep(slow_spruce[1]-value_to_offset, 5),lty=2,col='grey50')
# text(5,117,"dpaw40 without climate change",pos=3,cex=0.9)
# 
# legend(0,125,c("Current rate spruce","Ambitious rate spruce", "Current rate pine", "Ambitious rate pine","Combination ambitious rate", "Combination current rate"),
#        col=c(oranges_plot[2],oranges_plot[4], blues_plot[2], blues_plot[4],greens_plot[2],greens_plot[4]),lty=c(1,1,1,1,1,1),lwd = c(2,2,2,2,2,2),bty="n",pt.cex = 2,cex=0.8)
# 
# dev.off()



## ggplot version
cols_in_plot <- c(oranges_plot[2], oranges_plot[4], blues_plot[2], blues_plot[4], greens_plot[2],greens_plot[4])

p_time <- ggplot(data=all_results, aes(x=year, y=value, color=variable)) +
  geom_line() + geom_point() +
  scale_color_manual(values = cols_in_plot,
                     labels = c("Current rate spruce","Ambitious rate spruce","Current rate pine","Ambitious rate pine","Combination current rate", "Combination ambitious rate")) +
  # extras
  #geom_hline(yintercept = slow_spruce[1]-value_to_offset, linetype="dashed", color = "grey50", size=0.2) +
  #annotate("text", x=5, y=120, label="dpaw40 without climate change") +
  # labels and legend
  labs(x = "Years after conversion", y= expression(paste(italic(D[paw40])," [days/year]"))) +
  guides(colour = guide_legend(position="inside")) +
  theme_classic() +
  theme(legend.position.inside = c(0.2, 0.28),legend.title=element_blank())
   #     plot.margin=unit(c(5,0,5,0.5), 'cm'))
p_time

png("_targets/user/figures/figure5_timeseries.png",width=15,height=10,units="cm",res=300)
plot_grid(p_time, nrow=1)
dev.off()

#################################################
#################################################
# Map


shp_fast_pinespruce <- readRDS("plot_input/map_fast_pinespruce.rds")
shp_fast_spruce <- readRDS("plot_input/map_fast_spruce.rds")
shp_fast_pine <- readRDS("plot_input/map_fast_pine.rds")
shp_test_nans <- readRDS("plot_input/map_testnans.rds")

colours_for_plot <- c('#feedde','#fdd0a2','#fdae6b','#fd8d3c','#f16913','#d94801','#8c2d04')
#legendtitle <- expression(paste("Attributed", italic(D[paw40]), "[days/year]"))
legendtitle <- "Spruce [%]"


fs_legend <- ggplot(data = shp_fast_spruce)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  #scale_<color/fill>_manual(values = c('array', 'of', 'colors', 'to', 'use'))
  #scale_color_manual(values=c("grey","yellow","green","blue","red","black"))+
  #scale_fill_manual(values=c("grey","yellow","green","blue","red","black"))+
  scale_fill_stepsn(colours = c('grey',colours_for_plot[2:6]),
                    limits = c(-0.25, 1), 
                    breaks = c(-0.25, 0, 0.25, 0.5, 0.75, 1.0),
                    na.value = 'grey') +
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
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
fs <- fs_legend + theme(legend.position = "none")
fs_legend

colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
legendtitle <- "Pine [%]"
fp_legend <- ggplot(data = shp_fast_pine)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = c('grey',colours_for_plot[2:6]),
                    limits = c(-0.25, 1), 
                    breaks = c(-0.25, 0, 0.25, 0.5, 0.75, 1.0),
                    na.value = 'grey') +
  #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
  #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle, title = "Ambitious rate") +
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
        plot.title = element_text(size=16),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
fp <- fp_legend + theme(legend.position = "none")
fp
fp_legend

colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
legendtitle <- "Combined [%]"
fc_legend <- ggplot(data = shp_fast_pinespruce)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = c("grey",colours_for_plot[2:6]),
                    limits = c(-0.25, 1), 
                    breaks = c(-0.25, 0, 0.25, 0.5, 0.75, 1.0),
                    na.value = 'grey') +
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
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
fc <- fc_legend + theme(legend.position = "none")


# png("_targets/user/figures/figure5_maps_conversion.png",width=30,height=10,units="cm",res=300)
# plot_grid(pa, pb, pc,
#           labels = 'AUTO',
#           hjust = 0, vjust = 0, rel_widths = c(1,1,1), ncol=3)
# dev.off()

######################################################################
# map slow
shp_slow_pinespruce <- readRDS("plot_input/map_slow_pinespruce.rds")
shp_slow_spruce <- readRDS("plot_input/map_slow_spruce.rds")
shp_slow_pine <- readRDS("plot_input/map_slow_pine.rds")

colours_for_plot <- c('#feedde','#fdd0a2','#fdae6b','#fd8d3c','#f16913','#d94801','#8c2d04')
#legendtitle <- expression(paste("Attributed", italic(D[paw40]), "[days/year]"))
legendtitle <- "Spruce [%]"

ss_legend <- ggplot(data = shp_slow_spruce)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = c("grey",colours_for_plot[2:6]),
                    limits = c(-0.25, 1), 
                    breaks = c(-0.25, 0, 0.25, 0.5, 0.75, 1.0),
                    na.value = 'grey') +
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
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
ss <- ss_legend + theme(legend.position = "none")

colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
legendtitle <- "Pine [%]"
sp_legend <- ggplot(data = shp_slow_pine)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = c("grey",colours_for_plot[2:6]),
                    limits = c(-0.25, 1), 
                    breaks = c(-0.25, 0, 0.25, 0.5, 0.75, 1.0),
                    na.value = 'grey') +
  #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
  #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle, title="Current rate") +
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
        plot.title = element_text(size=16),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
sp <- sp_legend + theme(legend.position = "none")

colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
legendtitle <- "Combined [%]"
sc_legend <- ggplot(data = shp_slow_pinespruce)+
  geom_sf(aes(fill = contribution), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = c("grey",colours_for_plot[2:6]),
                    limits = c(-0.25, 1), 
                    breaks = c(-0.25, 0, 0.25, 0.5, 0.75, 1.0),
                    na.value = 'grey') +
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
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
sc <- sc_legend + theme(legend.position = "none")


#png("_targets/user/figures/figure5_maps_conversion_slow.png",width=30,height=10,units="cm",res=300)
#plot_grid(pa, pb, pc,
#          labels = 'AUTO',
#          hjust = 0, vjust = 0, rel_widths = c(1,1,1), ncol=3)
#dev.off()

##############

legend_spruce <- get_legend(fs_legend)
prow_spruce <- plot_grid(
  ss, fs,
  align = 'vh',
  nrow = 1
)
row_spruce <- plot_grid(prow_spruce, legend_spruce, rel_widths = c(3, 0.5))



legend_pine <- get_legend(fp_legend)
prow_pine <- plot_grid(
  sp, fp,
  align = 'vh',
  nrow = 1
)
row_pine <- plot_grid(prow_pine, legend_pine, rel_widths = c(3, 0.5))



legend_combination <- get_legend(fc_legend)
prow_combination <- plot_grid(
  sc, fc,
  align = 'vh',
  nrow = 1
)
row_combination <- plot_grid(prow_combination, legend_combination, rel_widths = c(3,0.5))
#row_combination

#png("_targets/user/figures/figure5_allmaps.png",width=15,height=20,units="cm",res=300)
#plot_grid(plot_grid(row_pine, row_spruce, row_combination, nrow=3, align = 'vh'))
#dev.off()


allmaps <- plot_grid(row_pine, row_spruce, row_combination, nrow=3, align = 'vh')
#allmaps

png("_targets/user/figures/figure5_complete.png",width=30,height=20,units="cm",res=300)
plot_grid(p_time, allmaps, nrow=1)
dev.off()



png("_targets/user/figures/figure5_maps.png",width=15,height=20,units="cm",res=300)
plot_grid(allmaps, nrow=1)
dev.off()




